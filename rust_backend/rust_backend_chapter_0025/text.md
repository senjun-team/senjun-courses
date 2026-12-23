# Глава 2.5. Практика. Пиццерия с базой данных

В конце первого модуля мы написали API пиццерии, которое хранит меню и заказы в памяти. В этой главе переведём его на PostgreSQL: опишем таблицы миграцией, вынесем запросы в репозитории и сохраним заказ в транзакции. Маршруты и формат JSON останутся прежними, поэтому для клиента API не изменится.

## Подготовка

Добавим в проект sqlx, а в Axum — фичу `macros`, которая понадобится для `FromRef`:

```bash
cargo add sqlx --no-default-features \
    --features runtime-tokio,postgres,macros,migrate
cargo add axum --features macros
```

Базу данных запустим так же, как для сервиса фиче-флагов, через `docker-compose.yaml`:

```yaml
services:
  db:
    image: postgres:18
    environment:
      POSTGRES_USER: pizzeria
      POSTGRES_PASSWORD: pass
      POSTGRES_DB: pizzeria
    ports:
      - "5432:5432"
    volumes:
      - pgdata:/var/lib/postgresql
    healthcheck:
      test: ["CMD-SHELL", "pg_isready -U pizzeria"]
      interval: 2s
      timeout: 3s
      retries: 10

volumes:
  pgdata:
```

Адрес базы положим в файл `.env`:

```env
DATABASE_URL=postgres://pizzeria:pass@localhost:5432/pizzeria
```

Модуль `state.rs` больше не нужен, вместо него появится `repository.rs` с запросами к базе данных.

## Таблицы

Создадим миграцию:

```bash
cargo sqlx migrate add -r init
```

В ней опишем три таблицы: меню, заказы и позиции заказов:

```sql
CREATE TABLE pizzas (
    id    SERIAL  PRIMARY KEY,
    name  TEXT    NOT NULL UNIQUE,
    price INTEGER NOT NULL CHECK (price > 0)
);

INSERT INTO pizzas (name, price) VALUES
    ('Маргарита', 490),
    ('Пепперони', 590),
    ('Четыре сыра', 650),
    ('Гавайская', 550);

CREATE TYPE order_status AS ENUM (
    'new', 'cooking', 'delivering', 'delivered', 'cancelled'
);

CREATE TABLE orders (
    id       SERIAL       PRIMARY KEY,
    customer TEXT         NOT NULL,
    address  TEXT         NOT NULL,
    status   order_status NOT NULL DEFAULT 'new',
    total    INTEGER      NOT NULL
);

CREATE TABLE order_items (
    id       SERIAL  PRIMARY KEY,
    order_id INTEGER NOT NULL REFERENCES orders (id),
    pizza_id INTEGER NOT NULL REFERENCES pizzas (id),
    price    INTEGER NOT NULL,
    quantity INTEGER NOT NULL CHECK (quantity BETWEEN 1 AND 10)
);
```

Меню заполняется прямо в миграции, поэтому пиццы появятся в базе при первом запуске.

Для статуса заказа создан отдельный тип `order_status` — перечисление PostgreSQL. В такую колонку нельзя записать ничего, кроме пяти перечисленных значений, даже если в коде окажется ошибка.

Позиции заказа лежат в отдельной таблице и ссылаются на заказ и пиццу через `REFERENCES`. Такое ограничение называется внешним ключом: база не даст создать позицию для несуществующего заказа или пиццы. Цена хранится и в позиции, как и в первой версии.

В файле `.down.sql` удалим всё в обратном порядке, потому что таблица `order_items` ссылается на остальные:

```sql
DROP TABLE IF EXISTS order_items;
DROP TABLE IF EXISTS orders;
DROP TYPE IF EXISTS order_status;
DROP TABLE IF EXISTS pizzas;
```

## Модели

Модели почти не меняются. В PostgreSQL нет беззнаковых целых, а `INTEGER` и `SERIAL` соответствуют `i32`, поэтому все `u32` и `u64` в моделях заменим на `i32`.

Чтобы sqlx умел читать и записывать `OrderStatus`, добавим к перечислению `sqlx::Type`:

```rust
// src/models.rs
#[derive(Clone, Copy, Debug, PartialEq, Serialize, Deserialize)]
#[derive(sqlx::Type)]
#[serde(rename_all = "snake_case")]
#[sqlx(type_name = "order_status", rename_all = "snake_case")]
pub enum OrderStatus {
    New,
    Cooking,
    Delivering,
    Delivered,
    Cancelled,
}
```

Атрибут `type_name` связывает перечисление с типом `order_status` в базе, а `rename_all` задаёт те же названия значений, что и для JSON. Трейт `Debug` нужен макросам sqlx для анонимных структур, в которых встречается это поле.

Метод `validate` у `NewOrder` и метод `can_change_to` у статуса остаются без изменений. А вот `Clone` для `Pizza`, `OrderItem` и `Order` больше не нужен: данные приходят из базы, и копировать их из общего хранилища не придётся.

## Ошибки

Чтобы применять оператор `?` к запросам, добавим к `AppError` преобразование из ошибки sqlx:

```rust
// src/error.rs
impl From<sqlx::Error> for AppError {
    fn from(err: sqlx::Error) -> Self {
        AppError::Internal(err.into())
    }
}
```

## Репозиторий меню

С меню всё просто: два запроса на чтение.

```rust
// src/repository.rs
use sqlx::PgPool;

use crate::error::AppError;
use crate::models::{
    NewOrder, Order, OrderItem, OrderStatus, OrderSummary, Pizza,
};

#[derive(Clone)]
pub struct MenuRepository {
    pool: PgPool,
}

impl MenuRepository {
    pub fn new(pool: PgPool) -> Self {
        Self { pool }
    }

    pub async fn list(&self) -> Result<Vec<Pizza>, AppError> {
        let pizzas = sqlx::query_as!(
            Pizza,
            "SELECT id, name, price FROM pizzas ORDER BY id"
        )
        .fetch_all(&self.pool)
        .await?;
        Ok(pizzas)
    }

    pub async fn find(
        &self,
        id: i32,
    ) -> Result<Option<Pizza>, AppError> {
        let pizza = sqlx::query_as!(
            Pizza,
            "SELECT id, name, price FROM pizzas WHERE id = $1",
            id
        )
        .fetch_optional(&self.pool)
        .await?;
        Ok(pizza)
    }
}
```

## Репозиторий заказов

### Создание заказа

Создание заказа состоит из нескольких шагов. Сначала одним запросом получим все пиццы из заказа. Оператор `ANY` проверяет, что `id` входит в переданный массив:

```rust
#[derive(Clone)]
pub struct OrderRepository {
    pool: PgPool,
}

impl OrderRepository {
    pub fn new(pool: PgPool) -> Self {
        Self { pool }
    }

    pub async fn create(
        &self,
        new: &NewOrder,
    ) -> Result<Order, AppError> {
        let ids: Vec<i32> =
            new.items.iter().map(|item| item.pizza_id).collect();
        let pizzas = sqlx::query_as!(
            Pizza,
            "SELECT id, name, price FROM pizzas WHERE id = ANY($1)",
            &ids
        )
        .fetch_all(&self.pool)
        .await?;
```

Дальше, как и в первой версии, соберём позиции заказа и посчитаем сумму. Если какой-то пиццы нет среди найденных, вернём ошибку:

```rust
        let mut items = Vec::new();
        for item in &new.items {
            let pizza = pizzas
                .iter()
                .find(|pizza| pizza.id == item.pizza_id)
                .ok_or_else(|| {
                    AppError::Validation(format!(
                        "пиццы с id {} нет в меню",
                        item.pizza_id
                    ))
                })?;
            items.push(OrderItem {
                pizza_id: pizza.id,
                name: pizza.name.clone(),
                price: pizza.price,
                quantity: item.quantity,
            });
        }
        let total: i32 =
            items.iter().map(|i| i.price * i.quantity).sum();
```

Тип `total` указан явно. Компилятор не может вывести его сам, потому что значение передаётся в макрос sqlx.

Теперь сохраним заказ. Это несколько запросов: один в таблицу `orders` и по одному на каждую позицию. Если вставка позиции завершится ошибкой, в базе останется заказ без пицц. Поэтому все запросы выполняются в одной транзакции:

```rust
        let mut tx = self.pool.begin().await?;
        let id = sqlx::query_scalar!(
            "INSERT INTO orders (customer, address, total)
             VALUES ($1, $2, $3) RETURNING id",
            new.customer,
            new.address,
            total
        )
        .fetch_one(&mut *tx)
        .await?;
        for item in &items {
            sqlx::query!(
                "INSERT INTO order_items
                     (order_id, pizza_id, price, quantity)
                 VALUES ($1, $2, $3, $4)",
                id,
                item.pizza_id,
                item.price,
                item.quantity
            )
            .execute(&mut *tx)
            .await?;
        }
        tx.commit().await?;

        Ok(Order {
            id,
            customer: new.customer.clone(),
            address: new.address.clone(),
            status: OrderStatus::New,
            items,
            total,
        })
    }
```

Статус в запросе не указан, база подставит значение по умолчанию `new` из определения таблицы.

### Получение заказа

Заказ собирается из двух запросов: сам заказ и его позиции вместе с названиями пицц из таблицы `pizzas`:

```rust
    pub async fn find(
        &self,
        id: i32,
    ) -> Result<Option<Order>, AppError> {
        let Some(row) = sqlx::query!(
            r#"SELECT id, customer, address, total,
                      status AS "status: OrderStatus"
               FROM orders WHERE id = $1"#,
            id
        )
        .fetch_optional(&self.pool)
        .await?
        else {
            return Ok(None);
        };

        let items = sqlx::query_as!(
            OrderItem,
            "SELECT i.pizza_id, p.name, i.price, i.quantity
             FROM order_items i JOIN pizzas p ON p.id = i.pizza_id
             WHERE i.order_id = $1 ORDER BY i.id",
            id
        )
        .fetch_all(&self.pool)
        .await?;

        Ok(Some(Order {
            id: row.id,
            customer: row.customer,
            address: row.address,
            status: row.status,
            items,
            total: row.total,
        }))
    }
```

Псевдоним `"status: OrderStatus"` сообщает макросу, в какой тип Rust читать колонку.

### Список заказов

Фильтр по статусу необязательный. Чтобы не писать два запроса, условие составлено так, что при `NULL` оно выполняется для всех строк:

```rust
    pub async fn list(
        &self,
        status: Option<OrderStatus>,
    ) -> Result<Vec<OrderSummary>, AppError> {
        let orders = sqlx::query_as!(
            OrderSummary,
            r#"SELECT id, customer, total,
                      status AS "status: OrderStatus"
               FROM orders
               WHERE $1::order_status IS NULL OR status = $1
               ORDER BY id"#,
            status as Option<OrderStatus>
        )
        .fetch_all(&self.pool)
        .await?;
        Ok(orders)
    }
```

Запись `status as Option<OrderStatus>` так же подсказывает макросу тип параметра.

### Смена статуса

В первой версии проверка и изменение статуса выполнялись под одним мьютексом. Теперь заказы могут менять несколько копий сервера одновременно и мьютекс в памяти процесса здесь не поможет. Если два запроса одновременно прочитают статус `new`, один может перевести заказ в `cooking`, а другой в `cancelled`.

Защититься от этого поможет транзакция с блокировкой строки. Конструкция `FOR UPDATE` блокирует прочитанную строку до конца транзакции. Второй запрос к тому же заказу будет ждать, пока первый не завершится, и прочитает уже новый статус:

```rust
    pub async fn update_status(
        &self,
        id: i32,
        next: OrderStatus,
    ) -> Result<(), AppError> {
        let mut tx = self.pool.begin().await?;
        let current = sqlx::query_scalar!(
            r#"SELECT status AS "status: OrderStatus"
               FROM orders WHERE id = $1 FOR UPDATE"#,
            id
        )
        .fetch_optional(&mut *tx)
        .await?
        .ok_or(AppError::NotFound("заказ не найден"))?;

        if !current.can_change_to(next) {
            return Err(AppError::Conflict(format!(
                "нельзя перевести заказ из статуса {} в {}",
                current.as_str(),
                next.as_str()
            )));
        }
        sqlx::query!(
            "UPDATE orders SET status = $2 WHERE id = $1",
            id,
            next as OrderStatus
        )
        .execute(&mut *tx)
        .await?;
        tx.commit().await?;
        Ok(())
    }
}
```

Если переход запрещён, функция выходит с ошибкой без `commit` и транзакция откатывается вместе с блокировкой.

## Хендлеры

Хендлеры стали короче. Теперь вся работа с данными перешла в репозитории. Каждый хендлер получает только тот репозиторий, который ему нужен:

```rust
// src/handlers.rs
use axum::{
    extract::{Path, Query, State},
    http::StatusCode,
    Json,
};

use crate::error::AppError;
use crate::models::{
    NewOrder, Order, OrderFilter, OrderSummary, Pizza, StatusUpdate,
};
use crate::repository::{MenuRepository, OrderRepository};

pub async fn list_menu(
    State(menu): State<MenuRepository>,
) -> Result<Json<Vec<Pizza>>, AppError> {
    Ok(Json(menu.list().await?))
}

pub async fn get_pizza(
    State(menu): State<MenuRepository>,
    Path(id): Path<i32>,
) -> Result<Json<Pizza>, AppError> {
    let pizza = menu
        .find(id)
        .await?
        .ok_or(AppError::NotFound("пицца не найдена"))?;
    Ok(Json(pizza))
}

pub async fn create_order(
    State(orders): State<OrderRepository>,
    Json(new): Json<NewOrder>,
) -> Result<(StatusCode, Json<Order>), AppError> {
    new.validate()?;
    let order = orders.create(&new).await?;
    Ok((StatusCode::CREATED, Json(order)))
}

pub async fn get_order(
    State(orders): State<OrderRepository>,
    Path(id): Path<i32>,
) -> Result<Json<Order>, AppError> {
    let order = orders
        .find(id)
        .await?
        .ok_or(AppError::NotFound("заказ не найден"))?;
    Ok(Json(order))
}

pub async fn list_orders(
    State(orders): State<OrderRepository>,
    Query(filter): Query<OrderFilter>,
) -> Result<Json<Vec<OrderSummary>>, AppError> {
    Ok(Json(orders.list(filter.status).await?))
}

pub async fn update_status(
    State(orders): State<OrderRepository>,
    Path(id): Path<i32>,
    Json(update): Json<StatusUpdate>,
) -> Result<Json<Order>, AppError> {
    orders.update_status(id, update.status).await?;
    let order = orders
        .find(id)
        .await?
        .ok_or(AppError::NotFound("заказ не найден"))?;
    Ok(Json(order))
}
```

## Сборка приложения

Оба репозитория кладём в состояние приложения. Атрибут `FromRef` позволяет хендлерам извлекать из него только нужную часть:

```rust
// src/main.rs
mod error;
mod handlers;
mod models;
mod repository;

use std::time::Duration;

use anyhow::Context;
use axum::{
    extract::FromRef,
    routing::{get, patch},
    Router,
};
use sqlx::postgres::PgPoolOptions;
use tokio::net::TcpListener;

use crate::repository::{MenuRepository, OrderRepository};

#[derive(Clone, FromRef)]
struct AppState {
    menu: MenuRepository,
    orders: OrderRepository,
}
```

В `Config` добавим адрес базы данных:

```rust
struct Config {
    host: String,
    port: u16,
    database_url: String,
}

impl Config {
    fn from_env() -> anyhow::Result<Self> {
        // чтение HOST и PORT, как раньше
        let database_url = std::env::var("DATABASE_URL")
            .context("не задана переменная DATABASE_URL")?;
        Ok(Self { host, port, database_url })
    }
}
```

В `main` перед сборкой роутера подключаемся к базе, применяем миграции и создаём репозитории. Оба репозитория работают с одним пулом соединений:

```rust
#[tokio::main]
async fn main() -> anyhow::Result<()> {
    dotenvy::dotenv().ok();
    let config = Config::from_env()?;

    let pool = PgPoolOptions::new()
        .max_connections(5)
        .acquire_timeout(Duration::from_secs(3))
        .connect(&config.database_url)
        .await
        .context("не удалось подключиться к базе данных")?;
    sqlx::migrate!()
        .run(&pool)
        .await
        .context("не удалось применить миграции")?;

    let state = AppState {
        menu: MenuRepository::new(pool.clone()),
        orders: OrderRepository::new(pool),
    };

    // маршруты те же, что и раньше
    let router = Router::new()
        // ...
        .with_state(state);

    // запуск сервера без изменений
}
```

## Проверка

Запустим базу и сервер:

```bash
docker compose up -d --wait
cargo run
```

Запросы из прошлой версии работают так же. Создадим заказ:

```bash
curl -i -H 'content-type: application/json' \
    -d '{"customer":"Анна","address":"ул. Ленина, 1",
         "items":[{"pizza_id":1,"quantity":2},
                  {"pizza_id":3,"quantity":1}]}' \
    http://127.0.0.1:3000/orders
```

```text
HTTP/1.1 201 Created
{"id":1,"customer":"Анна","address":"ул. Ленина, 1","status":"new",
"items":[{"pizza_id":1,"name":"Маргарита","price":490,"quantity":2},
{"pizza_id":3,"name":"Четыре сыра","price":650,"quantity":1}],
"total":1630}
```

Теперь заказ лежит в базе данных. Посмотрим на его позиции через `psql`:

```bash
docker compose exec db psql -U pizzeria -d pizzeria \
    -c 'SELECT * FROM order_items'
```

```text
 id | order_id | pizza_id | price | quantity
----+----------+----------+-------+----------
  1 |        1 |        1 |   490 |        2
  2 |        1 |        3 |   650 |        1
```

Если перезапустить сервер, запрос `GET /orders/1` вернёт тот же заказ.

Полный код этой главы можно посмотреть в [ветке `v2-database`](https://github.com/Jadedboat780/Pizzeria-backend/tree/v2-database) репозитория.

Пиццерия теперь хранит данные в базе и готова к нескольким копиям сервера. В следующем модуле добавим ей логирование, тесты и запуск в Docker.
