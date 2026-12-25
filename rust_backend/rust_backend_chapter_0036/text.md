# Глава 3.6. Практика. Пиццерия готовится к запуску

Пиццерия уже хранит меню и заказы в PostgreSQL. В этой главе подготовим её к работе на боевом сервере. Для этого подключим middleware и логирование, напишем тесты, научим сервер корректно останавливаться и соберём его в Docker-образ. Маршруты и формат JSON не изменятся, поэтому для клиента API останется прежним.

## Подготовка

Добавим зависимости:

```bash
cargo add tracing
cargo add tracing-subscriber --features env-filter
cargo add tower --features util
cargo add tower-http --features trace,request-id,timeout,catch-panic
cargo add tokio --features macros,rt-multi-thread,signal
cargo add --dev axum-test
cargo add --dev testcontainers-modules --features postgres
```

Теперь код разложен так:

```text
src/
├── lib.rs         — состояние, middleware и сборка роутера
├── main.rs        — настройки, логи и запуск сервера
├── error.rs       — тип ошибки AppError
├── models.rs      — пиццы, заказы и их проверка
├── repository.rs  — запросы к базе данных
└── handlers.rs    — хендлеры
tests/
└── orders.rs      — интеграционные тесты
```

## Приложение как библиотека

Чтобы интеграционные тесты могли собрать приложение, перенесём состояние и сборку роутера из `main.rs` в `lib.rs`. Модули объявляются там же и становятся публичными:

```rust
// src/lib.rs
pub mod error;
pub mod handlers;
pub mod models;
pub mod repository;

use crate::repository::{MenuRepository, OrderRepository};

#[derive(Clone, FromRef)]
pub struct AppState {
    pub menu: MenuRepository,
    pub orders: OrderRepository,
}

impl AppState {
    pub fn new(pool: PgPool) -> Self {
        Self {
            menu: MenuRepository::new(pool.clone()),
            orders: OrderRepository::new(pool),
        }
    }
}
```

Метод `new` создаёт оба репозитория из одного пула. Его вызывают и `main`, и тесты, поэтому создание состояния не придётся повторять.

## Middleware

Каждый запрос будем записывать в лог внутри отдельного спана. Функция `make_span` добавляет в него метод, путь и идентификатор из заголовка `x-request-id`:

```rust
// src/lib.rs
fn make_span(req: &Request) -> tracing::Span {
    let request_id = req
        .headers()
        .get("x-request-id")
        .and_then(|value| value.to_str().ok())
        .unwrap_or("-");
    tracing::info_span!(
        "request",
        method = %req.method(),
        uri = %req.uri(),
        request_id,
    )
}
```

Функция `app` собирает роутер и оборачивает его в middleware:

```rust
// src/lib.rs
pub fn app(state: AppState) -> Router {
    let trace = TraceLayer::new_for_http()
        .make_span_with(make_span)
        .on_response(DefaultOnResponse::new().level(Level::INFO));
    let layers = ServiceBuilder::new()
        .layer(SetRequestIdLayer::x_request_id(MakeRequestUuid))
        .layer(trace)
        .layer(PropagateRequestIdLayer::x_request_id())
        .layer(CatchPanicLayer::new())
        .layer(TimeoutLayer::with_status_code(
            StatusCode::REQUEST_TIMEOUT,
            Duration::from_secs(5),
        ));

    Router::new()
        .route("/menu", get(handlers::list_menu))
        .route("/menu/{id}", get(handlers::get_pizza))
        .route(
            "/orders",
            get(handlers::list_orders).post(handlers::create_order),
        )
        .route("/orders/{id}", get(handlers::get_order))
        .route("/orders/{id}/status", patch(handlers::update_status))
        .route("/health", get(handlers::health))
        .layer(layers)
        .with_state(state)
}
```

Слои выполняются сверху вниз:

- `SetRequestIdLayer` создаёт идентификатор запроса, если клиент его не прислал
- `TraceLayer` открывает спан и пишет в лог результат
- `PropagateRequestIdLayer` копирует идентификатор в ответ
- `CatchPanicLayer` превращает панику в хендлере в ответ `500`
- `TimeoutLayer` прерывает запрос, который выполняется дольше 5 секунд

## Логирование

В `AppError` внутренние ошибки до сих пор выводились через `eprintln!`. Заменим его на `tracing::error!`, чтобы ошибки попадали в лог вместе с идентификатором запроса:

```rust
// src/error.rs
let message = match &self {
    AppError::Internal(err) => {
        tracing::error!("внутренняя ошибка: {err:#}");
        "внутренняя ошибка сервера".to_string()
    }
    other => other.to_string(),
};
```

Создание заказа главное событие пиццерии, поэтому запишем его в лог с номером и суммой заказа:

```rust
// src/handlers.rs
pub async fn create_order(
    State(orders): State<OrderRepository>,
    Json(new): Json<NewOrder>,
) -> Result<(StatusCode, Json<Order>), AppError> {
    new.validate()?;
    let order = orders.create(&new).await?;
    tracing::info!(
        order_id = order.id,
        total = order.total,
        "заказ создан"
    );
    Ok((StatusCode::CREATED, Json(order)))
}
```

## Проверка работоспособности

Добавим маршрут `/health`, который проверяет базу данных. Простейший запрос выполняет новый метод репозитория меню:

```rust
// src/repository.rs
impl MenuRepository {
    pub async fn ping(&self) -> Result<(), AppError> {
        sqlx::query("SELECT 1").execute(&self.pool).await?;
        Ok(())
    }
}
```

```rust
// src/handlers.rs
pub async fn health(
    State(menu): State<MenuRepository>,
) -> Result<&'static str, AppError> {
    menu.ping().await?;
    Ok("ok")
}
```

## Запуск и остановка

В `main.rs` остаются настройки, подписчик tracing, подключение к базе и запуск сервера. Настройки читаем из переменных окружения:

```rust
// src/main.rs
struct Config {
    host: String,
    port: u16,
    database_url: String,
}

impl Config {
    fn from_env() -> anyhow::Result<Self> {
        let host = std::env::var("HOST")
            .unwrap_or_else(|_| "127.0.0.1".to_string());
        let port = std::env::var("PORT")
            .unwrap_or_else(|_| "3000".to_string())
            .parse()
            .context("PORT должен быть числом от 0 до 65535")?;
        let database_url = std::env::var("DATABASE_URL")
            .context("не задана переменная DATABASE_URL")?;
        Ok(Self {
            host,
            port,
            database_url,
        })
    }
}
```

Функция `shutdown_signal` ждёт `Ctrl+C` или сигнал `SIGTERM`, который отправляет Docker при остановке контейнера:

```rust
// src/main.rs
async fn shutdown_signal() {
    let ctrl_c = async {
        signal::ctrl_c()
            .await
            .expect("не удалось установить обработчик Ctrl+C");
    };

    #[cfg(unix)]
    let terminate = async {
        signal::unix::signal(signal::unix::SignalKind::terminate())
            .expect("не удалось установить обработчик SIGTERM")
            .recv()
            .await;
    };
    #[cfg(not(unix))]
    let terminate = std::future::pending::<()>();

    tokio::select! {
        _ = ctrl_c => {},
        _ = terminate => {},
    }
    tracing::info!("получен сигнал завершения");
}
```

Сигнал `SIGTERM` есть только в Unix-подобных системах, поэтому его обработчик помечен атрибутом `#[cfg(unix)]`. На Windows функция ждёт только `Ctrl+C`.

Осталось собрать всё в `main`. После сигнала сервер перестаёт принимать новые соединения, дожидается текущих запросов и закрывает пул:

```rust
// src/main.rs
use pizzeria::{app, AppState};

#[tokio::main]
async fn main() -> anyhow::Result<()> {
    dotenvy::dotenv().ok();
    let filter = EnvFilter::try_from_default_env()
        .unwrap_or_else(|_| EnvFilter::new("info,sqlx=warn"));
    tracing_subscriber::fmt().with_env_filter(filter).init();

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

    let listener =
        TcpListener::bind((config.host.as_str(), config.port)).await?;
    tracing::info!("пиццерия работает на {}", listener.local_addr()?);

    axum::serve(listener, app(AppState::new(pool.clone())))
        .with_graceful_shutdown(shutdown_signal())
        .await?;

    pool.close().await;
    tracing::info!("пиццерия остановлена");
    Ok(())
}
```

Адрес читается из переменной `HOST`, поэтому в Docker сервер сможет слушать `0.0.0.0`.

## Тесты

### Модульные тесты

Правила смены статуса и проверка заказа — самая важная логика пиццерии и её легко проверить без базы данных. Добавим тесты в конец `models.rs`:

```rust
// src/models.rs
#[cfg(test)]
mod tests {
    use super::*;
    use OrderStatus::*;

    fn order(items: Vec<(i32, i32)>) -> NewOrder {
        NewOrder {
            customer: "Анна".to_string(),
            address: "ул. Ленина, 1".to_string(),
            items: items
                .into_iter()
                .map(|(pizza_id, quantity)| NewOrderItem {
                    pizza_id,
                    quantity,
                })
                .collect(),
        }
    }

    #[test]
    fn allows_only_forward_transitions() {
        assert!(New.can_change_to(Cooking));
        assert!(New.can_change_to(Cancelled));
        assert!(Delivering.can_change_to(Delivered));
        assert!(!Cooking.can_change_to(Cancelled));
        assert!(!Delivered.can_change_to(Cooking));
    }

    #[test]
    fn rejects_empty_order() {
        assert!(order(vec![]).validate().is_err());
    }

    #[test]
    fn rejects_too_many_pizzas() {
        assert!(order(vec![(1, 11)]).validate().is_err());
    }

    #[test]
    fn accepts_valid_order() {
        assert!(order(vec![(1, 2), (3, 1)]).validate().is_ok());
    }
}
```

Функция `order` создаёт заказ из пар «идентификатор пиццы, количество», чтобы тесты оставались короткими.

### Интеграционные тесты

Функция `spawn_app` готовит окружение для каждого теста. Она запускает PostgreSQL в контейнере, применяет миграции и создаёт тестовый сервер. Меню заполняется прямо в миграции, поэтому в тестовой базе сразу есть пиццы. Контейнер хранится в поле `_db`. Он удаляется вместе со структурой `TestApp`, когда тест закончится.

```rust
// tests/orders.rs
use pizzeria::{app, AppState};

struct TestApp {
    server: TestServer,
    _db: ContainerAsync<Postgres>,
}

async fn spawn_app() -> TestApp {
    let db = Postgres::default()
        .with_tag("18")
        .start()
        .await
        .expect("не удалось запустить контейнер");
    let port = db.get_host_port_ipv4(5432).await.unwrap();
    let url = format!(
        "postgres://postgres:postgres@127.0.0.1:{port}/postgres"
    );

    let pool = PgPool::connect(&url).await.unwrap();
    sqlx::migrate!().run(&pool).await.unwrap();

    let server = TestServer::new(app(AppState::new(pool)));
    TestApp { server, _db: db }
}
```

Теперь сами тесты:

```rust
// tests/orders.rs
fn new_order() -> Value {
    json!({
        "customer": "Анна",
        "address": "ул. Ленина, 1",
        "items": [
            { "pizza_id": 1, "quantity": 2 },
            { "pizza_id": 3, "quantity": 1 },
        ],
    })
}

#[tokio::test]
async fn creates_order_with_total_from_menu() {
    let app = spawn_app().await;

    let response =
        app.server.post("/orders").json(&new_order()).await;

    response.assert_status(StatusCode::CREATED);
    let order = response.json::<Value>();
    assert_eq!(order["status"], "new");
    assert_eq!(order["total"], 2 * 490 + 650);
}

#[tokio::test]
async fn rejects_unknown_pizza() {
    let app = spawn_app().await;
    let order = json!({
        "customer": "Анна",
        "address": "ул. Ленина, 1",
        "items": [{ "pizza_id": 7, "quantity": 1 }],
    });

    let response = app.server.post("/orders").json(&order).await;

    response.assert_status_bad_request();
    response.assert_json(&json!({
        "error": "некорректные данные: пиццы с id 7 нет в меню"
    }));
}

#[tokio::test]
async fn cannot_cancel_cooking_order() {
    let app = spawn_app().await;
    app.server.post("/orders").json(&new_order()).await;

    let status = |status: &str| json!({ "status": status });
    app.server
        .patch("/orders/1/status")
        .json(&status("cooking"))
        .await
        .assert_status_ok();
    let response = app
        .server
        .patch("/orders/1/status")
        .json(&status("cancelled"))
        .await;

    response.assert_status(StatusCode::CONFLICT);
}
```

Первый тест проверяет, что сумму заказа считает сервер по ценам из меню. В третьем замыкание `status` собирает тело запроса для смены статуса, чтобы не повторять `json!` дважды.

Запустим все тесты:

```bash
cargo test
```

```text
running 4 tests
test models::tests::accepts_valid_order ... ok
test models::tests::allows_only_forward_transitions ... ok
test models::tests::rejects_too_many_pizzas ... ok
test models::tests::rejects_empty_order ... ok

test result: ok. 4 passed; 0 failed; 0 ignored; 0 measured;
0 filtered out; finished in 0.00s

running 3 tests
test rejects_unknown_pizza ... ok
test creates_order_with_total_from_menu ... ok
test cannot_cancel_cooking_order ... ok

test result: ok. 3 passed; 0 failed; 0 ignored; 0 measured;
0 filtered out; finished in 3.82s
```

## Docker

Репозитории пиццерии используют макросы sqlx, поэтому для сборки образа без базы данных подготовим каталог `.sqlx`, пока база запущена:

```bash
cargo sqlx prepare
```

В `.dockerignore` перечислим то, что не должно попасть в образ:

```text
target
.env
.git
```

В `Dockerfile` две стадии. Первая собирает статический исполняемый файл, вторая копирует его в пустой образ `scratch`. Переменная `SQLX_OFFLINE` велит макросам sqlx брать описания запросов из каталога `.sqlx`:

```docker
FROM rust:1.97-slim AS builder
RUN rustup target add x86_64-unknown-linux-musl
WORKDIR /usr/src/app
COPY . .
ENV SQLX_OFFLINE=true
RUN cargo build --release --target x86_64-unknown-linux-musl

FROM scratch
COPY --from=builder \
    /usr/src/app/target/x86_64-unknown-linux-musl/release/pizzeria \
    /usr/local/bin/pizzeria
USER 1000
ENV HOST=0.0.0.0
EXPOSE 3000
ENTRYPOINT ["/usr/local/bin/pizzeria"]
```

В `docker-compose.yaml` опишем приложение и базу данных. Приложение запустится только после того, как база пройдёт проверку `healthcheck`:

```yaml
services:
  app:
    build: .
    environment:
      DATABASE_URL: postgres://pizzeria:pass@db:5432/pizzeria
      RUST_LOG: info,sqlx=warn
    ports:
      - "3000:3000"
    depends_on:
      db:
        condition: service_healthy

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

## Проверка

Запустим пиццерию вместе с базой данных:

```bash
docker compose up -d --build
```

Сделаем заказ:

```bash
curl -i -H 'content-type: application/json' \
    -d '{"customer":"Анна","address":"ул. Ленина, 1",
         "items":[{"pizza_id":1,"quantity":2},
                  {"pizza_id":3,"quantity":1}]}' \
    http://127.0.0.1:3000/orders
```

```text
HTTP/1.1 201 Created
content-type: application/json
x-request-id: 9caea8d6-414b-48c6-a567-83871a8d5c30
content-length: 241
date: Sat, 19 Dec 2026 10:44:17 GMT

{"id":1,"customer":"Анна","address":"ул. Ленина, 1","status":"new",
"items":[{"pizza_id":1,"name":"Маргарита","price":490,"quantity":2},
{"pizza_id":3,"name":"Четыре сыра","price":650,"quantity":1}],
"total":1630}
```

В ответе есть заголовок `x-request-id`. По нему заказ легко найти в логе:

```bash
docker compose logs app
```

```text
INFO pizzeria: пиццерия работает на 0.0.0.0:3000
INFO request{method=POST uri=/orders request_id="9caea8d6-…"}:
pizzeria::handlers: заказ создан order_id=1 total=1630
INFO request{method=POST uri=/orders request_id="9caea8d6-…"}:
tower_http::trace::on_response: finished processing request
latency=66 ms status=201
```

Остановим контейнер командой `docker compose stop app`. Сервер получит `SIGTERM` и завершится корректно:

```text
INFO pizzeria: получен сигнал завершения
INFO pizzeria: пиццерия остановлена
```

Образ пиццерии весит 7,17 МБ.

Полный код этой главы можно посмотреть в [ветке `v3-production`](https://github.com/Jadedboat780/Pizzeria-backend/tree/v3-production) репозитория.

Пиццерия готова к запуску, но пока любой клиент может менять статус любого заказа. В следующем модуле разберёмся с аутентификацией и авторизацией и научимся ограничивать доступ к API.
