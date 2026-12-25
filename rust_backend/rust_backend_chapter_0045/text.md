# Глава 4.5. Практика. Пиццерия с пользователями

Пиццерия принимает заказы, но любой клиент может посмотреть чужие заказы и перевести любой заказ в статус «доставлен». В этой главе добавим пиццерии пользователей. Клиенты будут регистрироваться и видеть только свои заказы, а менять статус заказов смогут только сотрудники.

## Права доступа

В пиццерии будет две роли: клиент `customer` и сотрудник `staff`. Права распределим так:

| Маршрут                     | Без входа | Клиент      | Сотрудник |
| --------------------------- | --------- | ----------- | --------- |
| `GET /menu`, `/menu/{id}`   | да        | да          | да        |
| `POST /orders`              | нет       | да          | да        |
| `GET /orders`               | нет       | только свои | все       |
| `GET /orders/{id}`          | нет       | только свой | любой     |
| `PATCH /orders/{id}/status` | нет       | нет         | да        |

Меню остаётся открытым. Вход выдаёт access-токен на 15 минут и refresh-токен на 30 дней.

## Подготовка

Добавим зависимости:

```bash
cargo add argon2
cargo add jsonwebtoken --no-default-features --features rust_crypto
cargo add uuid --features v4
```

Ключ для подписи токенов добавим в `.env`:

```env
JWT_SECRET=dev-secret-change-me-0123456789abcdef
```

## Таблицы пользователей и токенов

Создадим миграцию:

```bash
cargo sqlx migrate add -r add_users
```

```sql
CREATE TYPE user_role AS ENUM ('customer', 'staff');

CREATE TABLE users (
    id            SERIAL    PRIMARY KEY,
    email         TEXT      NOT NULL UNIQUE,
    password_hash TEXT      NOT NULL,
    role          user_role NOT NULL DEFAULT 'customer'
);

CREATE TABLE refresh_tokens (
    token      TEXT        PRIMARY KEY,
    user_id    INTEGER     NOT NULL REFERENCES users (id)
                           ON DELETE CASCADE,
    expires_at TIMESTAMPTZ NOT NULL
);

ALTER TABLE orders ADD COLUMN user_id INTEGER REFERENCES users (id);
```

Сотрудников назначают прямо в базе. Колонка `user_id` может быть пустой, потому что в таблице уже есть заказы без пользователей.

Файл `.down.sql`:

```sql
ALTER TABLE orders DROP COLUMN IF EXISTS user_id;
DROP TABLE IF EXISTS refresh_tokens;
DROP TABLE IF EXISTS users;
DROP TYPE IF EXISTS user_role;
```

## Модели и ошибки

Роль и пользователь:

```rust
// src/models.rs
#[derive(
    Clone, Copy, Debug, PartialEq, Serialize, Deserialize, sqlx::Type,
)]
#[serde(rename_all = "snake_case")]
#[sqlx(type_name = "user_role", rename_all = "snake_case")]
pub enum Role {
    Customer,
    Staff,
}

#[derive(Serialize)]
pub struct User {
    pub id: i32,
    pub email: String,
    pub role: Role,
}

pub struct UserRecord {
    pub id: i32,
    pub password_hash: String,
    pub role: Role,
}
```

Данные для регистрации и входа:

```rust
// src/models.rs
fn validation(reason: &str) -> AppError {
    AppError::Validation(reason.to_string())
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Credentials {
    pub email: String,
    pub password: String,
}

impl Credentials {
    pub fn validate(&self) -> Result<(), AppError> {
        if !self.email.contains('@') {
            return Err(validation(
                "email должен содержать символ @",
            ));
        }
        if self.password.chars().count() < 8 {
            return Err(validation(
                "пароль должен быть не короче 8 символов",
            ));
        }
        Ok(())
    }
}
```

Пара токенов и запрос на её обновление:

```rust
// src/models.rs
#[derive(Serialize)]
pub struct TokenPair {
    pub access_token: String,
    pub refresh_token: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct RefreshRequest {
    pub refresh_token: String,
}
```

В `AppError` добавим два варианта. Здесь и дальше в изменённых файлах показаны только новые части, остальное заменено на `// ...`:

```rust
// src/error.rs
pub enum AppError {
    // ...
    #[error("{0}")]
    Unauthorized(&'static str),
    #[error("{0}")]
    Forbidden(&'static str),
}

impl IntoResponse for AppError {
    fn into_response(self) -> Response {
        let status = match &self {
            // ...
            AppError::Unauthorized(_) => StatusCode::UNAUTHORIZED,
            AppError::Forbidden(_) => StatusCode::FORBIDDEN,
        };
        // ...
    }
}
```

## Пароли и токены

Хеширование и проверка пароля:

```rust
// src/password.rs
use anyhow::anyhow;
use argon2::{
    password_hash::{
        phc::PasswordHash, PasswordHasher, PasswordVerifier,
    },
    Argon2,
};

pub async fn hash(password: String) -> anyhow::Result<String> {
    tokio::task::spawn_blocking(move || {
        let hash = Argon2::default()
            .hash_password(password.as_bytes())
            .map_err(|err| {
                anyhow!("не удалось получить хеш: {err}")
            })?;
        Ok(hash.to_string())
    })
    .await?
}

pub async fn verify(
    password: String,
    hash: String,
) -> anyhow::Result<bool> {
    tokio::task::spawn_blocking(move || {
        let hash = PasswordHash::new(&hash)
            .map_err(|err| anyhow!("некорректный хеш: {err}"))?;
        let result = Argon2::default()
            .verify_password(password.as_bytes(), &hash);
        Ok(result.is_ok())
    })
    .await?
}
```

Выпуск и проверка access-токенов:

```rust
// src/token.rs
use jsonwebtoken::{
    decode, encode, get_current_timestamp, DecodingKey, EncodingKey,
    Header, Validation,
};
use serde::{Deserialize, Serialize};

use crate::error::AppError;
use crate::models::Role;

const ACCESS_TTL_SECS: u64 = 15 * 60;

#[derive(Serialize, Deserialize)]
pub struct Claims {
    pub sub: String,
    pub role: Role,
    pub exp: u64,
}

#[derive(Clone)]
pub struct Tokens {
    encoding: EncodingKey,
    decoding: DecodingKey,
}

impl Tokens {
    pub fn new(secret: &str) -> anyhow::Result<Self> {
        Ok(Self {
            encoding: EncodingKey::from_secret(secret.as_bytes())?,
            decoding: DecodingKey::from_secret(secret.as_bytes())?,
        })
    }

    pub fn issue(
        &self,
        user_id: i32,
        role: Role,
    ) -> Result<String, AppError> {
        let claims = Claims {
            sub: user_id.to_string(),
            role,
            exp: get_current_timestamp() + ACCESS_TTL_SECS,
        };
        let token =
            encode(&Header::default(), &claims, &self.encoding)
                .map_err(anyhow::Error::from)?;
        Ok(token)
    }

    pub fn verify(&self, token: &str) -> Option<Claims> {
        let data = decode::<Claims>(
            token,
            &self.decoding,
            &Validation::default(),
        )
        .ok()?;
        Some(data.claims)
    }
}
```

## Экстракторы

`AuthUser` пропускает любого вошедшего пользователя:

```rust
// src/extract.rs
use axum::{
    extract::{FromRef, FromRequestParts},
    http::{header, request::Parts},
};

use crate::error::AppError;
use crate::models::Role;
use crate::token::Tokens;

pub struct AuthUser {
    pub id: i32,
    pub role: Role,
}

impl<S> FromRequestParts<S> for AuthUser
where
    Tokens: FromRef<S>,
    S: Send + Sync,
{
    type Rejection = AppError;

    async fn from_request_parts(
        parts: &mut Parts,
        state: &S,
    ) -> Result<Self, Self::Rejection> {
        let tokens = Tokens::from_ref(state);
        parts
            .headers
            .get(header::AUTHORIZATION)
            .and_then(|value| value.to_str().ok())
            .and_then(|value| value.strip_prefix("Bearer "))
            .and_then(|token| tokens.verify(token))
            .and_then(|claims| {
                let id = claims.sub.parse().ok()?;
                Some(AuthUser {
                    id,
                    role: claims.role,
                })
            })
            .ok_or(AppError::Unauthorized("требуется вход"))
    }
}
```

Добавим метод, который определяет, чьи заказы видит пользователь. `None` означает заказы всех пользователей:

```rust
// src/extract.rs
impl AuthUser {
    pub fn owner_filter(&self) -> Option<i32> {
        match self.role {
            Role::Staff => None,
            Role::Customer => Some(self.id),
        }
    }
}
```

`StaffUser` пропускает только сотрудников:

```rust
// src/extract.rs
pub struct StaffUser(pub AuthUser);

impl<S> FromRequestParts<S> for StaffUser
where
    Tokens: FromRef<S>,
    S: Send + Sync,
{
    type Rejection = AppError;

    async fn from_request_parts(
        parts: &mut Parts,
        state: &S,
    ) -> Result<Self, Self::Rejection> {
        let user = AuthUser::from_request_parts(parts, state).await?;
        if user.role != Role::Staff {
            return Err(AppError::Forbidden(
                "доступно только сотрудникам",
            ));
        }
        Ok(StaffUser(user))
    }
}
```

## Репозитории

Репозиторий пользователей:

```rust
// src/repository.rs
use sqlx::PgPool;

use crate::error::AppError;
use crate::models::{
    NewOrder, Order, OrderItem, OrderStatus, OrderSummary, Pizza,
    Role, User, UserRecord,
};

#[derive(Clone)]
pub struct UserRepository {
    pool: PgPool,
}

impl UserRepository {
    pub fn new(pool: PgPool) -> Self {
        Self { pool }
    }

    pub async fn create(
        &self,
        email: &str,
        password_hash: &str,
    ) -> Result<User, AppError> {
        sqlx::query_as!(
            User,
            r#"INSERT INTO users (email, password_hash)
               VALUES ($1, $2)
               RETURNING id, email, role AS "role: Role""#,
            email,
            password_hash
        )
        .fetch_one(&self.pool)
        .await
        .map_err(|err| match err.as_database_error() {
            Some(db) if db.is_unique_violation() => {
                AppError::Conflict(
                    "пользователь с таким email уже есть".to_string(),
                )
            }
            _ => AppError::from(err),
        })
    }

    pub async fn find_by_email(
        &self,
        email: &str,
    ) -> Result<Option<UserRecord>, AppError> {
        let user = sqlx::query_as!(
            UserRecord,
            r#"SELECT id, password_hash, role AS "role: Role"
               FROM users WHERE email = $1"#,
            email
        )
        .fetch_optional(&self.pool)
        .await?;
        Ok(user)
    }

    pub async fn find(
        &self,
        id: i32,
    ) -> Result<Option<User>, AppError> {
        let user = sqlx::query_as!(
            User,
            r#"SELECT id, email, role AS "role: Role"
               FROM users WHERE id = $1"#,
            id
        )
        .fetch_optional(&self.pool)
        .await?;
        Ok(user)
    }
}
```

Репозиторий refresh-токенов:

```rust
// src/repository.rs
#[derive(Clone)]
pub struct RefreshTokenRepository {
    pool: PgPool,
}

impl RefreshTokenRepository {
    pub fn new(pool: PgPool) -> Self {
        Self { pool }
    }

    pub async fn create(
        &self,
        user_id: i32,
    ) -> Result<String, AppError> {
        let token = uuid::Uuid::new_v4().to_string();
        sqlx::query!(
            "INSERT INTO refresh_tokens (token, user_id, expires_at)
             VALUES ($1, $2, now() + interval '30 days')",
            token,
            user_id
        )
        .execute(&self.pool)
        .await?;
        Ok(token)
    }

    pub async fn take(
        &self,
        token: &str,
    ) -> Result<Option<i32>, AppError> {
        let user_id = sqlx::query_scalar!(
            "DELETE FROM refresh_tokens
             WHERE token = $1 AND expires_at > now()
             RETURNING user_id",
            token
        )
        .fetch_optional(&self.pool)
        .await?;
        Ok(user_id)
    }

    pub async fn delete(&self, token: &str) -> Result<(), AppError> {
        sqlx::query!(
            "DELETE FROM refresh_tokens WHERE token = $1",
            token
        )
        .execute(&self.pool)
        .await?;
        Ok(())
    }
}
```

В `OrderRepository` метод `create` теперь сохраняет вместе с заказом и его владельца:

```rust
// src/repository.rs
pub async fn create(
    &self,
    new: &NewOrder,
    user_id: i32,
) -> Result<Order, AppError> {
    // ...
    let id = sqlx::query_scalar!(
        "INSERT INTO orders (customer, address, total, user_id)
         VALUES ($1, $2, $3, $4) RETURNING id",
        new.customer,
        new.address,
        total,
        user_id
    )
    .fetch_one(&mut *tx)
    .await?;
    // ...
}
```

Методы `find` и `list` получают параметр `owner` с результатом `owner_filter`:

```rust
// src/repository.rs
pub async fn find(
    &self,
    id: i32,
    owner: Option<i32>,
) -> Result<Option<Order>, AppError> {
    let Some(row) = sqlx::query!(
        r#"SELECT id, customer, address, total,
                  status AS "status: OrderStatus"
           FROM orders
           WHERE id = $1 AND ($2::int4 IS NULL OR user_id = $2)"#,
        id,
        owner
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

```rust
// src/repository.rs
pub async fn list(
    &self,
    status: Option<OrderStatus>,
    owner: Option<i32>,
) -> Result<Vec<OrderSummary>, AppError> {
    let orders = sqlx::query_as!(
        OrderSummary,
        r#"SELECT id, customer, total,
                  status AS "status: OrderStatus"
           FROM orders
           WHERE ($1::order_status IS NULL OR status = $1)
             AND ($2::int4 IS NULL OR user_id = $2)
           ORDER BY id"#,
        status as Option<OrderStatus>,
        owner
    )
    .fetch_all(&self.pool)
    .await?;
    Ok(orders)
}
```

Если `owner` равен `NULL`, условие `$2::int4 IS NULL` выполняется для любого заказа и ограничения нет.

## Хендлеры

Регистрация:

```rust
// src/auth.rs
use axum::{extract::State, http::StatusCode, Json};

use crate::error::AppError;
use crate::models::{
    Credentials, RefreshRequest, Role, TokenPair, User,
};
use crate::password;
use crate::repository::{RefreshTokenRepository, UserRepository};
use crate::token::Tokens;

pub async fn register(
    State(users): State<UserRepository>,
    Json(creds): Json<Credentials>,
) -> Result<(StatusCode, Json<User>), AppError> {
    creds.validate()?;
    let email = creds.email.trim().to_lowercase();
    let hash = password::hash(creds.password).await?;
    let user = users.create(&email, &hash).await?;
    Ok((StatusCode::CREATED, Json(user)))
}
```

Пара токенов нужна и при входе, и при обновлении, поэтому её выпускает отдельная функция:

```rust
// src/auth.rs
async fn issue_pair(
    tokens: &Tokens,
    refresh_tokens: &RefreshTokenRepository,
    user_id: i32,
    role: Role,
) -> Result<TokenPair, AppError> {
    Ok(TokenPair {
        access_token: tokens.issue(user_id, role)?,
        refresh_token: refresh_tokens.create(user_id).await?,
    })
}
```

Вход:

```rust
// src/auth.rs
const DUMMY_HASH: &str = concat!(
    "$argon2id$v=19$m=19456,t=2,p=1$",
    "z0G4uaWJIfYHZAd6tArmgw$",
    "yUlrKZxIK7XNaYk52f3wPTViAeTABSwaW6UACnLCchU",
);

pub async fn login(
    State(users): State<UserRepository>,
    State(tokens): State<Tokens>,
    State(refresh_tokens): State<RefreshTokenRepository>,
    Json(creds): Json<Credentials>,
) -> Result<Json<TokenPair>, AppError> {
    let email = creds.email.trim().to_lowercase();
    let user = users.find_by_email(&email).await?;
    let hash = match &user {
        Some(user) => user.password_hash.clone(),
        None => DUMMY_HASH.to_string(),
    };
    let valid = password::verify(creds.password, hash).await?;
    match user {
        Some(user) if valid => {
            let pair = issue_pair(
                &tokens,
                &refresh_tokens,
                user.id,
                user.role,
            )
            .await?;
            Ok(Json(pair))
        }
        _ => Err(AppError::Unauthorized("неверный email или пароль")),
    }
}
```

Обновление токенов и выход:

```rust
// src/auth.rs
pub async fn refresh(
    State(users): State<UserRepository>,
    State(tokens): State<Tokens>,
    State(refresh_tokens): State<RefreshTokenRepository>,
    Json(req): Json<RefreshRequest>,
) -> Result<Json<TokenPair>, AppError> {
    let user_id =
        refresh_tokens.take(&req.refresh_token).await?.ok_or(
            AppError::Unauthorized("refresh-токен недействителен"),
        )?;
    // роль читаем из базы: она могла измениться с прошлого входа
    let user = users.find(user_id).await?.ok_or(
        AppError::Unauthorized("refresh-токен недействителен"),
    )?;
    let pair =
        issue_pair(&tokens, &refresh_tokens, user.id, user.role)
            .await?;
    Ok(Json(pair))
}

pub async fn logout(
    State(refresh_tokens): State<RefreshTokenRepository>,
    Json(req): Json<RefreshRequest>,
) -> Result<StatusCode, AppError> {
    refresh_tokens.delete(&req.refresh_token).await?;
    Ok(StatusCode::NO_CONTENT)
}
```

Создавать и смотреть заказы может любой вошедший пользователь:

```rust
// src/handlers.rs
use axum::{
    extract::{Path, Query, State},
    http::StatusCode,
    Json,
};

use crate::error::AppError;
use crate::extract::{AuthUser, StaffUser};
use crate::models::{
    NewOrder, Order, OrderFilter, OrderSummary, Pizza, StatusUpdate,
};
use crate::repository::{MenuRepository, OrderRepository};

pub async fn create_order(
    user: AuthUser,
    State(orders): State<OrderRepository>,
    Json(new): Json<NewOrder>,
) -> Result<(StatusCode, Json<Order>), AppError> {
    new.validate()?;
    let order = orders.create(&new, user.id).await?;
    tracing::info!(
        order_id = order.id,
        user_id = user.id,
        "заказ создан"
    );
    Ok((StatusCode::CREATED, Json(order)))
}

pub async fn get_order(
    user: AuthUser,
    State(orders): State<OrderRepository>,
    Path(id): Path<i32>,
) -> Result<Json<Order>, AppError> {
    let order = orders
        .find(id, user.owner_filter())
        .await?
        .ok_or(AppError::NotFound("заказ не найден"))?;
    Ok(Json(order))
}

pub async fn list_orders(
    user: AuthUser,
    State(orders): State<OrderRepository>,
    Query(filter): Query<OrderFilter>,
) -> Result<Json<Vec<OrderSummary>>, AppError> {
    let list = orders.list(filter.status, user.owner_filter()).await?;
    Ok(Json(list))
}
```

А менять статус только сотрудник:

```rust
// src/handlers.rs
pub async fn update_status(
    _staff: StaffUser,
    State(orders): State<OrderRepository>,
    Path(id): Path<i32>,
    Json(update): Json<StatusUpdate>,
) -> Result<Json<Order>, AppError> {
    orders.update_status(id, update.status).await?;
    let order = orders
        .find(id, None)
        .await?
        .ok_or(AppError::NotFound("заказ не найден"))?;
    Ok(Json(order))
}
```

## Сборка приложения

Подключим новые модули и добавим в состояние репозитории и `Tokens`:

```rust
// src/lib.rs
pub mod auth;
pub mod extract;
pub mod password;
pub mod token;
// ...

use crate::repository::{
    MenuRepository, OrderRepository, RefreshTokenRepository,
    UserRepository,
};
use crate::token::Tokens;

#[derive(Clone, FromRef)]
pub struct AppState {
    // ...
    pub users: UserRepository,
    pub refresh_tokens: RefreshTokenRepository,
    pub tokens: Tokens,
}

impl AppState {
    pub fn new(
        pool: PgPool,
        jwt_secret: &str,
    ) -> anyhow::Result<Self> {
        Ok(Self {
            menu: MenuRepository::new(pool.clone()),
            orders: OrderRepository::new(pool.clone()),
            users: UserRepository::new(pool.clone()),
            refresh_tokens: RefreshTokenRepository::new(pool),
            tokens: Tokens::new(jwt_secret)?,
        })
    }
}
```

В функции `app` добавим маршруты для входа, а в импорт из `axum::routing` функцию `post`:

```rust
// src/lib.rs
    Router::new()
        // ...
        .route("/auth/register", post(auth::register))
        .route("/auth/login", post(auth::login))
        .route("/auth/refresh", post(auth::refresh))
        .route("/auth/logout", post(auth::logout))
        .layer(layers)
        .with_state(state)
```

Ключ для подписи читается вместе с остальными настройками и передаётся в состояние:

```rust
// src/main.rs
struct Config {
    // ...
    jwt_secret: String,
}

impl Config {
    fn from_env() -> anyhow::Result<Self> {
        // ...
        let jwt_secret = std::env::var("JWT_SECRET")
            .context("не задана переменная JWT_SECRET")?;
        Ok(Self {
            host,
            port,
            database_url,
            jwt_secret,
        })
    }
}

#[tokio::main]
async fn main() -> anyhow::Result<()> {
    // ...
    let state = AppState::new(pool.clone(), &config.jwt_secret)
        .context("некорректный JWT_SECRET")?;
    // ...
    axum::serve(listener, app(state))
        .with_graceful_shutdown(shutdown_signal())
        .await?;
    // ...
}
```

В `docker-compose.yaml` добавим его в переменные приложения:

```yaml
services:
  app:
    environment:
      JWT_SECRET: change-me-in-production-0123456789abcdef
```

Перед сборкой образа обновим каталог `.sqlx` командой `cargo sqlx prepare`.
## Проверка

Зарегистрируем клиента:

```bash
curl -i -H 'content-type: application/json' \
    -d '{"email":"anna@example.com","password":"correct-horse"}' \
    http://127.0.0.1:3000/auth/register
```

```text
HTTP/1.1 201 Created
content-type: application/json
x-request-id: d79c662d-332f-43ce-b58e-953bda4d6ae2
content-length: 53
date: Sat, 19 Dec 2026 16:25:24 GMT

{"id":1,"email":"anna@example.com","role":"customer"}
```

Так же зарегистрируем `cook@example.com` и назначим его сотрудником:

```bash
docker compose exec db psql -U pizzeria -d pizzeria -c \
    "UPDATE users SET role = 'staff'
     WHERE email = 'cook@example.com'"
```

Без токена заказ сделать нельзя:

```text
HTTP/1.1 401 Unauthorized
{"error":"требуется вход"}
```

Войдём клиентом:

```bash
curl -H 'content-type: application/json' \
    -d '{"email":"anna@example.com","password":"correct-horse"}' \
    http://127.0.0.1:3000/auth/login
```

```text
{"access_token":"eyJ0eXAiOiJKV1QiLCJhbGciOiJIUzI1NiJ9...",
"refresh_token":"21870829-fd5d-43d1-8f09-969da72d5315"}
```

Сохраним access-токен в переменную `ANNA_TOKEN` и сделаем заказ:

```bash
curl -i -H 'content-type: application/json' \
    -H "Authorization: Bearer $ANNA_TOKEN" \
    -d '{"customer":"Анна","address":"ул. Ленина, 1",
         "items":[{"pizza_id":1,"quantity":2},
                  {"pizza_id":3,"quantity":1}]}' \
    http://127.0.0.1:3000/orders
```

```text
HTTP/1.1 201 Created
content-type: application/json
x-request-id: 866e2967-2a6c-4652-ad0d-8dd3658957d8
content-length: 241
date: Sat, 19 Dec 2026 16:25:24 GMT

{"id":1,"customer":"Анна","address":"ул. Ленина, 1","status":"new",
"items":[{"pizza_id":1,"name":"Маргарита","price":490,"quantity":2},
{"pizza_id":3,"name":"Четыре сыра","price":650,"quantity":1}],
"total":1630}
```

Изменить статус клиент не может:

```bash
curl -i -X PATCH -H 'content-type: application/json' \
    -H "Authorization: Bearer $ANNA_TOKEN" \
    -d '{"status":"cooking"}' \
    http://127.0.0.1:3000/orders/1/status
```

```text
HTTP/1.1 403 Forbidden
content-type: application/json
x-request-id: 261574ab-3d71-4101-a5ee-d4e258f216da
content-length: 64
date: Sat, 19 Dec 2026 16:25:24 GMT

{"error":"доступно только сотрудникам"}
```

А сотрудник с токеном `COOK_TOKEN` может, и в списке он видит все заказы:

```bash
curl -H "Authorization: Bearer $COOK_TOKEN" \
    http://127.0.0.1:3000/orders
```

```text
[{"id":1,"customer":"Анна","status":"cooking","total":1630}]
```

В логе видно, кто сделал заказ:

```text
INFO request{method=POST uri=/orders request_id="866e2967-…"}:
pizzeria::handlers: заказ создан order_id=1 user_id=1
```

Полный код этой главы можно посмотреть в [ветке `v4-auth`](https://github.com/Jadedboat780/Pizzeria-backend/tree/v4-auth) репозитория.

Теперь пиццерия знает своих клиентов и сотрудников. В следующем модуле разберём более сложные возможности Axum: загрузку файлов, фоновые задачи, отправку событий клиентам, WebSocket и метрики.
