# Глава 4.1. Пользователи и хеширование паролей

Сейчас любой клиент может по запросу создавать и удалять данные. В этом модуле научим сервер узнавать пользователей и ограничивать доступ к API. Для этого с нуля напишем небольшой сервис аутентификации и будем развивать его от главы к главе. Начнём с регистрации и входа. Заведём таблицу пользователей и разберём, как правильно хранить пароли.

## Аутентификация и авторизация

Эти два слова часто путают, но они означают разные проверки. Аутентификация отвечает на вопрос «кто это?». Пользователь доказывает, что он тот, за кого себя выдаёт. Авторизация отвечает на вопрос «что ему можно?». Сервер решает, разрешено ли этому пользователю выполнить действие.

Если аутентификация не пройдена, сервер отвечает статусом `401 Unauthorized`. Несмотря на название, этот статус означает именно «не знаю, кто вы». А если пользователь известен, но действие ему запрещено, то сервер отвечает `403 Forbidden`.

## Подготовка проекта

Создадим проект и добавим зависимости, знакомые по прошлым модулям:

```bash
cargo new auth
cd auth
cargo add axum --features macros
cargo add tokio --features macros,rt-multi-thread
cargo add serde --features derive
cargo add serde_json anyhow thiserror dotenvy tracing
cargo add tracing-subscriber --features env-filter
cargo add sqlx --no-default-features \
    --features runtime-tokio,postgres,macros,migrate
```

Базу данных запустим в Docker. Файл `docker-compose.yaml`:

```yaml
services:
  db:
    image: postgres:18
    environment:
      POSTGRES_USER: auth
      POSTGRES_PASSWORD: pass
      POSTGRES_DB: auth
    ports:
      - "5432:5432"
    volumes:
      - pgdata:/var/lib/postgresql
    healthcheck:
      test: ["CMD-SHELL", "pg_isready -U auth"]
      interval: 2s
      timeout: 3s
      retries: 10

volumes:
  pgdata:
```

Адрес базы положим в файл `.env`:

```env
DATABASE_URL=postgres://auth:pass@localhost:5432/auth
```

Ошибки описывает тип `AppError`. Внутренние ошибки записываются в лог, а клиент получает только общее сообщение:

```rust
// src/error.rs
use axum::{
    http::StatusCode,
    response::{IntoResponse, Response},
    Json,
};
use serde_json::json;

#[derive(Debug, thiserror::Error)]
pub enum AppError {
    #[error("{0}")]
    NotFound(&'static str),
    #[error("{0}")]
    Conflict(String),
    #[error("некорректные данные: {0}")]
    Validation(String),
    #[error("{0}")]
    Unauthorized(&'static str),
    #[error(transparent)]
    Internal(#[from] anyhow::Error),
}

impl From<sqlx::Error> for AppError {
    fn from(err: sqlx::Error) -> Self {
        AppError::Internal(err.into())
    }
}

impl IntoResponse for AppError {
    fn into_response(self) -> Response {
        let status = match &self {
            AppError::NotFound(_) => StatusCode::NOT_FOUND,
            AppError::Conflict(_) => StatusCode::CONFLICT,
            AppError::Validation(_) => StatusCode::BAD_REQUEST,
            AppError::Unauthorized(_) => StatusCode::UNAUTHORIZED,
            AppError::Internal(_) => {
                StatusCode::INTERNAL_SERVER_ERROR
            }
        };
        let message = match &self {
            AppError::Internal(err) => {
                tracing::error!("внутренняя ошибка: {err:#}");
                "внутренняя ошибка сервера".to_string()
            }
            other => other.to_string(),
        };
        (status, Json(json!({ "error": message }))).into_response()
    }
}
```

## Таблица пользователей

Создадим миграцию:

```bash
cargo sqlx migrate add -r create_users
```

```sql
CREATE TABLE users (
    id            SERIAL PRIMARY KEY,
    email         TEXT   NOT NULL UNIQUE,
    password_hash TEXT   NOT NULL
);
```

## Как хранить пароли

Если хранить пароли как есть, любая утечка базы данных раскроет их все. А утечки в нашем инфополе случаются часто, например через уязвимость в приложении, украденную резервную копию или сотрудника с доступом к базе. К тому же люди часто используют один пароль на многих сайтах, поэтому утечка у вас станет утечкой и у других.

Поэтому вместо пароля хранят его хеш. Хеш — это строка фиксированной длины, которую хеш-функция вычисляет из исходных данных. Одинаковые данные всегда дают одинаковый хеш, а восстановить по нему исходные данные нельзя. Поэтому сервер может проверить введённый пароль, не храня его. Для этого он вычисляет хеш заново и сравнивает с сохранённым.

Обычные хеш-функции вроде SHA-256 для этого не подходят, они созданы, чтобы работать быстро. Современная видеокарта вычисляет миллиарды хешей SHA-256 в секунду, поэтому злоумышленник с утёкшей базой быстро переберёт распространённые пароли. Для паролей используют специальные функции, которые намеренно работают медленно и требуют много памяти. Самая рекомендуемая из них сейчас [Argon2](https://cheatsheetseries.owasp.org/cheatsheets/Password_Storage_Cheat_Sheet.html).

Кроме того, к каждому паролю перед хешированием добавляется соль. Это случайная строка, уникальная для каждого пользователя. Из-за соли одинаковые пароли дают разные хеши и злоумышленнику приходится перебирать пароли для каждого пользователя отдельно.

Подключим крейт `argon2`:

```bash
cargo add argon2
```

Хеширование выглядит так:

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

Метод `hash_password` сам генерирует соль и возвращает строку, в которой записаны алгоритм, его параметры, соль и хеш:

```text
$argon2id$v=19$m=19456,t=2,p=1$z0G4uaWJIfYHZAd6tArmgw$yUlrKZxIK7...
```

### Хеширование и асинхронный код

Хеширование занимает десятки миллисекунд процессорного времени и всё это время поток занят. В асинхронном приложении так делать не стоит, т.к. на одном потоке tokio выполняет много задач и пока он хеширует пароль, остальные запросы на этом потоке ждут.

Поэтому хеширование вынесено в `tokio::task::spawn_blocking`. Функция запускает замыкание на отдельном пуле потоков, предназначенном для блокирующих задач и возвращает объект `Future`, который завершится вместе с замыканием. Основные потоки рантайма в это время продолжают обрабатывать другие запросы. Так же поступают с любой долгой работой без `.await`, например со сжатием файлов, обработкой изображений, сложными вычислениями.

## Модели

Добавим в `models.rs` типы для пользователя:

```rust
// src/models.rs
#[derive(Serialize)]
pub struct User {
    pub id: i32,
    pub email: String,
}

pub struct UserRecord {
    pub id: i32,
    pub email: String,
    pub password_hash: String,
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
            let reason = "email должен содержать символ @";
            return Err(AppError::Validation(reason.to_string()));
        }
        if self.password.chars().count() < 8 {
            let reason = "пароль должен быть не короче 8 символов";
            return Err(AppError::Validation(reason.to_string()));
        }
        Ok(())
    }
}
```

`User` отправляется клиенту, а `UserRecord` с хешем пароля используется только внутри сервера. У `UserRecord` нет `Serialize`, поэтому хеш не получится случайно отправить в ответе. Такой код не скомпилируется. `Credentials` содержит данные для регистрации и входа.

## Репозиторий пользователей

Репозиторий создаёт пользователя и ищет его по email:

```rust
// src/repository.rs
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
            "INSERT INTO users (email, password_hash)
             VALUES ($1, $2) RETURNING id, email",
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
            "SELECT id, email, password_hash FROM users
             WHERE email = $1",
            email
        )
        .fetch_optional(&self.pool)
        .await?;
        Ok(user)
    }
}
```

Повторный email превращается в ответ `409 Conflict`.

## Состояние приложения

Репозиторий положим в структуру `AppState` с атрибутом `FromRef`:

```rust
// src/lib.rs
pub mod auth;
pub mod error;
pub mod models;
pub mod password;
pub mod repository;

use axum::{extract::FromRef, routing::post, Router};
use sqlx::PgPool;

use crate::repository::UserRepository;

#[derive(Clone, FromRef)]
pub struct AppState {
    pub users: UserRepository,
}

impl AppState {
    pub fn new(pool: PgPool) -> Self {
        Self {
            users: UserRepository::new(pool),
        }
    }
}

pub fn app(state: AppState) -> Router {
    Router::new()
        .route("/auth/register", post(auth::register))
        .route("/auth/login", post(auth::login))
        .with_state(state)
}
```

В `main.rs` остаётся настройка логов, подключение к базе и запуск сервера:

```rust
// src/main.rs
use std::time::Duration;

use anyhow::Context;
use auth::{app, AppState};
use sqlx::postgres::PgPoolOptions;
use tokio::net::TcpListener;
use tracing_subscriber::EnvFilter;

#[tokio::main]
async fn main() -> anyhow::Result<()> {
    dotenvy::dotenv().ok();
    let filter = EnvFilter::try_from_default_env()
        .unwrap_or_else(|_| EnvFilter::new("info,sqlx=warn"));
    tracing_subscriber::fmt().with_env_filter(filter).init();

    let database_url = std::env::var("DATABASE_URL")
        .context("не задана переменная DATABASE_URL")?;
    let pool = PgPoolOptions::new()
        .max_connections(5)
        .acquire_timeout(Duration::from_secs(3))
        .connect(&database_url)
        .await
        .context("не удалось подключиться к базе данных")?;
    sqlx::migrate!()
        .run(&pool)
        .await
        .context("не удалось применить миграции")?;

    let listener = TcpListener::bind("127.0.0.1:3000").await?;
    tracing::info!("сервер запущен на {}", listener.local_addr()?);
    axum::serve(listener, app(AppState::new(pool))).await?;
    Ok(())
}
```

Здесь `auth` имя нашего крейта.

## Регистрация

Хендлеры аутентификации положим в отдельный модуль `auth.rs`. Регистрация проверяет данные, хеширует пароль и сохраняет пользователя:

```rust
// src/auth.rs
use axum::{extract::State, http::StatusCode, Json};

use crate::error::AppError;
use crate::models::{Credentials, User};
use crate::password;
use crate::repository::UserRepository;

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

Email приводится к нижнему регистру, иначе `Anna@Example.com` и `anna@example.com` оказались бы разными пользователями.

## Вход

При входе нужно найти пользователя и проверить пароль. Здесь легко допустить ошибку, которая раскроет лишнее.

Во-первых, ответ не должен подсказывать, что именно неверно. Если на неизвестный email сервер ответит «пользователь не найден», а на неверный пароль «неверный пароль», злоумышленник сможет проверить, какие email зарегистрированы. Поэтому в обоих случаях ответ одинаковый, «неверный email или пароль».

Во-вторых, одинаковым должно быть и время ответа. В первой версии хендлера, если пользователь не найден, сервер сразу возвращал ошибку и отвечал за 2 мс. А проверка пароля существующего пользователя занимала 22 мс. По этой разнице можно было узнать то же самое, что и по тексту ответа. Поэтому, если пользователя нет, пароль всё равно проверяется с хешем случайного пароля:

```rust
const DUMMY_HASH: &str = concat!(
    "$argon2id$v=19$m=19456,t=2,p=1$",
    "z0G4uaWJIfYHZAd6tArmgw$",
    "yUlrKZxIK7XNaYk52f3wPTViAeTABSwaW6UACnLCchU",
);

pub async fn login(
    State(users): State<UserRepository>,
    Json(creds): Json<Credentials>,
) -> Result<Json<User>, AppError> {
    let email = creds.email.trim().to_lowercase();
    let user = users.find_by_email(&email).await?;

    let hash = match &user {
        Some(user) => user.password_hash.clone(),
        None => DUMMY_HASH.to_string(),
    };
    let valid = password::verify(creds.password, hash).await?;

    match user {
        Some(user) if valid => {
            Ok(Json(User { id: user.id, email: user.email }))
        }
        _ => Err(AppError::Unauthorized("неверный email или пароль")),
    }
}
```

Макрос `concat!` склеивает строки на этапе компиляции, чтобы длинный хеш не занимал одну строку. Хеш можно получить, вызвав `password::hash` для любого случайного пароля.

## Проверка

Зарегистрируем пользователя:

```bash
curl -i -H 'content-type: application/json' \
    -d '{"email":"anna@example.com","password":"correct-horse"}' \
    http://127.0.0.1:3000/auth/register
```

```text
HTTP/1.1 201 Created
{"id":1,"email":"anna@example.com"}
```

Повторная регистрация с тем же email, даже в другом регистре, не пройдёт:

```bash
curl -i -H 'content-type: application/json' \
    -d '{"email":"Anna@Example.com","password":"correct-horse"}' \
    http://127.0.0.1:3000/auth/register
```

```text
HTTP/1.1 409 Conflict
{"error":"пользователь с таким email уже есть"}
```

Неверный пароль и неизвестный email получают одинаковый ответ:

```bash
curl -i -H 'content-type: application/json' \
    -d '{"email":"anna@example.com","password":"wrong-password"}' \
    http://127.0.0.1:3000/auth/login
```

```text
HTTP/1.1 401 Unauthorized
{"error":"неверный email или пароль"}
```

А в базе вместо пароля хранится хеш:

```bash
docker compose exec db psql -U auth -d auth \
    -c 'SELECT email, password_hash FROM users'
```

```text
      email       |                password_hash
------------------+---------------------------------------------
 anna@example.com | $argon2id$v=19$m=19456,t=2,p=1$z0G4uaWJIf...
```

## Практика

Запретим при регистрации самые распространённые пароли. Злоумышленники перебирают их в первую очередь и требование длины от них не защищает. Например, `12345678` состоит из восьми символов.

```rust
// src/models.rs
const COMMON_PASSWORDS: [&str; 5] =
    ["password", "12345678", "qwertyui", "11111111", "iloveyou"];

impl Credentials {
    pub fn validate(&self) -> Result<(), AppError> {
        // проверки email и длины пароля
        ...
        let password = self.password.to_lowercase();
        if COMMON_PASSWORDS.contains(&password.as_str()) {
            let reason = "этот пароль слишком распространён";
            return Err(AppError::Validation(reason.to_string()));
        }
        Ok(())
    }
}
```

В реальном приложении список берут больше, например из [списков утёкших паролей](https://github.com/danielmiessler/SecLists/tree/master/Passwords/Common-Credentials).

И проверка:

```bash
curl -i -H 'content-type: application/json' \
    -d '{"email":"bob@example.com","password":"Password"}' \
    http://127.0.0.1:3000/auth/register
```

```text
HTTP/1.1 400 Bad Request
content-type: application/json
content-length: 114
date: Sun, 08 Nov 2026 16:29:10 GMT

{"error":"некорректные данные: этот пароль слишком распространён"}
```

Сервер научился проверять пароль, но тут же забывает, что пользователь вошёл. В следующей главе разберём сессии и узнаем, как сервер запоминает пользователя между запросами с помощью cookie.
