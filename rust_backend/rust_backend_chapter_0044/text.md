# Глава 4.4. Защита маршрутов и роли

Сервер умеет узнавать пользователя по токену, но пока любой вошедший пользователь может делать всё, что умеет API. В этой главе займёмся авторизацией. Добавим пользователям роли и сделаем так, чтобы некоторые действия, например удаление пользователей, были доступны только администраторам. А проверку токена вынесем в экстрактор, чтобы не повторять её в каждом хендлере.

## Роли

Роль — это набор прав пользователя. В нашем сервисе их будет две: обычный пользователь `user` и администратор `admin`. Добавим роль в таблицу пользователей миграцией `add_user_role`:

```sql
CREATE TYPE user_role AS ENUM ('user', 'admin');

ALTER TABLE users
    ADD COLUMN role user_role NOT NULL DEFAULT 'user';
```

```sql
ALTER TABLE users DROP COLUMN IF EXISTS role;
DROP TYPE IF EXISTS user_role;
```

Все существующие и новые пользователи получат роль `user` по умолчанию. Назначать администраторов через API, которым никто ещё не может управлять, нельзя, поэтому первого администратора назначают прямо в базе:

```bash
docker compose exec db psql -U auth -d auth -c \
    "UPDATE users SET role = 'admin'
     WHERE email = 'admin@example.com'"
```

В Rust роль описывается перечислением, связанным с типом `user_role` через `sqlx::Type`. Его же получат `User` и `UserRecord`:

```rust
// src/models.rs
#[derive(Clone, Copy, Debug, PartialEq, Serialize, Deserialize)]
#[derive(sqlx::Type)]
#[serde(rename_all = "snake_case")]
#[sqlx(type_name = "user_role", rename_all = "snake_case")]
pub enum Role {
    User,
    Admin,
}

#[derive(Serialize)]
pub struct User {
    pub id: i32,
    pub email: String,
    pub role: Role,
}
```

В запросах репозитория колонка роли читается с указанием типа, например:

```rust
sqlx::query_as!(
    User,
    r#"SELECT id, email, role AS "role: Role"
       FROM users WHERE id = $1"#,
    id
)
```

## Роль в токене

Чтобы не ходить в базу при каждом запросе, роль кладут прямо в access-токен:

```rust
// src/token.rs
#[derive(Serialize, Deserialize)]
pub struct Claims {
    pub sub: String,
    pub role: Role,
    pub exp: u64,
}
```

Метод `issue` теперь принимает роль вместе с идентификатором, а `verify` возвращает утверждения целиком:

```rust
impl Tokens {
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
        let validation = Validation::default();
        let data =
            decode::<Claims>(token, &self.decoding, &validation)
                .ok()?;
        Some(data.claims)
    }
}
```

При входе роль берётся из найденного пользователя. А при обновлении токенов её нужно заново прочитать из базы. Роль могла измениться с момента входа, и новый access-токен должен содержать актуальную:

```rust
// src/auth.rs
pub async fn refresh(
    State(tokens): State<Tokens>,
    State(users): State<UserRepository>,
    State(refresh_tokens): State<RefreshTokenRepository>,
    Json(req): Json<RefreshRequest>,
) -> Result<Json<TokenPair>, AppError> {
    let invalid =
        AppError::Unauthorized("refresh-токен недействителен");
    let user_id = refresh_tokens
        .take(&req.refresh_token)
        .await?
        .ok_or(invalid)?;
    let user = users.find(user_id).await?.ok_or(
        AppError::Unauthorized("refresh-токен недействителен"),
    )?;
    let pair =
        issue_pair(&tokens, &refresh_tokens, user.id, user.role)
            .await?;
    Ok(Json(pair))
}
```

Функция `issue_pair` получила параметр `role` и передаёт его в `tokens.issue`. Обратите внимание, что старый access-токен с прежней ролью проработает до истечения срока.

## Экстрактор пользователя

В прошлой главе хендлеры `me` и `logout_all` одинаково доставали токен из заголовка. Когда защищённых маршрутов станет больше, этот код начнёт повторяться повсюду.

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

Экстрактору нужен ключ для проверки подписи, поэтому он получает его из состояния. Условие `Tokens: FromRef<S>` означает, что экстрактор работает с любым состоянием, из которого можно достать `Tokens`. В нашем случае это `AppState`, у которого есть поле `tokens`. Ошибкой экстрактора служит `AppError`, поэтому клиент получит такой же JSON с ошибкой, как и от хендлеров.

Хендлер `me` теперь просто принимает пользователя аргументом:

```rust
// src/auth.rs
pub async fn me(
    user: AuthUser,
    State(users): State<UserRepository>,
) -> Result<Json<User>, AppError> {
    let user = users
        .find(user.id)
        .await?
        .ok_or(AppError::Unauthorized("требуется вход"))?;
    Ok(Json(user))
}
```

Если токена нет или он недействителен, Axum ответит `401` ещё до вызова хендлера. Внутри хендлера пользователь уже точно известен.

## Экстрактор администратора

Проверку роли сделаем вторым экстрактором. Он использует `AuthUser` и добавляет проверку роли:

```rust
// src/extract.rs
pub struct AdminUser(pub AuthUser);

impl<S> FromRequestParts<S> for AdminUser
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
        if user.role != Role::Admin {
            return Err(AppError::Forbidden("недостаточно прав"));
        }
        Ok(AdminUser(user))
    }
}
```

Неизвестный пользователь получит `401 Unauthorized`, а известный, но без нужной роли `403 Forbidden`. 

## Защита маршрутов

Чтобы закрыть маршрут, достаточно добавить хендлеру аргумент `AdminUser`. Сделаем маршрут `DELETE /users/{id}`, который удаляет пользователя. Такое действие должно быть доступно только администратору:

```rust
// src/users.rs
use axum::{
    extract::{Path, State},
    http::StatusCode,
};

use crate::error::AppError;
use crate::extract::AdminUser;
use crate::repository::UserRepository;

pub async fn delete_user(
    _admin: AdminUser,
    State(users): State<UserRepository>,
    Path(id): Path<i32>,
) -> Result<StatusCode, AppError> {
    if users.delete(id).await? {
        Ok(StatusCode::NO_CONTENT)
    } else {
        Err(AppError::NotFound("пользователь не найден"))
    }
}
```

Метод `delete` у репозитория выполняет `DELETE FROM users WHERE id = $1` и возвращает `true`, если строка была удалена. Refresh-токены пользователя удалятся вместе с ним благодаря `ON DELETE CASCADE`. Маршрут подключается как `.route("/users/{id}", delete(users::delete_user))`.

Сам администратор хендлеру не нужен, поэтому имя аргумента начинается с подчёркивания. Но тип аргумента делает требование видимым в сигнатуре. Открыв хендлер, сразу понятно, кому он доступен. И забыть проверку не получится. Если удалить аргумент, маршрут станет открытым, и это будет заметно при ревью кода.

Экстракторы выполняются по порядку, поэтому права проверяются раньше, чем Axum разберёт параметры и тело запроса. Посторонний не сможет даже узнать, правильный ли запрос он отправил.

## Проверка

Зарегистрируем пользователей `anna@example.com`, `admin@example.com` и `bob@example.com` и назначим второго администратором. Без токена удалить пользователя нельзя:

```bash
curl -i -X DELETE http://127.0.0.1:3000/users/3
```

```text
HTTP/1.1 401 Unauthorized
content-type: application/json
content-length: 39
date: Sat, 19 Dec 2026 16:18:47 GMT

{"error":"требуется вход"}
```

С токеном обычного пользователя тоже:

```bash
curl -i -X DELETE -H "Authorization: Bearer $USER_TOKEN" \
    http://127.0.0.1:3000/users/3
```

```text
HTTP/1.1 403 Forbidden
content-type: application/json
content-length: 45
date: Sat, 19 Dec 2026 16:18:47 GMT

{"error":"недостаточно прав"}
```

А администратор пользователя удалит:

```bash
curl -i -X DELETE -H "Authorization: Bearer $ADMIN_TOKEN" \
    http://127.0.0.1:3000/users/3
```

```text
HTTP/1.1 204 No Content
date: Sat, 19 Dec 2026 16:18:47 GMT
```

Повторное удаление вернёт `404 Not Found`, потому что такого пользователя уже нет.

Роль видна и в полезной нагрузке токена. Её можно раскодировать прямо в терминале. Команда `cut` берёт вторую часть токена, а `base64 -d` раскодирует её:

```bash
echo "$ADMIN_TOKEN" | cut -d. -f2 | base64 -d
```

```text
{"sub":"2","role":"admin","exp":1797698027}
```

В JWT используется вариант Base64 без символов `=` в конце, поэтому для некоторых токенов `base64` выведет результат вместе с предупреждением о некорректных данных.

## Тесты

Проверим права доступа автоматическими тестами:

```bash
cargo add --dev axum-test
cargo add --dev testcontainers-modules --features postgres
```

Тестовому приложению, кроме сервера, нужен пул соединений. Через него тест назначает пользователю роль прямо в базе. Метод `login_as` регистрирует пользователя с нужной ролью и возвращает его access-токен:

```rust
// tests/users.rs
use axum::http::StatusCode;
use axum_test::TestServer;
use auth::{app, AppState};
use serde_json::{json, Value};
use sqlx::PgPool;
use testcontainers_modules::{
    postgres::Postgres,
    testcontainers::{runners::AsyncRunner, ContainerAsync, ImageExt},
};

struct TestApp {
    server: TestServer,
    pool: PgPool,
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

    let state = AppState::new(pool.clone(), "test-secret").unwrap();
    let server = TestServer::new(app(state));
    TestApp {
        server,
        pool,
        _db: db,
    }
}

impl TestApp {
    async fn login_as(&self, email: &str, role: &str) -> String {
        let creds =
            json!({ "email": email, "password": "secret-pass" });
        self.server.post("/auth/register").json(&creds).await;
        sqlx::query(
            "UPDATE users SET role = $1::user_role WHERE email = $2",
        )
        .bind(role)
        .bind(email)
        .execute(&self.pool)
        .await
        .unwrap();

        let response =
            self.server.post("/auth/login").json(&creds).await;
        let body = response.json::<Value>();
        body["access_token"].as_str().unwrap().to_string()
    }
}
```

Состояние создаётся с тестовым ключом `test-secret`. Метод `authorization_bearer` у запроса axum-test добавляет заголовок `Authorization`:

```rust
#[tokio::test]
async fn user_cannot_delete_users() {
    let app = spawn_app().await;
    let token = app.login_as("anna@example.com", "user").await;

    let response = app
        .server
        .delete("/users/1")
        .authorization_bearer(&token)
        .await;

    response.assert_status(StatusCode::FORBIDDEN);
}

#[tokio::test]
async fn admin_deletes_user() {
    let app = spawn_app().await;
    app.login_as("anna@example.com", "user").await;
    let token = app.login_as("admin@example.com", "admin").await;

    let response = app
        .server
        .delete("/users/1")
        .authorization_bearer(&token)
        .await;

    response.assert_status(StatusCode::NO_CONTENT);
}
```

Тест для запроса без токена устроен так же и проверяет статус `401` методом `assert_status_unauthorized`:

```bash
cargo test --test users
```

```text
running 3 tests
test anonymous_cannot_delete_users ... ok
test user_cannot_delete_users ... ok
test admin_deletes_user ... ok

test result: ok. 3 passed; 0 failed; 0 ignored; 0 measured;
0 filtered out; finished in 4.60s
```

## Практика

Добавим раздел `/admin` для маршрутов, доступных только администраторам и первый маршрут в нём список пользователей. Когда закрытых маршрутов много, добавлять `AdminUser` каждому хендлеру утомительно. Удобнее подключить проверку ко всей группе через `route_layer`.

Middleware может принимать экстракторы перед `Request`, поэтому проверку роли сделает тот же `AdminUser`:

```rust
// src/lib.rs
use axum::{
    extract::{Request, State},
    middleware::{self, Next},
    response::Response,
    Json,
};

use crate::error::AppError;
use crate::extract::AdminUser;
use crate::models::User;

async fn require_admin(
    _admin: AdminUser,
    req: Request,
    next: Next,
) -> Response {
    next.run(req).await
}

async fn list_users(
    State(users): State<UserRepository>,
) -> Result<Json<Vec<User>>, AppError> {
    Ok(Json(users.list().await?))
}
```

Если `AdminUser` не извлечётся, Axum сразу вернёт ошибку экстрактора и `next.run` не вызовется. Метод `list` у репозитория выполняет `SELECT` всех пользователей и устроен так же, как `find`.

Соберём раздел и смонтируем его в основной роутер:

```rust
pub fn app(state: AppState) -> Router {
    // ...
    let admin = Router::new()
        .route("/users", get(list_users))
        .route_layer(middleware::from_fn_with_state(
            state.clone(),
            require_admin,
        ));

    Router::new()
        .nest("/admin", admin)
        // остальные маршруты
        ...
}
```

`from_fn_with_state` передаёт состояние экстрактору `AdminUser`, которому нужен ключ для проверки токена. А благодаря `route_layer` запрос к несуществующему пути внутри `/admin` получит `404`, а не `401`.

И проверка:

```bash
curl -i -H "Authorization: Bearer $ADMIN_TOKEN" \
    http://127.0.0.1:3000/admin/users
```

```text
HTTP/1.1 200 OK
content-type: application/json
content-length: 103
date: Sat, 21 Nov 2026 09:34:57 GMT

[{"id":1,"email":"anna@example.com","role":"user"},
{"id":2,"email":"admin@example.com","role":"admin"}]
```

Обычный пользователь получит отказ:

```bash
curl -i -H "Authorization: Bearer $USER_TOKEN" \
    http://127.0.0.1:3000/admin/users
```

```text
HTTP/1.1 403 Forbidden
{"error":"недостаточно прав"}
```

Теперь сервис защищён, опасные действия доступны только администраторам. Мы научились хранить пароли, выдавать и обновлять токены и проверять права через экстракторы. В следующей главе применим всё это к API пиццерии.
