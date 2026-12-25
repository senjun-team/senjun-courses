# Глава 4.3. JWT и refresh-токены

Сессии из прошлой главы хорошо подходят для сайта, но у них два ограничения. Каждый запрос к защищённому маршруту обращается к базе данных, а cookie неудобны мобильным приложениям. В этой главе разберём JWT токены.

## Что такое JWT

JWT (JSON Web Token) — это токен, который сам содержит данные о пользователе. Он состоит из трёх частей, разделённых точками:

```text
eyJ0eXAiOiJKV1QiLCJhbGciOiJIUzI1NiJ9.eyJzdWIiOiIzIiwiZXhwIjoxNzk0
MTU2MzIzfQ.KN2mc7kdJG0WOTcU5_WyEV_XcDCIj1qSJOfOdlvJp58
```

Первые две части — это JSON, закодированный в Base64. Заголовок описывает алгоритм подписи, а полезная нагрузка содержит утверждения (claims) — данные о пользователе:

```text
{"typ":"JWT","alg":"HS256"}
{"sub":"3","exp":1794156323}
```

Поле `sub` (subject) содержит идентификатор пользователя, а `exp` (expiration) — момент, после которого токен недействителен, в секундах с 1 января 1970 года.

Стандарт описывает семь таких полей, и все они необязательные:

| Поле  | Название   | Что содержит                                         |
| ----- | ---------- | ---------------------------------------------------- |
| `iss` | issuer     | Кто выпустил токен, например адрес сервера           |
| `sub` | subject    | О ком токен, обычно идентификатор пользователя       |
| `aud` | audience   | Для какого сервиса предназначен токен                |
| `exp` | expiration | Момент, после которого токен недействителен          |
| `nbf` | not before | Момент, до которого токен ещё не действует           |
| `iat` | issued at  | Когда токен выпущен                                  |
| `jti` | JWT ID     | Уникальный идентификатор токена, например для отзыва |

Кроме них, в токен можно добавить любые свои поля, например роль пользователя или название тарифа. Но токен отправляется с каждым запросом, поэтому в нём оставляют только то, что нужно серверу постоянно.

Третья часть — подпись. Сервер вычисляет её из первых двух частей и секретного ключа, который знает только он. Если изменить в токене хотя бы один символ, подпись перестанет совпадать, а подделать новую без ключа невозможно. Поэтому сервер может доверять данным из токена, не обращаясь к базе.

Учтите, что полезная нагрузка не зашифрована. Любой, у кого есть токен, может её прочитать. Поэтому в JWT не кладут ничего секретного.

## Главный недостаток JWT

Раз сервер не хранит токены, он не может отозвать уже выданный. Если JWT украли, он будет работать до истечения срока и выход из аккаунта этому не помешает. Поэтому JWT делают короткоживущими, например на 15 минут.

Но заставлять пользователя вводить пароль каждые 15 минут нельзя. Для этого при входе вместе с JWT выдаётся второй токен, refresh-токен. Он живёт долго, например 30 дней, и хранится в базе данных, как сессия. Когда JWT истекает, клиент отправляет refresh-токен и получает новую пару.

Получается, что большинство запросов проверяются быстро, без базы, а контроль над входом всё равно остаётся у сервера. Если удалить refresh-токен из базы, пользователь потеряет доступ, как только истечёт его JWT. В паре токенов JWT обычно называют access-токеном.

## Таблица refresh-токенов

В этом курсе продолжим работать с JWT, поэтому сессии больше не нужны. Код `SessionRepository` удалим, а таблицу заменим новой миграцией `create_refresh_tokens`:

```sql
DROP TABLE sessions;

CREATE TABLE refresh_tokens (
    token      TEXT        PRIMARY KEY,
    user_id    INTEGER     NOT NULL REFERENCES users (id)
                           ON DELETE CASCADE,
    expires_at TIMESTAMPTZ NOT NULL
);
```

Репозиторий refresh-токенов почти повторяет репозиторий сессий. Отличается он методом `take`, который удаляет токен и возвращает его владельца одним запросом:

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

Каждый refresh-токен можно использовать только один раз. При обновлении старый удаляется, а клиент получает новый. Это называется ротацией. Если злоумышленник украдёт refresh-токен, но владелец успеет им воспользоваться раньше, украденная копия станет бесполезной.

Удаление и проверка выполняются одним запросом `DELETE ... RETURNING`. Если два запроса одновременно попробуют обновить пару по одному и тому же токену, строку удалит только один из них, а второй получит пустой результат.

## Выпуск и проверка JWT

Подключим крейт jsonwebtoken. Для подписи ему нужна криптографическая библиотека, которую выбирают фичей. Фича `rust_crypto` подключает реализацию на чистом Rust, поэтому статическая сборка под musl из главы про деплой продолжит работать:

```bash
cargo add jsonwebtoken --no-default-features --features rust_crypto
```

Выпуск и проверку токенов соберём в типе `Tokens`:

```rust
// src/token.rs
use jsonwebtoken::{
    decode, encode, get_current_timestamp, DecodingKey, EncodingKey,
    Header, Validation,
};
use serde::{Deserialize, Serialize};

use crate::error::AppError;

const ACCESS_TTL_SECS: u64 = 15 * 60;

#[derive(Serialize, Deserialize)]
pub struct Claims {
    pub sub: String,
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

    pub fn issue(&self, user_id: i32) -> Result<String, AppError> {
        let claims = Claims {
            sub: user_id.to_string(),
            exp: get_current_timestamp() + ACCESS_TTL_SECS,
        };
        let token =
            encode(&Header::default(), &claims, &self.encoding)
                .map_err(anyhow::Error::from)?;
        Ok(token)
    }

    pub fn verify(&self, token: &str) -> Option<i32> {
        let validation = Validation::default();
        let data =
            decode::<Claims>(token, &self.decoding, &validation)
                .ok()?;
        data.claims.sub.parse().ok()
    }
}
```

Методы `from_secret` возвращают ошибку, если ключ пустой. Подписывать токены пустым ключом бессмысленно и лучше узнать об этом при запуске сервера. `Header::default()` выбирает алгоритм HS256. Токен подписывается и проверяется одним и тем же секретным ключом. Функция `decode` проверяет подпись и срок действия. По умолчанию допускается расхождение часов в 60 секунд, поэтому истёкший токен ещё минуту считается действительным. По стандарту поле `sub` — строка, поэтому идентификатор пользователя превращается в строку и обратно.

Ключ — это секрет, от которого зависит безопасность всех токенов. Зная его, можно выпустить токен для любого пользователя. Поэтому ключ не пишут в коде, а передают через переменную окружения `JWT_SECRET`. Он должен быть длинной случайной строкой, например такой:

```bash
openssl rand -base64 32
```

`Tokens` добавляется в `AppState` вместе с репозиторием refresh-токенов. Конструктор состояния теперь принимает ключ и, как и `Tokens::new`, возвращает `anyhow::Result`:

```rust
// src/lib.rs
impl AppState {
    pub fn new(
        pool: PgPool,
        jwt_secret: &str,
    ) -> anyhow::Result<Self> {
        Ok(Self {
            users: UserRepository::new(pool.clone()),
            refresh_tokens: RefreshTokenRepository::new(pool),
            tokens: Tokens::new(jwt_secret)?,
        })
    }
}
```

А `main` читает ключ из окружения:

```rust
// src/main.rs
let jwt_secret = std::env::var("JWT_SECRET")
    .context("не задана переменная JWT_SECRET")?;
let state = AppState::new(pool.clone(), &jwt_secret)
    .context("некорректный JWT_SECRET")?;
```

Если переменная задана, но пуста, сервер не запустится:

```text
Error: некорректный JWT_SECRET

Caused by:
    InvalidKeyFormat
```

## Вход и обновление токенов

В ответ на вход и обновление сервер отдаёт пару токенов:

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

Выпуск пары используется в двух хендлерах, поэтому вынесем его в функцию:

```rust
// src/auth.rs
async fn issue_pair(
    tokens: &Tokens,
    refresh_tokens: &RefreshTokenRepository,
    user_id: i32,
) -> Result<TokenPair, AppError> {
    Ok(TokenPair {
        access_token: tokens.issue(user_id)?,
        refresh_token: refresh_tokens.create(user_id).await?,
    })
}
```

Вход проверяет пароль так же, как раньше, но вместо cookie возвращает пару токенов:

```rust
pub async fn login(
    State(users): State<UserRepository>,
    State(tokens): State<Tokens>,
    State(refresh_tokens): State<RefreshTokenRepository>,
    Json(creds): Json<Credentials>,
) -> Result<Json<TokenPair>, AppError> {
    // поиск пользователя и проверка пароля
    ...
    match user {
        Some(user) if valid => {
            let pair =
                issue_pair(&tokens, &refresh_tokens, user.id).await?;
            Ok(Json(pair))
        }
        _ => Err(AppError::Unauthorized("неверный email или пароль")),
    }
}
```

Обновление забирает refresh-токен и выпускает новую пару, а выход просто удаляет refresh-токен:

```rust
pub async fn refresh(
    State(tokens): State<Tokens>,
    State(refresh_tokens): State<RefreshTokenRepository>,
    Json(req): Json<RefreshRequest>,
) -> Result<Json<TokenPair>, AppError> {
    let invalid =
        AppError::Unauthorized("refresh-токен недействителен");
    let user_id = refresh_tokens
        .take(&req.refresh_token)
        .await?
        .ok_or(invalid)?;
    let pair = issue_pair(&tokens, &refresh_tokens, user_id).await?;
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

## Проверка access-токена

Клиент передаёт access-токен в заголовке `Authorization` со словом `Bearer` перед ним. Хендлер `me` достаёт токен из заголовка, проверяет его и находит пользователя:

```rust
use axum::http::{header, HeaderMap};

pub async fn me(
    State(tokens): State<Tokens>,
    State(users): State<UserRepository>,
    headers: HeaderMap,
) -> Result<Json<User>, AppError> {
    let unauthorized = AppError::Unauthorized("требуется вход");
    let user_id = headers
        .get(header::AUTHORIZATION)
        .and_then(|value| value.to_str().ok())
        .and_then(|value| value.strip_prefix("Bearer "))
        .and_then(|token| tokens.verify(token))
        .ok_or(unauthorized)?;
    let user = users
        .find(user_id)
        .await?
        .ok_or(AppError::Unauthorized("требуется вход"))?;
    Ok(Json(user))
}
```

Метод `find` ищет пользователя по идентификатору и устроен так же, как `find_by_email`. Здесь запрос к базе всё же нужен, потому что хендлер возвращает email, которого нет в токене. А хендлерам, которым нужен только идентификатор, база не понадобится.

Маршруты аутентификации теперь выглядят так:

```rust
.route("/auth/register", post(auth::register))
.route("/auth/login", post(auth::login))
.route("/auth/refresh", post(auth::refresh))
.route("/auth/logout", post(auth::logout))
.route("/auth/me", get(auth::me))
```

## Проверка

Добавим ключ в `.env` и войдём:

```text
JWT_SECRET=dev-secret-change-me-0123456789abcdef
```

```bash
curl -H 'content-type: application/json' \
    -d '{"email":"anna@example.com","password":"correct-horse"}' \
    http://127.0.0.1:3000/auth/login
```

```text
{"access_token":"eyJ0eXAiOiJKV1QiLCJhbGciOiJIUzI1NiJ9.eyJzdWIiOiIzIiwi
ZXhwIjoxNzk0MTU2MzIzfQ.KN2mc7kdJG0WOTcU5_WyEV_XcDCIj1qSJOfOdlvJp58",
"refresh_token":"b5810d6d-64db-42f8-9806-506e5fa395eb"}
```

С access-токеном сервер узнаёт пользователя. Чтобы не копировать токен в каждую команду, сохраним его в переменную окружения:

```bash
TOKEN=eyJ0eXAiOiJKV1QiLCJhbGciOiJIUzI1NiJ9...
curl -i -H "Authorization: Bearer $TOKEN" \
    http://127.0.0.1:3000/auth/me
```

```text
HTTP/1.1 200 OK
{"id":3,"email":"anna@example.com"}
```

Если изменить в токене последний символ, подпись не совпадёт. Запись `${TOKEN%?}x` отрезает от токена последний символ и добавляет `x`:

```bash
curl -i -H "Authorization: Bearer ${TOKEN%?}x" \
    http://127.0.0.1:3000/auth/me
```

```text
HTTP/1.1 401 Unauthorized
{"error":"требуется вход"}
```

Обновим пару токенов по refresh-токену:

```bash
curl -i -H 'content-type: application/json' \
    -d '{"refresh_token":"b5810d6d-64db-42f8-9806-506e5fa395eb"}' \
    http://127.0.0.1:3000/auth/refresh
```

```text
HTTP/1.1 200 OK
{"access_token":"eyJ0eXAiOiJKV1Qi...",
"refresh_token":"5d43eb67-e654-4c97-b31d-15d0b9fe47a1"}
```

А если повторить ту же команду, запрос не пройдёт, потому что refresh-токен уже использован:

```text
HTTP/1.1 401 Unauthorized
{"error":"refresh-токен недействителен"}
```

## JWT или сессии

Сессии проще. Их легко отозвать, и с ними не нужно управлять ключами и сроками жизни двух токенов. Если API используется только своим сайтом, сессии в cookie будут хорошим выбором.

JWT удобнее, когда клиенты разные, например мобильные приложения, другие серверы, сторонние разработчики. Кроме того, токен может проверить любой сервис, у которого есть ключ, без доступа к общей базе данных. Ценой этого становится более сложная логика и задержка при отзыве доступа, равная времени жизни access-токена.

## Готовые решения

Писать аутентификацию самому необязательно. Есть готовые серверы, которые берут на себя регистрацию, вход и выпуск токенов. Самый известный из них [Keycloak](https://www.keycloak.org/), его можно запустить у себя. Есть и облачные сервисы, например [Auth0](https://auth0.com/).

В этом случае пароли хранит отдельный сервер, а ваше приложение только проверяет подпись JWT, который он выпустил. Такой вариант удобен, когда нужны вход через Google или GitHub, двухфакторная аутентификация или общий вход для нескольких приложений. Для небольшого API хватит и своей реализации, к тому же на ней проще понять, как всё устроено.

## Практика

Сделаем выход на всех устройствах и посмотрим, как он работает с JWT. Добавим в репозиторий метод, который удаляет все refresh-токены пользователя:

```rust
// src/repository.rs
impl RefreshTokenRepository {
    ...
    pub async fn delete_all(
        &self,
        user_id: i32,
    ) -> Result<u64, AppError> {
        let result = sqlx::query!(
            "DELETE FROM refresh_tokens WHERE user_id = $1",
            user_id
        )
        .execute(&self.pool)
        .await?;
        Ok(result.rows_affected())
    }
}
```

Хендлер определяет пользователя по access-токену так же, как `me`:

```rust
// src/auth.rs
use serde_json::{json, Value};

pub async fn logout_all(
    State(tokens): State<Tokens>,
    State(refresh_tokens): State<RefreshTokenRepository>,
    headers: HeaderMap,
) -> Result<Json<Value>, AppError> {
    let user_id = headers
        .get(header::AUTHORIZATION)
        .and_then(|value| value.to_str().ok())
        .and_then(|value| value.strip_prefix("Bearer "))
        .and_then(|token| tokens.verify(token))
        .ok_or(AppError::Unauthorized("требуется вход"))?;
    let revoked = refresh_tokens.delete_all(user_id).await?;
    Ok(Json(json!({ "revoked_tokens": revoked })))
}
```

Маршрут подключается как `.route("/auth/logout-all", post(auth::logout_all))`.

И проверка. Войдём дважды и выйдем на всех устройствах:

```bash
curl -i -X POST -H "Authorization: Bearer $TOKEN" \
    http://127.0.0.1:3000/auth/logout-all
```

```text
HTTP/1.1 200 OK
content-type: application/json
content-length: 20
date: Sun, 08 Nov 2026 16:30:57 GMT

{"revoked_tokens":2}
```

Refresh-токены больше не работают:

```bash
curl -i -H 'content-type: application/json' \
    -d '{"refresh_token":"b5810d6d-64db-42f8-9806-506e5fa395eb"}' \
    http://127.0.0.1:3000/auth/refresh
```

```text
HTTP/1.1 401 Unauthorized
{"error":"refresh-токен недействителен"}
```

А вот access-токен продолжает работать:

```bash
curl -i -H "Authorization: Bearer $TOKEN" \
    http://127.0.0.1:3000/auth/me
```

```text
HTTP/1.1 200 OK
{"id":3,"email":"anna@example.com"}
```

Это и есть та задержка при отзыве доступа, о которой шла речь выше. Выданный access-токен проработает ещё до 15 минут. Если такая задержка недопустима, срок жизни access-токена делают короче.

Теперь сервер знает, кто отправил запрос. Осталось решить, что этому пользователю разрешено. В следующей главе добавим роли и разрешим удалять пользователей только администраторам.
