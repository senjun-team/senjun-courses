# Глава 4.2. Сессии и cookie

В прошлой главе сервер научился проверять пароль, но сразу забывает, что пользователь вошёл. HTTP не хранит состояние между запросами. Каждый запрос для сервера новый и отправлять пароль с каждым из них неудобно и небезопасно. В этой главе разберём сессии, самый старый и простой способ запомнить пользователя после входа.

## Как работают сессии

При успешном входе сервер создаёт сессию. Он генерирует случайный токен, сохраняет у себя запись «этот токен принадлежит такому-то пользователю» и отправляет токен клиенту. Клиент прикладывает токен к каждому следующему запросу, а сервер по нему находит пользователя.

Токен хранится у клиента в cookie — небольшой записи, которую браузер сохраняет по команде сервера и затем сам отправляет с каждым запросом к этому серверу. Сервер передаёт cookie в заголовке ответа `set-cookie`, а браузер возвращает её в заголовке запроса `cookie`. Поэтому фронтенду не нужно ничего делать, после входа браузер сам отправляет токен.

Токен должен быть случайным и достаточно длинным, чтобы его нельзя было угадать. Знание токена равносильно входу под чужим именем, поэтому он такой же секрет, как пароль.

## Таблица сессий

Создадим миграцию `create_sessions`:

```sql
CREATE TABLE sessions (
    token      TEXT        PRIMARY KEY,
    user_id    INTEGER     NOT NULL REFERENCES users (id)
                           ON DELETE CASCADE,
    expires_at TIMESTAMPTZ NOT NULL
);
```

У каждой сессии есть срок действия `expires_at`. Даже если токен украдут, он перестанет работать. Тип `TIMESTAMPTZ` хранит момент времени с учётом часового пояса. Условие `ON DELETE CASCADE` удаляет сессии вместе с пользователем.

Для токена возьмём UUID версии 4. Это 122 случайных бита, которые крейт `uuid` получает из криптографически стойкого генератора случайных чисел операционной системы:

```bash
cargo add uuid --features v4
```

## Репозиторий сессий

Репозиторий создаёт сессию, ищет по токену её пользователя и удаляет сессию при выходе:

```rust
// src/repository.rs
#[derive(Clone)]
pub struct SessionRepository {
    pool: PgPool,
}

impl SessionRepository {
    pub fn new(pool: PgPool) -> Self {
        Self { pool }
    }

    pub async fn create(
        &self,
        user_id: i32,
    ) -> Result<String, AppError> {
        let token = uuid::Uuid::new_v4().to_string();
        sqlx::query!(
            "INSERT INTO sessions (token, user_id, expires_at)
             VALUES ($1, $2, now() + interval '7 days')",
            token,
            user_id
        )
        .execute(&self.pool)
        .await?;
        Ok(token)
    }

    pub async fn find_user(
        &self,
        token: &str,
    ) -> Result<Option<User>, AppError> {
        let user = sqlx::query_as!(
            User,
            "SELECT u.id, u.email
             FROM sessions s JOIN users u ON u.id = s.user_id
             WHERE s.token = $1 AND s.expires_at > now()",
            token
        )
        .fetch_optional(&self.pool)
        .await?;
        Ok(user)
    }

    pub async fn delete(&self, token: &str) -> Result<(), AppError> {
        sqlx::query!("DELETE FROM sessions WHERE token = $1", token)
            .execute(&self.pool)
            .await?;
        Ok(())
    }
}
```

Срок действия считает сама база функцией `now()`, поэтому в Rust не нужны типы для даты и времени. Просроченная сессия просто не найдётся. Чтобы такие записи не копились, их периодически удаляют запросом `DELETE FROM sessions WHERE expires_at < now()`.

## Cookie в Axum

Для работы с cookie используем крейт axum-extra с фичей `cookie`, а для срока её жизни крейт `time`:

```bash
cargo add axum-extra --features cookie
cargo add time
```

Экстрактор `CookieJar` даёт доступ к cookie запроса. Чтобы установить или удалить cookie, хендлер возвращает изменённый `CookieJar` вместе с ответом, а Axum превращает изменения в заголовки `set-cookie`.

У cookie с токеном сессии важно правильно выставить флаги:

- `HttpOnly` запрещает JavaScript на странице читать cookie. Если на сайте найдут уязвимость XSS и злоумышленник выполнит свой скрипт, токен он всё равно не украдёт.
- `Secure` разрешает отправлять cookie только по HTTPS, чтобы её нельзя было перехватить в сети.
- `SameSite=Lax` не отправляет cookie с запросами, которые инициирует чужой сайт, кроме обычных переходов по ссылке. Это защищает от атаки CSRF, при которой чужая страница отправляет запрос к вашему API от имени вошедшего пользователя.
- `Path=/` отправляет cookie со всеми запросами к серверу, а `Max-Age` задаёт срок её хранения в секундах.

## Вход

Хендлер входа теперь после проверки пароля создаёт сессию и устанавливает cookie:

```rust
// src/auth.rs
use axum_extra::extract::cookie::{Cookie, CookieJar, SameSite};

const SESSION_COOKIE: &str = "session";

pub async fn login(
    State(users): State<UserRepository>,
    State(sessions): State<SessionRepository>,
    jar: CookieJar,
    Json(creds): Json<Credentials>,
) -> Result<(CookieJar, Json<User>), AppError> {
    // поиск пользователя и проверка пароля 
    ...
    match user {
        Some(user) if valid => {
            let token = sessions.create(user.id).await?;
            let cookie = Cookie::build((SESSION_COOKIE, token))
                .http_only(true)
                .secure(true)
                .same_site(SameSite::Lax)
                .path("/")
                .max_age(time::Duration::days(7));
            let user = User { id: user.id, email: user.email };
            Ok((jar.add(cookie), Json(user)))
        }
        _ => Err(AppError::Unauthorized("неверный email или пароль")),
    }
}
```

## Текущий пользователь

Маршрут `GET /auth/me` возвращает пользователя, которому принадлежит сессия. Если cookie нет или сессия не найдена, сервер отвечает `401 Unauthorized`:

```rust
pub async fn me(
    State(sessions): State<SessionRepository>,
    jar: CookieJar,
) -> Result<Json<User>, AppError> {
    let cookie = jar
        .get(SESSION_COOKIE)
        .ok_or(AppError::Unauthorized("требуется вход"))?;
    let user = sessions
        .find_user(cookie.value())
        .await?
        .ok_or(AppError::Unauthorized("требуется вход"))?;
    Ok(Json(user))
}
```

## Выход

При выходе сессия удаляется из базы, а cookie из браузера:

```rust
pub async fn logout(
    State(sessions): State<SessionRepository>,
    jar: CookieJar,
) -> Result<(CookieJar, StatusCode), AppError> {
    if let Some(cookie) = jar.get(SESSION_COOKIE) {
        sessions.delete(cookie.value()).await?;
    }
    let removal = Cookie::build(SESSION_COOKIE).path("/");
    Ok((jar.remove(removal), StatusCode::NO_CONTENT))
}
```

Чтобы браузер удалил cookie, в `remove` передаётся cookie с тем же именем и путём. Удалить запись из базы важнее, чем cookie. Даже если кто-то сохранил копию токена, после выхода она бесполезна.

Подключим маршруты:

```rust
.route("/auth/me", get(auth::me))
.route("/auth/logout", post(auth::logout))
```

## Проверка

Флаг `-c` сохраняет полученные cookie в файл, а `-b` отправляет их с запросом. Так curl ведёт себя как браузер. Войдём:

```bash
curl -i -c cookies.txt -H 'content-type: application/json' \
    -d '{"email":"anna@example.com","password":"correct-horse"}' \
    http://127.0.0.1:3000/auth/login
```

```text
HTTP/1.1 200 OK
content-type: application/json
set-cookie: session=8f9fada9-cfa3-485a-b4ab-b5e6c0f4af46; HttpOnly;
SameSite=Lax; Secure; Path=/; Max-Age=604800

{"id":1,"email":"anna@example.com"}
```

Сервер узнаёт пользователя по cookie:

```bash
curl -i -b cookies.txt http://127.0.0.1:3000/auth/me
```

```text
HTTP/1.1 200 OK
{"id":1,"email":"anna@example.com"}
```

curl отправил cookie с флагом `Secure` по обычному HTTP, потому что запрос идёт на свой компьютер. Браузеры тоже считают `localhost` безопасным, поэтому при разработке HTTPS не нужен. Без cookie сервер пользователя не узнаёт:

```bash
curl -i http://127.0.0.1:3000/auth/me
```

```text
HTTP/1.1 401 Unauthorized
{"error":"требуется вход"}
```

После выхода cookie удаляется, а повторный запрос с её старой копией тоже получит `401`:

```bash
curl -i -b cookies.txt -c cookies.txt -X POST \
    http://127.0.0.1:3000/auth/logout
```

```text
HTTP/1.1 204 No Content
set-cookie: session=; Path=/; Max-Age=0;
Expires=Sat, 08 Nov 2025 16:28:31 GMT
```

## Плюсы и минусы сессий

Главное достоинство сессий — полный контроль на сервере. Чтобы завершить сессию, достаточно удалить запись из базы, и она перестанет работать мгновенно. Так можно разлогинить пользователя на всех устройствах после смены пароля или заблокировать украденный токен.

Ценой этого становится запрос к базе данных при каждом обращении к защищённому маршруту. Для большинства приложений это не проблема, ведь поиск по первичному ключу занимает доли миллисекунды. Но если запросы проверяют несколько сервисов, каждому из них нужен доступ к таблице сессий.

Кроме того, cookie удобны для браузера, но не для других клиентов. Мобильному приложению или другому серверу удобнее явно передавать токен в заголовке. В таких случаях обычно выбирают JWT.

## Практика

Реализуем выход на всех устройствах. Такой маршрут нужен, например, если пользователь потерял телефон или подозревает, что его аккаунт взломали. Добавим в репозиторий метод, удаляющий все сессии пользователя:

```rust
// src/repository.rs
impl SessionRepository {
    ...
    pub async fn delete_all(
        &self,
        user_id: i32,
    ) -> Result<u64, AppError> {
        let result = sqlx::query!(
            "DELETE FROM sessions WHERE user_id = $1",
            user_id
        )
        .execute(&self.pool)
        .await?;
        Ok(result.rows_affected())
    }
}
```

И хендлер, который находит пользователя по текущей сессии и закрывает все его сессии:

```rust
// src/auth.rs
use serde_json::{json, Value};

pub async fn logout_all(
    State(sessions): State<SessionRepository>,
    jar: CookieJar,
) -> Result<(CookieJar, Json<Value>), AppError> {
    let cookie = jar
        .get(SESSION_COOKIE)
        .ok_or(AppError::Unauthorized("требуется вход"))?;
    let user = sessions
        .find_user(cookie.value())
        .await?
        .ok_or(AppError::Unauthorized("требуется вход"))?;
    let closed = sessions.delete_all(user.id).await?;

    let removal = Cookie::build(SESSION_COOKIE).path("/");
    let body = Json(json!({ "closed_sessions": closed }));
    Ok((jar.remove(removal), body))
}
```

Маршрут подключается как `.route("/auth/logout-all", post(auth::logout_all))`.

И проверка. Войдём дважды, как с двух устройств, сохранив cookie в разные файлы, и выйдем на всех устройствах с первого:

```bash
curl -i -b phone.txt -X POST http://127.0.0.1:3000/auth/logout-all
```

```text
HTTP/1.1 200 OK
content-type: application/json
set-cookie: session=; Path=/; Max-Age=0;
Expires=Sat, 08 Nov 2025 16:28:49 GMT
content-length: 21
date: Sun, 08 Nov 2026 16:28:49 GMT

{"closed_sessions":2}
```

Сессия второго устройства тоже больше не работает:

```bash
curl -i -b laptop.txt http://127.0.0.1:3000/auth/me
```

```text
HTTP/1.1 401 Unauthorized
{"error":"требуется вход"}
```

В следующей главе разберём JWT.
