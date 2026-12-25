# Глава 3.3. Тестирование

Пока мы проверяли API вручную через curl. Это работает, пока маршрутов мало, но после каждого изменения пришлось бы заново проверять всё вручную. В этой главе напишем автоматические тесты. Модульные проверяют отдельные функции, а интеграционные весь API вместе с настоящей базой данных.

## Приложение для тестов

Тесты будем писать для небольшого API заметок. Оно хранит заметки в PostgreSQL и умеет создавать заметку, возвращать её по идентификатору и выдавать список всех заметок. Создадим проект и добавим зависимости:

```bash
cargo new notes
cd notes
cargo add axum anyhow serde_json
cargo add tokio --features macros,rt-multi-thread
cargo add serde --features derive
cargo add sqlx --no-default-features \
    --features runtime-tokio,postgres,macros,migrate
```

Таблицу заметок опишем миграцией `migrations/20261219100000_create_notes.up.sql`:

```sql
CREATE TABLE notes (
    id   SERIAL PRIMARY KEY,
    text TEXT   NOT NULL
);
```

## Приложение как библиотека

Интеграционные тесты проверяют приложение снаружи, так же, как с ним работает клиент. Они отправляют HTTP-запросы и проверяют ответы. В Rust они лежат в каталоге `tests` рядом с `src` и каждый файл в нём компилируется как отдельная единица компиляции. Такие тесты могут использовать только публичный код из библиотечной части крейта, а из `main.rs` ничего импортировать нельзя.

Поэтому весь код приложения положим в файл `src/lib.rs`, а в `main.rs` оставим только запуск. Начнём с моделей. Тело запроса на создание заметки проверяется методом `validate`. Текст не должен быть пустым и не должен быть длиннее 280 символов.

```rust
// src/lib.rs
use axum::{
    extract::{Path, State},
    http::StatusCode,
    routing::get,
    Json, Router,
};
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};
use sqlx::PgPool;

#[derive(Deserialize)]
pub struct NewNote {
    pub text: String,
}

impl NewNote {
    pub fn validate(&self) -> Result<(), String> {
        if self.text.trim().is_empty() {
            return Err("текст заметки пуст".to_string());
        }
        if self.text.chars().count() > 280 {
            return Err("заметка длиннее 280 символов".to_string());
        }
        Ok(())
    }
}

#[derive(Serialize, sqlx::FromRow)]
pub struct Note {
    pub id: i32,
    pub text: String,
}
```

Атрибут `sqlx::FromRow` позволяет функции `sqlx::query_as` собирать `Note` из строки результата. Мы используем функции, а не макросы sqlx, чтобы проект собирался без подключения к базе.

Ошибки хендлеры возвращают парой из статуса и JSON с текстом ошибки:

```rust
type ApiError = (StatusCode, Json<Value>);

fn error(status: StatusCode, message: &str) -> ApiError {
    (status, Json(json!({ "error": message })))
}

fn internal(err: sqlx::Error) -> ApiError {
    eprintln!("ошибка базы данных: {err}");
    error(StatusCode::INTERNAL_SERVER_ERROR, "внутренняя ошибка")
}
```

Хендлеры получают пул соединений из состояния:

```rust
async fn list_notes(
    State(pool): State<PgPool>,
) -> Result<Json<Vec<Note>>, ApiError> {
    let notes = sqlx::query_as(
        "SELECT id, text FROM notes ORDER BY id",
    )
    .fetch_all(&pool)
    .await
    .map_err(internal)?;
    Ok(Json(notes))
}

async fn create_note(
    State(pool): State<PgPool>,
    Json(new): Json<NewNote>,
) -> Result<(StatusCode, Json<Note>), ApiError> {
    new.validate()
        .map_err(|reason| error(StatusCode::BAD_REQUEST, &reason))?;
    let note = sqlx::query_as(
        "INSERT INTO notes (text) VALUES ($1) RETURNING id, text",
    )
    .bind(&new.text)
    .fetch_one(&pool)
    .await
    .map_err(internal)?;
    Ok((StatusCode::CREATED, Json(note)))
}

async fn get_note(
    State(pool): State<PgPool>,
    Path(id): Path<i32>,
) -> Result<Json<Note>, ApiError> {
    let note = sqlx::query_as(
        "SELECT id, text FROM notes WHERE id = $1",
    )
    .bind(id)
    .fetch_optional(&pool)
    .await
    .map_err(internal)?;
    note.map(Json).ok_or_else(|| {
        error(StatusCode::NOT_FOUND, "заметка не найдена")
    })
}
```

Для тестов важнее всего публичная функция `app`, которая собирает роутер. Её вызывают и `main`, и тесты:

```rust
pub fn app(pool: PgPool) -> Router {
    Router::new()
        .route("/notes", get(list_notes).post(create_note))
        .route("/notes/{id}", get(get_note))
        .with_state(pool)
}
```

Если в приложении есть middleware, их тоже подключают внутри `app`, чтобы тесты проверяли приложение в том же виде, в каком оно работает на сервере.

В `main.rs` библиотека подключается по имени крейта:

```rust
// src/main.rs
use anyhow::Context;
use notes::app;
use sqlx::PgPool;
use tokio::net::TcpListener;

#[tokio::main]
async fn main() -> anyhow::Result<()> {
    let url = std::env::var("DATABASE_URL")
        .context("не задана переменная DATABASE_URL")?;
    let pool = PgPool::connect(&url).await?;
    sqlx::migrate!().run(&pool).await?;

    let listener = TcpListener::bind("127.0.0.1:3000").await?;
    axum::serve(listener, app(pool)).await?;
    Ok(())
}
```

Здесь `notes` — имя пакета из `Cargo.toml`. Если пакет называется иначе, например `my-api`, библиотека подключается как `my_api`, потому что дефис в имени заменяется на подчёркивание.

## Модульные тесты

Модульный тест проверяет одну функцию в отрыве от остального приложения. В Rust такие тесты пишут в том же файле, что и код, в модуле с атрибутом `#[cfg(test)]`. Этот атрибут означает, что модуль компилируется только при запуске тестов и не попадает в обычную сборку.

Проверим метод `validate`. Добавим в конец `lib.rs`:

```rust
// src/lib.rs
#[cfg(test)]
mod tests {
    use super::*;

    fn note(text: &str) -> NewNote {
        NewNote {
            text: text.to_string(),
        }
    }

    #[test]
    fn rejects_empty_text() {
        assert!(note("   ").validate().is_err());
    }

    #[test]
    fn rejects_too_long_text() {
        let text = "а".repeat(281);
        assert_eq!(
            note(&text).validate(),
            Err("заметка длиннее 280 символов".to_string())
        );
    }

    #[test]
    fn accepts_valid_note() {
        assert!(note("купить молоко").validate().is_ok());
    }
}
```

Модуль `tests` вложен в модуль библиотеки, поэтому через `use super::*` ему доступно всё содержимое `lib.rs`, в том числе приватное. Функция `note` создаёт тестовые данные, чтобы не повторять их в каждом тесте. Макрос `assert!` проверяет, что условие истинно, а `assert_eq!` — что два значения равны, и при ошибке выводит оба.

Модульные тесты быстрые и не требуют базы данных, но проверяют только отдельные функции. Они не покажут, что маршрут объявлен с опечаткой или что хендлер возвращает не тот статус.

## Тестовый сервер и база данных

Отправлять запросы в тестах можно через HTTP-клиент, но для этого пришлось бы запускать сервер на свободном порту. Крейт [axum-test](https://docs.rs/axum-test/) упрощает задачу, он принимает роутер и по умолчанию передаёт ему запросы напрямую, без сети.

Хендлеры работают с базой данных, поэтому для интеграционных тестов она тоже нужна. Использовать базу для разработки неудобно, тесты будут мешать друг другу и оставлять после себя данные. Лучше, чтобы каждый тест получал чистую базу.

С этим поможет крейт [testcontainers](https://docs.rs/testcontainers/). Он запускает Docker-контейнер прямо из теста и удаляет его, когда тест закончится. Готовые настройки для популярных образов, в том числе для PostgreSQL, есть в крейте testcontainers-modules.

Обе библиотеки нужны только в тестах, поэтому их добавляют в раздел `[dev-dependencies]` флагом `--dev`. Такие зависимости не попадают в обычную сборку приложения:

```bash
cargo add --dev axum-test
cargo add --dev testcontainers-modules --features postgres
```

Напишем функцию, которая запускает базу данных и создаёт тестовый сервер:

```rust
// tests/notes.rs
use axum::http::StatusCode;
use axum_test::TestServer;
use notes::app;
use serde_json::{json, Value};
use sqlx::PgPool;
use testcontainers_modules::{
    postgres::Postgres,
    testcontainers::{runners::AsyncRunner, ContainerAsync, ImageExt},
};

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

    let server = TestServer::new(app(pool));
    TestApp { server, _db: db }
}
```

Метод `start` запускает контейнер `postgres:18` и ждёт, пока база будет готова принимать соединения. Порт 5432 внутри контейнера связывается со случайным свободным портом на компьютере, поэтому тесты могут работать параллельно, каждый со своей базой. Узнать этот порт позволяет метод `get_host_port_ipv4`. Имя пользователя, пароль и имя базы по умолчанию — `postgres`.

Контейнер работает, пока переменная `db` не вышла из области видимости, а затем удаляется. Поэтому `spawn_app` возвращает его вместе с сервером в структуре `TestApp`. Подчёркивание в начале имени поля `_db` говорит компилятору, что поле не читается намеренно. Оно нужно только для того, чтобы контейнер прожил до конца теста.

В тестах `unwrap` и `expect` уместны. Если что-то пошло не так, тест должен упасть.

## Интеграционные тесты

Теперь напишем сами тесты. Асинхронные тесты помечаются атрибутом `#[tokio::test]`, который запускает для теста рантайм Tokio:

```rust
#[tokio::test]
async fn creates_and_returns_note() {
    let app = spawn_app().await;

    let response = app
        .server
        .post("/notes")
        .json(&json!({ "text": "купить молоко" }))
        .await;
    response.assert_status(StatusCode::CREATED);
    let id = response.json::<Value>()["id"].as_i64().unwrap();

    let response = app.server.get(&format!("/notes/{id}")).await;
    response.assert_status_ok();
    response.assert_json(&json!({
        "id": id,
        "text": "купить молоко",
    }));
}

#[tokio::test]
async fn rejects_empty_note() {
    let app = spawn_app().await;

    let response = app
        .server
        .post("/notes")
        .json(&json!({ "text": "" }))
        .await;

    response.assert_status_bad_request();
    response.assert_json(&json!({ "error": "текст заметки пуст" }));
}

#[tokio::test]
async fn returns_404_for_unknown_note() {
    let app = spawn_app().await;

    let response = app.server.get("/notes/1").await;

    response.assert_status_not_found();
}
```

Методы `get` и `post` создают запрос, `json` добавляет тело и заголовок `content-type`, а `.await` отправляет запрос и возвращает ответ. Методы `assert_status` и `assert_json` проверяют статус и тело ответа, а `json` разбирает тело в нужный тип.

Первый тест проверяет сразу два маршрута. Он создаёт заметку и получает её по идентификатору, который вернул сервер. Каждый тест получает свою пустую базу, поэтому в третьем тесте заметки с идентификатором 1 точно нет.

Запустим тесты:

```bash
cargo test
```

```text
running 3 tests
test tests::accepts_valid_note ... ok
test tests::rejects_empty_text ... ok
test tests::rejects_too_long_text ... ok

test result: ok. 3 passed; 0 failed; 0 ignored; 0 measured;
0 filtered out; finished in 0.00s

running 3 tests
test rejects_empty_note ... ok
test returns_404_for_unknown_note ... ok
test creates_and_returns_note ... ok

test result: ok. 3 passed; 0 failed; 0 ignored; 0 measured;
0 filtered out; finished in 3.84s
```

Сначала выполняются модульные тесты из `lib.rs`, затем интеграционные из `tests/notes.rs`.

Если тест не прошёл, axum-test подробно опишет ответ сервера. Например, если по ошибке ожидать от списка заметок статус `201 Created`:

```rust
#[tokio::test]
async fn lists_notes() {
    let app = spawn_app().await;

    let response = app.server.get("/notes").await;

    response.assert_status(StatusCode::CREATED);
}
```

Тест упадёт с таким сообщением:

```text
Expected status code to be 201 (Created), received 200 (OK),
for request GET http://localhost/notes, with body []
```

Учтите, что для интеграционных тестов должен быть запущен Docker. При первом запуске образ PostgreSQL скачивается, поэтому тесты будут идти дольше.

## Тесты через sqlx

У sqlx есть свой способ получить чистую базу для каждого теста, атрибут `#[sqlx::test]`. Он подключается к серверу по адресу из `DATABASE_URL`, создаёт для теста отдельную базу, применяет к ней миграции и передаёт в тест готовый пул:

```rust
#[sqlx::test]
async fn returns_empty_list(pool: PgPool) {
    let server = TestServer::new(app(pool));

    let response = server.get("/notes").await;

    response.assert_status_ok();
    response.assert_json(&json!([]));
}
```

Такие тесты работают быстрее, потому что не запускают новый контейнер, но требуют заранее запущенного PostgreSQL. Например, его можно запустить в Docker и передать адрес через переменную окружения:

```bash
docker run -d --name notes-db -e POSTGRES_USER=notes \
    -e POSTGRES_PASSWORD=pass -e POSTGRES_DB=notes \
    -p 5432:5432 postgres:18
DATABASE_URL=postgres://notes:pass@localhost:5432/notes cargo test
```

Тесты на testcontainers ничего не требуют, кроме Docker, и полностью изолированы друг от друга. Выбирайте то, что удобнее в вашем проекте.

## Практика

Напишем тест, который проверяет список заметок. Они должны возвращаться все и в порядке создания.

```rust
// tests/notes.rs
#[tokio::test]
async fn lists_notes_in_order() {
    let app = spawn_app().await;
    for text in ["первая", "вторая"] {
        app.server
            .post("/notes")
            .json(&json!({ "text": text }))
            .await
            .assert_status(StatusCode::CREATED);
    }

    let response = app.server.get("/notes").await;

    response.assert_status_ok();
    response.assert_json(&json!([
        { "id": 1, "text": "первая" },
        { "id": 2, "text": "вторая" },
    ]));
}
```

Каждый тест получает свою пустую базу, поэтому идентификаторы заметок предсказуемы и равны 1 и 2. Если бы тесты работали с общей базой, идентификаторы зависели бы от того, какие тесты выполнились раньше.

И проверка. Имя теста после `cargo test` запускает только его:

```bash
cargo test --test notes lists_notes_in_order
```

```text
running 1 test
test lists_notes_in_order ... ok

test result: ok. 1 passed; 0 failed; 0 ignored; 0 measured;
4 filtered out; finished in 2.57s
```

Теперь изменения в коде можно проверять одной командой. В следующей главе разберёмся, как корректно останавливать сервер, чтобы при перезапуске он не обрывал запросы, которые обрабатывает в этот момент.
