# Глава 3.2. Логирование

Пока сервер сообщает о своей работе через `println!` и `eprintln!`. Когда что-то пойдёт не так на боевом сервере, по таким сообщениям трудно понять, что произошло. Их нельзя отфильтровать по важности, а строки от одновременных запросов перемешиваются и непонятно какая строка к какому запросу относится. В этой главе настроим логирование с помощью крейта [tracing](https://docs.rs/tracing/).

## События и уровни

Подключим tracing и крейт для вывода логов, о котором поговорим чуть ниже:

```bash
cargo add tracing
cargo add tracing-subscriber --features env-filter
```

Запись в логе называется событием. Событие создаётся одним из макросов, которые отличаются уровнем важности:
- `error!` — ошибка, которая требует внимания.
- `warn!` — подозрительная ситуация, с которой приложение справилось.
- `info!` — важные моменты в работе приложения: запуск, остановка, обработанный запрос.
- `debug!` — подробности, полезные при отладке.
- `trace!` — самые подробные сообщения, например о каждом шаге алгоритма.

Макросы принимают строку формата, как `println!`, а также поля пары ключ-значение. Например, хендлер регистрации пользователя может записывать такие события:

```rust
use axum::{http::StatusCode, Json};
use serde::Deserialize;

#[derive(Deserialize)]
struct NewUser {
    name: String,
}

async fn create_user(Json(new): Json<NewUser>) -> StatusCode {
    tracing::debug!(name = %new.name, "создаём пользователя");
    let user_id = 42; // здесь пользователь сохранялся бы в базу
    tracing::info!(user_id, "пользователь создан");
    StatusCode::CREATED
}
```

Поля записываются отдельно от текста сообщения, поэтому по ним удобно искать. Например, найти все события, связанные с пользователем номер 42. Если имя поля совпадает с именем переменной, как `user_id` здесь, его можно не повторять. Запись `user_id` — это сокращение для `user_id = user_id`.

Значением поля может быть число, строка или логическое значение. Для остальных типов нужно указать, как превратить значение в текст. Символ `%` перед значением записывает его через трейт `Display`, а `?` через `Debug`:

```rust
tracing::warn!(%addr, ?config, "используется конфигурация");
```

Строку можно записать и без `%`, но тогда в текстовом логе она выводится в кавычках, как при форматировании через `Debug`, например `name="Анна"`. Поэтому поле `name` в хендлере записано через `%`, и в логе будет `name=Анна`.

## Подписчик

Сам tracing ничего не выводит, макросы лишь создают события и передают их подписчику (subscriber). Подписчик решает, какие события записывать, в каком формате и куда. Без него события просто отбрасываются. Это разделение позволяет библиотекам писать логи через tracing, а приложению решать, что с ними делать.

Готовый подписчик есть в крейте tracing-subscriber. Настроим его в начале `main`:

```rust
use axum::{routing::post, Router};
use tokio::net::TcpListener;
use tracing_subscriber::EnvFilter;

#[tokio::main]
async fn main() {
    let filter = EnvFilter::try_from_default_env()
        .unwrap_or_else(|_| EnvFilter::new("info"));
    tracing_subscriber::fmt().with_env_filter(filter).init();

    let router = Router::new().route("/users", post(create_user));
    let listener = TcpListener::bind("127.0.0.1:3000").await.unwrap();
    let addr = listener.local_addr().unwrap();
    tracing::info!("сервер запущен на {addr}");
    axum::serve(listener, router).await.unwrap();
}
```

Функция `fmt` создаёт подписчика, который выводит события в терминал в текстовом виде. Метод `init` делает его глобальным для всей программы. Запустим сервер и зарегистрируем пользователя:

```bash
curl -H 'content-type: application/json' \
    -d '{"name":"Анна"}' http://127.0.0.1:3000/users
```

```text
2026-12-19T10:19:44.712281Z  INFO app: сервер запущен
на 127.0.0.1:3000
2026-12-19T10:20:04.050864Z  INFO app: пользователь создан
user_id=42
```

Строка содержит время, уровень, цель события, сообщение и поля. Цель — это путь к модулю, в котором создано событие. Здесь `app` — имя крейта нашего приложения. Событие уровня `debug` в лог не попало. Почему, разберём в следующем разделе.

### Фильтрация

Фильтр `EnvFilter` определяет, события каких уровней и из каких модулей попадут в лог. Он читает настройки из переменной окружения `RUST_LOG`, а если она не задана, используется значение из кода. Фильтр `info` выводит события уровня `info` и важнее, то есть `info`, `warn` и `error`.

Переменная `RUST_LOG` позволяет поменять уровень логирования без пересборки. Например, чтобы увидеть отладочные сообщения нашего приложения:

```bash
RUST_LOG=info,app=debug cargo run
```

```text
DEBUG app: создаём пользователя name=Анна
INFO app: пользователь создан user_id=42
```

Фильтр состоит из частей, разделённых запятыми. Часть без имени, `info`, задаёт уровень по умолчанию, а `app=debug` — уровень для отдельного крейта или модуля. Так можно включить подробные логи только там, где они нужны. И наоборот, приглушить слишком разговорчивую библиотеку. Например, sqlx при каждом запуске пишет служебные сообщения о миграциях, поэтому в проектах с ним часто используют фильтр `info,sqlx=warn`.

### Вывод в JSON

На боевом сервере логи обычно собирает отдельная система, например Grafana Loki или Elasticsearch. Ей удобнее разбирать логи в формате JSON, чем текст. Такой формат включается фичей `json` и методом `json`:

```bash
cargo add tracing-subscriber --features env-filter,json
```

```rust
tracing_subscriber::fmt()
    .json()
    .with_env_filter(filter)
    .init();
```

Каждое событие теперь записывается одной JSON-строкой, а сообщение и поля становятся отдельными ключами:

```json
{"timestamp":"2026-12-19T10:20:05.810290Z","level":"INFO",
"fields":{"message":"пользователь создан","user_id":42},
"target":"app"}
```

## Спаны

Событие описывает момент времени, а спан (span) — промежуток времени, например обработку запроса или выполнение функции. Все события, созданные внутри спана, получают его поля. Благодаря этому даже при одновременной обработке многих запросов по логу видно, к какому запросу относится каждая строка.

Удобнее всего создавать спаны атрибутом `#[tracing::instrument]`. Он создаёт спан на время выполнения функции и записывает в него её аргументы:

```rust
#[tracing::instrument(skip_all, fields(name = %new.name))]
async fn create_user(Json(new): Json<NewUser>) -> StatusCode {
    tracing::debug!("создаём пользователя");
    let user_id = 42;
    tracing::info!(user_id, "пользователь создан");
    StatusCode::CREATED
}
```

По умолчанию атрибут записывает в спан все аргументы через `Debug`, поэтому `skip_all` отключает это, а `fields` добавляет только нужное поле. Так в лог не попадут лишние данные, например пароль пользователя, если функция его принимает. Поле `name` теперь не нужно повторять в каждом событии. Оба события выводятся вместе со спаном:

```text
DEBUG create_user{name=Анна}: app: создаём пользователя
INFO create_user{name=Анна}: app: пользователь создан user_id=42
```

Для асинхронных функций атрибут особенно полезен. Асинхронная функция может приостановиться на `.await`, и пока она ждёт, на том же потоке выполняются другие задачи. Атрибут правильно входит в спан и выходит из него при каждой приостановке, поэтому события других запросов не получат чужих полей.

## Логирование запросов

Записывать в лог каждый запрос удобнее всего с помощью middleware `TraceLayer` из tower-http. Он создаёт спан на время обработки запроса и записывает события о его начале и завершении:

```bash
cargo add tower-http --features trace
```

```rust
use tower_http::trace::{DefaultOnResponse, TraceLayer};
use tracing::Level;

let trace = TraceLayer::new_for_http()
    .on_response(DefaultOnResponse::new().level(Level::INFO));

let router = Router::new()
    .route("/users", post(create_user))
    .layer(trace);
```

По умолчанию `TraceLayer` создаёт спан и пишет события на уровне `debug`. Метод `on_response` поднимает событие о завершении запроса до уровня `info`, чтобы оно попадало в лог при обычном фильтре. Чтобы увидеть и спан, и событие о начале запроса, включим для tower-http уровень `debug`:

```bash
RUST_LOG=info,tower_http=debug cargo run
```

```text
DEBUG request{method=GET uri=/nope version=HTTP/1.1}:
tower_http::trace::on_request: started processing request
INFO request{method=GET uri=/nope version=HTTP/1.1}:
tower_http::trace::on_response: finished processing request
latency=0 ms status=404
```

Событие о завершении уже содержит метод, путь, статус и время обработки, поэтому middleware `log_request` из прошлой главы больше не нужен. А если сервер ответил ошибкой с кодом 5xx, `TraceLayer` дополнительно запишет событие уровня `error`.

### Идентификатор запроса

Когда сервер обрабатывает много запросов одновременно, удобно присвоить каждому запросу уникальный идентификатор. По нему можно найти все строки лога, относящиеся к одному запросу. А если вернуть идентификатор клиенту в заголовке ответа, пользователь сможет сообщить его в поддержку и разработчик быстро найдёт в логе нужный запрос.

В tower-http для этого есть два middleware из фичи `request-id`. `SetRequestIdLayer` добавляет запросу заголовок `x-request-id` со случайным UUID, если клиент не передал свой. А `PropagateRequestIdLayer` копирует этот заголовок в ответ:

```bash
cargo add tower-http --features request-id
```

Чтобы идентификатор попал в лог, нужно добавить его в спан запроса. Спан для `TraceLayer` создаёт функция, которую передают в метод `make_span_with`:

```rust
use axum::extract::Request;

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

Макрос `info_span!` создаёт спан уровня `info` с именем `request` и тремя полями. Добавим новые middleware к набору из прошлой главы:

```rust
use tower_http::request_id::{
    MakeRequestUuid, PropagateRequestIdLayer, SetRequestIdLayer,
};

let layers = ServiceBuilder::new()
    .layer(SetRequestIdLayer::x_request_id(MakeRequestUuid))
    .layer(
        TraceLayer::new_for_http()
            .make_span_with(make_span)
            .on_response(DefaultOnResponse::new().level(Level::INFO)),
    )
    .layer(PropagateRequestIdLayer::x_request_id())
    .layer(CatchPanicLayer::new())
    .layer(TimeoutLayer::with_status_code(
        StatusCode::REQUEST_TIMEOUT,
        Duration::from_secs(5),
    ))
    .layer(DefaultBodyLimit::max(64 * 1024));
```

`SetRequestIdLayer` стоит раньше `TraceLayer`, чтобы к моменту создания спана идентификатор уже был в запросе. А `TraceLayer` стоит снаружи `CatchPanicLayer` и `TimeoutLayer`, поэтому увидит и ответы `500` после паники и ответы `408` по таймауту. Если поставить его внутрь `TimeoutLayer`, о завершении прерванного запроса в логе не останется записи. `TimeoutLayer` удалит future внутреннего middleware вместе с future хендлера раньше, чем `TraceLayer` успеет записать событие.

Зарегистрируем пользователя ещё раз. Идентификатор вернулся в заголовке ответа:

```bash
curl -i -H 'content-type: application/json' \
    -d '{"name":"Анна"}' http://127.0.0.1:3000/users
```

```text
HTTP/1.1 201 Created
x-request-id: b0e26735-b091-4502-8403-d15095127605
content-length: 0
date: Sat, 19 Dec 2026 10:19:48 GMT
```

А в логе все события этого запроса связаны тем же идентификатором:

```text
DEBUG request{method=POST uri=/users request_id="b0e26735-…"}:
create_user{name=Анна}: app: создаём пользователя
INFO request{method=POST uri=/users request_id="b0e26735-…"}:
create_user{name=Анна}: app: пользователь создан user_id=42
INFO request{method=POST uri=/users request_id="b0e26735-…"}:
tower_http::trace::on_response: finished processing request
latency=0 ms status=201
```

Спан хендлера `create_user` вложен в спан запроса, поэтому его события получили поля обоих спанов.

## Практика

Будем записывать в лог предупреждение о каждом запросе, который обрабатывался дольше 500 мс. Такие запросы стоит искать в первую очередь, когда сервер начинает отвечать медленно. Метод `on_response` у `TraceLayer` принимает не только `DefaultOnResponse`, но и обычную функцию:

```rust
use std::time::Duration;

use axum::response::Response;
use tower_http::trace::TraceLayer;
use tracing::Span;

fn log_slow(response: &Response, latency: Duration, _span: &Span) {
    if latency > Duration::from_millis(500) {
        tracing::warn!(
            ?latency,
            status = %response.status(),
            "медленный запрос"
        );
    }
}

...
    let router = Router::new()
        .route("/", get(hello))
        .route("/slow", get(slow))
        .layer(TraceLayer::new_for_http().on_response(log_slow));
...
```

Функция получает ответ, время его обработки и спан запроса. Хендлер `slow` для проверки отвечает через 700 мс с помощью `tokio::time::sleep`.

И проверка:

```bash
curl http://127.0.0.1:3000/
curl http://127.0.0.1:3000/slow
```

```text
WARN app: медленный запрос latency=700.92058ms status=200 OK
```

Быстрый запрос к `/` в лог не попал, а медленный записан с уровнем `warn`.

В следующей главе научимся проверять работу сервера автоматическими тестами.
