# Глава 3.1. Middleware

В первых двух модулях мы научились писать хендлеры и работать с базой данных. В этом модуле разберём, что нужно серверу для работы на боевом сервере: middleware, логирование, тесты, корректное завершение работы и сборка Docker-образа. Начнём с middleware.

Middleware — это код, который выполняется до или после хендлера. Одни и те же действия часто нужны для всех запросов: записать запрос в лог, ограничить время ответа, проверить размер тела. Писать это в каждом хендлере неудобно, поэтому такой код выносят в middleware, который оборачивает сразу все маршруты или их часть.

## Сервисы и слои tower

В Axum нет собственной системы middleware, он использует крейт [tower](https://docs.rs/tower/). Его основа — трейт `Service`, который описывает асинхронную функцию, превращающую запрос в ответ:

```rust
pub trait Service<Request> {
    type Response;
    type Error;
    type Future: Future<
        Output = Result<Self::Response, Self::Error>,
    >;

    fn poll_ready(
        &mut self,
        cx: &mut Context<'_>,
    ) -> Poll<Result<(), Self::Error>>;

    fn call(&mut self, req: Request) -> Self::Future;
}
```

Метод `call` принимает запрос и возвращает future с ответом. Метод `poll_ready` сообщает, готов ли сервис принять следующий запрос. Он нужен, например, чтобы ограничить число одновременных запросов, но реализовывать его самим нам не придётся.

Второй важный трейт называется `Layer`, то есть слой:

```rust
pub trait Layer<S> {
    type Service;

    fn layer(&self, inner: S) -> Self::Service;
}
```

Метод `layer` принимает сервис `inner` и возвращает новый сервис, который оборачивает исходный. Обёртка может изменить запрос перед передачей внутрь, изменить ответ или вообще не вызывать внутренний сервис и сразу вернуть свой ответ. Именно так и устроен middleware. Это слой, который оборачивает приложение. Например, слой таймаута возвращает сервис, который вызывает внутренний сервис и отвечает ошибкой, если тот не успел за отведённое время.

Для Axum хендлеры и сам `Router` — это сервисы. Поэтому к приложению можно подключить любой middleware, написанный для tower. На tower построены и другие библиотеки, например gRPC-фреймворк tonic и HTTP-клиенты reqwest, поэтому одни и те же middleware работают во всей экосистеме Tokio.

## Свой middleware

Реализовывать `Service` и `Layer` вручную долго, нужно описать структуру, future и обработку `poll_ready`. Для большинства задач хватает функции `axum::middleware::from_fn`, которая превращает обычную асинхронную функцию в middleware.

Напишем middleware, который выводит метод, путь, статус ответа и время обработки каждого запроса:

```rust
use std::time::Instant;

use axum::{extract::Request, middleware::Next, response::Response};

async fn log_request(req: Request, next: Next) -> Response {
    let method = req.method().clone();
    let path = req.uri().path().to_string();
    let start = Instant::now();
    let response = next.run(req).await;

    println!(
        "{method} {path} -> {} за {:?}",
        response.status(),
        start.elapsed()
    );
    response
}
```

Функция получает запрос и объект `Next`. Через него запрос передаётся дальше по цепочке, в следующий middleware, если он есть, а в конце в хендлер. Вызов `next.run(req)` отправляет запрос дальше и возвращает готовый ответ. Всё, что написано до этого вызова, выполняется до хендлера, а всё что после, когда ответ уже готов.

Подключается middleware методом `layer`:

```rust
use axum::{extract::Path, middleware, routing::get, Router};

async fn hello() -> &'static str {
    "Hello, World!"
}

async fn user(Path(id): Path<u32>) -> String {
    format!("пользователь {id}")
}

let router = Router::new()
    .route("/", get(hello))
    .route("/users/{id}", get(user))
    .layer(middleware::from_fn(log_request));
```

Отправим несколько запросов, в том числе к несуществующему пути:

```bash
curl http://127.0.0.1:3000/
curl http://127.0.0.1:3000/users/7
curl http://127.0.0.1:3000/nope
```

Каждый запрос оставил строку в терминале, где запущен сервер:

```text
GET / -> 200 OK за 20.458µs
GET /users/7 -> 200 OK за 31.85µs
GET /nope -> 404 Not Found за 14.528µs
```

Перед `Request` функция может принимать экстракторы, как обычный хендлер, кроме тех, что читают тело запроса. Если middleware нужно состояние приложения, его подключают функцией `from_fn_with_state`. Например, middleware, который отвечает ошибкой `503 Service Unavailable`, пока сервис на обслуживании:

```rust
use axum::{
    extract::State,
    http::StatusCode,
    response::IntoResponse,
};

#[derive(Clone)]
struct AppState {
    maintenance: bool,
}

async fn maintenance(
    State(state): State<AppState>,
    req: Request,
    next: Next,
) -> Response {
    if state.maintenance {
        let msg = "сервис на обслуживании";
        return (StatusCode::SERVICE_UNAVAILABLE, msg).into_response();
    }
    next.run(req).await
}

let state = AppState { maintenance: true };
let router = Router::new()
    .route("/", get(hello))
    .layer(middleware::from_fn_with_state(
        state.clone(),
        maintenance,
    ))
    .with_state(state);
```

```bash
curl -i http://127.0.0.1:3000/
```

```text
HTTP/1.1 503 Service Unavailable
content-type: text/plain; charset=utf-8
content-length: 42
date: Sat, 19 Dec 2026 10:17:58 GMT

сервис на обслуживании
```

Middleware не вызвал `next.run`, поэтому запрос не дошёл до хендлера.

## Порядок middleware

Middleware оборачивают приложение как луковица. Каждый новый вызов `layer` добавляет новый middleware снаружи всех предыдущих. Запрос проходит их снаружи внутрь, а ответ в обратном порядке. Проверим это на двух middleware, которые выводят сообщения до и после вызова `next.run`:

```rust
async fn first(req: Request, next: Next) -> Response {
    println!("first: до");
    let response = next.run(req).await;
    println!("first: после");
    response
}

async fn handler() -> &'static str {
    println!("хендлер");
    "ok"
}
```

Middleware `second` устроен так же, только выводит своё имя. Подключим оба:

```rust
let router = Router::new()
    .route("/", get(handler))
    .layer(middleware::from_fn(first))
    .layer(middleware::from_fn(second));
```

```text
second: до
first: до
хендлер
first: после
second: после
```

Middleware `second` добавлен последним, поэтому он внешний. Запрос попадает в него первым, а ответ покидает его последним.

Когда middleware много, читать их снизу вверх неудобно. Поэтому их объединяют с помощью `ServiceBuilder` из tower. В нём порядок обратный и более привычный, первый middleware в списке внешний:

```bash
cargo add tower --features util
```

```rust
use tower::ServiceBuilder;

let layers = ServiceBuilder::new()
    .layer(middleware::from_fn(second))
    .layer(middleware::from_fn(first));

let router = Router::new().route("/", get(handler)).layer(layers);
```

Этот код 
дущий. Набор middleware удобно собирать в отдельной переменной. Так он не загромождает описание маршрутов, а порядок слоёв видно сразу.

## Методы layer и route_layer

Метод `layer` оборачивает только те маршруты, которые добавлены до его вызова. Маршруты, объявленные ниже, middleware не затронет. Кроме того, middleware из `layer` срабатывает и для запросов, которым не нашлось маршрута, и они получают ответ `404 Not Found` уже после прохождения middleware.

Метод `route_layer` срабатывает, только если маршрут найден:

```rust
let router = Router::new()
    .route("/", get(handler))
    .route_layer(middleware::from_fn(first))
    .layer(middleware::from_fn(second));
```

На запрос к несуществующему пути сработает только `second`:

```text
second: до
second: после
```

Например, это важно для middleware, который проверяет доступ. Если подключить такую проверку через `layer`, запрос к несуществующему пути без токена получит `401 Unauthorized` вместо `404 Not Found`. Поэтому проверки доступа подключают через `route_layer`.

## Готовые middleware из tower-http

Многие middleware уже написаны за нас. Большая часть из них собрана в крейте [tower-http](https://docs.rs/tower-http/). Каждый middleware включается своей фичей:

| Фича               | Middleware                                     | Что делает                           |
| ------------------ | ---------------------------------------------- | ------------------------------------ |
| `cors`             | `CorsLayer`                                    | Добавляет заголовки CORS             |
| `timeout`          | `TimeoutLayer`                                 | Ограничивает время обработки запроса |
| `catch-panic`      | `CatchPanicLayer`                              | Превращает панику в ответ `500`      |
| `trace`            | `TraceLayer`                                   | Записывает запросы в лог             |
| `request-id`       | `SetRequestIdLayer`, `PropagateRequestIdLayer` | Присваивает запросу идентификатор    |
| `compression-gzip` | `CompressionLayer`                             | Сжимает ответы                       |
| `set-header`       | `SetResponseHeaderLayer`                       | Добавляет заголовки ко всем ответам  |
| `normalize-path`   | `NormalizePathLayer`                           | Убирает лишний слеш в конце пути     |
| `fs`               | `ServeDir`                                     | Раздаёт статические файлы            |

Фичи перечисляются через запятую:

```bash
cargo add tower-http --features timeout,catch-panic
```

Полный список есть в [документации](https://docs.rs/tower-http/latest/tower_http/#modules). 

### Ограничение времени ответа

Если хендлер завис, например в ожидании внешнего сервиса, клиент будет ждать ответа бесконечно, а сервер тратить на этот запрос ресурсы. Middleware `TimeoutLayer` прерывает обработку запроса, если она длится дольше заданного времени, и возвращает ответ с указанным статусом:

```rust
use std::time::Duration;

use axum::http::StatusCode;
use tower_http::timeout::TimeoutLayer;

async fn slow() -> &'static str {
    tokio::time::sleep(Duration::from_secs(10)).await;
    "готово"
}

let router = Router::new().route("/slow", get(slow)).layer(
    TimeoutLayer::with_status_code(
        StatusCode::REQUEST_TIMEOUT,
        Duration::from_secs(5),
    ),
);
```

Хендлер отвечает через 10 секунд, но через 5 секунд обработка прерывается:

```bash
curl -i http://127.0.0.1:3000/slow
```

```text
HTTP/1.1 408 Request Timeout
content-length: 0
date: Sat, 19 Dec 2026 10:18:08 GMT
```

### Перехват паник

Если хендлер паникует, Axum не падает целиком. Паника завершает только задачу, которая обрабатывала запрос, но клиент не получает никакого ответа, а соединение закрывается. Проверим это на хендлере, который обращается к несуществующему элементу вектора:

```rust
async fn broken() -> &'static str {
    let numbers: Vec<i32> = Vec::new();
    let _ = numbers[3];
    "ok"
}

let router = Router::new().route("/", get(broken));
```

```bash
curl -i http://127.0.0.1:3000/
```

```text
curl: (52) Empty reply from server
```

Middleware `CatchPanicLayer` перехватывает панику и возвращает клиенту ответ `500 Internal Server Error`:

```rust
use tower_http::catch_panic::CatchPanicLayer;

let router = Router::new()
    .route("/", get(broken))
    .layer(CatchPanicLayer::new());
```

```bash
curl -i http://127.0.0.1:3000/
```

```text
HTTP/1.1 500 Internal Server Error
content-type: text/plain; charset=utf-8
content-length: 16
date: Sat, 19 Dec 2026 10:18:02 GMT

Service panicked
```

Паника по-прежнему означает ошибку в коде и её нужно исправить. Middleware лишь гарантирует, что клиент получит корректный ответ.

### Ограничение размера тела

Экстракторы, которые читают тело запроса целиком, например `Json`, `String` и `Bytes`, по умолчанию принимают не больше 2 МБ. Это защищает сервер от клиента, который пытается отправить гигабайты данных и занять всю память. Обычному JSON API хватает гораздо меньшего, поэтому лимит можно уменьшить с помощью `DefaultBodyLimit` из самого Axum:

```rust
use axum::{extract::DefaultBodyLimit, routing::post};

async fn echo(body: String) -> String {
    format!("получено {} байт", body.len())
}

let router = Router::new()
    .route("/echo", post(echo))
    .layer(DefaultBodyLimit::max(64 * 1024));
```

Отправим файл размером 100 КБ:

```bash
curl -i --data-binary @big.txt http://127.0.0.1:3000/echo
```

```text
HTTP/1.1 413 Payload Too Large
content-type: text/plain; charset=utf-8
content-length: 56
date: Sat, 19 Dec 2026 10:18:02 GMT

Failed to buffer the request body: length limit exceeded
```

`DefaultBodyLimit` позволяет и увеличить лимит, например для маршрута загрузки файлов, если подключить его только к этому маршруту.

## Все middleware вместе

В реальном приложении middleware собирают в один `ServiceBuilder`:

```rust
let layers = ServiceBuilder::new()
    .layer(CatchPanicLayer::new())
    .layer(TimeoutLayer::with_status_code(
        StatusCode::REQUEST_TIMEOUT,
        Duration::from_secs(5),
    ))
    .layer(DefaultBodyLimit::max(64 * 1024));

let router = Router::new()
    .route("/", get(hello))
    .route("/users/{id}", get(user))
    .layer(layers);
```

`CatchPanicLayer` стоит первым, то есть снаружи, чтобы перехватывать панику в любом из внутренних слоёв.

## Практика

Напишем middleware, который добавляет к каждому ответу заголовок `x-response-time` со временем обработки запроса. По нему клиент может увидеть, сколько времени запрос занял на сервере, без учёта сети.

```rust
use std::time::Instant;

use axum::{
    extract::Request,
    http::HeaderValue,
    middleware::{self, Next},
    response::Response,
    routing::get,
    Router,
};

async fn response_time(req: Request, next: Next) -> Response {
    let start = Instant::now();
    let mut response = next.run(req).await;
    let elapsed = format!("{}us", start.elapsed().as_micros());
    if let Ok(value) = HeaderValue::from_str(&elapsed) {
        response.headers_mut().insert("x-response-time", value);
    }
    response
}

...
    let router = Router::new()
        .route("/", get(hello))
        .layer(middleware::from_fn(response_time));
...
```

Ответ, который вернул `next.run`, можно изменить перед отправкой. Метод `headers_mut` даёт доступ к его заголовкам. Значение заголовка имеет тип `HeaderValue`, а функция `from_str` проверяет, что строка подходит для HTTP-заголовка.

И проверка:

```bash
curl -i http://127.0.0.1:3000/
```

```text
HTTP/1.1 200 OK
content-type: text/plain; charset=utf-8
x-response-time: 41us
content-length: 13
date: Sat, 19 Dec 2026 10:38:52 GMT

Hello, World!
```

В следующей главе добавим к этому набору логирование запросов.
