# Глава 3.5. Деплой в Docker

Сервер уже умеет писать логи, проверяется тестами и корректно останавливается. Осталось подготовить его к запуску на боевом сервере. Чаще всего для этого упаковывают приложение в Docker-образ, который одинаково запускается на любой машине с Docker. В этой главе соберём такой образ и запустим его вместе с базой данных.

## Подготовка приложения

Сейчас сервер слушает адрес `127.0.0.1`. Это локальный адрес, к нему можно подключиться только с той же машины, а внутри контейнера «той же машиной» будет сам контейнер. Запросы снаружи до сервера не дойдут. Чтобы принимать соединения на всех сетевых интерфейсах, сервер должен слушать адрес `0.0.0.0`.

При разработке открывать сервер для всей сети незачем, поэтому адрес будем читать из переменной окружения `HOST`, а по умолчанию оставим локальный:

```rust
let host = std::env::var("HOST")
    .unwrap_or_else(|_| "127.0.0.1".to_string());
let listener = TcpListener::bind((host.as_str(), 3000)).await?;
```

### Проверка работоспособности

Системы, которые управляют контейнерами, например Kubernetes, и балансировщики нагрузки периодически проверяют, что приложение работает. Для этого у сервера заводят отдельный маршрут, обычно `/health`. Если он не отвечает или отвечает ошибкой, приложение перезапускают или перестают направлять на него запросы.

Соберём небольшой сервер, который работает с PostgreSQL. Сервер без базы данных бесполезен, поэтому маршрут `/health` будет проверять и её:

```bash
cargo new app
cd app
cargo add axum anyhow tracing
cargo add tokio --features macros,rt-multi-thread,signal
cargo add tracing-subscriber --features env-filter
cargo add tower-http --features trace
cargo add sqlx --no-default-features --features runtime-tokio,postgres
```

```rust
use axum::{extract::State, http::StatusCode};
use sqlx::PgPool;

async fn health(
    State(pool): State<PgPool>,
) -> Result<&'static str, StatusCode> {
    match sqlx::query("SELECT 1").execute(&pool).await {
        Ok(_) => Ok("ok"),
        Err(err) => {
            tracing::error!("база данных недоступна: {err}");
            Err(StatusCode::SERVICE_UNAVAILABLE)
        }
    }
}
```

Хендлер выполняет простейший запрос. Если база недоступна, он вернёт `503 Service Unavailable`, а причина попадёт в лог.

Остальные части нам уже знакомы. Это подписчик tracing, подключение к базе, `TraceLayer` и graceful shutdown:
```rust
use std::time::Duration;

use anyhow::Context;
use axum::{routing::get, Router};
use sqlx::postgres::PgPoolOptions;
use tokio::net::TcpListener;
use tower_http::trace::{DefaultOnResponse, TraceLayer};
use tracing::Level;
use tracing_subscriber::EnvFilter;

async fn hello() -> &'static str {
    "Hello, World!"
}

#[tokio::main]
async fn main() -> anyhow::Result<()> {
    let filter = EnvFilter::try_from_default_env()
        .unwrap_or_else(|_| EnvFilter::new("info"));
    tracing_subscriber::fmt().with_env_filter(filter).init();

    let database_url = std::env::var("DATABASE_URL")
        .context("не задана переменная DATABASE_URL")?;
    let pool = PgPoolOptions::new()
        .acquire_timeout(Duration::from_secs(3))
        .connect(&database_url)
        .await
        .context("не удалось подключиться к базе данных")?;

    let trace = TraceLayer::new_for_http()
        .on_response(DefaultOnResponse::new().level(Level::INFO));
    let router = Router::new()
        .route("/", get(hello))
        .route("/health", get(health))
        .layer(trace)
        .with_state(pool.clone());

    let host = std::env::var("HOST")
        .unwrap_or_else(|_| "127.0.0.1".to_string());
    let listener = TcpListener::bind((host.as_str(), 3000)).await?;
    tracing::info!("сервер запущен на {}", listener.local_addr()?);

    axum::serve(listener, router)
        .with_graceful_shutdown(shutdown_signal())
        .await?;

    pool.close().await;
    tracing::info!("сервер остановлен");
    Ok(())
}
```

## Что не должно попасть в образ

Каталог `target` и файл `.env` в образ попадать не должны. `target` занимает гигабайты и всё равно будет собран заново, а в `.env` лежат настройки для разработки, в том числе пароли. Исключить их из сборки позволяет файл `.dockerignore` в корне проекта:

```text
target
.env
.git
```

Если в проекте используются макросы sqlx, например `query!`, учтите, что во время сборки образа базы данных нет, и макросам понадобится офлайн-режим. Каталог `.sqlx` готовят командой `cargo sqlx prepare`, пока база запущена, и копируют в образ вместе с исходным кодом, а в Dockerfile перед сборкой добавляют строку `ENV SQLX_OFFLINE=true`. 

## Многоэтапная сборка

Для сборки Rust-приложения нужны компилятор, Cargo и все зависимости проекта. Образ с ними занимает сотни мегабайт, но запускать приложение он не нужен, ведь итогом сборки будет один статический исполняемый файл. Поэтому образ собирают в два этапа. На первом этапе программа компилируется в образе с Rust, а на втором готовый файл копируется в минимальный образ, в котором и будет работать приложение.

Создадим в корне проекта файл `Dockerfile`:

```docker
FROM rust:1.97-slim AS builder
RUN rustup target add x86_64-unknown-linux-musl
WORKDIR /usr/src/app
COPY . .
RUN cargo build --release --target x86_64-unknown-linux-musl

FROM scratch
COPY --from=builder \
    /usr/src/app/target/x86_64-unknown-linux-musl/release/app \
    /usr/local/bin/app
USER 1000
ENV HOST=0.0.0.0
EXPOSE 3000
ENTRYPOINT ["/usr/local/bin/app"]
```

Первый этап называется `builder`. Он основан на официальном образе Rust, копирует в него проект и собирает его в профиле `release`.

Второй этап основан на пустом образе `scratch`, в котором нет вообще ничего, ни оболочки, ни системных библиотек. Инструкция `COPY --from=builder` копирует в него исполняемый файл из первого этапа. `USER 1000` запускает приложение от имени обычного пользователя, а не `root`. Если в приложении найдут уязвимость, у злоумышленника будет меньше прав внутри контейнера. `EXPOSE` лишь документирует, какой порт слушает приложение, а сам порт открывается при запуске контейнера.

### Статическая сборка

Обычно программа на Rust для Linux использует системную библиотеку glibc, которая должна быть установлена на машине, где программа запускается. В образе `scratch` её нет, поэтому программа просто не запустится.

Решение, собрать программу для `x86_64-unknown-linux-musl`. Вместо glibc она использует библиотеку musl, которая встраивается прямо в исполняемый файл. Такой файл называется статически собранным, ему не нужны никакие библиотеки и он запустится на любом Linux той же архитектуры. Цель добавляется командой `rustup target add`, а при сборке указывается флагом `--target`.

Наше приложение и все его зависимости написаны на Rust, поэтому для сборки под musl больше ничего не нужно. Если же какая-то зависимость компилирует код на C или C++, например библиотека для gRPC или сжатия, в образ для сборки придётся установить компилятор для musl и другие нужные инструменты:

```docker
RUN apt-get update && \
    apt-get install -y --no-install-recommends \
    musl-tools cmake pkg-config
```

У musl есть и недостаток, её аллокатор памяти заметно медленнее, чем в glibc, когда много потоков одновременно выделяют память. Если это станет узким местом, можно подключить другой аллокатор, например [mimalloc](https://docs.rs/mimalloc/), или собирать программу с glibc и взять для второго этапа образ с ней, например `debian:trixie-slim` или `gcr.io/distroless/cc-debian13`.

### Сборка образа

Собираем образ:

```bash
docker build -t app .
```

Итоговый образ весит около 5 МБ и почти всё это занимает наш исполняемый файл:

```bash
docker images app --format '{{.Size}}'
```

## Запуск вместе с базой данных

Запустить приложение вместе с базой данных удобнее всего через Docker Compose. Опишем оба сервиса в файле `docker-compose.yaml`:

```yaml
services:
  app:
    build: .
    environment:
      DATABASE_URL: postgres://app:pass@db:5432/app
      RUST_LOG: info
    ports:
      - "3000:3000"
    depends_on:
      db:
        condition: service_healthy

  db:
    image: postgres:18
    environment:
      POSTGRES_USER: app
      POSTGRES_PASSWORD: pass
      POSTGRES_DB: app
    volumes:
      - pgdata:/var/lib/postgresql
    healthcheck:
      test: ["CMD-SHELL", "pg_isready -U app"]
      interval: 2s
      timeout: 3s
      retries: 10

volumes:
  pgdata:
```

Раздел `build` указывает, что образ нужно собрать из `Dockerfile` в текущем каталоге. В адресе базы данных вместо `localhost` указано имя сервиса `db`. Контейнеры одного файла `docker-compose.yaml` находятся в общей сети и обращаются друг к другу по именам сервисов. А `localhost` внутри контейнера приложения указывает на сам этот контейнер.

Условие `service_healthy` в разделе `depends_on` запускает приложение только после того, как проверка `healthcheck` базы данных пройдёт успешно. Иначе приложение могло бы стартовать раньше базы и завершиться с ошибкой подключения.

Запускаем:

```bash
docker compose up -d --build
```

Флаг `--build` пересобирает образ, если код изменился. Проверим, что сервер работает:

```bash
curl http://127.0.0.1:3000/health
```

```text
ok
```

```bash
docker compose logs app
```

```text
INFO app: сервер запущен на 0.0.0.0:3000
INFO tower_http::trace::on_response: finished processing request
latency=1 ms status=200
```

### Остановка контейнера

Команда `docker compose stop` отправляет приложению сигнал `SIGTERM`. Сервер обрабатывает его и останавливается за доли секунды:

```text
INFO app: получен сигнал завершения
INFO app: сервер остановлен
```

Учтите, что в образе `scratch` нет ни оболочки, ни curl, поэтому проверку `healthcheck` для приложения в `docker-compose.yaml` через curl не описать. Маршрут `/health` в этом случае используют внешние системы, например балансировщик нагрузки или Kubernetes, который сам отправляет HTTP-запросы к контейнеру.

## Практика

В образе `scratch` нет curl, поэтому выше мы не смогли описать для приложения `healthcheck`. Но проверку может выполнить само приложение. Научим его запускаться в режиме проверки. Если передан аргумент `healthcheck`, программа отправляет запрос на свой `/health` и завершается с кодом 0 или 1.

HTTP-клиент для этого не нужен. Запрос можно отправить через обычное TCP-соединение из стандартной библиотеки.

```rust
// проверяет, что сервер на этой же машине отвечает на /health
fn healthcheck() -> anyhow::Result<()> {
    use std::io::{Read, Write};
    use std::net::TcpStream;

    let mut stream = TcpStream::connect("127.0.0.1:3000")?;
    stream.set_read_timeout(Some(Duration::from_secs(3)))?;
    stream.write_all(
        b"GET /health HTTP/1.1\r\nHost: localhost\r\n\
          Connection: close\r\n\r\n",
    )?;
    let mut response = String::new();
    stream.read_to_string(&mut response)?;
    anyhow::ensure!(
        response.starts_with("HTTP/1.1 200"),
        "сервер ответил ошибкой"
    );
    Ok(())
}

#[tokio::main]
async fn main() -> anyhow::Result<()> {
    if std::env::args().nth(1).as_deref() == Some("healthcheck") {
        return healthcheck();
    }
    // запуск сервера без изменений
    ...
}
```

Запрос записан вручную в формате HTTP/1.1. В нём есть строка запроса, заголовки и пустая строка в конце. Заголовок `Connection: close` просит сервер закрыть соединение после ответа, поэтому `read_to_string` прочитает ответ до конца. Если `main` вернёт ошибку, процесс завершится с кодом 1, и Docker посчитает проверку неудачной.

В `docker-compose.yaml` добавим проверку для приложения:

```yaml
services:
  app:
    # ...
    healthcheck:
      test: ["CMD", "/usr/local/bin/app", "healthcheck"]
      interval: 5s
      timeout: 3s
      retries: 3
```

И проверка:

```bash
docker compose up -d --build
docker compose ps --format '{{.Service}}  {{.Status}}'
```

```text
app  Up 8 seconds (healthy)
db  Up 12 seconds (healthy)
```

Если остановить базу данных командой `docker compose stop db`, через несколько проверок приложение станет `unhealthy`, потому что маршрут `/health` больше не отвечает успешно.

```text
app  Up 28 seconds (unhealthy)
```

Мы научились подключать middleware, писать понятные логи, проверять API тестами, корректно останавливать сервер и запускать его в Docker одной командой. В следующей главе применим всё это к API пиццерии.
