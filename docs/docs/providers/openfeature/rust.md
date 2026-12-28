---
sidebar_position: 2
title: Rust
---

# Rust — Superposition OpenFeature Provider

The Rust provider is the native implementation of the Superposition OpenFeature provider. It offers two provider variants:

- **`LocalResolutionProvider`** — Fetches config from a data source (HTTP server or local file), caches it locally, and evaluates flags in-process. Supports polling, on-demand, file-watch, and manual refresh strategies. This is the **recommended provider** for most use cases.
- **`SuperpositionAPIProvider`** — A stateless remote provider that makes an HTTP API call to the Superposition server on every evaluation. No local caching — useful for serverless or low-traffic scenarios.

**Crate:** [`superposition_provider`](https://crates.io/crates/superposition_provider)

## Installation

Add the following to your `Cargo.toml`:

```toml
[dependencies]
superposition_provider = "<version>"
open-feature = "0.2.5"
tokio = { version = "1", features = ["full"] }
env_logger = "0.10"
```

## Quick Start

This is the most common usage — the provider connects to a Superposition server via HTTP, polls for config updates, and evaluates flags locally.

```rust
use open_feature::{EvaluationContext, OpenFeature};
use superposition_provider::{
    data_source::http::HttpDataSource,
    local_provider::LocalResolutionProvider,
    AuthMethod, PollingStrategy, RefreshStrategy, SuperpositionOptions,
};

#[tokio::main]
async fn main() {
    env_logger::init();

    // 1. Create an HTTP data source pointing to your Superposition server
    let http_source = HttpDataSource::new(
        SuperpositionOptions::new(
            "http://localhost:8080".to_string(),
            AuthMethod::Token("your_token_here".to_string()),
            "localorg".to_string(),
            "test".to_string(),
            10_000, // request timeout in milliseconds
        )
        .expect("valid Superposition options"),
    );

    // 2. Create the provider with a polling refresh strategy
    let provider = LocalResolutionProvider::new(
        Box::new(http_source),
        None, // no fallback data source
        RefreshStrategy::Polling(PollingStrategy::new(60_000)), // poll every 60 seconds
    );

    // 3. Register with OpenFeature (waits for initialization) and create a client
    let mut api = OpenFeature::singleton_mut().await;
    api.set_provider(provider).await;
    let client = api.create_client();

    // 4. Evaluate feature flags
    let context = EvaluationContext::default()
        .with_targeting_key("user-42")
        .with_custom_field("city", "Berlin");

    let string_val = client
        .get_string_value("currency", Some(&context), None)
        .await
        .unwrap();
    println!("currency = {}", string_val);

    let int_val = client
        .get_int_value("price", Some(&context), None)
        .await
        .unwrap();
    println!("price = {}", int_val);

    let bool_val = client
        .get_bool_value("dark_mode", Some(&context), None)
        .await
        .unwrap();
    println!("dark_mode = {}", bool_val);
}
```

## Configuration Options

### `SuperpositionOptions`

Connection options shared by `HttpDataSource` and `SuperpositionAPIProvider`:

| Field                          | Type         | Required | Description                                  |
| ------------------------------ | ------------ | -------- | -------------------------------------------- |
| `endpoint`                     | `String`     | Yes      | Superposition server URL                     |
| `auth`                         | `AuthMethod` | Yes      | Bearer token, or username and password       |
| `org_id`                       | `String`     | Yes      | Organisation ID                              |
| `workspace_id`                 | `String`     | Yes      | Workspace ID                                 |
| `request_timeout_milliseconds` | `u64`        | Yes      | Limit for each server call. Must be positive |

`SuperpositionOptions::new` returns an error if a value is empty or the timeout is `0`.

```rust
let options = SuperpositionOptions::new(
    "http://localhost:8080".to_string(),
    AuthMethod::Token("your_token".to_string()), // or AuthMethod::Basic { username, password }
    "localorg".to_string(),
    "test".to_string(),
    10_000,
)
.expect("valid Superposition options");
```

### Refresh Strategies

All durations are in milliseconds. `RefreshStrategy::default()` is OnDemand with a 5 minute TTL and a 30 second timeout.

```rust
// Polling: refreshes in the background
RefreshStrategy::Polling(
    PollingStrategy::new(60_000) // interval
        .with_timeout(30_000),   // optional
);

// OnDemand: refreshes during an evaluation once the TTL has passed
RefreshStrategy::OnDemand(
    OnDemandStrategy::new(300_000)     // TTL
        .with_use_stale_on_error(true) // serve cached data if a refresh fails (default: true)
        .with_timeout(2_000),          // optional
);

// Watch: refreshes when the file changes (FileDataSource only)
RefreshStrategy::Watch(WatchStrategy {
    debounce_ms: Some(500), // default: Some(500)
});

// Manual: refreshes only when you call `provider.refresh().await`
RefreshStrategy::Manual;
```

### Timeouts

| Setting | Limits | Required |
| ------- | ------ | -------- |
| `request_timeout_milliseconds` | One server call, including retries. Also applies during initialization | Yes, there is no default |
| `timeout_milliseconds` (Polling and OnDemand) | One whole refresh, config and experiments together | No, leaving it out means no limit |

During a refresh, whichever is shorter ends it.

## Provider Variants

### 1. `LocalResolutionProvider` (Recommended)

Fetches config from a pluggable data source (HTTP or file), caches locally, and evaluates flags in-process. Supports all four refresh strategies. Accepts an optional fallback data source.

```rust
use open_feature::EvaluationContext;
use superposition_provider::{
    data_source::http::HttpDataSource,
    local_provider::LocalResolutionProvider,
    traits::{AllFeatureProvider, FeatureExperimentMeta},
    AuthMethod, PollingStrategy, RefreshStrategy, SuperpositionOptions,
};

let http_source = HttpDataSource::new(
    SuperpositionOptions::new(
        "http://localhost:8080".to_string(),
        AuthMethod::Token("token".to_string()),
        "localorg".to_string(),
        "dev".to_string(),
        10_000, // request timeout in milliseconds
    )
    .expect("valid Superposition options"),
);

let provider = LocalResolutionProvider::new(
    Box::new(http_source),
    None, // optional fallback: Option<Box<dyn SuperpositionDataSource>>
    RefreshStrategy::Polling(PollingStrategy::new(30_000)),
);

// Initialize the provider (fetches initial config)
provider.init(EvaluationContext::default()).await.unwrap();

// Resolve all features
let context = EvaluationContext::default()
    .with_targeting_key("user-1234")
    .with_custom_field("dimension", "d2");

let all_config = provider.resolve_all_features(context.clone()).await.unwrap();
println!("All config: {:?}", all_config);

// Get applicable experiment variants
let variants = provider.get_applicable_variants(context, None, None).await.unwrap();
println!("Variants: {:?}", variants);

// Cleanup
provider.close_provider().await.unwrap();
```

**Key capabilities:**

- **Pluggable data sources** — use `HttpDataSource` for server-backed, `FileDataSource` for local TOML or JSON files, or implement the `SuperpositionDataSource` trait for custom sources
- **Optional fallback** — provide a secondary data source (e.g. a local file) that is used if the primary source fails during initialization
- **Manual refresh** — call `provider.refresh().await` to trigger a config refresh on demand
- **Chainable** — `LocalResolutionProvider` itself implements `SuperpositionDataSource`, so it can be used as a data source for another provider

### 2. `SuperpositionAPIProvider` (Remote / Stateless)

A stateless provider that calls the Superposition server on every evaluation. No local caching — each flag evaluation makes an HTTP request. Best for serverless, low-traffic, or scenarios where you always want the latest config.

```rust
use open_feature::{EvaluationContext, OpenFeature};
use superposition_provider::{
    remote_provider::SuperpositionAPIProvider,
    AuthMethod, SuperpositionOptions,
};

let provider = SuperpositionAPIProvider::new(
    SuperpositionOptions::new(
        "http://localhost:8080".to_string(),
        AuthMethod::Token("token".to_string()),
        "localorg".to_string(),
        "dev".to_string(),
        10_000, // request timeout in milliseconds
    )
    .expect("valid Superposition options"),
);

// Use with OpenFeature
let mut api = OpenFeature::singleton_mut().await;
api.set_provider(provider).await;
let client = api.create_client();

let context = EvaluationContext::default()
    .with_custom_field("city", "Berlin");

let value = client
    .get_string_value("currency", Some(&context), None)
    .await
    .unwrap();
println!("currency = {}", value);
```

## Local File Resolution (SuperTOML)

Resolve configs from a local `.toml` file without needing a server:

```rust
use std::path::PathBuf;
use open_feature::EvaluationContext;
use superposition_provider::{
    data_source::file::FileDataSource,
    local_provider::LocalResolutionProvider,
    traits::AllFeatureProvider,
    OnDemandStrategy, RefreshStrategy,
};

#[tokio::main]
async fn main() {
    env_logger::init();

    let file_source = FileDataSource::new(PathBuf::from("config.toml"))
        .expect("supported config file");

    let provider = LocalResolutionProvider::new(
        Box::new(file_source),
        None,
        RefreshStrategy::OnDemand(OnDemandStrategy::new(60_000)),
    );
    provider.init(EvaluationContext::default()).await.unwrap();

    let context = EvaluationContext::default()
        .with_custom_field("os", "linux")
        .with_custom_field("city", "Boston");

    let config = provider.resolve_all_features(context).await.unwrap();
    println!("Config: {:?}", config);

    provider.close_provider().await.unwrap();
}
```

:::note
The `FileDataSource` supports the `Watch` refresh strategy for automatic reloading on file changes. It does **not** support experimentation.
:::

## Local HTTP with File Fallback

Use the server as the primary data source with a local TOML file as fallback. If the HTTP source fails during initialization, the provider loads config from the fallback file instead — ensuring your application always starts with a valid configuration.

```rust
use std::path::PathBuf;
use open_feature::{EvaluationContext, OpenFeature};
use superposition_provider::{
    data_source::file::FileDataSource,
    data_source::http::HttpDataSource,
    local_provider::LocalResolutionProvider,
    AuthMethod, PollingStrategy, RefreshStrategy, SuperpositionOptions,
};

#[tokio::main]
async fn main() {
    env_logger::init();

    // Primary: HTTP data source (Superposition server)
    let http_source = HttpDataSource::new(
        SuperpositionOptions::new(
            "http://localhost:8080".to_string(),
            AuthMethod::Token("token".to_string()),
            "localorg".to_string(),
            "dev".to_string(),
            10_000, // request timeout in milliseconds
        )
        .expect("valid Superposition options"),
    );

    // Fallback: local TOML config file
    let file_source = FileDataSource::new(PathBuf::from("config.toml"))
        .expect("supported config file");

    let provider = LocalResolutionProvider::new(
        Box::new(http_source),
        Some(Box::new(file_source)), // used when HTTP source is unavailable
        RefreshStrategy::Polling(PollingStrategy::new(10_000)),
    );

    // Register with OpenFeature
    let mut api = OpenFeature::singleton_mut().await;
    api.set_provider(provider).await;
    let client = api.create_client();

    let context = EvaluationContext::default()
        .with_targeting_key("user-456")
        .with_custom_field("os", "linux")
        .with_custom_field("city", "Berlin");

    let currency = client
        .get_string_value("currency", Some(&context), None)
        .await
        .unwrap();
    println!("currency = {}", currency);

    let price = client
        .get_int_value("price", Some(&context), None)
        .await
        .unwrap();
    println!("price = {}", price);
}
```

:::tip
The fallback is only used during initialization. Later refreshes use the primary source only, so polling keeps trying it on each interval.
:::

## Startup and Fallback

- **Config is required.** If the primary source fails, the fallback is tried. If neither returns config, initialization fails.
- **Experiments are best-effort.** If they cannot be fetched, the provider logs a warning and starts without them, so flags resolve from config only. They are tried again on the next refresh: the next poll, or the first evaluation after the TTL with OnDemand.
- **The fallback is only used during initialization.** If a later refresh fails, the provider keeps the last good data and its status becomes `STALE` until a refresh succeeds.
- With OnDemand, the evaluation that triggers a refresh waits for it. If the server may be slow or unreachable, set a short strategy timeout or use Polling, which refreshes in the background.

:::note
`api.set_provider(provider).await` waits for initialization but does not return an error if it fails. The provider's status becomes `Error` instead. To handle the error yourself, call `provider.init(context).await` before `set_provider`. OpenFeature's global context is then merged over the one you passed to `init`.
:::

## Evaluation Context

Pass dimensions and a targeting key for experiment bucketing:

```rust
use open_feature::EvaluationContext;

let context = EvaluationContext::default()
    .with_targeting_key("user-42")
    .with_custom_field("city", "Berlin")
    .with_custom_field("os", "android");

let value = client
    .get_string_value("currency", Some(&context), None)
    .await
    .unwrap();
```

## Supported Value Types

| Method             | Return Type                  |
| ------------------ | ---------------------------- |
| `get_bool_value`   | `bool`                       |
| `get_int_value`    | `i64`                        |
| `get_float_value`  | `f64`                        |
| `get_string_value` | `String`                     |
| `get_struct_value` | `T: TryFrom<StructValue>`    |

The `LocalResolutionProvider` and `SuperpositionAPIProvider` also implement the `AllFeatureProvider` trait:

```rust
// Resolve all features
let all_config = provider.resolve_all_features(context.clone()).await.unwrap();

// Resolve with a prefix filter (e.g. only keys starting with "payment.")
let filtered = provider
    .resolve_all_features_with_filter(
        context.clone(),
        Some(vec!["payment.".to_string()]),
        None, // optional prefixes to exclude
    )
    .await
    .unwrap();
```

And `FeatureExperimentMeta` for experiment metadata:

```rust
// Get applicable experiment variant IDs
let variants = provider
    .get_applicable_variants(
        context,
        None, // optional prefix filter: Option<Vec<String>>
        None, // optional prefixes to exclude: Option<Vec<String>>
    )
    .await
    .unwrap();
```

## Logging

The provider uses the `log` crate. Enable with `env_logger`:

```bash
RUST_LOG=debug cargo run
```

## Examples

- [`polling_example.rs`](https://github.com/juspay/superposition/blob/main/crates/superposition_provider/examples/polling_example.rs) — Polling with OpenFeature client
- [`local_http_example.rs`](https://github.com/juspay/superposition/blob/main/crates/superposition_provider/examples/local_http_example.rs) — HTTP data source with `AllFeatureProvider` trait
- [`local_file_example.rs`](https://github.com/juspay/superposition/blob/main/crates/superposition_provider/examples/local_file_example.rs) — Local TOML file resolution
- [`local_file_watch_example.rs`](https://github.com/juspay/superposition/blob/main/crates/superposition_provider/examples/local_file_watch_example.rs) — File watch with auto-reload
- [`local_with_fallback_example.rs`](https://github.com/juspay/superposition/blob/main/crates/superposition_provider/examples/local_with_fallback_example.rs) — HTTP primary with file fallback
