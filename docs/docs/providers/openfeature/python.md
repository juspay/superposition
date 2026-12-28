---
sidebar_position: 3
title: Python
---

# Python — Superposition OpenFeature Provider

The Python provider is an OpenFeature-compatible provider for Superposition. It offers two provider variants:

- **`LocalResolutionProvider`** — Fetches config from a data source (HTTP server or local file), caches it locally, and evaluates flags in-process. Supports polling, on-demand, file-watch and manual refresh strategies. This is the **recommended provider** for most use cases.
- **`SuperpositionAPIProvider`** — A stateless remote provider that makes an HTTP API call to the Superposition server on every evaluation. No local caching — useful for serverless or low-traffic scenarios.

**PyPI:** [`superposition-provider`](https://pypi.org/project/superposition-provider/)

## Installation

```bash
pip install openfeature-sdk superposition-provider
```

:::note
You need a running Superposition server. See [Quick Start](../../quick_start) for setup instructions.
:::

## Quick Start

This is the most common usage — the provider connects to a Superposition server via HTTP, polls for config updates, and evaluates flags locally.

```python
import asyncio

from openfeature import api
from openfeature.evaluation_context import EvaluationContext
from superposition_provider import (
    HttpDataSource,
    LocalResolutionProvider,
    PollingStrategy,
    SuperpositionOptions,
    TokenAuth,
)


async def main():
    # 1. Create an HTTP data source pointing to your Superposition server
    http_source = HttpDataSource(SuperpositionOptions(
        endpoint="http://localhost:8080",
        auth=TokenAuth("your-api-token"),
        org_id="localorg",
        workspace_id="test",
        request_timeout_milliseconds=10_000,
    ))

    # 2. Create the provider with a polling refresh strategy
    provider = LocalResolutionProvider(
        primary_source=http_source,
        refresh_strategy=PollingStrategy(interval_milliseconds=60_000),
    )

    # 3. Initialize the provider (fetches the initial config, starts polling).
    #    This must happen before set_provider.
    await provider.init(EvaluationContext())

    # 4. Register with OpenFeature
    api.set_provider(provider)
    client = api.get_client()

    # 5. Evaluate feature flags
    ctx = EvaluationContext(
        targeting_key="user-42",
        attributes={"city": "Berlin", "os": "android"},
    )

    string_val = client.get_string_details("currency", "USD", ctx)
    print(f"currency = {string_val.value}")

    int_val = client.get_integer_details("price", 0, ctx)
    print(f"price = {int_val.value}")

    bool_val = client.get_boolean_details("dark_mode", False, ctx)
    print(f"dark_mode = {bool_val.value}")

    # 6. Cleanup: stops polling, releases resources
    await provider.close_provider()


if __name__ == "__main__":
    asyncio.run(main())
```

## Configuration Options

### `SuperpositionOptions`

Connection options shared by `HttpDataSource` and `SuperpositionAPIProvider`:

| Field                          | Type                       | Required | Description                                       |
| ------------------------------ | -------------------------- | -------- | ------------------------------------------------- |
| `endpoint`                     | `str`                      | Yes      | Superposition server URL                          |
| `auth`                         | `TokenAuth` or `BasicAuth` | Yes      | Bearer token, or username and password            |
| `org_id`                       | `str`                      | Yes      | Organisation ID                                   |
| `workspace_id`                 | `str`                      | Yes      | Workspace ID                                      |
| `request_timeout_milliseconds` | `int`                      | Yes      | Limit for each server call. Must be positive      |

```python
options = SuperpositionOptions(
    endpoint="http://localhost:8080",
    auth=TokenAuth("your-api-token"),  # or BasicAuth("username", "password")
    org_id="localorg",
    workspace_id="test",
    request_timeout_milliseconds=10_000,
)
```

### Refresh Strategies

All durations are in milliseconds. If you don't pass a strategy, the provider uses OnDemand with a 5 minute TTL and a 30 second timeout.

```python
# Polling: refreshes in the background
PollingStrategy(
    interval_milliseconds=60_000,
    timeout_milliseconds=30_000,  # optional
)

# OnDemand: refreshes during an evaluation once the TTL has passed
OnDemandStrategy(
    ttl_milliseconds=300_000,
    use_stale_on_error=True,     # serve cached data if a refresh fails (default: True)
    timeout_milliseconds=2_000,  # optional
)

# Watch: refreshes when the file changes (FileDataSource only)
WatchStrategy(debounce_ms=500)

# Manual: refreshes only when you call `await provider.refresh()`
ManualStrategy()
```

:::note
OnDemand only refreshes on async calls, such as `client.get_string_details_async(...)`. Synchronous calls always use the cached data.
:::

### Timeouts

| Setting | Limits | Required |
| ------- | ------ | -------- |
| `request_timeout_milliseconds` | One server call, including retries. Also applies during initialization | Yes, there is no default |
| `timeout_milliseconds` (Polling and OnDemand) | One whole refresh, config and experiments together | No, leaving it out means no limit |

During a refresh, whichever is shorter ends it.

## Provider Variants

### 1. `LocalResolutionProvider` (Recommended)

Fetches config from a data source, caches it locally, and evaluates flags in-process. Accepts an optional fallback data source.

```python
from openfeature.evaluation_context import EvaluationContext
from superposition_provider import (
    FileDataSource,
    HttpDataSource,
    LocalResolutionProvider,
    PollingStrategy,
    SuperpositionOptions,
    TokenAuth,
)

provider = LocalResolutionProvider(
    primary_source=HttpDataSource(SuperpositionOptions(
        endpoint="http://localhost:8080",
        auth=TokenAuth("token"),
        org_id="localorg",
        workspace_id="dev",
        request_timeout_milliseconds=10_000,
    )),
    fallback_source=FileDataSource("config.toml"),  # optional
    refresh_strategy=PollingStrategy(interval_milliseconds=30_000),
)
await provider.init(EvaluationContext())

ctx = EvaluationContext(
    targeting_key="user-1234",
    attributes={"city": "Berlin", "os": "android"},
)

# Resolve all features at once
all_features = provider.resolve_all_features(ctx)

# Get the applicable experiment variant IDs
variants = await provider.get_applicable_variants(ctx)

await provider.close_provider()
```

### 2. `SuperpositionAPIProvider` (Remote / Stateless)

A stateless provider that calls the Superposition server on every evaluation. There is no local cache. Best for serverless, low-traffic, or scenarios where you always want the latest config.

```python
from openfeature import api
from openfeature.evaluation_context import EvaluationContext
from superposition_provider import (
    SuperpositionAPIProvider,
    SuperpositionOptions,
    TokenAuth,
)

provider = SuperpositionAPIProvider(SuperpositionOptions(
    endpoint="http://localhost:8080",
    auth=TokenAuth("token"),
    org_id="localorg",
    workspace_id="dev",
    request_timeout_milliseconds=10_000,
))
api.set_provider(provider)
client = api.get_client()

ctx = EvaluationContext(
    targeting_key="user-42",
    attributes={"city": "Berlin"},
)

currency = await client.get_string_details_async("currency", "USD", ctx)
print(f"currency = {currency.value}")
```

:::note
This provider only supports the async methods. Synchronous evaluation is not implemented.
:::

## Initialization and Shutdown

OpenFeature's Python SDK calls providers synchronously, so it cannot wait for `LocalResolutionProvider` to fetch its config. Do both steps yourself:

| Step | Call | If you skip it |
| ---- | ---- | -------------- |
| Start | `await provider.init(context)`, **before** `api.set_provider(provider)` | OpenFeature reports the status as `ERROR`, and every flag returns its default value |
| Stop | `await provider.close_provider()` | Background refreshes keep running until `api.shutdown()` is called or the event loop stops |

- The context passed to `init` is optional and applies to every evaluation. `api.set_provider` merges OpenFeature's global context over it, and a context passed to an evaluation overrides both.
- If you call the provider directly, for example `provider.resolve_all_features(ctx)`, it uses OpenFeature's global context as it was when `set_provider` ran. Set it before that with `api.set_evaluation_context(...)`.
- `init` raises an exception if initialization fails. You can call it again on the same provider to retry.
- `api.shutdown()` also stops the provider, but it cannot wait. Inside a running event loop, it stops refreshes immediately and closes the data sources in the background. Prefer `close_provider` when your program is about to exit.
- Don't call `provider.initialize()` or `provider.shutdown()` yourself. They exist for OpenFeature to call.

`SuperpositionAPIProvider` fetches nothing at startup, so it needs neither step. Pass it straight to `api.set_provider(provider)`.

## Startup and Fallback

- **Config is required.** If the primary source fails, the fallback is tried. If neither returns config, initialization fails.
- **Experiments are best-effort.** If they cannot be fetched, the provider logs a warning and starts without them, so flags resolve from config only. They are tried again on the next refresh: the next poll, or the first evaluation after the TTL with OnDemand.
- **The fallback is only used during initialization.** Later refreshes use the primary source only. If one fails, the provider keeps the last good data and its status becomes `STALE` until a refresh succeeds.
- With OnDemand, the evaluation that triggers a refresh waits for it. If the server may be slow or unreachable, set a short strategy timeout or use Polling, which refreshes in the background.
- File sources do not support experiments. Use the `Watch` strategy to reload a file when it changes.

### Provider Status

| Status      | Meaning                                                    |
| ----------- | ---------------------------------------------------------- |
| `NOT_READY` | Not initialized yet, or already shut down                  |
| `READY`     | Initialized and ready for use                              |
| `STALE`     | The last refresh failed, so cached data is being served    |
| `ERROR`     | Initialization failed                                      |

## Evaluation Context

Pass dimensions and a targeting key for experiment bucketing:

```python
from openfeature.evaluation_context import EvaluationContext

ctx = EvaluationContext(
    targeting_key="user-42",          # Used for experiment variant selection
    attributes={
        "city": "Berlin",
        "os": "ios",
        "customers": "platinum",
    },
)
```

- **`targeting_key`** — Maps to the toss value for experiment bucketing. Typically a user ID or session ID.
- **`attributes`** — Key-value pairs matching your Superposition dimensions.

## Supported Value Types

| Method                       | Return Type                    | Description             |
| ---------------------------- | ------------------------------ | ----------------------- |
| `get_boolean_details`        | `FlagResolutionDetails[bool]`  | Boolean flag evaluation |
| `get_string_details`         | `FlagResolutionDetails[str]`   | String flag evaluation  |
| `get_integer_details`        | `FlagResolutionDetails[int]`   | Integer flag evaluation |
| `get_float_details`          | `FlagResolutionDetails[float]` | Float flag evaluation   |
| `get_object_details`         | `FlagResolutionDetails[Any]`   | Object/JSON evaluation  |

Each method also has an async version, such as `get_string_details_async`.

Both providers can also resolve every feature in one call. This calls the provider directly, bypassing the OpenFeature client:

```python
all_features = await provider.resolve_all_features_async(ctx)
```

## Dependencies

The Python provider depends on:

- [`openfeature-sdk`](https://pypi.org/project/openfeature-sdk/) — OpenFeature Python SDK
- `superposition_sdk` — Smithy-generated client for Superposition API (bundled)
- `superposition_bindings` — Native FFI bindings (via Rust) for local config resolution (bundled)

## Full Example

See the integration test: [`clients/python/provider-sdk-tests/main.py`](https://github.com/juspay/superposition/blob/main/clients/python/provider-sdk-tests/main.py)
