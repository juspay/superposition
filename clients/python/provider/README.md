# Superposition Provider

Superposition provider is an openfeature provider that works with [Superposition](https://juspay.io/open-source/superposition) to fetch feature flags, configurations, and experiment variants from a Superposition server, store it in-memory and do configuration resolutions based on dynamic contexts. Read the [docs](https://juspay.io/open-source/superposition/docs) for more details.

### Installation

Install the provider

```bash
pip install openfeature-sdk
pip install superposition-provider
```

> **Note:** You will need to boot up Superposition before running the client code. Check the docs on how to get started with Superposition.

## Initialization

Create the provider, await `init`, and then register it with OpenFeature's API.

```python
from openfeature import api
from openfeature.evaluation_context import EvaluationContext
from superposition_provider import (
    HttpDataSource,
    LocalResolutionProvider,
    PollingStrategy,
    SuperpositionOptions,
    TokenAuth,
)

provider = LocalResolutionProvider(
    primary_source=HttpDataSource(SuperpositionOptions(
        endpoint="http://localhost:8080",
        auth=TokenAuth("api-token"),
        org_id="localorg",
        workspace_id="test",
        request_timeout_milliseconds=10_000,
    )),
    refresh_strategy=PollingStrategy(interval_milliseconds=60_000),
)

await provider.init(EvaluationContext())
api.set_provider(provider)
```

> **Important:** `api.set_provider` cannot await, so it does not initialize the provider for you. If you skip `await provider.init(...)`, OpenFeature reports the provider status as `ERROR` and every flag returns its default value.

## Usage

Once the provider is initialized, you can evaluate feature flags and configurations using the OpenFeature client.

```python
client = api.get_client()

ctx = EvaluationContext(
    targeting_key="25",  # Used to pick the experiment variant
    attributes={"d1": "d1"},
)

bool_val = client.get_boolean_details(
    flag_key="bool",
    default_value=True,
    evaluation_context=ctx,
)
print("Successfully resolved boolean flag details:", bool_val)

# To get the whole config, use the provider directly
print("All config:", provider.resolve_all_features(ctx))
```

## Shutdown

```python
await provider.close_provider()
```

This stops background refreshes and closes the data sources. `api.shutdown()` also works, but it cannot await: inside a running event loop, it stops refreshes immediately and closes the data sources in the background.

See the [Python provider docs](https://juspay.io/open-source/superposition/docs/providers/openfeature/python) for refresh strategies, timeouts and the remote provider.
