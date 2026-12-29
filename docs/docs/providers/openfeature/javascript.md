---
sidebar_position: 4
title: JavaScript
---

# JavaScript — Superposition OpenFeature Provider

The JavaScript provider is an OpenFeature-compatible provider for Superposition that runs in Node.js. It offers two provider variants:

- **`LocalResolutionProvider`** — Fetches config from a data source (HTTP server or local file), caches it locally, and evaluates flags in-process. Supports polling, on-demand, file-watch and manual refresh strategies. This is the **recommended provider** for most use cases.
- **`SuperpositionAPIProvider`** — A stateless remote provider that makes an HTTP API call to the Superposition server on every evaluation. No local caching — useful for serverless or low-traffic scenarios.

**npm:** [`superposition-provider`](https://www.npmjs.com/package/superposition-provider)

## Installation

```bash
npm install @openfeature/server-sdk superposition-provider
```

:::note
You need a running Superposition server. See [Quick Start](../../quick_start) for setup instructions.
:::

## Quick Start

This is the most common usage — the provider connects to a Superposition server via HTTP, polls for config updates, and evaluates flags locally.

```javascript
import { OpenFeature } from "@openfeature/server-sdk";
import {
    AuthMethod,
    HttpDataSource,
    LocalResolutionProvider,
    RefreshStrategy,
} from "superposition-provider";

async function main() {
    // 1. Create an HTTP data source pointing to your Superposition server
    const httpSource = new HttpDataSource({
        endpoint: "http://localhost:8080",
        auth: AuthMethod.token("your-api-token"),
        orgId: "localorg",
        workspaceId: "test",
        requestTimeoutMilliseconds: 10_000,
    });

    // 2. Create the provider with a polling refresh strategy
    const provider = new LocalResolutionProvider(
        httpSource,
        undefined, // no fallback data source
        RefreshStrategy.polling(60_000),
    );

    // 3. Register with OpenFeature and wait for initialization
    await OpenFeature.setProviderAndWait(provider);

    // 4. Create a client
    const client = OpenFeature.getClient();

    // 5. Define evaluation context (dimensions)
    const context = {
        targetingKey: "user-42",
        city: "Berlin",
        os: "android",
    };

    // 6. Evaluate feature flags
    const stringVal = await client.getStringValue("currency", "USD", context);
    console.log("currency:", stringVal);

    const numberVal = await client.getNumberValue("price", 0, context);
    console.log("price:", numberVal);

    const boolVal = await client.getBooleanValue("dark_mode", false, context);
    console.log("dark_mode:", boolVal);

    // 7. Cleanup
    await OpenFeature.close();
}

main().catch(console.error);
```

## Configuration Options

### `SuperpositionOptions`

A plain object with the connection options shared by `HttpDataSource` and `SuperpositionAPIProvider`:

| Field                        | Type         | Required | Description                                  |
| ---------------------------- | ------------ | -------- | -------------------------------------------- |
| `endpoint`                   | `string`     | Yes      | Superposition server URL                     |
| `auth`                       | `AuthMethod` | Yes      | Bearer token, or username and password       |
| `orgId`                      | `string`     | Yes      | Organisation ID                              |
| `workspaceId`                | `string`     | Yes      | Workspace ID                                 |
| `requestTimeoutMilliseconds` | `number`     | Yes      | Limit for each server call. Must be positive |

```javascript
const options = {
    endpoint: "http://localhost:8080",
    auth: AuthMethod.token("your-api-token"), // or AuthMethod.basic("username", "password")
    orgId: "localorg",
    workspaceId: "test",
    requestTimeoutMilliseconds: 10_000,
};
```

### Refresh Strategies

All durations are in milliseconds. If you don't pass a strategy, the provider uses OnDemand with a 5 minute TTL and a 30 second timeout.

```javascript
// Polling: refreshes in the background
RefreshStrategy.polling(
    60_000, // interval
    30_000, // timeout (optional)
);

// OnDemand: refreshes during an evaluation once the TTL has passed
RefreshStrategy.onDemand(
    300_000, // TTL
    true,    // serve cached data if a refresh fails (default: true)
    2_000,   // timeout (optional)
);

// Watch: refreshes when the file changes (FileDataSource only)
RefreshStrategy.watch(500); // debounce (default: 500)

// Manual: refreshes only when you call `await provider.refresh()`
RefreshStrategy.manual();
```

### Timeouts

| Setting | Limits | Required |
| ------- | ------ | -------- |
| `requestTimeoutMilliseconds` | One server call, including retries. Also applies during initialization | Yes, there is no default |
| `timeoutMilliseconds` (Polling and OnDemand) | One whole refresh, config and experiments together | No, leaving it out means no limit |

During a refresh, whichever is shorter ends it.

## Provider Variants

### 1. `LocalResolutionProvider` (Recommended)

Fetches config from a data source, caches it locally, and evaluates flags in-process. Accepts an optional fallback data source.

```javascript
import { OpenFeature } from "@openfeature/server-sdk";
import {
    AuthMethod,
    FileDataSource,
    HttpDataSource,
    LocalResolutionProvider,
    RefreshStrategy,
} from "superposition-provider";

const provider = new LocalResolutionProvider(
    new HttpDataSource({
        endpoint: "http://localhost:8080",
        auth: AuthMethod.token("token"),
        orgId: "localorg",
        workspaceId: "dev",
        requestTimeoutMilliseconds: 10_000,
    }),
    new FileDataSource("config.toml"), // optional fallback
    RefreshStrategy.polling(30_000),
);
await OpenFeature.setProviderAndWait(provider);

const context = { targetingKey: "user-1234", city: "Berlin", os: "android" };

// Resolve all features at once
const allFeatures = await provider.resolveAllFeatures(context);

// Get the applicable experiment variant IDs
const variants = await provider.getApplicableVariants(context);
```

### 2. `SuperpositionAPIProvider` (Remote / Stateless)

A stateless provider that calls the Superposition server on every evaluation. There is no local cache. Best for serverless, low-traffic, or scenarios where you always want the latest config.

```javascript
import { OpenFeature } from "@openfeature/server-sdk";
import { AuthMethod, SuperpositionAPIProvider } from "superposition-provider";

const provider = new SuperpositionAPIProvider({
    endpoint: "http://localhost:8080",
    auth: AuthMethod.token("token"),
    orgId: "localorg",
    workspaceId: "dev",
    requestTimeoutMilliseconds: 10_000,
});

await OpenFeature.setProviderAndWait(provider);
const client = OpenFeature.getClient();

const context = { targetingKey: "user-42", city: "Berlin" };
const value = await client.getStringValue("currency", "USD", context);
console.log("currency:", value);
```

## Startup and Fallback

- **Config is required.** If the primary source fails, the fallback is tried. If neither returns config, initialization fails.
- **Experiments are best-effort.** If they cannot be fetched, the provider logs a warning and starts without them, so flags resolve from config only. They are tried again on the next refresh: the next poll, or the first evaluation after the TTL with OnDemand.
- **The fallback is only used during initialization.** Later refreshes use the primary source only. If one fails, the provider keeps the last good data and its status becomes `STALE` until a refresh succeeds.
- With OnDemand, the evaluation that triggers a refresh waits for it. If the server may be slow or unreachable, set a short strategy timeout or use Polling, which refreshes in the background.
- File sources do not support experiments. Use the `watch` strategy to reload a file when it changes.

## Evaluation Context

```javascript
const context = {
    targetingKey: "user-42",  // Used for experiment bucketing
    city: "Berlin",
    os: "ios",
    customers: "platinum",
};

const value = await client.getStringValue("currency", "USD", context);
```

- **`targetingKey`** — Used for experiment variant bucketing. Typically a user ID.
- All other keys map to your Superposition dimensions.

## Supported Value Types

| Method            | Return Type | Description             |
| ----------------- | ----------- | ----------------------- |
| `getBooleanValue` | `boolean`   | Boolean flag evaluation |
| `getStringValue`  | `string`    | String flag evaluation  |
| `getNumberValue`  | `number`    | Number flag evaluation  |
| `getObjectValue`  | `object`    | Object/JSON evaluation  |

Both providers can also resolve every feature in one call. This calls the provider directly, bypassing the OpenFeature client:

```javascript
const allFeatures = await provider.resolveAllFeatures(context);
```

## ES Modules and CommonJS

The package works with both `import` and `require`, and includes TypeScript types for each:

```javascript
// ES modules
import { LocalResolutionProvider } from "superposition-provider";

// CommonJS
const { LocalResolutionProvider } = require("superposition-provider");
```

## Dependencies

The JavaScript provider depends on:

- [`@openfeature/server-sdk`](https://www.npmjs.com/package/@openfeature/server-sdk) — OpenFeature Server SDK
- `superposition-sdk` — Smithy-generated client for Superposition API
- Native bindings for local config resolution (bundled)

## Full Example

See the integration test: [`clients/javascript/provider-sdk-tests/index.js`](https://github.com/juspay/superposition/blob/main/clients/javascript/provider-sdk-tests/index.js)
