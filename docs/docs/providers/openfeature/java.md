---
sidebar_position: 5
title: Java / Kotlin
---

# Java / Kotlin — Superposition OpenFeature Provider

The Java provider is an OpenFeature-compatible provider for Superposition that works with both Java and Kotlin. It offers two provider variants:

- **`LocalResolutionProvider`** — Fetches config from a data source (HTTP server or local file), caches it locally, and evaluates flags in-process. Supports polling, on-demand, file-watch and manual refresh strategies. This is the **recommended provider** for most use cases.
- **`SuperpositionAPIProvider`** — A stateless remote provider that makes an HTTP API call to the Superposition server on every evaluation. No local caching — useful for serverless or low-traffic scenarios.

**Maven Central:** [`io.juspay.superposition:openfeature-provider`](https://central.sonatype.com/artifact/io.juspay.superposition/openfeature-provider)

## Installation

### Gradle (Kotlin DSL)

```kotlin
implementation("dev.openfeature:sdk:<openfeature-version>")
implementation("io.juspay.superposition:openfeature-provider:<superposition-version>")
```

### Gradle (Groovy)

```groovy
implementation "dev.openfeature:sdk:<openfeature-version>"
implementation "io.juspay.superposition:openfeature-provider:<superposition-version>"
```

### Maven

```xml
<dependency>
    <groupId>dev.openfeature</groupId>
    <artifactId>sdk</artifactId>
    <version>${openfeature.version}</version>
</dependency>
<dependency>
    <groupId>io.juspay.superposition</groupId>
    <artifactId>openfeature-provider</artifactId>
    <version>${superposition.version}</version>
</dependency>
```

:::note
You need a running Superposition server. See [Quick Start](../../quick_start) for setup instructions.
:::

## Quick Start (Java)

This is the most common usage — the provider connects to a Superposition server via HTTP, polls for config updates, and evaluates flags locally.

```java
import dev.openfeature.sdk.*;
import io.juspay.superposition.openfeature.data_source.HttpDataSource;
import io.juspay.superposition.openfeature.options.AuthMethod;
import io.juspay.superposition.openfeature.options.RefreshStrategy;
import io.juspay.superposition.openfeature.options.SuperpositionOptions;
import io.juspay.superposition.openfeature.provider.LocalResolutionProvider;

import java.util.List;
import java.util.Map;
import java.util.Optional;

public class Example {
    public static void main(String[] args) throws Exception {
        // 1. Create an HTTP data source pointing to your Superposition server
        HttpDataSource httpSource = new HttpDataSource(new SuperpositionOptions(
            "http://localhost:8080",                // endpoint
            new AuthMethod.Token("your-api-token"), // auth
            "localorg",                             // org ID
            "test",                                 // workspace ID
            10_000));                               // request timeout in milliseconds

        // 2. Create the provider with a polling refresh strategy
        LocalResolutionProvider provider = new LocalResolutionProvider(
            httpSource,
            Optional.empty(), // no fallback data source
            new RefreshStrategy.Polling(60_000));

        // 3. Register with OpenFeature and wait for initialization
        OpenFeatureAPI api = OpenFeatureAPI.getInstance();
        api.setProviderAndWait(provider);
        Client client = api.getClient();

        // 4. Define evaluation context
        EvaluationContext ctx = new ImmutableContext(
            "user-42",
            Map.of(
                "city", new Value("Berlin"),
                "os", new Value("android")
            )
        );

        // 5. Evaluate feature flags
        String currency = client.getStringValue("currency", "USD", ctx);
        System.out.println("currency = " + currency);

        Integer price = client.getIntegerValue("price", 0, ctx);
        System.out.println("price = " + price);

        boolean darkMode = client.getBooleanValue("dark_mode", false, ctx);
        System.out.println("dark_mode = " + darkMode);

        // 6. Resolve all features (provider-specific, values are JSON-encoded)
        Map<String, String> allFeatures = provider.resolveAllFeatures(ctx);
        System.out.println("All features: " + allFeatures);

        // 7. Get applicable experiment variants (provider-specific)
        List<String> variants = provider.getApplicableVariants(ctx);
        System.out.println("Applicable variants: " + variants);

        // 8. Cleanup
        api.shutdown();
    }
}
```

## Quick Start (Kotlin)

```kotlin
import dev.openfeature.sdk.*
import io.juspay.superposition.openfeature.data_source.HttpDataSource
import io.juspay.superposition.openfeature.options.AuthMethod
import io.juspay.superposition.openfeature.options.RefreshStrategy
import io.juspay.superposition.openfeature.options.SuperpositionOptions
import io.juspay.superposition.openfeature.provider.LocalResolutionProvider
import java.util.Optional

fun main() {
    // 1. Create an HTTP data source
    val httpSource = HttpDataSource(
        SuperpositionOptions(
            endpoint = "http://localhost:8080",
            auth = AuthMethod.Token("your-api-token"),
            orgId = "localorg",
            workspaceId = "test",
            requestTimeoutMilliseconds = 10_000,
        )
    )

    // 2. Create the provider
    val provider = LocalResolutionProvider(
        httpSource,
        Optional.empty(), // no fallback data source
        RefreshStrategy.Polling(intervalMilliseconds = 60_000),
    )

    // 3. Register with OpenFeature and wait for initialization
    val api = OpenFeatureAPI.getInstance()
    api.setProviderAndWait(provider)
    val client = api.client

    // 4. Evaluate feature flags
    val ctx = ImmutableContext(
        "user-42",
        mapOf("city" to Value("Berlin"), "os" to Value("android"))
    )

    val currency = client.getStringValue("currency", "USD", ctx)
    println("currency = $currency")

    val darkMode = client.getBooleanValue("dark_mode", false, ctx)
    println("dark_mode = $darkMode")

    val price = client.getIntegerValue("price", 0, ctx)
    println("price = $price")

    // 5. Resolve all features
    val allFeatures = provider.resolveAllFeatures(ctx)
    println("All features: $allFeatures")

    // 6. Cleanup
    api.shutdown()
}
```

## Configuration Options

### `SuperpositionOptions`

Connection options shared by `HttpDataSource` and `SuperpositionAPIProvider`. The constructor takes them in this order:

| Field                        | Type         | Required | Description                                  |
| ---------------------------- | ------------ | -------- | -------------------------------------------- |
| `endpoint`                   | `String`     | Yes      | Superposition server URL                     |
| `auth`                       | `AuthMethod` | Yes      | Bearer token, or username and password       |
| `orgId`                      | `String`     | Yes      | Organisation ID                              |
| `workspaceId`                | `String`     | Yes      | Workspace ID                                 |
| `requestTimeoutMilliseconds` | `long`       | Yes      | Limit for each server call. Must be positive |

```java
SuperpositionOptions options = new SuperpositionOptions(
    "http://localhost:8080",
    new AuthMethod.Token("your-api-token"), // or new AuthMethod.Basic("username", "password")
    "localorg",
    "test",
    10_000);
```

### Refresh Strategies

All durations are in milliseconds. A strategy is always required.

```java
// Polling: refreshes in the background
new RefreshStrategy.Polling(
    60_000,  // interval
    30_000); // timeout (optional)

// OnDemand: refreshes during an evaluation once the TTL has passed
new RefreshStrategy.OnDemand(
    300_000, // TTL
    true,    // serve cached data if a refresh fails (default: true)
    2_000);  // timeout (optional)

// Watch: refreshes when the file changes (FileDataSource only)
new RefreshStrategy.Watch(500); // debounce (default: 500)

// Manual: refreshes only when you call provider.refresh()
RefreshStrategy.Manual.INSTANCE; // RefreshStrategy.Manual in Kotlin
```

:::caution
Earlier versions took the timeout first: `Polling(timeout, interval)`. Old calls still compile, but with the two values swapped.
:::

### Timeouts

| Setting | Limits | Required |
| ------- | ------ | -------- |
| `requestTimeoutMilliseconds` | One server call, including retries. Also applies during initialization | Yes, there is no default |
| `timeoutMilliseconds` (Polling and OnDemand) | One whole refresh, config and experiments together | No, leaving it out means no limit |

During a refresh, whichever is shorter ends it.

## Provider Variants

### 1. `LocalResolutionProvider` (Recommended)

Fetches config from a data source, caches it locally, and evaluates flags in-process. Accepts an optional fallback data source.

```java
HttpDataSource httpSource = new HttpDataSource(new SuperpositionOptions(
    "http://localhost:8080",
    new AuthMethod.Token("token"),
    "localorg",
    "dev",
    10_000));

LocalResolutionProvider provider = new LocalResolutionProvider(
    httpSource,
    Optional.of(new FileDataSource(Path.of("config.toml"))), // optional fallback
    new RefreshStrategy.Polling(30_000));
OpenFeatureAPI.getInstance().setProviderAndWait(provider);

EvaluationContext ctx = new ImmutableContext(
    "user-1234",
    Map.of("city", new Value("Berlin")));

// Resolve all features at once (values are JSON-encoded)
Map<String, String> allFeatures = provider.resolveAllFeatures(ctx);

// Get the applicable experiment variant IDs
List<String> variants = provider.getApplicableVariants(ctx);
```

### 2. `SuperpositionAPIProvider` (Remote / Stateless)

A stateless provider that calls the Superposition server on every evaluation. There is no local cache. Best for serverless, low-traffic, or scenarios where you always want the latest config.

```java
SuperpositionAPIProvider provider = new SuperpositionAPIProvider(new SuperpositionOptions(
    "http://localhost:8080",
    new AuthMethod.Token("token"),
    "localorg",
    "dev",
    10_000));

OpenFeatureAPI api = OpenFeatureAPI.getInstance();
api.setProviderAndWait(provider);
Client client = api.getClient();

EvaluationContext ctx = new ImmutableContext(
    "user-42",
    Map.of("city", new Value("Berlin")));

String currency = client.getStringValue("currency", "USD", ctx);
System.out.println("currency = " + currency);
```

## Startup and Fallback

- **Config is required.** If the primary source fails, the fallback is tried. If neither returns config, initialization fails.
- **Experiments are best-effort.** If they cannot be fetched, the provider logs a warning and starts without them, so flags resolve from config only. They are tried again on the next refresh: the next poll, or the first evaluation after the TTL with OnDemand.
- **The fallback is only used during initialization.** Later refreshes use the primary source only. If one fails, the provider keeps the last good data and its status becomes `STALE` until a refresh succeeds.
- With OnDemand, the evaluation that triggers a refresh waits for it. If the server may be slow or unreachable, set a short strategy timeout or use Polling, which refreshes in the background.
- File sources do not support experiments. Use the `Watch` strategy to reload a file when it changes.

## Evaluation Context

```java
// Java — with targeting key for experiments
EvaluationContext ctx = new ImmutableContext(
    "user-42",                              // targeting key
    Map.of(
        "city", new Value("Berlin"),
        "os", new Value("android"),
        "customers", new Value("platinum")
    )
);
```

```kotlin
// Kotlin — equivalent
val ctx = ImmutableContext(
    "user-42",
    mapOf("city" to Value("Berlin"), "os" to Value("android"))
)
```

- **`targeting_key`** — Used for experiment variant bucketing. Typically a user ID or session ID.
- All other keys map to your Superposition dimensions.

## Supported Value Types

| Method             | Return Type | Description             |
| ------------------ | ----------- | ----------------------- |
| `getBooleanValue`  | `Boolean`   | Boolean flag evaluation |
| `getStringValue`   | `String`    | String flag evaluation  |
| `getIntegerValue`  | `Integer`   | Integer flag evaluation |
| `getDoubleValue`   | `Double`    | Double flag evaluation  |
| `getObjectValue`   | `Value`     | Object/JSON evaluation  |

Both providers also have these methods, which bypass the OpenFeature client:

```java
// Resolve all features (values are JSON-encoded)
Map<String, String> allFeatures = provider.resolveAllFeatures(ctx);

// Get applicable experiment variant IDs
List<String> variants = provider.getApplicableVariants(ctx);
```

## Dependencies

The Java provider depends on:

- [`dev.openfeature:sdk`](https://central.sonatype.com/artifact/dev.openfeature/sdk) — OpenFeature Java SDK
- Smithy-generated Java SDK for Superposition API
- Native bindings via JNA for local config resolution

## Full Example

See the integration test: [`clients/java/provider-sdk-tests/src/main/kotlin/io/juspay/superposition/providertests/Main.kt`](https://github.com/juspay/superposition/blob/main/clients/java/provider-sdk-tests/src/main/kotlin/io/juspay/superposition/providertests/Main.kt)
