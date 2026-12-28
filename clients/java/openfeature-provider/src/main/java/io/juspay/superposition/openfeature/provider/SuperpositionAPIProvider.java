package io.juspay.superposition.openfeature.provider;

import dev.openfeature.sdk.EvaluationContext;
import dev.openfeature.sdk.FeatureProvider;
import dev.openfeature.sdk.ImmutableContext;
import dev.openfeature.sdk.Metadata;
import dev.openfeature.sdk.ProviderEvaluation;
import dev.openfeature.sdk.ProviderState;
import dev.openfeature.sdk.Value;
import io.juspay.superposition.client.SuperpositionAsyncClient;
import io.juspay.superposition.model.ApplicableVariantsInput;
import io.juspay.superposition.model.ApplicableVariantsOutput;
import io.juspay.superposition.model.GetResolvedConfigWithIdentifierInput;
import io.juspay.superposition.model.GetResolvedConfigWithIdentifierOutput;
import io.juspay.superposition.model.Variant;
import io.juspay.superposition.openfeature.EvaluationArgs;
import io.juspay.superposition.openfeature.FfiUtils;
import io.juspay.superposition.openfeature.data_source.PrefixQueryInterceptor;
import io.juspay.superposition.openfeature.error.SuperpositionError;
import io.juspay.superposition.openfeature.options.SuperpositionOptions;
import io.juspay.superposition.openfeature.traits.AllFeatureProvider;
import io.juspay.superposition.openfeature.traits.FeatureExperimentMeta;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Collectors;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import software.amazon.smithy.java.client.core.endpoint.EndpointResolver;
import software.amazon.smithy.java.core.serde.document.Document;

/**
 * Remote resolution provider: delegates all resolution to the Superposition API.
 *
 * Every evaluation is a server-side resolve — the service applies contexts, overrides and
 * experiment variants and returns the finished config. Use this when:
 * - Near real-time config updates are required (zero cache staleness)
 * - Local storage is not desirable
 * - The application can tolerate the HTTP round-trip latency
 *
 * Uses the Smithy-generated asynchronous {@link SuperpositionAsyncClient}.
 */
public class SuperpositionAPIProvider implements FeatureProvider, AllFeatureProvider, FeatureExperimentMeta {

    private static final Logger log = LoggerFactory.getLogger(SuperpositionAPIProvider.class);

    private final SuperpositionOptions options;
    private final SuperpositionAsyncClient sdk;
    private final AtomicReference<ProviderState> state = new AtomicReference<>(ProviderState.NOT_READY);
    private volatile EvaluationContext globalContext = new ImmutableContext();

    /**
     * Create a new remote resolution provider.
     *
     * @param options connection options (endpoint, token, org_id, workspace_id)
     */
    public SuperpositionAPIProvider(SuperpositionOptions options) {
        options.validate();
        this.options = options;
        this.sdk = SuperpositionAsyncClient.builder()
                .endpointResolver(EndpointResolver.staticEndpoint(options.getEndpoint()))
                .addIdentityResolver(options.getAuth().identityResolver())
                .addInterceptor(new PrefixQueryInterceptor())
                .build();
        log.debug("SuperpositionAPIProvider created for endpoint: {}", options.getEndpoint());
    }

    // ========== FeatureProvider ==========

    @Override
    public Metadata getMetadata() {
        return () -> "SuperpositionAPIProvider";
    }

    @Override
    public ProviderState getState() {
        return state.get();
    }

    @Override
    public void initialize(EvaluationContext context) {
        this.globalContext = context != null ? context : new ImmutableContext();
        state.set(ProviderState.READY);
        log.info("SuperpositionAPIProvider initialized successfully");
    }

    @Override
    public void shutdown() {
        state.set(ProviderState.NOT_READY);
        log.info("SuperpositionAPIProvider shut down");
    }

    /**
     * Guard resolution against an un-initialized or shut-down provider. Status-based (blocks both
     * pre-init and post-shutdown); JS/Python guard on a nulled client, which only blocks the latter.
     * The SDK client is {@code final} and not closeable, so there is nothing else to tear down.
     */
    private void requireReady() throws SuperpositionError {
        if (state.get() != ProviderState.READY) {
            throw SuperpositionError.providerError("SuperpositionAPIProvider is not ready");
        }
    }

    // ========== Typed evaluations ==========
    // Delegated to AllFeatureProvider, which parses the JSON-encoded values and reports
    // FLAG_NOT_FOUND / TYPE_MISMATCH the way the OpenFeature spec expects.

    @Override
    public ProviderEvaluation<Boolean> getBooleanEvaluation(
            String key, Boolean defaultValue, EvaluationContext context) {
        return resolveBool(key, context);
    }

    @Override
    public ProviderEvaluation<String> getStringEvaluation(
            String key, String defaultValue, EvaluationContext context) {
        return resolveString(key, context);
    }

    @Override
    public ProviderEvaluation<Integer> getIntegerEvaluation(
            String key, Integer defaultValue, EvaluationContext context) {
        return resolveInt(key, context);
    }

    @Override
    public ProviderEvaluation<Double> getDoubleEvaluation(
            String key, Double defaultValue, EvaluationContext context) {
        return resolveFloat(key, context);
    }

    @Override
    public ProviderEvaluation<Value> getObjectEvaluation(
            String key, Value defaultValue, EvaluationContext context) {
        return resolveStruct(key, context);
    }

    // ========== AllFeatureProvider ==========

    @Override
    public Map<String, String> resolveAllFeaturesWithFilter(
            EvaluationContext context,
            Optional<List<String>> prefixFilter,
            Optional<List<String>> excludePrefixFilter) throws SuperpositionError {
        requireReady();
        EvaluationContext merged = mergeWithGlobal(context);

        GetResolvedConfigWithIdentifierInput.Builder inputBuilder =
                GetResolvedConfigWithIdentifierInput.builder()
                        .workspaceId(options.getWorkspaceId())
                        .orgId(options.getOrgId())
                        .context(contextOf(merged));

        inputBuilder.identifier(
                Optional.ofNullable(merged.getTargetingKey()).orElse(""));
        prefixFilter.filter(prefixes -> !prefixes.isEmpty()).ifPresent(inputBuilder::prefix);
        excludePrefixFilter.filter(prefixes -> !prefixes.isEmpty()).ifPresent(inputBuilder::excludePrefix);

        try {
            GetResolvedConfigWithIdentifierOutput output =
                    sdk.getResolvedConfigWithIdentifier(inputBuilder.build())
                            .get(options.getRequestTimeoutMilliseconds(), TimeUnit.MILLISECONDS);
            return FfiUtils.resolvedConfigToJsonMap(output.config());
        } catch (TimeoutException e) {
            throw SuperpositionError.networkError(
                "Timed out resolving config after " + options.getRequestTimeoutMilliseconds() + "ms", e);
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw SuperpositionError.networkError("Interrupted while resolving config", e);
        } catch (Exception e) {
            throw SuperpositionError.networkError(
                    "Failed to get resolved config: " + e.getMessage(), e);
        }
    }

    // ========== FeatureExperimentMeta ==========

    @Override
    public List<String> getApplicableVariants(
            EvaluationContext context,
            Optional<List<String>> prefixFilter,
            Optional<List<String>> excludePrefixFilter) throws SuperpositionError {
        requireReady();
        EvaluationContext merged = mergeWithGlobal(context);

        ApplicableVariantsInput.Builder inputBuilder = ApplicableVariantsInput.builder()
                .workspaceId(options.getWorkspaceId())
                .orgId(options.getOrgId())
                .context(contextOf(merged));

        inputBuilder.identifier(
                Optional.ofNullable(merged.getTargetingKey()).orElse(""));

        prefixFilter.filter(prefixes -> !prefixes.isEmpty()).ifPresent(inputBuilder::prefix);
        excludePrefixFilter.filter(prefixes -> !prefixes.isEmpty()).ifPresent(inputBuilder::excludePrefix);

        try {
            ApplicableVariantsOutput output = sdk.applicableVariants(inputBuilder.build())
                    .get(options.getRequestTimeoutMilliseconds(), TimeUnit.MILLISECONDS);
            return output.data().stream().map(Variant::id).collect(Collectors.toList());
        } catch (TimeoutException e) {
            throw SuperpositionError.networkError(
                "Timed out fetching applicable variants after " + options.getRequestTimeoutMilliseconds() + "ms", e);
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw SuperpositionError.networkError("Interrupted while fetching applicable variants", e);
        } catch (Exception e) {
            throw SuperpositionError.networkError(
                    "Failed to get applicable variants: " + e.getMessage(), e);
        }
    }

    // ========== Private helpers ==========

    /** Global context supplies defaults; the evaluation context wins on conflict. */
    private EvaluationContext mergeWithGlobal(EvaluationContext context) {
        return context == null ? globalContext : globalContext.merge(context);
    }

    /**
     * Build the request context. Values go through the same JSON encoding the FFI uses, so
     * numbers and booleans reach the service as numbers and booleans rather than strings.
     */
    private static Map<String, Document> contextOf(EvaluationContext context) {
        return FfiUtils.contextToDocuments(EvaluationArgs.buildQueryData(context));
    }
}
