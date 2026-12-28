package io.juspay.superposition.openfeature;

import com.google.gson.JsonSyntaxException;
import io.juspay.superposition.client.SuperpositionAsyncClient;
import io.juspay.superposition.client.auth.BearerTokenIdentityResolver;
import io.juspay.superposition.openfeature.options.RefreshStrategy;
import io.juspay.superposition.model.*;
import lombok.NonNull;
import lombok.SneakyThrows;
import lombok.extern.slf4j.Slf4j;
import org.jetbrains.annotations.Nullable;
import software.amazon.smithy.java.client.core.endpoint.EndpointResolver;
import dev.openfeature.sdk.*;
import com.google.gson.Gson;
import uniffi.superposition_client.ExperimentationArgs;
import uniffi.superposition_client.FfiExperiment;
import uniffi.superposition_client.FfiExperimentGroup;
import uniffi.superposition_client.OperationException;
import uniffi.superposition_client.ProviderCache;
import uniffi.superposition_types.MergeStrategy;

import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;
import java.util.stream.Collectors;

/**
 * Openfeature Provider implementation for Superposition.
 * <h2>Basic Usage:</h2>
 * <pre>{@code
 * // Configure experimentation options
 * SuperpositionProviderOptions.ExperimentationOptions expOptions =
 * SuperpositionProviderOptions.ExperimentationOptions.builder()
 * .refreshStrategy(new RefreshStrategy.Polling(2000, 5000)) // 2s interval, 5s timeout
 * .build();
 *
 * // Configure provider options
 * SuperpositionProviderOptions options =
 * SuperpositionProviderOptions.builder()
 * .orgId("your-org-id")
 * .workspaceId("your-workspace-id")
 * .endpoint("https://api.superposition.dev")
 * .token("your-api-token")
 * .refreshStrategy(new RefreshStrategy.Polling(5000, 10000)) // 5s interval, 10s timeout
 * .experimentationOptions(expOptions)
 * .build();
 *
 * // Initialize provider
 * SuperpositionOpenFeatureProvider provider =
 * new SuperpositionOpenFeatureProvider(options);
 * EvaluationContext initCtx =
 * new ImmutableContext(Map.of("foo", new Value("bar")));
 * provider.initialize(initCtx);
 * OpenFeatureAPI.getInstance().setProvider(provider);
 * Client client = OpenFeatureAPI.getInstance().getClient();
 *
 * // Create evaluation context (optional)
 * EvaluationContext ctx =
 * new ImmutableContext(Map.of("userId", new Value("123")));
 *
 * // Evaluate a boolean flag
 * boolean enabled = client.getBooleanValue("my-feature-flag", false, ctx);
 *  }
 *  </pre>
 */
@SuppressWarnings("OptionalUsedAsFieldOrParameterType")
@Slf4j
public class SuperpositionOpenFeatureProvider implements FeatureProvider {
    private static final Gson gson = new Gson();
    private final SuperpositionAsyncClient sdk;
    private final ProviderCache cache;
    private final RefreshJob<EvaluationArgs> configRefresh;
    private final Optional<RefreshJob<List<FfiExperiment>>> expRefresh;
    private final Optional<RefreshJob<List<FfiExperimentGroup>>> expGroupRefresh;
    private Optional<EvaluationContext> defaultCtx;
    private final Optional<EvaluationArgs> fallbackArgs;
    private final CompletableFuture<Void> cacheReady = new CompletableFuture<>();
    private volatile CompletableFuture<Void> experimentsReady = new CompletableFuture<>();
    private final int configTimeout;
    private final int experimentationTimeout;

    // timeoutMilliseconds now lives only on Polling/OnDemand (Watch/Manual are unbounded), so extract
    // it per-variant. This legacy provider only supports Polling/OnDemand refresh; other variants fall
    // back to a default. (Legacy path — kept compiling for its tests, not for new use.)
    static int refreshTimeoutOf(RefreshStrategy strategy) {
        if (strategy instanceof RefreshStrategy.Polling p && p.getTimeoutMilliseconds() != null) {
            return p.getTimeoutMilliseconds();
        }
        if (strategy instanceof RefreshStrategy.OnDemand o && o.getTimeoutMilliseconds() != null) {
            return o.getTimeoutMilliseconds();
        }
        return 30000;
    }

    public SuperpositionOpenFeatureProvider(@NonNull SuperpositionProviderOptions options) {
        if (options.fallbackConfig != null) {
            fallbackArgs = Optional.of(new EvaluationArgs(options.fallbackConfig));
        } else {
            fallbackArgs = Optional.empty();
        }
        var builder = SuperpositionAsyncClient.builder()
            .endpointResolver(EndpointResolver.staticEndpoint(options.endpoint))
            .addIdentityResolver(new BearerTokenIdentityResolver(options.token));
        if (options.transport != null) {
            builder.transport(options.transport);
        }
        this.sdk = builder.build();
        this.cache = new ProviderCache();
        this.configTimeout = refreshTimeoutOf(options.refreshStrategy);

        var getConfigInput = GetConfigInput.builder()
            .context(Map.of())
            .orgId(options.orgId)
            .workspaceId(options.workspaceId)
            .build();
        this.configRefresh = RefreshJob.create(
            options.refreshStrategy,
            () -> sdk.getConfig(getConfigInput).thenApply(EvaluationArgs::new),
            this::reinitConfigCache
        );

        if (options.experimentationOptions != null) {
            this.experimentationTimeout =
                refreshTimeoutOf(options.experimentationOptions.refreshStrategy);
            var listExpInput = ListExperimentInput.builder()
                .orgId(options.orgId)
                .workspaceId(options.workspaceId)
                .status(List.of(ExperimentStatusType.CREATED, ExperimentStatusType.INPROGRESS))
                .build();
            this.expRefresh = Optional.of(
                RefreshJob.create(
                    options.experimentationOptions.refreshStrategy,
                    () -> sdk.listExperiment(listExpInput)
                        .thenApply(e -> e
                            .data()
                            .stream()
                            .map(EvaluationArgs.Helpers::toFfiExperiment)
                            .toList()
                        ),
                    this::reinitExperimentsCache)
            );

            // New logic for experiment_groups
            var listExpGroupInput = ListExperimentGroupsInput.builder()
                .orgId(options.orgId)
                .workspaceId(options.workspaceId)
                .build();
            this.expGroupRefresh = Optional.of(
                RefreshJob.create(
                    options.experimentationOptions.refreshStrategy,
                    () -> sdk.listExperimentGroups(listExpGroupInput)
                        .thenApply(g -> g
                            .data()
                            .stream()
                            .map(EvaluationArgs.Helpers::toFfiExperimentGroup)
                            .toList()
                        ),
                    this::reinitExperimentsCache)
            );
        } else {
            this.expRefresh = Optional.empty();
            this.expGroupRefresh = Optional.empty();
            this.experimentationTimeout = 0;
            // No experimentation configured: unblock the evaluation path immediately.
            this.experimentsReady.complete(null);
        }
    }

    @Override
    public Metadata getMetadata() {
        return () -> "SuperpositionOpenFeatureProvider";
    }

    @Override
    public void initialize(EvaluationContext eCtx) {
        this.defaultCtx = Optional.ofNullable(eCtx);
        if (configRefresh instanceof RefreshJob.Poll) {
            ((RefreshJob.Poll<?>) configRefresh).start();
        }
        if (expRefresh.isPresent()) {
            var r = expRefresh.get();
            if (r instanceof RefreshJob.Poll) {
                ((RefreshJob.Poll<?>) r).start();
            }
        }
        if (expGroupRefresh.isPresent()) {
            var r = expGroupRefresh.get();
            if (r instanceof RefreshJob.Poll) {
                ((RefreshJob.Poll<?>) r).start();
            }
        }
    }

    @Override
    public void shutdown() {
        configRefresh.shutdown();
        expRefresh.ifPresent(RefreshJob::shutdown);
        expGroupRefresh.ifPresent(RefreshJob::shutdown);
        cache.close();
    }

    @SneakyThrows
    @Override
    public ProviderEvaluation<Boolean> getBooleanEvaluation(
        @NonNull String key,
        @NonNull Boolean defaultValue,
        @NonNull EvaluationContext ctx
    ) {
        return getEvaluation(key, defaultValue, ctx, Boolean.class);
    }

    @Override
    public ProviderEvaluation<String> getStringEvaluation(
        @NonNull String key,
        @NonNull String defaultValue,
        @NonNull EvaluationContext ctx
    ) {
        return getEvaluation(key, defaultValue, ctx, String.class);
    }

    @Override
    public ProviderEvaluation<Integer> getIntegerEvaluation(
        @NonNull String key,
        @NonNull Integer defaultValue,
        @NonNull EvaluationContext ctx
    ) {
        return getEvaluation(key, defaultValue, ctx, Integer.class);
    }

    @Override
    public ProviderEvaluation<Double> getDoubleEvaluation(
        @NonNull String key,
        @NonNull Double defaultValue,
        @NonNull EvaluationContext ctx
    ) {
        return getEvaluation(key, defaultValue, ctx, Double.class);
    }

    @SneakyThrows
    @Override
    public ProviderEvaluation<Value> getObjectEvaluation(
        @NonNull String key,
        @NonNull Value defaultValue,
        @NonNull EvaluationContext ctx
    ) {
        ProviderEvaluation<Object> pe = getEvaluation(key, defaultValue, ctx, Object.class);
        return ProviderEvaluation.<Value>builder()
            .value(Value.objectToValue(pe.getValue()))
            .variant(pe.getVariant())
            .errorMessage(pe.getErrorMessage())
            .errorCode(pe.getErrorCode())
            .build();
    }

    private <T> ProviderEvaluation<T> getEvaluation(String key, T defaultValue, EvaluationContext ctx, Class<T> c) {
        try {
            var config = evaluateConfigInternal(ctx);
            var entry = config.get(key);
            if (entry == null) {
                throw new NullPointerException("Evaluation-key: " + key + " not found!");
            }
            var value = gson.fromJson(entry, c);
            return ProviderEvaluation.<T>builder()
                .value(value)
                .variant("evaluated")
                .build();
        } catch (Exception e) {
            log.error("An exception occurred during evaluation.\nMessage: {}.", e.getMessage());
            ErrorCode ec = ErrorCode.PROVIDER_NOT_READY;
            if (e instanceof JsonSyntaxException) {
                ec = ErrorCode.TYPE_MISMATCH;
            } else if (e instanceof NullPointerException) {
                ec = ErrorCode.FLAG_NOT_FOUND;
            } else if (e instanceof OperationException) {
                ec = ErrorCode.PROVIDER_FATAL;
            }
            return ProviderEvaluation.<T>builder()
                .value(defaultValue)
                .variant("default")
                .errorCode(ec)
                .errorMessage(e.getMessage())
                .build();
        }
    }

    public @Nullable List<String> getApplicableVariants(@NonNull EvaluationContext ctx) {
        try {
            return getApplicableVariantsInternal(ctx);
        } catch (Exception e) {
            log.error("An exception occurred during evaluation.\nMessage: {}.", e.getMessage());
            return null;
        }
    }

    public @Nullable Map<String, Object> evaluateConfig(@NonNull EvaluationContext ctx) {
        try {
            var config = evaluateConfigInternal(ctx);
            return config.entrySet().stream().collect(Collectors.toMap(
                Map.Entry::getKey,
                entry -> gson.fromJson(entry.getValue(), Object.class)
            ));
        } catch (Exception e) {
            log.error("An exception occurred during evaluation.\nMessage: {}.", e.getMessage());
            return null;
        }
    }

    private EvaluationArgs getEvaluationArgs(EvaluationContext ctx) throws Exception {
        EvaluationArgs args;
        var out = configRefresh.getOutput();
        if (out.isEmpty() && fallbackArgs.isPresent()) {
            log.error("Config refresh failed, evaluating using fallback-config.");
            args = fallbackArgs.get();
        } else if (out.isPresent()) {
            args = out.get();
        } else {
            throw new Exception("No configuration available to evaluate.");
        }
        return args;
    }

    private Map<String, String> evaluateConfigInternal(EvaluationContext ctx) throws Exception {
        // Block until cache.initConfig has been called (completed inside reinitConfigCache).
        // This guarantees cache.evalConfig never runs on an uninitialized cache.
        if (!cacheReady.isDone()) {
            try {
                cacheReady.get(configTimeout, TimeUnit.MILLISECONDS);
            } catch (TimeoutException e) {
                throw new Exception("Config cache not initialized within timeout (" + configTimeout + "ms).");
            }
        }
        // When experimentation is configured, also block until cache.initExperiments has
        // been called, otherwise evalConfig may apply an empty experiment set and silently
        // fall back to the default config for users that should be bucketed into a variant.
        if (!experimentsReady.isDone()) {
            try {
                experimentsReady.get(experimentationTimeout, TimeUnit.MILLISECONDS);
            } catch (TimeoutException e) {
                throw new Exception("Experiments cache not initialized within timeout (" + experimentationTimeout + "ms).");
            }
        }
        var ctx_ = defaultCtx.isPresent() ? defaultCtx.get().merge(ctx) : ctx;
        var queryData = EvaluationArgs.Companion.buildQueryData(ctx_);
        String targetingKey = ctx_.getTargetingKey();
        return cache.evalConfig(queryData, MergeStrategy.MERGE, null, null, targetingKey);
    }

    private List<String> getApplicableVariantsInternal(EvaluationContext ctx) throws Exception {
        EvaluationArgs args = getEvaluationArgs(ctx);
        var ctx_ = defaultCtx.isPresent() ? defaultCtx.get().merge(ctx) : ctx;
        return args.getApplicableVariants(ctx_, Objects.requireNonNull(getExperimentationArgs(ctx_)));
    }

    private ExperimentationArgs getExperimentationArgs(EvaluationContext ctx) {
        var job = expRefresh.orElse(null);
        var jobGroups = expGroupRefresh.orElse(null);
        var tkey = ctx.getTargetingKey();
        if (tkey != null) {
            log.debug("Targeting-key is: {}", tkey);
            if (job == null || jobGroups == null) {
                log.warn("Attempting to use targeting-key w/o setting up experimentation.");
            } else if (job.getOutput().isEmpty() || jobGroups.getOutput().isEmpty()) {
                log.error("Experimentation data is not available.");
            } else {
                log.debug("Using experimentation output: {}", job.getOutput().get());
                log.debug("Using experimentation group output: {}", jobGroups.getOutput().get());
                return new ExperimentationArgs(job.getOutput().get(), jobGroups.getOutput().get(), tkey);
            }
        }
        return null;
    }

    private void reinitConfigCache() {
        var out = configRefresh.getOutput();
        if (out.isPresent()) {
            var args = out.get();
            try {
                cache.initConfig(
                    args.getDefaultConfig(),
                    args.getContexts(),
                    args.getOverrides(),
                    args.getDimensions()
                );
                cacheReady.complete(null);
                log.debug("Config cache re-initialized");
            } catch (Exception e) {
                log.error("Failed to reinitialize config cache: {}", e.getMessage());
            }
        }
    }

    private void reinitExperimentsCache() {
        if (expRefresh.isPresent() && expGroupRefresh.isPresent()) {
            var exps = expRefresh.get().getOutput();
            var groups = expGroupRefresh.get().getOutput();
            if (exps.isPresent() && groups.isPresent()) {
                try {
                    cache.initExperiments(exps.get(), groups.get());
                    experimentsReady.complete(null);
                    log.debug("Experiments cache re-initialized");
                } catch (Exception e) {
                    log.error("Failed to reinitialize experiments cache: {}", e.getMessage());
                    experimentsReady = new CompletableFuture<>();
                }
            }
        }
    }
}
