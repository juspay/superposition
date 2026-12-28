import path from "path";
import os from "os";
import fs from "fs";
import koffi from "koffi";
import { fileURLToPath } from "url";
import { Buffer } from "buffer";

const ERROR_BUFFER_SIZE = 2048;

export enum MarkupFormat {
    TOML = "TOML",
    JSON = "JSON",
}

export interface Context {
    id: string;
    condition: Record<string, any>;
    priority: number;
    weight: number;
    override_with_keys: string[];
}

export type DimensionType =
    | { REGULAR: Record<string, never> }
    | { LOCAL_COHORT: string }
    | { REMOTE_COHORT: string };

export interface DimensionInfo {
    schema: Record<string, any>;
    position: number;
    dimension_type: DimensionType;
    dependency_graph: Record<string, any>;
    value_compute_function_name?: string;
    description?: string;
}

export interface Config {
    default_configs: Record<string, any>;
    contexts: Context[];
    overrides: Record<string, Record<string, any>>;
    dimensions: Record<string, DimensionInfo>;
}

export interface Variant {
    id: string;
    variant_type: "CONTROL" | "EXPERIMENTAL";
    context_id?: string;
    override_id?: string;
    overrides: Record<string, string>;
}

export interface FfiExperiment {
    id: string;
    context: Record<string, string>;
    variants: Variant[];
    traffic_percentage: number;
    status: "CREATED" | "INPROGRESS" | "CONCLUDED" | "PAUSED" | "DISCARDED";
}

export interface Bucket {
    variant_id: string;
    experiment_id: string;
}

export interface FfiExperimentGroup {
    id: string;
    context: Record<string, string>;
    traffic_percentage: number;
    member_experiment_ids: string[];
    group_type: "SYSTEM_GENERATED" | "USER_CREATED";
    buckets: Bucket[];
}

export interface ExperimentConfig {
    experiments: FfiExperiment[];
    experiment_groups: FfiExperimentGroup[];
}

export interface ResolverLogger {
    debug(...args: unknown[]): void;
}
let ownedStrTypeRegistered = false;

export class NativeResolver {
    private lib: any;
    private isAvailable: boolean = false;

    constructor(libPath?: string) {
        try {
            this.lib = koffi.load(libPath || this.getDefaultLibPath());

            this.lib.core_free_string = this.lib.func(
                "void core_free_string(char*)",
            );

            if (!ownedStrTypeRegistered) {
                koffi.disposable("OwnedStr", "str", this.lib.core_free_string);
                ownedStrTypeRegistered = true;
            }

            this.lib.core_get_resolved_config = this.lib.func(
                "OwnedStr core_get_resolved_config(const char*, const char*, const char*, const char*, const char*, const char*, const char*, const char*, const char*, const char*, size_t)",
            );
            this.lib.core_get_applicable_variants = this.lib.func(
                "OwnedStr core_get_applicable_variants(const char*, const char*, const char*, const char*, const char*, const char*, const char*, char*, size_t)",
            );
            this.lib.core_test_connection = this.lib.func(
                "int core_test_connection()",
            );
            this.lib.core_parse_config_file_with_filters = this.lib.func(
                "OwnedStr core_parse_config_file_with_filters(const char*, const char*, const OwnedStr, const char*, const char*, char*, size_t)",
            );
            this.lib.core_provider_cache_new = this.lib.func(
                "void* core_provider_cache_new()",
            );
            this.lib.core_provider_cache_free = this.lib.func(
                "void core_provider_cache_free(void*)",
            );
            this.lib.core_provider_cache_init_config = this.lib.func(
                "void core_provider_cache_init_config(void*, const char*, const char*, const char*, const char*, char*, size_t)",
            );
            this.lib.core_provider_cache_init_experiments = this.lib.func(
                "void core_provider_cache_init_experiments(void*, const char*, const char*, char*, size_t)",
            );
            this.lib.core_provider_cache_eval_config = this.lib.func(
                "OwnedStr core_provider_cache_eval_config(void*, const char*, const char*, const char*, const char*, const char*, char*, size_t)",
            );
            this.lib.core_provider_cache_filter_config = this.lib.func(
                "OwnedStr core_provider_cache_filter_config(void*, const char*, const char*, const char*, char*, size_t)",
            );
            this.lib.core_provider_cache_filter_experiment_config = this.lib.func(
                "OwnedStr core_provider_cache_filter_experiment_config(void*, const char*, const char*, const char*, bool, char*, size_t)",
            );
            this.lib.core_provider_cache_get_applicable_variants = this.lib.func(
                "OwnedStr core_provider_cache_get_applicable_variants(void*, const char*, const char*, const char*, const char*, char*, size_t)",
            );

            this.isAvailable = true;
        } catch (error) {
            console.warn(
                "Native resolver library not available, falling back to JavaScript implementation:",
                error,
            );
            this.isAvailable = false;
        }
    }

    isNativeAvailable(): boolean {
        return this.isAvailable;
    }

    resolveConfig(
        defaultConfigs: Record<string, any>,
        contexts: any[],
        overrides: Record<string, Record<string, any>>,
        dimensions: Record<string, Record<string, any>>,
        queryData: Record<string, any>,
        mergeStrategy: "merge" | "replace" = "merge",
        filterPrefixes?: string[],
        filterExcludePrefixes?: string[],
        experimentation?: any,
        logger?: ResolverLogger,
    ): Record<string, any> {
        if (!this.isAvailable) {
            throw new Error(
                "Native resolver is not available. Please ensure the native library is built and accessible.",
            );
        }

        // Input validation
        if (!contexts) {
            throw new Error("contexts parameter is required");
        }
        if (!overrides) {
            throw new Error("overrides parameter is required");
        }
        if (!dimensions) {
            throw new Error("dimensions parameter is required");
        }
        if (!queryData) {
            throw new Error("queryData parameter is required");
        }
        if (!mergeStrategy) {
            throw new Error("mergeStrategy parameter is required");
        }

        const defaultConfigsJson = JSON.stringify(defaultConfigs || {});
        const contextsJson = JSON.stringify(contexts);
        const overridesJson = JSON.stringify(overrides);
        const dimensionsJson = JSON.stringify(dimensions);
        const queryDataJson = JSON.stringify(queryData);
        const filterPrefixesJson =
            filterPrefixes && filterPrefixes.length > 0
                ? JSON.stringify(filterPrefixes)
                : null;
        const filterExcludePrefixesJson =
            filterExcludePrefixes && filterExcludePrefixes.length > 0
                ? JSON.stringify(filterExcludePrefixes)
                : null;
        const experimentationJson = experimentation
            ? JSON.stringify(experimentation)
            : null;

        logger?.debug("Calling FFI with parameters", {
            defaultConfigs,
            contextsLength: contextsJson.length,
            overridesLength: overridesJson.length,
            dimensionsLength: dimensionsJson.length,
            queryData: queryDataJson,
            mergeStrategy,
            filterPrefixes,
            experimentCount: experimentation?.experiments?.length,
            experimentGroupCount: experimentation?.experiment_groups?.length,
            targetingKey: experimentation?.targetingKey,
        });

        if (
            !defaultConfigsJson ||
            defaultConfigsJson === "null" ||
            defaultConfigsJson === "undefined"
        ) {
            throw new Error("defaultConfigs serialization failed");
        }
        if (
            !contextsJson ||
            contextsJson === "null" ||
            contextsJson === "undefined"
        ) {
            throw new Error("contexts serialization failed");
        }
        if (
            !overridesJson ||
            overridesJson === "null" ||
            overridesJson === "undefined"
        ) {
            throw new Error("overrides serialization failed");
        }
        if (
            !dimensionsJson ||
            dimensionsJson === "null" ||
            dimensionsJson === "undefined"
        ) {
            throw new Error("dimensions serialization failed");
        }
        if (
            !queryDataJson ||
            queryDataJson === "null" ||
            queryDataJson === "undefined"
        ) {
            throw new Error("queryData serialization failed");
        }

        const ebuf = Buffer.alloc(ERROR_BUFFER_SIZE);
        const result = this.lib.core_get_resolved_config(
            defaultConfigsJson,
            contextsJson,
            overridesJson,
            dimensionsJson,
            queryDataJson,
            mergeStrategy,
            filterPrefixesJson,
            filterExcludePrefixesJson,
            experimentationJson,
            ebuf,
            ebuf.length,
        );

        console.log("🔧 FFI call completed, result:", result);

        const err = ebuf.toString("utf8").split("\0")[0];
        if (err.length !== 0) {
            this.throwFFIError(err);
        }

        const configStr = result;

        try {
            return JSON.parse(configStr);
        } catch (parseError) {
            console.error("Failed to parse config result:", parseError);
            console.error("Raw result string:", configStr);
            throw new Error(
                `Failed to parse config evaluation result: ${parseError}`,
            );
        }
    }

    getApplicableVariants(
        experiments: any[],
        experiment_groups: any[],
        dimensions: Record<string, Record<string, any>>,
        userContext: Record<string, any>,
        identifier: string,
        filterPrefixes: string[] = [],
        filterExcludePrefixes: string[] = [],
    ): string[] {
        if (!this.isAvailable) {
            throw new Error(
                "Native resolver is not available. Please ensure the native library is built and accessible.",
            );
        }

        if (!experiments) {
            throw new Error("experiments parameter is required");
        }
        if (!userContext) {
            throw new Error("userContext parameter is required");
        }

        const experimentsJson = JSON.stringify(experiments);
        const experimentGroupsJson = JSON.stringify(experiment_groups);
        const userContextJson = JSON.stringify(userContext);
        const dimensionsJson = JSON.stringify(dimensions);
        const filterPrefixesJson =
            filterPrefixes.length > 0 ? JSON.stringify(filterPrefixes) : null;
        const filterExcludePrefixesJson =
            filterExcludePrefixes.length > 0
                ? JSON.stringify(filterExcludePrefixes)
                : null;

        console.log("Calling FFI getApplicableVariants with parameters:");
        console.log("  experiments:", experiments.length);
        console.log("  experimentGroups:", experiment_groups.length);
        console.log("  userContext:", userContext);
        console.log("  identifier:", identifier);
        console.log("  filterPrefixes:", filterPrefixes);
        console.log("  filterExcludePrefixes:", filterExcludePrefixes);

        const ebuf = Buffer.alloc(ERROR_BUFFER_SIZE);
        const result = this.lib.core_get_applicable_variants(
            experimentsJson,
            experimentGroupsJson,
            dimensionsJson,
            userContextJson,
            identifier,
            filterPrefixesJson,
            filterExcludePrefixesJson,
            ebuf,
            ebuf.length,
        );

        console.log(
            "FFI getApplicableVariants call completed, result:",
            result,
        );

        const err = ebuf.toString("utf8").split("\0")[0];
        if (err.length !== 0) {
            this.throwFFIError(err);
        }

        const resultStr = result;

        try {
            return JSON.parse(resultStr);
        } catch (parseError) {
            console.error("Failed to parse variants result:", parseError);
            console.error("Raw result string:", resultStr);
            throw new Error(
                `Failed to parse variants evaluation result: ${parseError}`,
            );
        }
    }

    /**
     * Parse configuration into structured format matching the Config type
     *
     * @param content - Configuration string
     * @param format - Format of the configuration
     * @param dimensions - Dimensions data for parsing
     * @param filterPrefixes - Optional array of prefixes to filter contexts
     * @param filterExcludePrefixes - Optional array of prefixes to exclude contexts
     * @returns Parsed Config object with contexts, overrides, default_configs, dimensions
     * @throws Error if parsing fails
     */
    parseConfigFileWithFilters(
        content: string,
        format: MarkupFormat,
        dimensions: Record<string, Record<string, any>> = {},
        filterPrefixes: string[] = [],
        filterExcludePrefixes: string[] = [],
    ): {
        contexts: any[];
        overrides: Record<string, Record<string, any>>;
        default_configs: Record<string, any>;
        dimensions: Record<string, any>;
    } {
        if (!this.isAvailable) {
            throw new Error(
                "Native resolver is not available. Please ensure the native library is built and accessible.",
            );
        }

        if (typeof content !== "string") {
            throw new TypeError("tomlContent must be a string");
        }

        // Allocate error buffer (matching the Rust implementation)
        const errorBuffer = Buffer.alloc(ERROR_BUFFER_SIZE);

        // Call the C function
        const resultJson = this.lib.core_parse_config_file_with_filters(
            content,
            format,
            Object.keys(dimensions).length > 0
                ? JSON.stringify(dimensions)
                : null,
            filterPrefixes.length > 0 ? JSON.stringify(filterPrefixes) : null,
            filterExcludePrefixes.length > 0
                ? JSON.stringify(filterExcludePrefixes)
                : null,
            errorBuffer,
            errorBuffer.length,
        );

        // Check for errors
        if (!resultJson) {
            // Read error message from buffer
            const nullTermIndex = errorBuffer.indexOf(0);
            const errorMsg = errorBuffer.toString(
                "utf8",
                0,
                nullTermIndex > 0 ? nullTermIndex : errorBuffer.length,
            );
            throw new Error(`TOML parsing failed: ${errorMsg}`);
        }

        const configStr = resultJson;

        // Parse the JSON result
        try {
            const result = JSON.parse(configStr);
            return result;
        } catch (parseError) {
            console.error("Failed to parse TOML result:", parseError);
            console.error("Raw result string:", configStr);
            throw new Error(`Failed to parse TOML result: ${parseError}`);
        }
    }

    /**
     * Get the path to the native library.
     * Uses the same approach as Java and Python - looks for GitHub artifacts first,
     * then falls back to local build.
     */
    private getDefaultLibPath(): string {
        const platform = os.platform();
        const arch = os.arch();

        let filename: string;
        let extension: string;

        // Determine file extension based on platform
        if (platform === "win32" && arch === "x64") {
            extension = "x86_64-pc-windows-msvc.dll";
        } else if (platform === "darwin" && arch === "arm64") {
            extension = "aarch64-apple-darwin.dylib";
        } else if (platform === "darwin" && arch === "x64") {
            extension = "x86_64-apple-darwin.dylib";
        } else {
            extension = "x86_64-unknown-linux-gnu.so";
        }

        filename = `libsuperposition_core-${extension}`;

        const dirname = path.dirname(fileURLToPath(import.meta.url));

        const packageRootPath = path.resolve(dirname, "..", filename);
        if (this.fileExists(packageRootPath)) {
            console.log(
                `Using native library from package root: ${packageRootPath}`,
            );
            return packageRootPath;
        }

        // 1. First try to load from package's native-lib directory (GitHub artifacts)
        const packageNativeLibPath = path.resolve(
            dirname,
            "native-lib",
            filename,
        );
        if (this.fileExists(packageNativeLibPath)) {
            console.log(
                `Using native library from package: ${packageNativeLibPath}`,
            );
            return packageNativeLibPath;
        }

        const packageNative2LibPath = path.resolve(
            dirname,
            "..",
            "native-lib",
            filename,
        );
        if (this.fileExists(packageNative2LibPath)) {
            console.log(
                `Using native library from package: ${packageNative2LibPath}`,
            );
            return packageNative2LibPath;
        }

        // 2. Try platform-specific subdirectory in native-lib
        const platformDir = `${platform}-${arch}`;
        const platformSpecificPath = path.resolve(
            dirname,
            "..",
            "native-lib",
            platformDir,
            filename,
        );
        if (this.fileExists(platformSpecificPath)) {
            console.log(
                `Using platform-specific native library: ${platformSpecificPath}`,
            );
            return platformSpecificPath;
        }

        // 3. Fall back to local build (relative to repository root)
        const localBuildPath = path.resolve(
            dirname,
            "..",
            "..",
            "..",
            "..",
            "target",
            "release",
            filename,
        );
        if (this.fileExists(localBuildPath)) {
            console.log(`Using local build: ${localBuildPath}`);
            return localBuildPath;
        }

        // 4. Try simple library name format (libsuperposition_core.dylib/so/dll)
        let simpleLibName: string;
        if (platform === "win32") {
            simpleLibName = "superposition_core.dll";
        } else if (platform === "darwin") {
            simpleLibName = "libsuperposition_core.dylib";
        } else {
            simpleLibName = "libsuperposition_core.so";
        }

        // 5. Final fallback - assume it's in the system path
        console.warn(
            `Native library not found in expected locations, trying: ${filename}`,
        );
        return filename;
    }

    private fileExists(filePath: string): boolean {
        try {
            return fs.existsSync(filePath);
        } catch {
            console.trace(`Binary not found for path ${filePath}`);
            return false;
        }
    }

    createProviderCache() {
        if (!this.isAvailable) {
            throw new Error("Native resolver is not available.");
        }
        const handle = this.lib.core_provider_cache_new();
        if (!handle) {
            throw new Error("core_provider_cache_new returned null");
        }
        const lib = this.lib;
        return {
            initConfig(
                defaultConfigs: Record<string, any>,
                contexts: any[],
                overrides: Record<string, any>,
                dimensions: Record<string, any>,
            ): void {
                const ebuf = Buffer.alloc(ERROR_BUFFER_SIZE);
                lib.core_provider_cache_init_config(
                    handle,
                    JSON.stringify(defaultConfigs || {}),
                    JSON.stringify(contexts || []),
                    JSON.stringify(overrides || {}),
                    JSON.stringify(dimensions || {}),
                    ebuf,
                    ebuf.length,
                );
                const err = ebuf.toString("utf8").split("\0")[0];
                if (err.length !== 0) throw new Error("ffi: " + err);
            },
            initExperiments(experiments: any[], experimentGroups: any[]): void {
                const ebuf = Buffer.alloc(ERROR_BUFFER_SIZE);
                lib.core_provider_cache_init_experiments(
                    handle,
                    JSON.stringify(experiments || []),
                    JSON.stringify(experimentGroups || []),
                    ebuf,
                    ebuf.length,
                );
                const err = ebuf.toString("utf8").split("\0")[0];
                if (err.length !== 0) throw new Error("ffi: " + err);
            },
            evalConfig(
                queryData: Record<string, any>,
                mergeStrategy: string = "merge",
                filterPrefixes?: string[],
                filterExcludePrefixes?: string[],
                targetingKey?: string | null,
            ): Record<string, any> {
                const ebuf = Buffer.alloc(ERROR_BUFFER_SIZE);
                const filterPrefixesJson =
                    filterPrefixes && filterPrefixes.length > 0
                        ? JSON.stringify(filterPrefixes)
                        : null;
                const filterExcludePrefixesJson =
                    filterExcludePrefixes && filterExcludePrefixes.length > 0
                        ? JSON.stringify(filterExcludePrefixes)
                        : null;
                const result = lib.core_provider_cache_eval_config(
                    handle,
                    JSON.stringify(queryData || {}),
                    mergeStrategy,
                    filterPrefixesJson,
                    filterExcludePrefixesJson,
                    targetingKey || null,
                    ebuf,
                    ebuf.length,
                );
                const err = ebuf.toString("utf8").split("\0")[0];
                if (err.length !== 0) throw new Error("ffi: " + err);
                return JSON.parse(result);
            },
            filterConfig(
                dimensionData?: Record<string, any>,
                filterPrefixes?: string[],
                filterExcludePrefixes?: string[],
            ): any {
                const ebuf = Buffer.alloc(ERROR_BUFFER_SIZE);
                const dimensionDataJson =
                    dimensionData && Object.keys(dimensionData).length > 0
                        ? JSON.stringify(dimensionData)
                        : null;
                const filterPrefixesJson =
                    filterPrefixes && filterPrefixes.length > 0
                        ? JSON.stringify(filterPrefixes)
                        : null;
                const filterExcludePrefixesJson =
                    filterExcludePrefixes && filterExcludePrefixes.length > 0
                        ? JSON.stringify(filterExcludePrefixes)
                        : null;
                const result = lib.core_provider_cache_filter_config(
                    handle,
                    dimensionDataJson,
                    filterPrefixesJson,
                    filterExcludePrefixesJson,
                    ebuf,
                    ebuf.length,
                );
                const err = ebuf.toString("utf8").split("\0")[0];
                if (err.length !== 0) throw new Error("ffi: " + err);
                return JSON.parse(result);
            },
            filterExperiment(
                dimensionData?: Record<string, any>,
                filterPrefixes?: string[],
                filterExcludePrefixes?: string[],
                partialApply: boolean = false,
            ): any {
                const ebuf = Buffer.alloc(ERROR_BUFFER_SIZE);
                const dimensionDataJson =
                    dimensionData && Object.keys(dimensionData).length > 0
                        ? JSON.stringify(dimensionData)
                        : null;
                const filterPrefixesJson =
                    filterPrefixes && filterPrefixes.length > 0
                        ? JSON.stringify(filterPrefixes)
                        : null;
                const filterExcludePrefixesJson =
                    filterExcludePrefixes && filterExcludePrefixes.length > 0
                        ? JSON.stringify(filterExcludePrefixes)
                        : null;
                const result = lib.core_provider_cache_filter_experiment_config(
                    handle,
                    dimensionDataJson,
                    filterPrefixesJson,
                    filterExcludePrefixesJson,
                    partialApply,
                    ebuf,
                    ebuf.length,
                );
                const err = ebuf.toString("utf8").split("\0")[0];
                if (err.length !== 0) throw new Error("ffi: " + err);
                return JSON.parse(result);
            },
            getApplicableVariants(
                dimensionData?: Record<string, any>,
                filterPrefixes?: string[],
                filterExcludePrefixes?: string[],
                targetingKey?: string | null,
            ): string[] {
                const ebuf = Buffer.alloc(ERROR_BUFFER_SIZE);
                const dimensionDataJson =
                    dimensionData && Object.keys(dimensionData).length > 0
                        ? JSON.stringify(dimensionData)
                        : null;
                const filterPrefixesJson =
                    filterPrefixes && filterPrefixes.length > 0
                        ? JSON.stringify(filterPrefixes)
                        : null;
                const filterExcludePrefixesJson =
                    filterExcludePrefixes && filterExcludePrefixes.length > 0
                        ? JSON.stringify(filterExcludePrefixes)
                        : null;
                const result = lib.core_provider_cache_get_applicable_variants(
                    handle,
                    dimensionDataJson,
                    filterPrefixesJson,
                    filterExcludePrefixesJson,
                    targetingKey || null,
                    ebuf,
                    ebuf.length,
                );
                const err = ebuf.toString("utf8").split("\0")[0];
                if (err.length !== 0) throw new Error("ffi: " + err);
                return JSON.parse(result);
            },
            free(): void {
                lib.core_provider_cache_free(handle);
            },
        };
    }

    private throwFFIError(err: String): never {
        throw new Error("ffi: " + err);
    }
}

/**
 * The provider-cache handle returned by {@link NativeResolver.createProviderCache}.
 * Derived from the factory's return so the two never drift.
 */
export type ProviderCache = ReturnType<NativeResolver["createProviderCache"]>;
