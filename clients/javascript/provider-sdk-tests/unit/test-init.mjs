/**
 * Initialization and remote resolves are bounded by the request timeout.
 *
 * Run standalone (from clients/javascript/provider-sdk-tests): node unit/test-init.mjs
 */

import assert from "node:assert";
import net from "node:net";
import { ProviderStatus } from "@openfeature/server-sdk";
import {
    AuthMethod,
    HttpDataSource,
    LocalResolutionProvider,
    RefreshStrategy,
    SuperpositionAPIProvider,
} from "superposition-provider";

const REQUEST_TIMEOUT_MS = 300;
const UPPER_BOUND_MS = 800;

async function withHangingServer(run) {
    const sockets = new Set();
    const server = net.createServer((socket) => {
        sockets.add(socket);
        socket.on("error", () => {});
        socket.resume();
    });
    await new Promise((resolve) => server.listen(0, "127.0.0.1", resolve));
    try {
        await run({
            endpoint: `http://127.0.0.1:${server.address().port}`,
            auth: AuthMethod.token("token"),
            orgId: "org",
            workspaceId: "workspace",
            requestTimeoutMilliseconds: REQUEST_TIMEOUT_MS,
        });
    } finally {
        sockets.forEach((socket) => socket.destroy());
        await new Promise((resolve) => server.close(resolve));
    }
}

async function test_init_fails_instead_of_hanging_without_a_fallback() {
    await withHangingServer(async (options) => {
        const provider = new LocalResolutionProvider(
            new HttpDataSource(options),
            undefined,
            RefreshStrategy.manual(),
        );
        const started = performance.now();
        await assert.rejects(provider.initialize({}));
        assert.ok(performance.now() - started < UPPER_BOUND_MS);
        assert.strictEqual(provider.status, ProviderStatus.ERROR);
    });
}

async function test_remote_resolve_is_bounded_by_the_request_timeout() {
    await withHangingServer(async (options) => {
        const provider = new SuperpositionAPIProvider(options);
        await provider.initialize({});
        const started = performance.now();
        await assert.rejects(provider.resolveAllFeatures({}));
        const elapsed = performance.now() - started;
        assert.ok(elapsed >= REQUEST_TIMEOUT_MS * 0.9 && elapsed < UPPER_BOUND_MS, `${elapsed}ms`);
        await provider.shutdown();
    });
}

const CASES = [
    test_init_fails_instead_of_hanging_without_a_fallback,
    test_remote_resolve_is_bounded_by_the_request_timeout,
];

for (const c of CASES) {
    try {
        await c();
        console.log(`ok  ${c.name}`);
    } catch (e) {
        console.error(`FAIL ${c.name}:`, e && e.stack ? e.stack : e);
        process.exitCode = 1;
    }
}
if (!process.exitCode) {
    console.log(`\n${CASES.length} passed`);
}
