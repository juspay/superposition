package io.juspay.superposition.openfeature.provider;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import dev.openfeature.sdk.ImmutableContext;
import dev.openfeature.sdk.ProviderState;
import io.juspay.superposition.openfeature.data_source.HttpDataSource;
import io.juspay.superposition.openfeature.error.SuperpositionError;
import io.juspay.superposition.openfeature.options.AuthMethod;
import io.juspay.superposition.openfeature.options.RefreshStrategy;
import io.juspay.superposition.openfeature.options.SuperpositionOptions;
import java.net.InetAddress;
import java.net.ServerSocket;
import java.util.Optional;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

/** Initialization and remote resolves are bounded by the request timeout. */
class InitTest {

    private static final long REQUEST_TIMEOUT_MS = 300;

    private ServerSocket hangingServer;
    private SuperpositionOptions options;

    @BeforeEach
    void setUp() throws Exception {
        hangingServer = new ServerSocket(0, 50, InetAddress.getByName("127.0.0.1"));
        options = new SuperpositionOptions(
            "http://127.0.0.1:" + hangingServer.getLocalPort(),
            new AuthMethod.Token("token"),
            "org",
            "workspace",
            REQUEST_TIMEOUT_MS);
    }

    @AfterEach
    void tearDown() throws Exception {
        hangingServer.close();
    }

    @Test
    void initFailsInsteadOfHangingWithoutAFallback() {
        LocalResolutionProvider provider = new LocalResolutionProvider(
            new HttpDataSource(options), Optional.empty(), RefreshStrategy.Manual.INSTANCE);

        long startedAt = System.nanoTime();
        assertThrows(SuperpositionError.class, () -> provider.initialize(new ImmutableContext()));
        assertTrue(elapsedMs(startedAt) < 5_000);
        assertEquals(ProviderState.ERROR, provider.getState());
    }

    @Test
    void remoteResolveIsBoundedByTheRequestTimeout() {
        SuperpositionAPIProvider provider = new SuperpositionAPIProvider(options);
        provider.initialize(new ImmutableContext());

        long startedAt = System.nanoTime();
        assertThrows(SuperpositionError.class,
            () -> provider.resolveAllFeatures(new ImmutableContext()));
        long elapsed = elapsedMs(startedAt);
        assertTrue(elapsed >= REQUEST_TIMEOUT_MS * 9 / 10 && elapsed < 5_000, elapsed + "ms");
    }

    private static long elapsedMs(long startedAt) {
        return (System.nanoTime() - startedAt) / 1_000_000;
    }
}
