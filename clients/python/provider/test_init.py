"""Initialization, shutdown and the request timeout.

Run standalone: python test_init.py
"""

import asyncio
import socket
import time
from contextlib import contextmanager
from pathlib import Path
from tempfile import TemporaryDirectory

from openfeature import api
from openfeature.evaluation_context import EvaluationContext
from openfeature.provider import ProviderStatus

from superposition_provider.file_data_source import FileDataSource
from superposition_provider.http_data_source import HttpDataSource
from superposition_provider.local_provider import LocalResolutionProvider
from superposition_provider.remote_provider import SuperpositionAPIProvider
from superposition_provider.types import (
    ManualStrategy,
    PollingStrategy,
    SuperpositionOptions,
    TokenAuth,
)

REQUEST_TIMEOUT_MS = 300
UPPER_BOUND_S = 0.8


@contextmanager
def _hanging_server():
    with socket.create_server(("127.0.0.1", 0)) as server:
        yield SuperpositionOptions(
            endpoint=f"http://127.0.0.1:{server.getsockname()[1]}",
            auth=TokenAuth("token"),
            org_id="org",
            workspace_id="workspace",
            request_timeout_milliseconds=REQUEST_TIMEOUT_MS,
        )


def test_init_fails_instead_of_hanging_without_a_fallback():
    async def run(options):
        provider = LocalResolutionProvider(
            HttpDataSource(options), refresh_strategy=ManualStrategy()
        )
        started = time.monotonic()
        try:
            await provider.init(EvaluationContext())
            raise AssertionError("init must fail")
        except AssertionError:
            raise
        except Exception:
            pass
        assert time.monotonic() - started < UPPER_BOUND_S
        assert provider.get_status() == ProviderStatus.ERROR

    with _hanging_server() as options:
        asyncio.run(run(options))


def test_remote_resolve_is_bounded_by_the_request_timeout():
    async def run(options):
        provider = SuperpositionAPIProvider(options)
        provider.initialize(EvaluationContext())
        started = time.monotonic()
        try:
            await provider.resolve_all_features_async(EvaluationContext())
            raise AssertionError("resolve must fail")
        except AssertionError:
            raise
        except Exception:
            pass
        assert REQUEST_TIMEOUT_MS / 1000 * 0.9 <= time.monotonic() - started < UPPER_BOUND_S

    with _hanging_server() as options:
        asyncio.run(run(options))


@contextmanager
def _file_provider():
    with TemporaryDirectory() as directory:
        path = Path(directory) / "config.toml"
        path.write_text(
            '[default-configs]\ncurrency = { value = "EUR", schema = { type = "string" } }\n'
            "[dimensions]\n"
        )
        source = FileDataSource(str(path))
        source.closed = False

        async def close():
            source.closed = True

        source.close = close
        yield LocalResolutionProvider(
            source, refresh_strategy=PollingStrategy(interval_milliseconds=60_000)
        )


def test_set_provider_reports_an_error_without_init():
    with _file_provider() as provider:
        api.set_provider(provider)
        assert api.get_client().get_provider_status() == ProviderStatus.ERROR


def test_set_provider_merges_the_global_context_over_the_init_context():
    async def run(provider):
        await provider.init(
            EvaluationContext("init-user", {"city": "Berlin", "os": "ios"})
        )
        api.set_provider(provider)
        assert provider.global_context == EvaluationContext(
            "init-user", {"city": "Berlin", "os": "ios"}
        )

        api.set_evaluation_context(EvaluationContext(attributes={"os": "android"}))
        try:
            api.set_provider(provider, "other")
        finally:
            api.set_evaluation_context(EvaluationContext())
        assert provider.global_context == EvaluationContext(
            "init-user", {"city": "Berlin", "os": "android"}
        )
        await provider.close_provider()

    with _file_provider() as provider:
        asyncio.run(run(provider))


def test_api_shutdown_stops_polling_and_closes_sources():
    async def run(provider):
        await provider.init(EvaluationContext())
        api.set_provider(provider)
        client = api.get_client()
        assert client.get_provider_status() == ProviderStatus.READY
        assert client.get_string_value("currency", "USD") == "EUR"

        polling = provider._background_task
        api.shutdown()
        await asyncio.wait([polling], timeout=1)
        assert polling.cancelled() or polling.done()
        await provider._closing_task
        assert provider.primary_source.closed
        assert provider.get_status() == ProviderStatus.NOT_READY

    with _file_provider() as provider:
        asyncio.run(run(provider))


def test_shutdown_closes_sources_without_a_running_loop():
    with _file_provider() as provider:
        provider.shutdown()
        assert provider.primary_source.closed


if __name__ == "__main__":
    cases = [v for k, v in sorted(globals().items()) if k.startswith("test_")]
    for case in cases:
        case()
        print(f"ok  {case.__name__}")
    print(f"\n{len(cases)} passed")
