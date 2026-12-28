use std::net::TcpListener;
use std::time::{Duration, Instant};

use open_feature::{
    provider::{FeatureProvider, ProviderStatus},
    EvaluationContext,
};
use superposition_provider::{
    data_source::{file::FileDataSource, http::HttpDataSource},
    AllFeatureProvider, AuthMethod, LocalResolutionProvider, RefreshStrategy,
    SuperpositionAPIProvider, SuperpositionOptions,
};

const REQUEST_TIMEOUT_MS: u64 = 300;

fn hanging_server() -> (TcpListener, SuperpositionOptions) {
    let listener = TcpListener::bind("127.0.0.1:0").unwrap();
    let options = SuperpositionOptions::new(
        format!("http://{}", listener.local_addr().unwrap()),
        AuthMethod::Token("token".to_string()),
        "org".to_string(),
        "workspace".to_string(),
        REQUEST_TIMEOUT_MS,
    )
    .unwrap();
    (listener, options)
}

#[tokio::test]
async fn init_fails_instead_of_hanging_without_a_fallback() {
    let (_server, options) = hanging_server();
    let mut provider = LocalResolutionProvider::new(
        Box::new(HttpDataSource::new(options)),
        None,
        RefreshStrategy::Manual,
    );
    tokio::time::timeout(
        Duration::from_secs(5),
        provider.initialize(&EvaluationContext::default()),
    )
    .await
    .expect("initialize must not hang");
    assert!(matches!(provider.status(), ProviderStatus::Error));
}

#[tokio::test]
async fn initialize_merges_its_context_over_the_init_context() {
    let source = FileDataSource::new("tests/config.toml".into()).unwrap();
    let mut provider =
        LocalResolutionProvider::new(Box::new(source), None, RefreshStrategy::Manual);
    provider
        .init(
            EvaluationContext::default()
                .with_custom_field("name", "karbik")
                .with_custom_field("city", "Boston"),
        )
        .await
        .unwrap();
    provider
        .initialize(&EvaluationContext::default().with_custom_field("city", "Berlin"))
        .await;

    let features = provider
        .resolve_all_features(EvaluationContext::default())
        .await
        .unwrap();
    assert_eq!(features["price"], 1);
    assert_eq!(features["currency"], "Euro");
}

#[tokio::test]
async fn remote_resolve_is_bounded_by_the_request_timeout() {
    let (_server, options) = hanging_server();
    let mut provider = SuperpositionAPIProvider::new(options);
    provider.initialize(&EvaluationContext::default()).await;

    let started = Instant::now();
    let result = tokio::time::timeout(
        Duration::from_secs(5),
        provider.resolve_all_features(EvaluationContext::default()),
    )
    .await
    .expect("resolve must not hang");
    assert!(result.is_err());
    assert!(started.elapsed() >= Duration::from_millis(REQUEST_TIMEOUT_MS));
}
