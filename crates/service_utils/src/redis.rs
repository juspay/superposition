use derive_more::Deref;
use fred::{
    prelude::{KeysInterface, RedisClient, RedisPool},
    types::{Expiration, RedisValue},
};
use serde::{Serialize, de::DeserializeOwned};
use superposition_macros::unexpected_error;
use superposition_types::{DBConnection, result as superposition};

use crate::{
    db::{PgSchemaConnectionPool, run_query},
    service::types::SchemaName,
};

pub const LAST_MODIFIED_KEY_SUFFIX: &str = "::cac_config::last_modified_at";
pub const CONFIG_VERSION_KEY_SUFFIX: &str = "::cac_config::config_version";
pub const CONFIG_KEY_SUFFIX: &str = "::cac_config";
pub const EXPERIMENTS_LIST_KEY_SUFFIX: &str = "::experiments_list";
pub const EXPERIMENTS_LAST_MODIFIED_KEY_SUFFIX: &str = "::experiments::last_modified_at";
pub const EXPERIMENT_GROUPS_LIST_KEY_SUFFIX: &str = "::experiment_groups_list";
pub const EXPERIMENT_GROUPS_LAST_MODIFIED_KEY_SUFFIX: &str =
    "::experiment_groups::last_modified_at";
pub const EXPERIMENT_CONFIG_LAST_MODIFIED_KEY_SUFFIX: &str =
    "::experiment_config::last_modified_at";

/// The Redis pool together with the TTL that applies to every key we cache.
/// It is built once at startup and derefs to the pool, so commands can be run on it directly.
#[derive(Clone, Deref)]
pub struct RedisCache {
    #[deref]
    pool: RedisPool,
    key_ttl: i64,
}

impl RedisCache {
    /// `key_ttl` is in seconds
    pub fn new(pool: RedisPool, key_ttl: i64) -> Self {
        Self { pool, key_ttl }
    }

    pub fn expiration(&self) -> Expiration {
        Expiration::EX(self.key_ttl)
    }
}

/// Fetch data from Redis if available, else fall back to database call and write back to Redis
/// if redis is disabled read from the database directly
/// the fallback function is expected to return Result<T, diesel::error::Error>
/// You can use move closures to capture variables in the run_query
pub async fn read_through_cache<T>(
    key: String,
    schema_name: &SchemaName,
    redis: &Option<RedisCache>,
    db_pool: &PgSchemaConnectionPool,
    fallback_fn: impl FnOnce(&mut DBConnection) -> superposition::DieselResult<T>,
) -> superposition::Result<T>
where
    T: Serialize + DeserializeOwned,
{
    let Some(cache) = redis else {
        log::trace!("Redis pool not configured, using fallback");
        return run_query(db_pool, fallback_fn);
    };

    let client = cache.next_connected();

    if let Ok(data) = get_data_from_redis(key.clone(), client).await {
        return Ok(data);
    }

    log::info!(
        "Cache miss for schema {}, falling back to DB",
        **schema_name,
    );

    let data = run_query(db_pool, fallback_fn)?;

    // Best-effort writeback — don't fail the request if Redis write fails
    if let Ok(serialized) = serde_json::to_string(&data) {
        let _ = client
            .set::<(), String, String>(
                key,
                serialized,
                Some(cache.expiration()),
                None,
                false,
            )
            .await
            .map_err(|e| log::error!("Failed to write back to Redis: {e}"));
    } else {
        log::error!("Failed to serialize data for Redis writeback");
    }

    Ok(data)
}

pub async fn get_data_from_redis<T>(
    key_name: String,
    client: &RedisClient,
) -> Result<T, String>
where
    T: DeserializeOwned,
{
    use fred::interfaces::MetricsInterface;

    log::debug!("Started redis fetch for config");
    let data = {
        // this block is so that the client connection is dropped
        // before we move on to parsing the config
        let data = client
            .replicas()
            .get::<String, String>(key_name.clone())
            .await
            .map_err(|e| {
                log::error!("Failed to fetch {key_name} from redis: {}", e);
                format!("Failed to fetch {key_name} from redis due to: {}", e)
            })?;
        let metrics = client.take_latency_metrics();
        let network_metrics = client.take_network_latency_metrics();
        log::trace!(
            "Network metrics for data fetch in milliseconds :: max: {}, min: {}, avg: {}; Latency metrics :: max: {}, min: {}, avg: {}",
            network_metrics.max,
            network_metrics.min,
            network_metrics.avg,
            metrics.max,
            metrics.min,
            metrics.avg
        );
        data
    };

    let value = serde_json::from_str::<T>(&data).map_err(|e| {
        log::error!("Failed to parse value from redis: {}", e);
        format!("Failed to parse value from redis due to: {}", e)
    })?;
    Ok(value)
}

pub async fn redis_set_data<T: Send + Into<RedisValue>>(
    cache: &RedisCache,
    key_name: String,
    value: T,
) -> superposition::Result<()> {
    let key = key_name.clone();
    cache
        .set::<(), String, T>(key_name, value, Some(cache.expiration()), None, false)
        .await
        .map_err(|e| {
            log::warn!("Failed to set {} in redis: {}", key, e);
            unexpected_error!("failed to set {} in redis", key)
        })
}

#[cfg(test)]
mod tests {
    use fred::types::RedisConfig;

    use super::*;

    #[test]
    fn cache_expires_keys_after_the_configured_ttl() {
        // the pool is never connected, so no Redis server is needed
        let pool = RedisPool::new(RedisConfig::default(), None, None, None, 1).unwrap();
        let cache = RedisCache::new(pool, 120);

        assert_eq!(cache.expiration(), Expiration::EX(120));
    }
}
