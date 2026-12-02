mod handlers;

use std::collections::{HashMap, HashSet};

use casbin::{
    CoreApi, DefaultModel, Enforcer, MgmtApi, function_map::OperatorFunction,
    rhai::Dynamic,
};
use chrono::{DateTime, Utc};
use diesel_adapter::DieselAdapter;
use futures_util::future::LocalBoxFuture;
use superposition_macros::unexpected_error;
use superposition_types::{
    Resource, User, api::authz::ResourceActionType, result as superposition,
};
use tokio::sync::RwLock;

use crate::{
    db::utils::get_database_url,
    helpers::{get_from_env_or_default, get_from_env_unsafe},
    kms::SecretProviderClient,
    middlewares::auth_z::AuthZDomain,
    service::types::AppEnv,
};

use super::authorization::Authorizer;

pub use handlers::{admin_endpoints, org_endpoints, workspace_endpoints};

// based on this condition: (r.dom == p.dom || p.dom == "*" || globMatch(r.dom, p.dom))
fn domain_matcher(request_domain: &str, policy_domain: &str) -> bool {
    // Exact match or wildcard match (*) or glob pattern match (o1_*)
    request_domain == policy_domain // exact match
        || policy_domain == "*" // full wildcard match
    || (policy_domain.ends_with('*') // glob pattern match
        && request_domain.starts_with(&policy_domain[..policy_domain.len() - 1]))
}

fn org_domain(domain: Dynamic) -> Dynamic {
    match domain.into_immutable_string() {
        Ok(d) => match d.split_once('_') {
            Some((org, _)) => format!("{org}_*").into(),
            None => d.into(),
        },
        Err(_) => Dynamic::UNIT,
    }
}

fn register_functions(enforcer: &mut Enforcer) {
    enforcer.add_function("orgDomain", OperatorFunction::Arg1(org_domain));
}

pub struct CasbinPolicyEngine {
    enforcer: RwLock<Enforcer>,
    last_policy_load_time: RwLock<DateTime<Utc>>,
    policy_refresh_interval: u64,
}

impl CasbinPolicyEngine {
    /// Acquire an exclusive lock on the enforcer with automatic refresh check.
    /// Returns the enforcer for mutation while ensuring policies are fresh.
    pub async fn enforcer_mut<T, F>(&self, f: F) -> superposition::Result<T>
    where
        F: AsyncFnOnce(&mut Enforcer) -> superposition::Result<T>,
    {
        let mut enforcer = self.enforcer.write().await;

        // Check if refresh is needed while holding the write lock
        let now = Utc::now();
        let last_load_time = self.last_policy_load_time.read().await;
        let needs_refresh = now.signed_duration_since(*last_load_time).num_seconds()
            >= self.policy_refresh_interval as i64;
        drop(last_load_time);

        if needs_refresh {
            enforcer.load_policy().await.map_err(|e| {
                unexpected_error!("Failed to refresh Casbin policies: {}", e)
            })?;

            let mut last_load_time = self.last_policy_load_time.write().await;
            *last_load_time = Utc::now();
        }

        let resp = f(&mut enforcer).await?;

        // The closure has already mutated the in-memory model, so a rejected
        // write has to be undone by reloading, or readers would act on a change
        // the database never accepted.
        if let Err(e) = enforcer.save_policy().await {
            if let Err(reload_err) = enforcer.load_policy().await {
                log::error!(
                    "Failed to reload Casbin policies after a failed save, in-memory policy may be stale: {reload_err}"
                );
            }

            return Err(unexpected_error!("Failed to save Casbin policies: {}", e));
        }

        Ok(resp)
    }

    pub async fn enforcer<T, F>(&self, f: F) -> Result<T, String>
    where
        F: AsyncFnOnce(&Enforcer) -> Result<T, String>,
    {
        let needs_refresh = {
            let now = Utc::now();
            let last_load_time = self.last_policy_load_time.read().await;
            now.signed_duration_since(*last_load_time).num_seconds()
                >= self.policy_refresh_interval as i64
        };

        if needs_refresh {
            let mut enforcer = self.enforcer.write().await;

            enforcer.load_policy().await.map_err(|e| {
                log::error!("Failed to refresh Casbin policies: {}", e);
                e.to_string()
            })?;

            {
                let mut last_load_time = self.last_policy_load_time.write().await;
                *last_load_time = Utc::now();
            }

            f(&enforcer).await
        } else {
            let enforcer = self.enforcer.read().await;
            f(&enforcer).await
        }
    }

    pub async fn refresh_policies(self: &CasbinPolicyEngine) -> Result<(), String> {
        let mut enforcer = self.enforcer.write().await;
        enforcer.load_policy().await.map_err(|e| e.to_string())?;
        let mut last_load_time = self.last_policy_load_time.write().await;
        *last_load_time = Utc::now();
        Ok(())
    }

    async fn add_org_policy(
        enforcer: &mut Enforcer,
        organisation_id: String,
        org_admin_email: String,
    ) -> Result<bool, String> {
        enforcer
            .add_grouping_policy(vec![
                org_admin_email,
                "admin".to_string(),
                format!("{organisation_id}_*"),
            ])
            .await
            .map_err(|e| e.to_string())
    }

    fn list_domain_action_groups(enforcer: &Enforcer, domain: &str) -> Vec<Vec<String>> {
        enforcer
            .get_named_grouping_policy("g2")
            .into_iter()
            .filter(|rule| rule.get(1).is_some_and(|d| domain_matcher(domain, d)))
            .collect()
    }

    fn list_root_action_groups(enforcer: &Enforcer) -> Vec<Vec<String>> {
        enforcer.get_named_grouping_policy("g3")
    }

    fn get_resource_action_map(
        &self,
        enforcer: &Enforcer,
        domain: AuthZDomain,
    ) -> HashMap<Resource, HashSet<ResourceActionType>> {
        let mut resp = self.get_source_resource_action_map();

        let mut helper_fn = |res_act_pair: &str, group: &str| {
            let Some(resource) = res_act_pair
                .split_once(":")
                .and_then(|(res, _)| Resource::try_from(res).ok())
            else {
                return;
            };

            resp.entry(resource)
                .or_default()
                .insert(ResourceActionType::Group(group.to_string()));
        };

        for group_policy in Self::list_root_action_groups(enforcer) {
            if group_policy.len() != 2 {
                continue;
            }

            helper_fn(&group_policy[0], &group_policy[1]);
        }

        for group_policy in Self::list_domain_action_groups(enforcer, &domain.to_string())
        {
            if group_policy.len() != 3 {
                continue;
            }

            helper_fn(&group_policy[0], &group_policy[2]);
        }

        resp
    }
}

impl Authorizer for CasbinPolicyEngine {
    fn is_allowed(
        &self,
        domain: &AuthZDomain,
        user: &User,
        resource: &Resource,
        action: &str,
        attributes: Option<&[&String]>,
    ) -> LocalBoxFuture<'_, Result<bool, String>> {
        let sub = user.get_email();
        let domain = domain.to_string();
        let resource = resource.to_string();
        let action = action.to_string();
        let attributes = attributes
            .map(|v| v.iter().map(|s| s.to_string()).collect::<Vec<_>>())
            .unwrap_or(vec!["*".to_string()]);

        Box::pin(async move {
            // Check if policy refresh is needed (for distributed systems)
            let needs_refresh = {
                let now = Utc::now();
                let last_load_time = self.last_policy_load_time.read().await;
                now.signed_duration_since(*last_load_time).num_seconds()
                    >= self.policy_refresh_interval as i64
            };

            // Refresh policies if needed
            if needs_refresh {
                if let Err(e) = self.refresh_policies().await {
                    log::warn!("Failed to refresh Casbin policies: {}", e);
                }
            }

            let enforcer = self.enforcer.read().await;

            for attr in attributes {
                let allowed = enforcer
                    .enforce((&sub, &domain, &resource, &action, &attr))
                    .map_err(|e| {
                        log::error!("Casbin enforcement error: {}", e);
                        e.to_string()
                    })?;

                if !allowed {
                    return Ok(false);
                }
            }
            Ok(true)
        })
    }

    fn on_org_creation(
        &self,
        organisation_id: String,
        org_admin_email: String,
    ) -> LocalBoxFuture<'_, superposition::Result<bool>> {
        Box::pin(async move {
            self.enforcer_mut(async |enforcer| {
                Self::add_org_policy(enforcer, organisation_id, org_admin_email)
                    .await
                    .map_err(|e| {
                        unexpected_error!("Failed to add org admin data in Casbin: {}", e)
                    })
            })
            .await
        })
    }

    // async fn get_permitted_attributes<A: Action>(
    //     &self,
    //     domain: &AuthZDomain,
    //     user: &User,
    //     resource: &Resource,
    //     action: &AuthZ<A>,
    // ) -> Result<Vec<String>, String> {
    //     let sub = &user.get_email();
    //     let obj = format!("{}:{}", resource.kind, resource.id);
    //     let act = action.0.clone();

    //     let mut attrs = vec![];

    //     // Check user's effective roles + their own policies
    //     for role in self
    //         .get_roles_for_user(sub)
    //         .map_err(|e| e.to_string())?
    //         .into_iter()
    //         .chain(std::iter::once(sub.to_string()))
    //     {
    //         let policies = self.get_filtered_policy(0, vec![act, obj, act]);

    //         for p in policies {
    //             if p.len() >= 4 {
    //                 if let Ok(json_attrs) = from_str::<Vec<String>>(&p[3]) {
    //                     attrs.extend(json_attrs);
    //                 }
    //             }
    //         }
    //     }

    //     Ok(attrs)
    // }
}

const MODEL_CONF: &str = include_str!("casbin/model.conf");

impl CasbinPolicyEngine {
    pub async fn new(
        kms_client: &Option<SecretProviderClient>,
        app_env: &AppEnv,
        db_pool_size: Option<u32>,
    ) -> Result<Self, String> {
        let db_url = get_database_url(kms_client, app_env, Some("CASBIN")).await;
        let db_pool_size = db_pool_size
            .unwrap_or_else(|| get_from_env_or_default("CASBIN_DB_POOL_SIZE", 2));
        let adapter = DieselAdapter::new(db_url, db_pool_size).map_err(|e| {
            log::error!("Failed to create Casbin adapter: {e}");
            e.to_string()
        })?;

        let model = DefaultModel::from_str(MODEL_CONF).await.map_err(|e| {
            log::error!("Failed to create Casbin model from config: {e}");
            e.to_string()
        })?;

        let mut enforcer = Enforcer::new(model, adapter).await.map_err(|e| {
            log::error!("Failed to create Casbin enforcer: {e}");
            e.to_string()
        })?;

        register_functions(&mut enforcer);
        enforcer.enable_auto_save(false);

        if let Ok(root_admin_email) = get_from_env_unsafe::<String>("ROOT_ADMIN_EMAIL") {
            let result = enforcer
                .add_grouping_policy(vec![
                    root_admin_email,
                    "admin".to_string(),
                    "*".to_string(),
                ])
                .await
                .map_err(|e| {
                    log::error!("Failed to add root admin policy: {e}");
                    e.to_string()
                })?;

            // Only persist when the policy was actually added. save_policy()
            // rewrites the whole table (DELETE + re-INSERT), so running it on
            // every boot would churn the policy store and can clobber a
            // concurrent admin change made since this enforcer loaded.
            if result {
                log::info!("Root admin policy added");
                enforcer.save_policy().await.map_err(|e| {
                    log::error!(
                        "Failed to save Casbin policies after adding root admin: {e}"
                    );
                    e.to_string()
                })?;
            } else {
                log::info!("Root admin policy already exists");
            }
        }

        let now = Utc::now();
        enforcer.load_policy().await.map_err(|e| {
            log::error!("Failed to load Casbin policy: {e}");
            e.to_string()
        })?;

        Ok(Self {
            enforcer: RwLock::new(enforcer),
            last_policy_load_time: RwLock::new(now),
            policy_refresh_interval: get_from_env_or_default(
                "CASBIN_POLICY_REFRESH_INTERVAL",
                60,
            ),
        })
    }

    pub async fn management(
        kms_client: &Option<SecretProviderClient>,
        app_env: &AppEnv,
    ) -> Result<Self, String> {
        Self::new(kms_client, app_env, Some(1)).await
    }
}

#[cfg(test)]
mod tests {
    use casbin::{
        CoreApi, DefaultModel, Enforcer, MemoryAdapter, MgmtApi, rhai::Dynamic,
    };

    use super::{CasbinPolicyEngine, MODEL_CONF, org_domain, register_functions};

    fn rule(parts: &[&str]) -> Vec<String> {
        parts.iter().map(|s| s.to_string()).collect()
    }

    async fn enforcer(policies: &[&[&str]], groupings: &[&[&str]]) -> Enforcer {
        let model = DefaultModel::from_str(MODEL_CONF).await.unwrap();
        let mut enforcer = Enforcer::new(model, MemoryAdapter::default())
            .await
            .unwrap();
        register_functions(&mut enforcer);
        for p in policies {
            enforcer.add_policy(rule(p)).await.unwrap();
        }
        for g in groupings {
            enforcer.add_grouping_policy(rule(g)).await.unwrap();
        }
        enforcer
    }

    fn allowed(e: &Enforcer, sub: &str, dom: &str, obj: &str, act: &str) -> bool {
        e.enforce((sub, dom, obj, act, "*")).unwrap()
    }

    #[test]
    fn org_domain_mapping() {
        let map = |s: &str| {
            org_domain(Dynamic::from(s.to_string()))
                .into_string()
                .unwrap()
        };
        assert_eq!(map("aarokyasbx_backend"), "aarokyasbx_*");
        assert_eq!(map("aarokyasbx_*"), "aarokyasbx_*");
        assert_eq!(map("*"), "*");
        assert_eq!(map(""), "");
        assert!(org_domain(Dynamic::from(1_i64)).is_unit());
    }
    #[tokio::test]
    async fn org_grant_applies_to_workspaces_of_that_org() {
        let e = enforcer(
            &[&["admin", "*", "*", "*", "*"]],
            &[&["sandeep", "admin", "aarokyasbx_*"]],
        )
        .await;
        assert!(allowed(
            &e,
            "sandeep",
            "aarokyasbx_backend",
            "config",
            "update"
        ));
        assert!(allowed(
            &e,
            "sandeep",
            "aarokyasbx_app",
            "context",
            "create"
        ));
        assert!(allowed(
            &e,
            "sandeep",
            "aarokyasbx_*",
            "workspace",
            "update"
        ));
    }

    #[tokio::test]
    async fn org_grant_does_not_cross_orgs() {
        let e = enforcer(
            &[
                &["admin", "*", "*", "*", "*"],
                &["admin", "breeze_*", "*", "*", "*"],
            ],
            &[&["sandeep", "admin", "aarokyasbx_*"]],
        )
        .await;
        assert!(!allowed(
            &e,
            "sandeep",
            "breeze_backend",
            "config",
            "update"
        ));
        assert!(!allowed(&e, "sandeep", "breeze_*", "config", "update"));
        assert!(!allowed(
            &e,
            "sandeep",
            "aarokya_backend",
            "config",
            "update"
        ));
        assert!(!allowed(&e, "sandeep", "*", "config", "update"));
    }

    #[tokio::test]
    async fn workspace_grant_stays_in_workspace() {
        let e = enforcer(
            &[&["admin", "*", "*", "*", "*"]],
            &[&["yaswanth", "admin", "aarokyasbx_app"]],
        )
        .await;
        assert!(allowed(
            &e,
            "yaswanth",
            "aarokyasbx_app",
            "config",
            "update"
        ));
        assert!(!allowed(
            &e,
            "yaswanth",
            "aarokyasbx_backend",
            "config",
            "update"
        ));
        assert!(!allowed(&e, "yaswanth", "aarokyasbx_*", "config", "update"));
    }

    #[tokio::test]
    async fn org_grant_keeps_role_action_limits() {
        let e = enforcer(
            &[&["reader", "*", "*", "read", "*"]],
            &[&["bhandar", "reader", "breeze_*"]],
        )
        .await;
        assert!(allowed(&e, "bhandar", "breeze_backend", "config", "read"));
        assert!(!allowed(
            &e,
            "bhandar",
            "breeze_backend",
            "config",
            "update"
        ));
        assert!(!allowed(&e, "bhandar", "xyne_backend", "config", "read"));
    }

    #[tokio::test]
    async fn org_creation_grants_admin_without_org_policy() {
        let mut e = enforcer(&[&["admin", "*", "*", "*", "*"]], &[]).await;
        CasbinPolicyEngine::add_org_policy(&mut e, "neworg".into(), "owner".into())
            .await
            .unwrap();
        assert!(e.get_filtered_policy(1, vec!["neworg_*".into()]).is_empty());
        assert!(allowed(&e, "owner", "neworg_backend", "config", "update"));
        assert!(allowed(&e, "owner", "neworg_*", "workspace", "update"));
        assert!(!allowed(
            &e,
            "owner",
            "otherorg_backend",
            "config",
            "update"
        ));
    }

    #[tokio::test]
    async fn policy_domain_levels() {
        let e = enforcer(
            &[
                &["org_editor", "aarokyasbx_*", "config", "update", "*"],
                &["ws_editor", "aarokyasbx_app", "context", "create", "*"],
            ],
            &[
                &["u1", "org_editor", "aarokyasbx_*"],
                &["u2", "ws_editor", "aarokyasbx_*"],
                &["u3", "ws_editor", "aarokyasbx_app"],
                &["u4", "org_editor", "aarokyasbx_app"],
            ],
        )
        .await;
        assert!(allowed(&e, "u1", "aarokyasbx_backend", "config", "update"));
        assert!(allowed(&e, "u1", "aarokyasbx_*", "config", "update"));
        assert!(!allowed(&e, "u1", "aarokya_backend", "config", "update"));
        assert!(!allowed(&e, "u1", "*", "config", "update"));
        assert!(allowed(&e, "u2", "aarokyasbx_app", "context", "create"));
        assert!(!allowed(
            &e,
            "u2",
            "aarokyasbx_backend",
            "context",
            "create"
        ));
        assert!(!allowed(&e, "u2", "aarokyasbx_*", "context", "create"));
        assert!(allowed(&e, "u3", "aarokyasbx_app", "context", "create"));
        assert!(!allowed(
            &e,
            "u3",
            "aarokyasbx_backend",
            "context",
            "create"
        ));
        assert!(allowed(&e, "u4", "aarokyasbx_app", "config", "update"));
        assert!(!allowed(&e, "u4", "aarokyasbx_backend", "config", "update"));
    }

    #[tokio::test]
    async fn reader_actions_resolve_through_action_groups() {
        let mut e = enforcer(
            &[
                &["reader", "*", "*", "read", "*"],
                &["*", "*", "workspace", "read", "*"],
            ],
            &[
                &["org_reader", "reader", "aarokyasbx_*"],
                &["ws_reader", "reader", "aarokyasbx_app"],
            ],
        )
        .await;
        for g3 in [["config:get", "read"], ["workspace:list", "read"]] {
            e.add_named_grouping_policy("g3", rule(&g3)).await.unwrap();
        }
        for user in ["org_reader", "ws_reader"] {
            assert!(allowed(&e, user, "aarokyasbx_app", "config", "get"));
            assert!(!allowed(&e, user, "aarokyasbx_app", "config", "get_json"));
            assert!(!allowed(&e, user, "aarokyasbx_app", "config", "update"));
        }
        assert!(allowed(
            &e,
            "org_reader",
            "aarokyasbx_backend",
            "config",
            "get"
        ));
        assert!(!allowed(
            &e,
            "ws_reader",
            "aarokyasbx_backend",
            "config",
            "get"
        ));
        assert!(allowed(&e, "anyone", "aarokyasbx_*", "workspace", "list"));
        assert!(!allowed(
            &e,
            "anyone",
            "aarokyasbx_*",
            "workspace",
            "update"
        ));
        assert!(!allowed(&e, "anyone", "aarokyasbx_app", "config", "get"));
    }

    #[tokio::test]
    async fn global_grant_unchanged() {
        let e = enforcer(
            &[&["admin", "*", "*", "*", "*"]],
            &[&["ayush", "admin", "*"]],
        )
        .await;
        assert!(allowed(
            &e,
            "ayush",
            "aarokyasbx_backend",
            "config",
            "update"
        ));
        assert!(allowed(&e, "ayush", "*", "organisation", "create"));
    }
}
