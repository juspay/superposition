mod collectives;
mod handlers;

use std::collections::{HashMap, HashSet};

use casbin::{
    CoreApi, DefaultModel, Enforcer, MgmtApi, function_map::OperatorFunction,
    rhai::Dynamic,
};
use chrono::{DateTime, Utc};
use diesel_adapter::DieselAdapter;
use futures_util::future::LocalBoxFuture;
use globset::{GlobBuilder, GlobMatcher};
use serde_json::{Map, Value};
use superposition_macros::unexpected_error;
use superposition_types::{
    Resource, User,
    api::authz::{AuthzCapabilities, ResourceActionType, casbin::ActionGroupMember},
    result as superposition,
};
use tokio::sync::RwLock;

use crate::{
    db::utils::get_database_url,
    helpers::{get_from_env_or_default, get_from_env_unsafe},
    kms::SecretProviderClient,
    middlewares::auth_z::AuthZDomain,
    service::types::AppEnv,
};

use super::authorization::{
    Authorizer, AuthzError, Dimension, attributes_or_any, dimensions_of,
};

pub use handlers::{admin_endpoints, org_endpoints, workspace_endpoints};

// based on this condition: (r.dom == p.dom || p.dom == "*" || globMatch(r.dom, p.dom))
fn domain_matcher(request_domain: &str, policy_domain: &str) -> bool {
    // Exact match or wildcard match (*) or glob pattern match (o1_*)
    request_domain == policy_domain // exact match
        || policy_domain == "*" // full wildcard match
    || (policy_domain.ends_with('*') // glob pattern match
        && request_domain.starts_with(&policy_domain[..policy_domain.len() - 1]))
}

fn org_level(domain: &str) -> String {
    match domain.split_once('_') {
        Some((org, _)) => format!("{org}_*"),
        None => domain.to_string(),
    }
}

fn org_domain(domain: Dynamic) -> Dynamic {
    match domain.into_immutable_string() {
        Ok(d) => org_level(&d).into(),
        Err(_) => Dynamic::UNIT,
    }
}

fn compile_pattern(pattern: &str) -> Option<GlobMatcher> {
    GlobBuilder::new(pattern)
        .backslash_escape(true)
        .build()
        .ok()
        .map(|glob| glob.compile_matcher())
}

fn attr_match(attr: Dynamic, pattern: Dynamic) -> Dynamic {
    match (
        attr.into_immutable_string(),
        pattern.into_immutable_string(),
    ) {
        (Ok(attr), Ok(pattern)) => {
            compile_pattern(&pattern).is_some_and(|m| m.is_match(attr.as_str()))
        }
        _ => false,
    }
    .into()
}

fn register_functions(enforcer: &mut Enforcer) {
    enforcer.add_function("orgDomain", OperatorFunction::Arg1(org_domain));
    enforcer.add_function("attrMatch", OperatorFunction::Arg2(attr_match));
    enforcer
        .get_role_manager()
        .write()
        .matching_fn(None, Some(domain_matcher));
}

fn pad_policies(enforcer: &mut Enforcer) {
    if let Some(section) = enforcer.get_mut_model().get_mut_model().get_mut("p") {
        for assertion in section.values_mut() {
            let fields = assertion.tokens.len();
            if assertion.policy.iter().any(|rule| rule.len() < fields) {
                let rules = std::mem::take(&mut assertion.policy);
                assertion.policy = rules
                    .into_iter()
                    .map(|mut rule| {
                        if rule.len() < fields {
                            rule.resize(fields, "*".to_string());
                        }
                        rule
                    })
                    .collect();
            }
        }
    }
}

async fn load_policies(enforcer: &mut Enforcer) -> casbin::Result<()> {
    enforcer.load_policy().await?;
    pad_policies(enforcer);
    Ok(())
}

fn dim_value(dimension: Dimension) -> String {
    match dimension {
        Dimension::Any => "*".to_string(),
        Dimension::Empty => "*:*".to_string(),
        Dimension::Pair(dimension, value) => format!("{dimension}:{value}"),
    }
}

fn enforcement_error(e: casbin::Error) -> String {
    log::error!("Casbin enforcement error: {}", e);
    e.to_string()
}

pub struct CasbinPolicyEngine {
    enforcer: RwLock<Enforcer>,
    last_policy_load_time: RwLock<DateTime<Utc>>,
    policy_refresh_interval: u64,
    capabilities: AuthzCapabilities,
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
            load_policies(&mut enforcer).await.map_err(|e| {
                unexpected_error!("Failed to refresh Casbin policies: {}", e)
            })?;

            let mut last_load_time = self.last_policy_load_time.write().await;
            *last_load_time = Utc::now();
        }

        let resp = f(&mut enforcer).await?;
        // Casbin deletes a link only from its own domain, not from the copies domain matching made below it.
        enforcer.build_role_links().map_err(|e| {
            unexpected_error!("Failed to rebuild Casbin role links: {}", e)
        })?;

        // The closure has already mutated the in-memory model, so a rejected
        // write has to be undone by reloading, or readers would act on a change
        // the database never accepted.
        if let Err(e) = enforcer.save_policy().await {
            if let Err(reload_err) = load_policies(&mut enforcer).await {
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

            load_policies(&mut enforcer).await.map_err(|e| {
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

    async fn refresh_if_due(&self) {
        let needs_refresh = {
            let last_load_time = self.last_policy_load_time.read().await;
            Utc::now()
                .signed_duration_since(*last_load_time)
                .num_seconds()
                >= self.policy_refresh_interval as i64
        };

        if needs_refresh {
            if let Err(e) = self.refresh_policies().await {
                log::warn!("Failed to refresh Casbin policies: {}", e);
            }
        }
    }

    pub async fn refresh_policies(self: &CasbinPolicyEngine) -> Result<(), String> {
        let mut enforcer = self.enforcer.write().await;
        load_policies(&mut enforcer)
            .await
            .map_err(|e| e.to_string())?;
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

    fn list_domain_action_groups(
        enforcer: &Enforcer,
        domain: &str,
    ) -> Vec<ActionGroupMember> {
        enforcer
            .get_named_grouping_policy("g2")
            .into_iter()
            .filter_map(|row| ActionGroupMember::from_domain_row(row).ok())
            .filter(|m| {
                m.domain
                    .as_deref()
                    .is_some_and(|d| domain_matcher(domain, d))
            })
            .collect()
    }

    fn list_root_action_groups(enforcer: &Enforcer) -> Vec<ActionGroupMember> {
        enforcer
            .get_named_grouping_policy("g3")
            .into_iter()
            .filter_map(|row| ActionGroupMember::from_global_row(row).ok())
            .collect()
    }

    fn get_resource_action_map(
        &self,
        enforcer: &Enforcer,
        domain: AuthZDomain,
    ) -> HashMap<Resource, HashSet<ResourceActionType>> {
        let mut resp = self.get_source_resource_action_map();
        let members = Self::list_root_action_groups(enforcer).into_iter().chain(
            Self::list_domain_action_groups(enforcer, &domain.to_string()),
        );
        for member in members {
            resp.entry(member.resource)
                .or_default()
                .insert(ResourceActionType::Group(member.action_group));
        }
        resp
    }
}

impl Authorizer for CasbinPolicyEngine {
    fn capabilities(&self) -> AuthzCapabilities {
        self.capabilities
    }

    fn authorize(
        &self,
        domain: &AuthZDomain,
        user: &User,
        resource: &Resource,
        action: &str,
        attributes: Option<&[&String]>,
        condition: Option<&Map<String, Value>>,
    ) -> LocalBoxFuture<'_, Result<(), AuthzError>> {
        let sub = user.get_email();
        let domain = domain.to_string();
        let resource = resource.to_string();
        let action = action.to_string();
        let attributes = attributes_or_any(attributes);
        let condition = condition
            .filter(|_| self.capabilities.dimension_rules)
            .cloned();

        Box::pin(async move {
            let dimensions = dimensions_of(condition.as_ref());
            self.refresh_if_due().await;
            let enforcer = self.enforcer.read().await;
            for attr in &attributes {
                let mut allowed = false;
                for dimension in &dimensions {
                    let dim = dim_value(*dimension);
                    let request = (&sub, &domain, &resource, &action, attr, &dim);
                    if enforcer
                        .enforce(request)
                        .map_err(|e| AuthzError::Internal(enforcement_error(e)))?
                    {
                        allowed = true;
                        break;
                    }
                }
                if !allowed {
                    return Err(AuthzError::NotGranted);
                }
            }
            Ok(())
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
        pad_policies(&mut enforcer);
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
        load_policies(&mut enforcer).await.map_err(|e| {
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
            capabilities: super::authz_capabilities(),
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
    use chrono::Utc;
    use serde_json::{Map, Value, json};
    use superposition_types::{Resource, User, api::authz::AuthzCapabilities};
    use tokio::sync::RwLock;

    use superposition_macros::unexpected_error;

    use super::{
        Authorizer, AuthzError, CasbinPolicyEngine, MODEL_CONF, attr_match, dim_value,
        org_domain, pad_policies, register_functions,
    };
    use crate::middlewares::auth_z::AuthZDomain;

    fn rule(parts: &[&str]) -> Vec<String> {
        parts.iter().map(|s| s.to_string()).collect()
    }

    fn policy(parts: &[&str]) -> Vec<String> {
        let mut row = rule(parts);
        row.resize(6, "*".to_string());
        row
    }

    async fn enforcer(policies: &[&[&str]], groupings: &[&[&str]]) -> Enforcer {
        let model = DefaultModel::from_str(MODEL_CONF).await.unwrap();
        let mut enforcer = Enforcer::new(model, MemoryAdapter::default())
            .await
            .unwrap();
        register_functions(&mut enforcer);
        for p in policies {
            enforcer.add_policy(policy(p)).await.unwrap();
        }
        for g in groupings {
            enforcer.add_grouping_policy(rule(g)).await.unwrap();
        }
        enforcer
    }

    fn allowed(e: &Enforcer, sub: &str, dom: &str, obj: &str, act: &str) -> bool {
        e.enforce((sub, dom, obj, act, "*", "*")).unwrap()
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

    async fn hierarchy_enforcer() -> Enforcer {
        let mut e = enforcer(
            &[
                &["admin", "*", "*", "*", "*"],
                &["reader", "*", "*", "read", "*"],
                &["ws_editor", "acme_app", "config", "update", "*"],
                &["dave", "acme_app", "config", "update", "*"],
                &["erin", "*", "config", "update", "*"],
                &["gina", "acme_*", "dimension", "create", "*"],
                &["*", "*", "workspace", "read", "*"],
            ],
            &[
                &["root", "admin", "*"],
                &["alice", "admin", "acme_*"],
                &["wendy", "admin", "acme_app"],
                &["bob", "reader", "acme_app"],
                &["carol", "reader", "acme_*"],
                &["hank", "reader", "acme_other"],
                &["ivan", "reader", "beta_app"],
                &["frank", "ws_editor", "acme_*"],
                &["*", "reader", "gamma_*"],
            ],
        )
        .await;
        for g3 in [
            "config:get",
            "dimension:get",
            "type_template:get",
            "workspace:get",
        ] {
            e.add_named_grouping_policy("g3", rule(&[g3, "read"]))
                .await
                .unwrap();
        }
        e
    }

    fn allowed_key(
        e: &Enforcer,
        sub: &str,
        dom: &str,
        obj: &str,
        act: &str,
        key: &str,
    ) -> bool {
        e.enforce((sub, dom, obj, act, key, "*")).unwrap()
    }

    #[tokio::test]
    async fn everyone_gets_roles_linked_to_it() {
        let mut e = hierarchy_enforcer().await;
        e.add_policy(policy(&["*", "*", "secret", "get"]))
            .await
            .unwrap();
        let check = |dom, obj, act| allowed(&e, "anyone", dom, obj, act);

        assert!(check("gamma_app", "config", "get"));
        assert!(check("gamma_other", "type_template", "get"));
        assert!(!check("acme_app", "config", "get"));
        assert!(!check("gamma_app", "secret", "get"));
    }

    #[tokio::test]
    async fn chains_mix_levels() {
        let e = enforcer(
            &[&["maker", "*", "experiment", "create", "*"]],
            &[
                &["alice", "team", "acme_app"],
                &["team", "maker", "acme_*"],
                &["bob", "crew", "acme_*"],
                &["crew", "maker", "acme_app"],
                &["carl", "squad", "*"],
                &["squad", "maker", "acme_app"],
                &["dora", "club", "acme_app"],
                &["club", "maker", "*"],
                &["erin", "guild", "*"],
                &["guild", "maker", "acme_*"],
            ],
        )
        .await;
        let can = |sub, dom| allowed(&e, sub, dom, "experiment", "create");

        for sub in ["alice", "bob", "carl", "dora", "erin"] {
            assert!(can(sub, "acme_app"), "{sub}");
        }
        for sub in ["alice", "bob", "carl", "dora"] {
            assert!(!can(sub, "acme_other"), "{sub}");
            assert!(!can(sub, "acme_*"), "{sub}");
        }
        assert!(can("erin", "acme_other"));
        assert!(can("erin", "acme_*"));
        assert!(!can("erin", "beta_app"));
        assert!(!can("erin", "*"));
    }

    #[tokio::test]
    async fn removing_a_higher_link_revokes_it_below() {
        let e = engine(
            enforcer(
                &[&["maker", "*", "experiment", "create", "*"]],
                &[&["alice", "team", "acme_app"], &["team", "maker", "acme_*"]],
            )
            .await,
        );
        let can = async || {
            allowed(
                &*e.enforcer.read().await,
                "alice",
                "acme_app",
                "experiment",
                "create",
            )
        };
        assert!(can().await);

        e.enforcer_mut(async |enforcer| {
            enforcer
                .remove_grouping_policy(rule(&["team", "maker", "acme_*"]))
                .await
                .map_err(|err| unexpected_error!("{}", err))
        })
        .await
        .unwrap();
        assert!(!can().await);
    }

    #[test]
    fn attr_match_patterns() {
        let m = |attr: &str, pattern: &str| {
            attr_match(
                Dynamic::from(attr.to_string()),
                Dynamic::from(pattern.to_string()),
            )
            .as_bool()
            .unwrap()
        };
        assert!(m("hidden.timeout", "hidden.*"));
        assert!(!m("public.timeout", "hidden.*"));
        assert!(m("hidden.a", "hidden.?"));
        assert!(m("path:\"/api/v1\"", "path:\"/api*"));
        assert!(m("x[", "x[[]"));
        assert!(!m("hidden[", "hidden["));
        assert!(
            !attr_match(Dynamic::from(1_i64), Dynamic::from("*".to_string()))
                .as_bool()
                .unwrap()
        );
    }

    #[tokio::test]
    async fn invalid_pattern_row_matches_nothing() {
        let e = enforcer(
            &[
                &["dave", "acme_app", "default_config", "update", "hidden["],
                &["dave", "acme_app", "default_config", "update", "public.*"],
            ],
            &[],
        )
        .await;
        assert!(!allowed_key(
            &e,
            "dave",
            "acme_app",
            "default_config",
            "update",
            "hidden.a"
        ));
        assert!(allowed_key(
            &e,
            "dave",
            "acme_app",
            "default_config",
            "update",
            "public.a"
        ));
    }

    fn engine(enforcer: Enforcer) -> CasbinPolicyEngine {
        CasbinPolicyEngine {
            enforcer: RwLock::new(enforcer),
            last_policy_load_time: RwLock::new(Utc::now()),
            policy_refresh_interval: i64::MAX as u64,
            capabilities: AuthzCapabilities {
                dimension_rules: true,
            },
        }
    }

    async fn dimension_check(
        e: &CasbinPolicyEngine,
        sub: &str,
        keys: &[&str],
        condition: Value,
    ) -> Result<(), AuthzError> {
        let keys = rule(keys);
        let keys = keys.iter().collect::<Vec<_>>();
        let condition: Map<String, Value> = serde_json::from_value(condition).unwrap();
        e.authorize(
            &AuthZDomain::new("acme_app".to_string()),
            &User::new(sub.to_string(), sub.to_string()),
            &Resource::Context,
            "create",
            Some(&keys),
            Some(&condition),
        )
        .await
    }

    async fn dimension_enforcer() -> Enforcer {
        enforcer(
            &[
                &["admin", "*", "*", "*", "*", "*"],
                &[
                    "india",
                    "acme_app",
                    "context",
                    "create",
                    "*",
                    "country:\"IN\"",
                ],
                &[
                    "team_x",
                    "acme_app",
                    "context",
                    "create",
                    "checkout.*",
                    "country:\"IN\"",
                ],
                &[
                    "team_x",
                    "acme_app",
                    "context",
                    "create",
                    "payments.*",
                    "country:\"US\"",
                ],
                &["builds", "acme_app", "context", "create", "*", "build:1"],
                &[
                    "platform",
                    "acme_app",
                    "context",
                    "create",
                    "*",
                    "platform:*",
                ],
            ],
            &[&["root", "admin", "*"]],
        )
        .await
    }

    #[tokio::test]
    async fn dimension_grants_pair_keys_with_dimensions() {
        let e = engine(dimension_enforcer().await);
        let ok = Ok(());
        let not_granted = Err(AuthzError::NotGranted);

        assert_eq!(
            dimension_check(&e, "india", &["a.b"], json!({"country": "IN", "os": "ios"}))
                .await,
            ok
        );
        assert_eq!(
            dimension_check(&e, "india", &["a.b"], json!({"os": "ios"})).await,
            not_granted
        );
        assert_eq!(
            dimension_check(&e, "india", &["a.b"], json!({})).await,
            not_granted
        );
        assert_eq!(dimension_check(&e, "root", &["a.b"], json!({})).await, ok);

        assert_eq!(
            dimension_check(&e, "team_x", &["checkout.a"], json!({"country": "IN"}))
                .await,
            ok
        );
        assert_eq!(
            dimension_check(&e, "team_x", &["payments.a"], json!({"country": "IN"}))
                .await,
            not_granted
        );
        assert_eq!(
            dimension_check(&e, "team_x", &["payments.a"], json!({"country": "US"}))
                .await,
            ok
        );
        assert_eq!(
            dimension_check(
                &e,
                "team_x",
                &["checkout.a", "payments.a"],
                json!({"country": "IN"})
            )
            .await,
            not_granted
        );

        assert_eq!(
            dimension_check(&e, "builds", &["a"], json!({"build": 1})).await,
            ok
        );
        assert_eq!(
            dimension_check(&e, "builds", &["a"], json!({"build": "1"})).await,
            not_granted
        );
    }

    #[tokio::test]
    async fn dimension_rows_do_not_block_the_pre_check() {
        let e = dimension_enforcer().await;
        let pre_check = |sub| allowed(&e, sub, "acme_app", "context", "create");
        assert!(pre_check("india"));
        assert!(pre_check("team_x"));
        assert!(pre_check("platform"));
        assert!(!pre_check("nobody"));
        assert!(!allowed(&e, "india", "acme_app", "default_config", "get"));
    }

    #[test]
    fn dim_values_keep_json_types() {
        use super::Dimension;
        assert_eq!(dim_value(Dimension::Any), "*");
        assert_eq!(dim_value(Dimension::Empty), "*:*");
        assert_eq!(dim_value(Dimension::Pair("build", &json!(1))), "build:1");
        assert_eq!(
            dim_value(Dimension::Pair("code", &json!("1"))),
            "code:\"1\""
        );
        assert_eq!(
            dim_value(Dimension::Pair("beta", &json!(true))),
            "beta:true"
        );
    }

    #[tokio::test]
    async fn rows_without_seg_are_padded() {
        let mut e = enforcer(&[], &[&["bob", "reader", "acme_app"]]).await;
        e.add_policy(rule(&["reader", "*", "*", "read", "*"]))
            .await
            .unwrap();
        e.add_named_grouping_policy("g3", rule(&["config:get", "read"]))
            .await
            .unwrap();
        assert!(
            e.enforce(("bob", "acme_app", "config", "get", "*", "*"))
                .is_err()
        );

        pad_policies(&mut e);
        assert!(
            e.get_policy()
                .iter()
                .all(|row| row.len() == 6 && row[5] == "*")
        );
        assert!(allowed(&e, "bob", "acme_app", "config", "get"));
    }

    #[tokio::test]
    async fn org_action_group_applies_to_workspaces_of_that_org() {
        let mut e = enforcer(
            &[&["releaser", "*", "experiment", "release", "*"]],
            &[
                &["rita", "releaser", "acme_app"],
                &["sam", "releaser", "beta_app"],
            ],
        )
        .await;
        for g2 in [
            ["experiment:conclude", "acme_*", "release"],
            ["experiment:ramp", "beta_*", "release"],
        ] {
            e.add_named_grouping_policy("g2", rule(&g2)).await.unwrap();
        }
        assert!(allowed(&e, "rita", "acme_app", "experiment", "conclude"));
        assert!(!allowed(&e, "rita", "acme_app", "experiment", "ramp"));
        assert!(allowed(&e, "sam", "beta_app", "experiment", "ramp"));
        assert!(!allowed(&e, "sam", "beta_app", "experiment", "conclude"));
    }
}
