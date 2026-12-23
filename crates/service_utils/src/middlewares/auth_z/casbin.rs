mod handlers;

use std::collections::{HashMap, HashSet};

use casbin::{
    CoreApi, DefaultModel, EnforceContext, Enforcer, MgmtApi,
    function_map::OperatorFunction, rhai::Dynamic,
};
use chrono::{DateTime, Utc};
use diesel_adapter::DieselAdapter;
use futures_util::future::LocalBoxFuture;
use globset::{Glob, GlobMatcher};
use superposition_macros::unexpected_error;
use superposition_types::{
    Resource, User,
    api::authz::{AuthzCapabilities, PolicyEffect, ResourceActionType},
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

use super::authorization::{Authorizer, AuthzError, Decision, attributes_or_any};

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
    Glob::new(pattern).ok().map(|glob| glob.compile_matcher())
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
}

fn levels(domain: &str) -> Vec<String> {
    let mut levels = vec!["*".to_string()];
    for level in [org_level(domain), domain.to_string()] {
        if !levels.contains(&level) {
            levels.push(level);
        }
    }
    levels
}

fn context(r_type: &str, p_type: &str, m_type: &str) -> EnforceContext {
    EnforceContext {
        r_type: r_type.to_string(),
        p_type: p_type.to_string(),
        e_type: "e".to_string(),
        m_type: m_type.to_string(),
    }
}

const DENY_POLICY_TYPE: &str = "p2";

fn policy_type(effect: PolicyEffect) -> &'static str {
    match effect {
        PolicyEffect::Allow => "p",
        PolicyEffect::Deny => DENY_POLICY_TYPE,
    }
}

fn has_deny_policies(enforcer: &Enforcer) -> bool {
    enforcer
        .get_model()
        .get_model()
        .get("p")
        .and_then(|policies| policies.get(DENY_POLICY_TYPE))
        .is_some_and(|deny| !deny.get_policy().is_empty())
}

fn decide(
    enforcer: &Enforcer,
    sub: &str,
    dom: &str,
    obj: &str,
    act: &str,
    attr: &str,
) -> casbin::Result<Decision> {
    let request = (sub, dom, obj, act, attr);
    if !has_deny_policies(enforcer)
        || !enforcer.enforce_with_context(context("r", "p2", "m2"), request)?
    {
        return Ok(if enforcer.enforce(request)? {
            Decision::Allow
        } else {
            Decision::NoMatch
        });
    }
    for level in levels(dom) {
        let request = (sub, dom, obj, act, attr, level.as_str());
        if enforcer.enforce_with_context(context("r2", "p2", "m3"), request)? {
            return Ok(Decision::Deny);
        }
        if enforcer.enforce_with_context(context("r2", "p", "m4"), request)? {
            return Ok(Decision::Allow);
        }
    }
    Ok(Decision::NoMatch)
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
    ) -> LocalBoxFuture<'_, Result<(), AuthzError>> {
        let sub = user.get_email();
        let domain = domain.to_string();
        let resource = resource.to_string();
        let action = action.to_string();
        let attributes = attributes_or_any(attributes);

        Box::pin(async move {
            self.refresh_if_due().await;
            let enforcer = self.enforcer.read().await;
            for attr in attributes {
                decide(&enforcer, &sub, &domain, &resource, &action, &attr)
                    .map_err(|e| AuthzError::Internal(enforcement_error(e)))?
                    .into_result(&attr)?;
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

    use super::{
        CasbinPolicyEngine, Decision, MODEL_CONF, attr_match, context, decide, levels,
        org_domain, register_functions,
    };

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

    async fn hierarchy_enforcer(deny: &[&[&str]]) -> Enforcer {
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
        for d in deny {
            e.add_named_policy("p2", rule(d)).await.unwrap();
        }
        e
    }

    fn permitted(e: &Enforcer, sub: &str, dom: &str, obj: &str, act: &str) -> bool {
        decide(e, sub, dom, obj, act, "*").unwrap() == Decision::Allow
    }

    fn permitted_key(
        e: &Enforcer,
        sub: &str,
        dom: &str,
        obj: &str,
        act: &str,
        key: &str,
    ) -> bool {
        decide(e, sub, dom, obj, act, key).unwrap() == Decision::Allow
    }

    fn allow_levels(
        e: &Enforcer,
        sub: &str,
        dom: &str,
        obj: &str,
        act: &str,
    ) -> Vec<String> {
        levels(dom)
            .into_iter()
            .filter(|lvl| {
                e.enforce_with_context(
                    context("r2", "p", "m4"),
                    (sub, dom, obj, act, "*", lvl.as_str()),
                )
                .unwrap()
            })
            .collect()
    }

    #[test]
    fn levels_per_domain() {
        assert_eq!(levels("*"), ["*"]);
        assert_eq!(levels("acme_*"), ["*", "acme_*"]);
        assert_eq!(levels("acme_app"), ["*", "acme_*", "acme_app"]);
    }

    #[tokio::test]
    async fn allow_level_is_more_specific_of_grant_and_policy() {
        let e = hierarchy_enforcer(&[]).await;
        let at = |sub, obj, act| allow_levels(&e, sub, "acme_app", obj, act);
        assert_eq!(at("root", "secret", "get"), ["*"]);
        assert_eq!(at("alice", "secret", "get"), ["acme_*"]);
        assert_eq!(at("wendy", "secret", "get"), ["acme_app"]);
        assert_eq!(at("bob", "config", "get"), ["acme_app"]);
        assert_eq!(at("carol", "config", "get"), ["acme_*"]);
        assert_eq!(at("frank", "config", "update"), ["acme_app"]);
        assert_eq!(at("dave", "config", "update"), ["acme_app"]);
        assert_eq!(at("erin", "config", "update"), ["*"]);
        assert_eq!(at("gina", "dimension", "create"), ["acme_*"]);
        assert_eq!(at("anyone", "workspace", "get"), ["*"]);
        assert!(at("hank", "config", "get").is_empty());
    }

    #[tokio::test]
    async fn level_allows_match_allow_decision() {
        let e = hierarchy_enforcer(&[]).await;
        let subs = [
            "root", "alice", "wendy", "bob", "carol", "hank", "ivan", "frank", "dave",
            "erin", "gina", "anyone",
        ];
        let doms = [
            "*",
            "acme_*",
            "acme_app",
            "acme_other",
            "beta_*",
            "beta_app",
        ];
        let acts = [
            ("config", "get"),
            ("config", "update"),
            ("dimension", "get"),
            ("dimension", "create"),
            ("secret", "get"),
            ("workspace", "get"),
            ("workspace", "update"),
            ("organisation", "create"),
        ];
        for sub in subs {
            for dom in doms {
                for (obj, act) in acts {
                    assert_eq!(
                        allowed(&e, sub, dom, obj, act),
                        !allow_levels(&e, sub, dom, obj, act).is_empty(),
                        "{sub} {dom} {obj}:{act}"
                    );
                    assert_eq!(
                        allowed(&e, sub, dom, obj, act),
                        permitted(&e, sub, dom, obj, act),
                        "{sub} {dom} {obj}:{act}"
                    );
                }
            }
        }
    }

    #[tokio::test]
    async fn higher_level_rule_wins() {
        let e = hierarchy_enforcer(&[
            &["admin", "acme_app", "secret", "*", "*"],
            &["admin", "acme_*", "function", "*", "*"],
            &["reader", "acme_*", "config", "read", "*"],
            &["reader", "acme_app", "dimension", "read", "*"],
            &["dave", "acme_*", "config", "update", "*"],
            &["frank", "acme_app", "config", "update", "*"],
            &["*", "acme_app", "context", "create", "*"],
        ])
        .await;
        let check = |sub, obj, act| permitted(&e, sub, "acme_app", obj, act);

        assert!(check("alice", "secret", "get"));
        assert!(!check("wendy", "secret", "get"));
        assert!(check("root", "function", "get"));
        assert!(!check("alice", "function", "get"));

        assert!(!check("bob", "config", "get"));
        assert!(!check("carol", "config", "get"));
        assert!(!check("bob", "dimension", "get"));
        assert!(check("carol", "dimension", "get"));
        assert!(check("bob", "type_template", "get"));

        assert!(!check("dave", "config", "update"));
        assert!(!check("frank", "config", "update"));
        assert!(check("erin", "config", "update"));

        assert!(check("alice", "context", "create"));
        assert!(!check("wendy", "context", "create"));
        assert!(check("root", "context", "create"));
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
        assert!(!permitted_key(
            &e,
            "dave",
            "acme_app",
            "default_config",
            "update",
            "hidden.a"
        ));
        assert!(permitted_key(
            &e,
            "dave",
            "acme_app",
            "default_config",
            "update",
            "public.a"
        ));
    }

    #[tokio::test]
    async fn decision_tells_deny_from_no_match() {
        let e = hierarchy_enforcer(&[&["reader", "acme_*", "config", "read", "*"]]).await;
        let d = |sub, dom| decide(&e, sub, dom, "config", "get", "*").unwrap();
        assert_eq!(d("bob", "acme_app"), Decision::Deny);
        assert_eq!(d("hank", "beta_app"), Decision::NoMatch);
        assert_eq!(d("ivan", "beta_app"), Decision::Allow);
    }

    #[tokio::test]
    async fn deny_stays_in_its_scope() {
        let e = hierarchy_enforcer(&[
            &["reader", "acme_*", "config", "read", "*"],
            &["reader", "acme_app", "dimension", "read", "*"],
        ])
        .await;
        assert!(!permitted(&e, "hank", "acme_other", "config", "get"));
        assert!(permitted(&e, "hank", "acme_other", "dimension", "get"));
        assert!(permitted(&e, "ivan", "beta_app", "config", "get"));
        assert!(permitted(&e, "ivan", "beta_app", "dimension", "get"));
        assert!(permitted(&e, "anyone", "acme_*", "workspace", "get"));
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

        e.add_named_policy(
            "p2",
            rule(&["releaser", "acme_app", "experiment", "release", "*"]),
        )
        .await
        .unwrap();
        assert!(!permitted(&e, "rita", "acme_app", "experiment", "conclude"));
        assert!(permitted(&e, "sam", "beta_app", "experiment", "ramp"));
    }

    #[tokio::test]
    async fn key_scoped_deny_only_blocks_matching_keys() {
        let mut e = enforcer(
            &[
                &["admin", "*", "*", "*", "*"],
                &["analyst", "*", "default_config", "*", "*"],
            ],
            &[
                &["alice", "admin", "acme_*"],
                &["wendy", "admin", "acme_app"],
                &["amy", "analyst", "acme_app"],
            ],
        )
        .await;
        for deny in [
            ["analyst", "*", "default_config", "*", "hidden.*"],
            ["admin", "acme_app", "default_config", "*", "hidden.*"],
        ] {
            e.add_named_policy("p2", rule(&deny)).await.unwrap();
        }
        let check =
            |sub, dom, key| permitted_key(&e, sub, dom, "default_config", "update", key);

        assert!(check("amy", "acme_app", "*"));
        assert!(check("amy", "acme_app", "pricing.tier"));
        assert!(check("amy", "acme_app", "hiddenflag"));
        assert!(!check("amy", "acme_app", "hidden.flag"));

        assert!(check("wendy", "acme_app", "*"));
        assert!(check("wendy", "acme_app", "pricing.tier"));
        assert!(!check("wendy", "acme_app", "hidden.flag"));
        assert!(!check("wendy", "acme_other", "pricing.tier"));

        assert!(check("alice", "acme_app", "*"));
        assert!(check("alice", "acme_app", "hidden.flag"));
    }

    #[tokio::test]
    async fn deny_without_key_pattern_blocks_whole_action() {
        let mut e = enforcer(
            &[&["analyst", "*", "default_config", "*", "*"]],
            &[&["amy", "analyst", "acme_app"]],
        )
        .await;
        e.add_named_policy(
            "p2",
            rule(&["analyst", "acme_app", "default_config", "delete", "*"]),
        )
        .await
        .unwrap();
        let check =
            |act, key| permitted_key(&e, "amy", "acme_app", "default_config", act, key);

        assert!(!check("delete", "*"));
        assert!(!check("delete", "pricing.tier"));
        assert!(check("update", "*"));
        assert!(check("update", "pricing.tier"));
    }
}
