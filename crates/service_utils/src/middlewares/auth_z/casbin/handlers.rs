use std::collections::HashMap;

use actix_web::{
    HttpResponse, Scope, delete, get, post,
    web::{Data, Json, Path},
};
use casbin::{Enforcer, MgmtApi, RbacApi};
use diesel::{
    ExpressionMethods, RunQueryDsl,
    query_dsl::methods::{OrderDsl, SelectDsl},
};
use superposition_derives::{authorized, declare_resource};
use superposition_macros::{bad_argument, unexpected_error};
use superposition_types::{
    Resource,
    api::authz::{
        AuthzCapabilities, PolicyEffect, ResourceActionType,
        casbin::{
            ActionGroupPolicyRequest, ActionResponse, GroupingPolicyRequest,
            PolicyRequest, PolicyResponse,
        },
    },
    database::superposition_schema::superposition::organisations,
    result as superposition,
};

use crate::{
    middlewares::auth_z::{
        AuthZDomain, AuthZManager,
        authorization::Authorizer,
        casbin::{CasbinPolicyEngine, domain_matcher, policy_type},
    },
    service::types::DbConnection,
};

declare_resource!(Auth);

fn policy_rule(domain: &AuthZDomain, body: PolicyRequest) -> (&'static str, Vec<String>) {
    (
        policy_type(body.effect),
        vec![
            body.sub.into_inner(),
            domain.to_string(),
            body.obj.to_string(),
            body.act.into_inner(),
            body.attr.map(|a| a.into_inner()).unwrap_or("*".to_string()),
        ],
    )
}

fn ensure_effect_supported(
    capabilities: AuthzCapabilities,
    effect: PolicyEffect,
) -> superposition::Result<()> {
    match effect {
        PolicyEffect::Deny if !capabilities.deny_policies => Err(bad_argument!(
            "Deny policies are disabled for this deployment"
        )),
        _ => Ok(()),
    }
}

fn ensure_valid_pattern(attr: Option<&str>) -> superposition::Result<()> {
    match attr {
        Some(pattern) if super::compile_pattern(pattern).is_none() => {
            Err(bad_argument!("Invalid attribute pattern '{}'", pattern))
        }
        _ => Ok(()),
    }
}

fn list_policies(enforcer: &Enforcer, domain: &str) -> Vec<PolicyResponse> {
    [PolicyEffect::Allow, PolicyEffect::Deny]
        .into_iter()
        .flat_map(|effect| {
            enforcer
                .get_named_policy(policy_type(effect))
                .into_iter()
                .filter(|rule| rule.get(1).is_some_and(|d| domain_matcher(domain, d)))
                .map(move |rule| {
                    let field = |i: usize| rule.get(i).cloned().unwrap_or_default();
                    PolicyResponse {
                        sub: field(0),
                        domain: field(1),
                        obj: field(2),
                        act: field(3),
                        attr: field(4),
                        effect,
                    }
                })
        })
        .collect()
}

pub fn workspace_endpoints() -> Scope {
    Scope::new("/casbin")
        .service(add_policy_handler)
        .service(delete_policy_handler)
        .service(list_policy_handler)
        .service(add_roles_handler)
        .service(delete_roles_handler)
        .service(list_roles_handler)
        .service(add_domain_action_group_handler)
        .service(delete_domain_action_group_handler)
        .service(list_domain_action_group_handler)
        .service(list_resource_action_map_handler)
    // .service(get_roles_for_user_handler)
    // .service(get_users_for_role_handler)
}

pub fn org_endpoints() -> Scope {
    Scope::new("/casbin")
        .service(add_policy_handler)
        .service(delete_policy_handler)
        .service(list_policy_handler)
        .service(add_roles_handler)
        .service(delete_roles_handler)
        .service(list_roles_handler)
        .service(add_domain_action_group_handler)
        .service(delete_domain_action_group_handler)
        .service(list_domain_action_group_handler)
        .service(list_resource_action_map_handler)
    // .service(get_roles_for_user_handler)
    // .service(get_users_for_role_handler)
}

pub fn admin_endpoints() -> Scope {
    Scope::new("/casbin")
        .service(add_policy_handler)
        .service(delete_policy_handler)
        .service(list_policy_handler)
        .service(add_roles_handler)
        .service(delete_roles_handler)
        .service(list_roles_handler)
        .service(add_action_group_handler)
        .service(delete_action_group_handler)
        .service(list_action_group_handler)
        .service(backfill_orgs_handler)
        .service(list_resource_action_map_handler)
    // .service(get_roles_for_user_handler)
    // .service(get_users_for_role_handler)
}

#[authorized]
#[post("/policy")]
async fn add_policy_handler(
    data: Data<AuthZManager>,
    body: Json<PolicyRequest>,
    domain: AuthZDomain,
) -> superposition::Result<Json<ActionResponse>> {
    let data = data.try_get_casbin_policy_engine()?;
    let body = body.into_inner();
    ensure_effect_supported(data.capabilities(), body.effect)?;
    ensure_valid_pattern(body.attr.as_ref().map(|a| a.inner()))?;
    let added = data
        .enforcer_mut(async |enforcer| {
            let action_map = data.get_resource_action_map(enforcer, domain.clone());
            let act = body.act.to_string();

            action_map
                .get(&body.obj)
                .and_then(|actions| actions.iter().find(|a| a.get_name() == act))
                .ok_or_else(|| {
                    bad_argument!(
                        "The action '{}' is not valid for resource '{}'",
                        act,
                        body.obj
                    )
                })?;

            let (ptype, rule) = policy_rule(&domain, body);
            enforcer
                .add_named_policy(ptype, rule)
                .await
                .map_err(|e| unexpected_error!("{}", e))
        })
        .await?;

    if !added {
        bad_argument!("The specified policy already exists");
    }

    Ok(Json(ActionResponse {
        message: "Policy added".to_string(),
    }))
}

#[authorized]
#[delete("/policy")]
async fn delete_policy_handler(
    data: Data<AuthZManager>,
    body: Json<PolicyRequest>,
    domain: AuthZDomain,
) -> superposition::Result<Json<ActionResponse>> {
    let data = data.try_get_casbin_policy_engine()?;
    let body = body.into_inner();
    let removed = data
        .enforcer_mut(async |enforcer| {
            let (ptype, rule) = policy_rule(&domain, body);
            enforcer
                .remove_named_policy(ptype, rule)
                .await
                .map_err(|e| unexpected_error!("{}", e))
        })
        .await?;

    if !removed {
        bad_argument!("The specified policy does not exist");
    }

    Ok(Json(ActionResponse {
        message: "Policy removed".to_string(),
    }))
}

#[authorized]
#[get("/policy")]
async fn list_policy_handler(
    data: Data<AuthZManager>,
    domain: AuthZDomain,
) -> superposition::Result<Json<Vec<PolicyResponse>>> {
    let data = data.try_get_casbin_policy_engine()?;
    let dom = domain.to_string();
    let policies = data
        .enforcer(async |enforcer| Ok(list_policies(enforcer, &dom)))
        .await
        .map_err(|e| unexpected_error!(e))?;

    Ok(Json(policies))
}

#[authorized]
#[post("/roles")]
async fn add_roles_handler(
    data: Data<AuthZManager>,
    body: Json<GroupingPolicyRequest>,
    domain: AuthZDomain,
) -> superposition::Result<Json<ActionResponse>> {
    let data = data.try_get_casbin_policy_engine()?;
    let body = body.into_inner();
    let added = data
        .enforcer_mut(async |enforcer| {
            enforcer
                // g = user, role, dom
                .add_grouping_policy(vec![
                    body.user.into_inner(),
                    body.role.into_inner(),
                    domain.to_string(),
                ])
                .await
                .map_err(|e| unexpected_error!("{}", e))
        })
        .await?;

    if !added {
        bad_argument!("The specified grouping policy already exists");
    }

    Ok(Json(ActionResponse {
        message: "Grouping policy added".to_string(),
    }))
}

#[authorized]
#[delete("/roles")]
async fn delete_roles_handler(
    data: Data<AuthZManager>,
    body: Json<GroupingPolicyRequest>,
    domain: AuthZDomain,
) -> superposition::Result<Json<ActionResponse>> {
    let data = data.try_get_casbin_policy_engine()?;
    let body = body.into_inner();
    let removed = data
        .enforcer_mut(async |enforcer| {
            enforcer
                .remove_grouping_policy(vec![
                    body.user.into_inner(),
                    body.role.into_inner(),
                    domain.to_string(),
                ])
                .await
                .map_err(|e| unexpected_error!("{}", e))
        })
        .await?;

    if !removed {
        bad_argument!("The specified grouping policy does not exist");
    }

    Ok(Json(ActionResponse {
        message: "Grouping policy removed".to_string(),
    }))
}

#[authorized]
#[get("/roles")]
async fn list_roles_handler(
    data: Data<AuthZManager>,
    domain: AuthZDomain,
) -> superposition::Result<Json<Vec<Vec<String>>>> {
    let data = data.try_get_casbin_policy_engine()?;
    // g = user, role, dom. Filter by dom.
    let dom = domain.to_string();
    let policies = data
        .enforcer(async |enforcer| {
            let resp = enforcer
                .get_grouping_policy()
                .into_iter()
                .filter(|rule| rule.get(2).is_some_and(|d| domain_matcher(&dom, d)))
                .collect::<Vec<_>>();

            Ok(resp)
        })
        .await
        .map_err(|e| unexpected_error!(e))?;
    Ok(Json(policies))
}

#[authorized]
#[post("/domain-action-groups")]
async fn add_domain_action_group_handler(
    data: Data<AuthZManager>,
    body: Json<ActionGroupPolicyRequest>,
    domain: AuthZDomain,
) -> superposition::Result<Json<ActionResponse>> {
    let data = data.try_get_casbin_policy_engine()?;
    let body = body.into_inner();
    let added = data
        .enforcer_mut(async |enforcer| {
            enforcer
                .add_named_grouping_policy(
                    "g2",
                    vec![
                        format!("{}:{}", body.resource, body.action.into_inner()),
                        domain.to_string(),
                        body.action_group.into_inner(),
                    ],
                )
                .await
                .map_err(|e| unexpected_error!("{}", e))
        })
        .await?;

    if !added {
        bad_argument!("The specified policy already exists");
    }

    Ok(Json(ActionResponse {
        message: "Action-group policy added".to_string(),
    }))
}

#[authorized]
#[delete("/domain-action-groups")]
async fn delete_domain_action_group_handler(
    data: Data<AuthZManager>,
    body: Json<ActionGroupPolicyRequest>,
    domain: AuthZDomain,
) -> superposition::Result<Json<ActionResponse>> {
    let data = data.try_get_casbin_policy_engine()?;
    let body = body.into_inner();
    let removed = data
        .enforcer_mut(async |enforcer| {
            enforcer
                .remove_named_grouping_policy(
                    "g2",
                    vec![
                        format!("{}:{}", body.resource, body.action.into_inner()),
                        domain.to_string(),
                        body.action_group.into_inner(),
                    ],
                )
                .await
                .map_err(|e| unexpected_error!("{}", e))
        })
        .await?;

    if !removed {
        bad_argument!("The specified action-group policy does not exist");
    }

    Ok(Json(ActionResponse {
        message: "Action-group policy removed".to_string(),
    }))
}

#[authorized]
#[get("/domain-action-groups")]
async fn list_domain_action_group_handler(
    data: Data<AuthZManager>,
    domain: AuthZDomain,
) -> superposition::Result<Json<Vec<Vec<String>>>> {
    let data = data.try_get_casbin_policy_engine()?;
    let dom = domain.to_string();
    let policies = data
        .enforcer(async |enforcer| {
            let resp = CasbinPolicyEngine::list_domain_action_groups(enforcer, &dom);
            Ok(resp)
        })
        .await
        .map_err(|e| unexpected_error!(e))?;
    Ok(Json(policies))
}

#[authorized]
#[post("/action-groups")]
async fn add_action_group_handler(
    data: Data<AuthZManager>,
    body: Json<ActionGroupPolicyRequest>,
) -> superposition::Result<Json<ActionResponse>> {
    let data = data.try_get_casbin_policy_engine()?;
    let body = body.into_inner();
    let added = data
        .enforcer_mut(async |enforcer| {
            enforcer
                .add_named_grouping_policy(
                    "g3",
                    vec![
                        format!("{}:{}", body.resource, body.action.into_inner()),
                        body.action_group.into_inner(),
                    ],
                )
                .await
                .map_err(|e| unexpected_error!("{}", e))
        })
        .await?;

    if !added {
        bad_argument!("The specified action-group policy already exists");
    }

    Ok(Json(ActionResponse {
        message: "Action-group policy added".to_string(),
    }))
}

#[authorized]
#[delete("/action-groups")]
async fn delete_action_group_handler(
    data: Data<AuthZManager>,
    body: Json<ActionGroupPolicyRequest>,
) -> superposition::Result<Json<ActionResponse>> {
    let data = data.try_get_casbin_policy_engine()?;
    let body = body.into_inner();
    let removed = data
        .enforcer_mut(async |enforcer| {
            enforcer
                .remove_named_grouping_policy(
                    "g3",
                    vec![
                        format!("{}:{}", body.resource, body.action.into_inner()),
                        body.action_group.into_inner(),
                    ],
                )
                .await
                .map_err(|e| unexpected_error!("{}", e))
        })
        .await?;

    if !removed {
        bad_argument!("The specified action-group policy does not exist");
    }

    Ok(Json(ActionResponse {
        message: "Action-group policy removed".to_string(),
    }))
}

#[authorized]
#[get("/action-groups")]
async fn list_action_group_handler(
    data: Data<AuthZManager>,
) -> superposition::Result<Json<Vec<Vec<String>>>> {
    let data = data.try_get_casbin_policy_engine()?;
    let policies = data
        .enforcer(async |enforcer| {
            Ok(CasbinPolicyEngine::list_root_action_groups(enforcer))
        })
        .await
        .map_err(|e| unexpected_error!(e))?;
    Ok(Json(policies))
}

#[authorized]
#[get("/resource-action-map")]
async fn list_resource_action_map_handler(
    data: Data<AuthZManager>,
    domain: AuthZDomain,
) -> superposition::Result<Json<HashMap<Resource, Vec<ResourceActionType>>>> {
    let data = data.try_get_casbin_policy_engine()?;
    let map = data
        .enforcer(async |enforcer| {
            Ok(data
                .get_resource_action_map(enforcer, domain)
                .into_iter()
                .map(|(k, v)| {
                    let mut list = v.into_iter().collect::<Vec<_>>();
                    list.sort();
                    (k, list)
                })
                .collect::<HashMap<_, _>>())
        })
        .await
        .map_err(|e| unexpected_error!(e))?;
    Ok(Json(map))
}

#[authorized]
#[get("/users/{user}/roles")]
async fn get_roles_for_user_handler(
    data: Data<AuthZManager>,
    path: Path<String>,
) -> superposition::Result<HttpResponse> {
    let data = data.try_get_casbin_policy_engine()?;
    let user = path.into_inner();
    let roles = data
        .enforcer(async |enforcer| Ok(enforcer.get_roles_for_user(&user, None)))
        .await
        .map_err(|e| unexpected_error!(e))?;
    Ok(HttpResponse::Ok().json(roles))
}

#[authorized]
#[get("/roles/{role}/users")]
async fn get_users_for_role_handler(
    data: Data<AuthZManager>,
    path: Path<String>,
) -> superposition::Result<HttpResponse> {
    let data = data.try_get_casbin_policy_engine()?;
    let role = path.into_inner();
    let users = data
        .enforcer(async |enforcer| Ok(enforcer.get_users_for_role(&role, None)))
        .await
        .map_err(|e| unexpected_error!(e))?;
    Ok(HttpResponse::Ok().json(users))
}

#[authorized]
#[post("/backfill")]
async fn backfill_orgs_handler(
    data: Data<AuthZManager>,
    db_conn: DbConnection,
) -> superposition::Result<HttpResponse> {
    let DbConnection(mut conn) = db_conn;
    let data = data.try_get_casbin_policy_engine()?;

    let orgs = organisations::table
        .order(organisations::created_at.desc())
        .select((organisations::id, organisations::admin_email))
        .get_results::<(String, String)>(&mut conn)?;

    data.enforcer_mut(async |enforcer| {
        for (org_id, admin_email) in orgs {
            CasbinPolicyEngine::add_org_policy(enforcer, org_id, admin_email)
                .await
                .map_err(|e| unexpected_error!("{}", e))?;
        }
        Ok(())
    })
    .await?;

    Ok(HttpResponse::Ok().body("Org backfill completed"))
}

#[cfg(test)]
mod tests {
    use casbin::{CoreApi, DefaultModel, Enforcer, MemoryAdapter, MgmtApi};
    use serde_json::json;
    use superposition_types::api::authz::{
        AuthzCapabilities, PolicyEffect,
        casbin::{PolicyRequest, PolicyResponse},
    };

    use super::{
        ensure_effect_supported, ensure_valid_pattern, list_policies, policy_rule,
    };
    use crate::middlewares::auth_z::{
        AuthZDomain,
        casbin::{MODEL_CONF, register_functions},
    };

    async fn enforcer() -> Enforcer {
        let model = DefaultModel::from_str(MODEL_CONF).await.unwrap();
        let mut enforcer = Enforcer::new(model, MemoryAdapter::default())
            .await
            .unwrap();
        register_functions(&mut enforcer);
        enforcer
    }

    fn request(value: serde_json::Value) -> PolicyRequest {
        serde_json::from_value(value).unwrap()
    }

    async fn add(e: &mut Enforcer, domain: &str, value: serde_json::Value) -> bool {
        let (ptype, rule) =
            policy_rule(&AuthZDomain::new(domain.to_string()), request(value));
        e.add_named_policy(ptype, rule).await.unwrap()
    }

    fn response(
        sub: &str,
        domain: &str,
        obj: &str,
        act: &str,
        attr: &str,
        effect: PolicyEffect,
    ) -> PolicyResponse {
        PolicyResponse {
            sub: sub.to_string(),
            domain: domain.to_string(),
            obj: obj.to_string(),
            act: act.to_string(),
            attr: attr.to_string(),
            effect,
        }
    }

    #[test]
    fn effect_defaults_to_allow_and_serializes_lowercase() {
        let req = request(json!({"sub": "bob", "obj": "config", "act": "get"}));
        assert_eq!(req.effect, PolicyEffect::Allow);
        let req = request(
            json!({"sub": "bob", "obj": "config", "act": "get", "effect": "deny"}),
        );
        assert_eq!(req.effect, PolicyEffect::Deny);
        assert_eq!(
            serde_json::to_value(PolicyEffect::Deny).unwrap(),
            json!("deny")
        );
        assert!(
            serde_json::from_value::<PolicyRequest>(
                json!({"sub": "bob", "obj": "config", "act": "get", "effect": "block"})
            )
            .is_err()
        );
    }

    #[test]
    fn rule_goes_to_policy_type_by_effect() {
        let domain = AuthZDomain::new("acme_app".to_string());
        let (ptype, rule) = policy_rule(
            &domain,
            request(json!({"sub": "bob", "obj": "config", "act": "get"})),
        );
        assert_eq!(ptype, "p");
        assert_eq!(rule, ["bob", "acme_app", "config", "get", "*"]);

        let (ptype, rule) = policy_rule(
            &domain,
            request(json!({
                "sub": "bob", "obj": "default_config", "act": "update",
                "attr": "hidden.*", "effect": "deny"
            })),
        );
        assert_eq!(ptype, "p2");
        assert_eq!(
            rule,
            ["bob", "acme_app", "default_config", "update", "hidden.*"]
        );
    }

    #[tokio::test]
    async fn list_returns_allow_and_deny_rows_for_domain() {
        let mut e = enforcer().await;
        assert!(
            add(
                &mut e,
                "*",
                json!({"sub": "admin", "obj": "config", "act": "get"})
            )
            .await
        );
        assert!(
            add(
                &mut e,
                "acme_*",
                json!({"sub": "reader", "obj": "config", "act": "read", "effect": "deny"})
            )
            .await
        );
        assert!(
            add(
                &mut e,
                "acme_app",
                json!({"sub": "bob", "obj": "config", "act": "get"})
            )
            .await
        );
        assert!(
            add(
                &mut e,
                "beta_app",
                json!({"sub": "eve", "obj": "config", "act": "get", "effect": "deny"})
            )
            .await
        );

        let listed = list_policies(&e, "acme_app");
        assert_eq!(
            listed,
            [
                response("admin", "*", "config", "get", "*", PolicyEffect::Allow),
                response("bob", "acme_app", "config", "get", "*", PolicyEffect::Allow),
                response(
                    "reader",
                    "acme_*",
                    "config",
                    "read",
                    "*",
                    PolicyEffect::Deny
                ),
            ]
        );
        assert_eq!(
            list_policies(&e, "beta_app")
                .into_iter()
                .filter(|p| p.effect == PolicyEffect::Deny)
                .map(|p| p.sub)
                .collect::<Vec<_>>(),
            ["eve"]
        );
    }

    #[tokio::test]
    async fn delete_only_touches_rows_of_the_same_effect() {
        let mut e = enforcer().await;
        let body = json!({"sub": "bob", "obj": "config", "act": "get"});
        let mut deny = body.clone();
        deny["effect"] = json!("deny");
        assert!(add(&mut e, "acme_app", body.clone()).await);
        assert!(add(&mut e, "acme_app", deny.clone()).await);
        assert!(!add(&mut e, "acme_app", deny.clone()).await);

        let domain = AuthZDomain::new("acme_app".to_string());
        let (ptype, rule) = policy_rule(&domain, request(deny.clone()));
        assert!(e.remove_named_policy(ptype, rule).await.unwrap());
        assert_eq!(
            list_policies(&e, "acme_app"),
            [response(
                "bob",
                "acme_app",
                "config",
                "get",
                "*",
                PolicyEffect::Allow
            )]
        );
        let (ptype, rule) = policy_rule(&domain, request(deny));
        assert!(!e.remove_named_policy(ptype, rule).await.unwrap());
        assert!(
            e.enforce(("bob", "acme_app", "config", "get", "*"))
                .unwrap()
        );
    }

    #[test]
    fn deny_policies_can_be_turned_off_for_new_rules() {
        let on = AuthzCapabilities {
            deny_policies: true,
        };
        let off = AuthzCapabilities::default();
        assert!(ensure_effect_supported(on, PolicyEffect::Deny).is_ok());
        assert!(ensure_effect_supported(on, PolicyEffect::Allow).is_ok());
        assert!(ensure_effect_supported(off, PolicyEffect::Allow).is_ok());
        assert!(ensure_effect_supported(off, PolicyEffect::Deny).is_err());
    }

    #[test]
    fn invalid_attribute_patterns_are_rejected() {
        assert!(ensure_valid_pattern(None).is_ok());
        assert!(ensure_valid_pattern(Some("hidden.*")).is_ok());
        assert!(ensure_valid_pattern(Some("hidden[")).is_err());
    }
}
