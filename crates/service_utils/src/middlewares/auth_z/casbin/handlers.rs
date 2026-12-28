use std::collections::HashMap;

use actix_web::{
    HttpResponse, Scope, delete, get, post,
    web::{Data, Json, Path, Query},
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
        AuthzCapabilities, ResourceActionType,
        casbin::{
            ActionGroupMember, ActionGroupPolicyRequest, ActionResponse, Collective,
            CollectiveCreateQuery, CollectiveRequest, GroupingPolicyRequest, Link,
            Policy, PolicyDimension, PolicyObject, PolicyRequest,
        },
    },
    database::superposition_schema::superposition::organisations,
    result as superposition,
};

use crate::{
    middlewares::auth_z::{
        AuthZDomain, AuthZManager,
        authorization::Authorizer,
        casbin::{
            CasbinPolicyEngine,
            collectives::{COLLECTIVE_POLICY_TYPE, Collectives},
            domain_matcher,
        },
    },
    service::types::DbConnection,
};

declare_resource!(Auth);

fn policy_rule(domain: &AuthZDomain, body: PolicyRequest) -> Vec<String> {
    vec![
        body.sub.into_inner(),
        domain.to_string(),
        body.obj.to_string(),
        body.act.into_inner(),
        body.attr.map(|a| a.into_inner()).unwrap_or("*".to_string()),
        body.dimension.to_string(),
    ]
}

fn ensure_valid_dimension(
    capabilities: AuthzCapabilities,
    dimension: &PolicyDimension,
) -> superposition::Result<()> {
    match dimension {
        PolicyDimension::All => return Ok(()),
        PolicyDimension::Unrecognized { .. } => {
            return Err(bad_argument!("Unrecognized dimensions cannot be added"));
        }
        _ => {}
    }
    if !capabilities.dimension_rules {
        return Err(bad_argument!(
            "Dimension rules are disabled for this deployment"
        ));
    }
    match dimension {
        PolicyDimension::Pattern { pattern, .. }
            if super::compile_pattern(&dimension.to_string()).is_none() =>
        {
            Err(bad_argument!("Invalid dimension pattern '{}'", **pattern))
        }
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

fn list_policies(enforcer: &Enforcer, domain: &str) -> Vec<Policy> {
    enforcer
        .policies()
        .filter(|policy| domain_matcher(domain, &policy.domain))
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
        .service(add_collective_handler)
        .service(delete_collective_handler)
        .service(list_collective_handler)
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
        .service(add_collective_handler)
        .service(delete_collective_handler)
        .service(list_collective_handler)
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
        .service(add_collective_handler)
        .service(delete_collective_handler)
        .service(list_collective_handler)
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
    ensure_valid_pattern(body.attr.as_ref().map(|a| a.inner()))?;
    ensure_valid_dimension(data.capabilities(), &body.dimension)?;
    let added = data
        .enforcer_mut(async |enforcer| {
            let action_map = data.get_resource_action_map(enforcer, domain.clone());
            let act = body.act.to_string();
            let valid = match body.obj {
                PolicyObject::Resource(resource) => action_map
                    .get(&resource)
                    .is_some_and(|actions| actions.iter().any(|a| a.get_name() == act)),
                PolicyObject::All => {
                    act == "*"
                        || action_map.values().flatten().any(|a| a.get_name() == act)
                }
            };
            if !valid {
                return Err(bad_argument!(
                    "The action '{}' is not valid for resource '{}'",
                    act,
                    body.obj
                ));
            }

            enforcer.ensure_no_collective_below(&body.sub, &domain.to_string())?;
            enforcer
                .add_policy(policy_rule(&domain, body))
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
            enforcer
                .remove_policy(policy_rule(&domain, body))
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
) -> superposition::Result<Json<Vec<Policy>>> {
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
    let link = Link {
        user: body.user.into_inner(),
        role: body.role.into_inner(),
        domain: domain.to_string(),
    };
    let added = data
        .enforcer_mut(async |enforcer| {
            enforcer.ensure_linkable(&link)?;
            enforcer
                .add_grouping_policy(link.into())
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
) -> superposition::Result<Json<Vec<Link>>> {
    let data = data.try_get_casbin_policy_engine()?;
    let dom = domain.to_string();
    let links = data
        .enforcer(async |enforcer| {
            Ok(enforcer
                .links()
                .filter(|link| domain_matcher(&dom, &link.domain))
                .collect::<Vec<_>>())
        })
        .await
        .map_err(|e| unexpected_error!(e))?;
    Ok(Json(links))
}

#[authorized]
#[post("/collectives")]
async fn add_collective_handler(
    data: Data<AuthZManager>,
    body: Json<CollectiveRequest>,
    query: Query<CollectiveCreateQuery>,
    domain: AuthZDomain,
) -> superposition::Result<Json<ActionResponse>> {
    let data = data.try_get_casbin_policy_engine()?;
    let CollectiveRequest { name, kind } = body.into_inner();
    let collective = Collective {
        name: name.into_inner(),
        domain: domain.to_string(),
        kind,
    };
    let message = format!("Created {} '{}'", collective.kind, collective.name);
    data.enforcer_mut(async |enforcer| {
        enforcer.ensure_creatable(&collective, query.adopt)?;
        enforcer
            .add_named_policy(COLLECTIVE_POLICY_TYPE, collective.into())
            .await
            .map_err(|e| unexpected_error!("{}", e))
    })
    .await?;
    Ok(Json(ActionResponse { message }))
}

#[authorized]
#[delete("/collectives")]
async fn delete_collective_handler(
    data: Data<AuthZManager>,
    body: Json<CollectiveRequest>,
    domain: AuthZDomain,
) -> superposition::Result<Json<ActionResponse>> {
    let data = data.try_get_casbin_policy_engine()?;
    let CollectiveRequest { name, kind } = body.into_inner();
    let collective = Collective {
        name: name.into_inner(),
        domain: domain.to_string(),
        kind,
    };
    let message = format!("Deleted {} '{}'", collective.kind, collective.name);
    data.enforcer_mut(async |enforcer| {
        enforcer.ensure_deletable(&collective)?;
        enforcer
            .remove_named_policy(COLLECTIVE_POLICY_TYPE, collective.into())
            .await
            .map_err(|e| unexpected_error!("{}", e))
    })
    .await?;
    Ok(Json(ActionResponse { message }))
}

#[authorized]
#[get("/collectives")]
async fn list_collective_handler(
    data: Data<AuthZManager>,
    domain: AuthZDomain,
) -> superposition::Result<Json<Vec<Collective>>> {
    let data = data.try_get_casbin_policy_engine()?;
    let dom = domain.to_string();
    let collectives = data
        .enforcer(async |enforcer| Ok(enforcer.get_collectives(&dom)))
        .await
        .map_err(|e| unexpected_error!(e))?;
    Ok(Json(collectives))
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
) -> superposition::Result<Json<Vec<ActionGroupMember>>> {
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
) -> superposition::Result<Json<Vec<ActionGroupMember>>> {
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
    use superposition_types::Resource;
    use superposition_types::api::authz::{
        AuthzCapabilities,
        casbin::{Policy, PolicyDimension, PolicyObject, PolicyRequest},
    };

    use super::{
        ensure_valid_dimension, ensure_valid_pattern, list_policies, policy_rule,
    };
    use crate::middlewares::auth_z::{
        AuthZDomain,
        casbin::{MODEL_CONF, compile_pattern, register_functions},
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
        e.add_policy(policy_rule(
            &AuthZDomain::new(domain.to_string()),
            request(value),
        ))
        .await
        .unwrap()
    }

    fn response(sub: &str, domain: &str, obj: &str, act: &str, attr: &str) -> Policy {
        Policy {
            sub: sub.to_string(),
            domain: domain.to_string(),
            obj: obj.to_string(),
            act: act.to_string(),
            attr: attr.to_string(),
            dimension: PolicyDimension::All,
        }
    }

    #[test]
    fn policy_object_is_a_plain_string() {
        let all = request(json!({"sub": "admin", "obj": "*", "act": "*"}));
        assert_eq!(all.obj, PolicyObject::All);
        let one = request(json!({"sub": "bob", "obj": "config", "act": "get"}));
        assert_eq!(one.obj, PolicyObject::Resource(Resource::Config));
        assert_eq!(serde_json::to_value(all.obj).unwrap(), json!("*"));
        assert_eq!(serde_json::to_value(one.obj).unwrap(), json!("config"));
        assert!(
            serde_json::from_value::<PolicyRequest>(
                json!({"sub": "bob", "obj": "nope", "act": "get"})
            )
            .is_err()
        );
    }

    #[test]
    fn rule_fields() {
        let domain = AuthZDomain::new("acme_app".to_string());
        let rule = policy_rule(
            &domain,
            request(json!({"sub": "bob", "obj": "config", "act": "get"})),
        );
        assert_eq!(rule, ["bob", "acme_app", "config", "get", "*", "*"]);

        let rule = policy_rule(
            &domain,
            request(json!({
                "sub": "bob", "obj": "default_config", "act": "update", "attr": "hidden.*"
            })),
        );
        assert_eq!(
            rule,
            [
                "bob",
                "acme_app",
                "default_config",
                "update",
                "hidden.*",
                "*"
            ]
        );
    }

    #[tokio::test]
    async fn list_returns_rows_visible_at_domain() {
        let mut e = enforcer().await;
        for (domain, body) in [
            ("*", json!({"sub": "admin", "obj": "config", "act": "get"})),
            (
                "acme_*",
                json!({"sub": "reader", "obj": "config", "act": "read"}),
            ),
            (
                "acme_app",
                json!({"sub": "bob", "obj": "config", "act": "get"}),
            ),
            (
                "beta_app",
                json!({"sub": "eve", "obj": "config", "act": "get"}),
            ),
        ] {
            assert!(add(&mut e, domain, body).await);
        }

        assert_eq!(
            list_policies(&e, "acme_app"),
            [
                response("admin", "*", "config", "get", "*"),
                response("reader", "acme_*", "config", "read", "*"),
                response("bob", "acme_app", "config", "get", "*"),
            ]
        );
    }

    #[test]
    fn invalid_attribute_patterns_are_rejected() {
        assert!(ensure_valid_pattern(None).is_ok());
        assert!(ensure_valid_pattern(Some("hidden.*")).is_ok());
        assert!(ensure_valid_pattern(Some("hidden[")).is_err());
    }

    fn dimension(value: serde_json::Value) -> PolicyDimension {
        serde_json::from_value(value).unwrap()
    }

    #[test]
    fn encoded_dimensions_match_condition_values() {
        let matches = |s: serde_json::Value, value: serde_json::Value| {
            compile_pattern(&dimension(s).to_string())
                .unwrap()
                .is_match(format!("d:{value}"))
        };
        let exact =
            |v: serde_json::Value| json!({"type": "exact", "dimension": "d", "value": v});
        let any = json!({"type": "any_value", "dimension": "d"});
        let pattern = json!({"type": "pattern", "dimension": "d", "pattern": "v1*"});
        assert!(matches(exact(json!("a*b")), json!("a*b")));
        assert!(!matches(exact(json!("a*b")), json!("aXb")));
        assert!(matches(exact(json!("a\\b")), json!("a\\b")));
        assert!(matches(exact(json!("a\"b")), json!("a\"b")));
        assert!(matches(exact(json!(1)), json!(1)));
        assert!(!matches(exact(json!(1)), json!("1")));
        assert!(matches(any.clone(), json!("x")));
        assert!(matches(any, json!(2)));
        assert!(matches(pattern.clone(), json!("v1.2")));
        assert!(!matches(pattern, json!("v2")));
    }

    #[test]
    fn dimension_input_is_validated() {
        let on = AuthzCapabilities {
            dimension_rules: true,
        };
        let off = AuthzCapabilities::default();
        let check =
            |caps, s: serde_json::Value| ensure_valid_dimension(caps, &dimension(s));
        let country = json!({"type": "any_value", "dimension": "country"});
        assert!(check(off, json!({"type": "all"})).is_ok());
        assert!(check(off, country.clone()).is_err());
        assert!(check(on, country).is_ok());
        assert!(check(on, json!({"type": "unrecognized", "raw": "*:*"})).is_err());
        let pattern =
            |p: &str| json!({"type": "pattern", "dimension": "app", "pattern": p});
        assert!(check(on, pattern("v1*")).is_ok());
        assert!(check(on, pattern("v1[")).is_err());
    }

    #[tokio::test]
    async fn list_decodes_dimensions() {
        let mut e = enforcer().await;
        let dim = json!({"type": "exact", "dimension": "country", "value": "IN"});
        assert!(
            add(
                &mut e,
                "acme_app",
                json!({"sub": "bob", "obj": "context", "act": "create", "dimension": dim}),
            )
            .await
        );
        let listed = list_policies(&e, "acme_app");
        assert_eq!(listed.len(), 1);
        assert_eq!(listed[0].dimension, dimension(dim));
    }
}
