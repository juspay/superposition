use std::collections::{HashMap, HashSet};

use futures_util::future::LocalBoxFuture;
use serde_json::{Map, Value};
use superposition_macros::{forbidden, unexpected_error};
use superposition_types::{
    Resource, User,
    api::authz::{AuthzCapabilities, ResourceActionType},
    result as superposition,
};

use crate::{middlewares::auth_z::AuthZDomain, registry::ActionRegistry};

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Dimension<'a> {
    Any,
    Empty,
    Pair(&'a str, &'a Value),
}

pub(super) fn dimensions_of(
    condition: Option<&Map<String, Value>>,
) -> Vec<Dimension<'_>> {
    match condition {
        None => vec![Dimension::Any],
        Some(c) if c.is_empty() => vec![Dimension::Empty],
        Some(c) => c.iter().map(|(d, v)| Dimension::Pair(d, v)).collect(),
    }
}

#[derive(Debug, PartialEq, Eq)]
pub enum AuthzError {
    NotGranted,
    Internal(String),
}

impl From<AuthzError> for superposition::AppError {
    fn from(err: AuthzError) -> Self {
        match err {
            AuthzError::NotGranted => {
                forbidden!("You are not authorized to perform this action.")
            }
            AuthzError::Internal(e) => {
                unexpected_error!("Error checking authorization: {}", e)
            }
        }
    }
}

pub(super) fn attributes_or_any(attributes: Option<&[&String]>) -> Vec<String> {
    match attributes {
        Some(v) if !v.is_empty() => v.iter().map(|s| s.to_string()).collect(),
        _ => vec!["*".to_string()],
    }
}

pub trait Authorizer: Sync + Send {
    fn capabilities(&self) -> AuthzCapabilities;

    fn on_org_creation(
        &self,
        organisation_id: String,
        org_admin_email: String,
    ) -> LocalBoxFuture<'_, superposition::Result<bool>>;

    fn authorize(
        &self,
        domain: &AuthZDomain,
        user: &User,
        resource: &Resource,
        action: &str,
        attributes: Option<&[&String]>,
        condition: Option<&Map<String, Value>>,
    ) -> LocalBoxFuture<'_, Result<(), AuthzError>>;

    fn get_source_resource_action_map(
        &self,
    ) -> HashMap<Resource, HashSet<ResourceActionType>> {
        ActionRegistry::group_by_resource()
            .into_iter()
            .map(|(resource, actions)| {
                let action_names = actions
                    .into_iter()
                    .map(|action| {
                        ResourceActionType::Action(action.action_name.to_string())
                    })
                    .collect();
                (resource, action_names)
            })
            .collect::<HashMap<_, _>>()
    }

    // fn get_permitted_attributes<A: Action>(
    //     &self,
    //     domain: &AuthZDomain,
    //     user: &User,
    //     resource: &Resource,
    //     action: &AuthZ<A>,
    // ) -> LocalBoxFuture<'_, Result<PermittedAttributes, String>>;

    // async fn enforce_with_context(
    //     &self,
    //     domain: &AuthZDomain,
    //     user: &User,
    //     resource: &ResourceContext,
    //     action: &Action,
    //     context: HashMap<String, Value>,
    // ) -> Result<bool>;
}

#[cfg(test)]
mod tests {
    use serde_json::{Map, Value, json};

    use super::{Dimension, dimensions_of};

    #[test]
    fn dimensions_from_condition() {
        let condition: Map<String, Value> =
            serde_json::from_value(json!({"country": "IN", "build": 1})).unwrap();
        assert_eq!(dimensions_of(None), [Dimension::Any]);
        assert_eq!(dimensions_of(Some(&Map::new())), [Dimension::Empty]);
        let dimensions = dimensions_of(Some(&condition));
        assert_eq!(dimensions.len(), 2);
        assert!(dimensions.contains(&Dimension::Pair("build", &json!(1))));
        assert!(dimensions.contains(&Dimension::Pair("country", &json!("IN"))));
    }
}
