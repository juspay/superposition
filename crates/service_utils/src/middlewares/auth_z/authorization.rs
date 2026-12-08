use std::collections::{HashMap, HashSet};

use futures_util::future::LocalBoxFuture;
use superposition_macros::{forbidden, unexpected_error};
use superposition_types::{
    Resource, User,
    api::authz::{AuthzCapabilities, ResourceActionType},
    result as superposition,
};

use crate::{middlewares::auth_z::AuthZDomain, registry::ActionRegistry};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Decision {
    Allow,
    Deny,
    NoMatch,
}

impl Decision {
    pub fn into_result(self, attr: &str) -> Result<(), AuthzError> {
        match self {
            Decision::Allow => Ok(()),
            Decision::Deny => Err(AuthzError::Denied(attr.to_string())),
            Decision::NoMatch => Err(AuthzError::NotGranted),
        }
    }
}

#[derive(Debug, PartialEq, Eq)]
pub enum AuthzError {
    Denied(String),
    NotGranted,
    Internal(String),
}

impl From<AuthzError> for superposition::AppError {
    fn from(err: AuthzError) -> Self {
        match err {
            AuthzError::Denied(attr) if attr == "*" => {
                forbidden!("This action is blocked by a deny rule.")
            }
            AuthzError::Denied(attr) => {
                forbidden!("Access to `{}` is blocked by a deny rule.", attr)
            }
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
