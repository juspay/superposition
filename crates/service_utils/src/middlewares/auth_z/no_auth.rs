use futures_util::future::LocalBoxFuture;
use serde_json::{Map, Value};
use superposition_types::{
    Resource, User, api::authz::AuthzCapabilities, result as superposition,
};

use crate::middlewares::auth_z::AuthZDomain;

use super::authorization::{Authorizer, AuthzError};

pub struct NoAuth;

impl Authorizer for NoAuth {
    fn capabilities(&self) -> AuthzCapabilities {
        AuthzCapabilities::default()
    }

    fn authorize(
        &self,
        _: &AuthZDomain,
        _: &User,
        _: &Resource,
        _: &str,
        _: Option<&[&String]>,
        _: Option<&Map<String, Value>>,
    ) -> LocalBoxFuture<'_, Result<(), AuthzError>> {
        Box::pin(async { Ok(()) })
    }

    fn on_org_creation(
        &self,
        _: String,
        _: String,
    ) -> LocalBoxFuture<'_, superposition::Result<bool>> {
        Box::pin(async { Ok(true) })
    }
}
