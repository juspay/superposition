use futures_util::future::LocalBoxFuture;
use superposition_types::{Resource, User, result as superposition};

use crate::middlewares::auth_z::AuthZDomain;

use super::authorization::Authorizer;

pub struct NoAuth;

impl Authorizer for NoAuth {
    fn is_allowed(
        &self,
        _: &AuthZDomain,
        _: &User,
        _: &Resource,
        _: &str,
        _: Option<&[&String]>,
    ) -> LocalBoxFuture<'_, Result<bool, String>> {
        Box::pin(async { Ok(true) })
    }

    fn on_org_creation(
        &self,
        _: String,
        _: String,
    ) -> LocalBoxFuture<'_, superposition::Result<bool>> {
        Box::pin(async { Ok(true) })
    }
}
