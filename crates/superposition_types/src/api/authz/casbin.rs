use serde::{Deserialize, Serialize};

use crate::{database::models::NonEmptyString, Resource};

use super::PolicyEffect;

#[derive(Deserialize, Serialize)]
pub struct PolicyRequest {
    pub sub: NonEmptyString,
    pub obj: Resource,
    pub act: NonEmptyString,
    pub attr: Option<NonEmptyString>,
    #[serde(default)]
    pub effect: PolicyEffect,
}

#[derive(Deserialize, Serialize, Clone, Debug, PartialEq, Eq)]
pub struct PolicyResponse {
    pub sub: String,
    pub domain: String,
    pub obj: String,
    pub act: String,
    pub attr: String,
    pub effect: PolicyEffect,
}

#[derive(Deserialize, Serialize)]
pub struct GroupingPolicyRequest {
    pub user: NonEmptyString,
    pub role: NonEmptyString,
}

#[derive(Deserialize, Serialize)]
pub struct ActionGroupPolicyRequest {
    pub resource: Resource,
    pub action: NonEmptyString,
    pub action_group: NonEmptyString,
}

#[derive(Deserialize, Serialize)]
pub struct ActionResponse {
    pub message: String,
}
