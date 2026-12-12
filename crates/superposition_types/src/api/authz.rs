use serde::{Deserialize, Serialize};

pub mod casbin;

#[derive(Eq, PartialEq, Hash, Clone, Debug, Serialize, Deserialize, PartialOrd, Ord)]
pub enum ResourceActionType {
    Action(String),
    Group(String),
}

#[derive(
    Deserialize,
    Serialize,
    Clone,
    Copy,
    Debug,
    Default,
    PartialEq,
    Eq,
    strum_macros::Display,
    strum_macros::EnumIter,
)]
#[serde(rename_all = "lowercase")]
#[strum(serialize_all = "lowercase")]
pub enum PolicyEffect {
    #[default]
    Allow,
    Deny,
}

#[derive(Serialize, Deserialize, Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct AuthzCapabilities {
    #[serde(default)]
    pub deny_policies: bool,
}

impl ResourceActionType {
    pub fn get_name(&self) -> &str {
        match self {
            ResourceActionType::Action(name) | ResourceActionType::Group(name) => name,
        }
    }
}
