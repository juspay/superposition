use serde::{Deserialize, Serialize};

pub mod casbin;

#[derive(Eq, PartialEq, Hash, Clone, Debug, Serialize, Deserialize, PartialOrd, Ord)]
pub enum ResourceActionType {
    Action(String),
    Group(String),
}

#[derive(Serialize, Deserialize, Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct AuthzCapabilities {
    #[serde(default)]
    pub dimension_rules: bool,
}

impl ResourceActionType {
    pub fn get_name(&self) -> &str {
        match self {
            ResourceActionType::Action(name) | ResourceActionType::Group(name) => name,
        }
    }
}
