use std::fmt;

use derive_more::{AsRef, Deref, Into};
use serde::{Deserialize, Serialize};
use serde_json::{Number, Value};
use superposition_derives::QueryParam;

use crate::{
    api::dimension::DimensionName, custom_query::QueryParam,
    database::models::NonEmptyString, Resource,
};

/// What a policy is on: every resource (`*`) or one resource.
#[derive(Deserialize, Serialize, Clone, Copy, Debug, PartialEq, Eq)]
pub enum PolicyObject {
    #[serde(rename = "*")]
    All,
    #[serde(untagged)]
    Resource(Resource),
}

impl fmt::Display for PolicyObject {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::All => f.write_str("*"),
            Self::Resource(resource) => write!(f, "{resource}"),
        }
    }
}

impl std::str::FromStr for PolicyObject {
    type Err = String;

    fn from_str(obj: &str) -> Result<Self, Self::Err> {
        match obj {
            "*" => Ok(Self::All),
            obj => obj
                .parse()
                .map(Self::Resource)
                .map_err(|_| format!("Unknown resource '{obj}'")),
        }
    }
}

#[derive(Deserialize, Serialize)]
pub struct PolicyRequest {
    pub sub: NonEmptyString,
    pub obj: PolicyObject,
    pub act: NonEmptyString,
    pub attr: Option<NonEmptyString>,
    #[serde(default)]
    pub dimension: PolicyDimension,
}

#[derive(Deserialize, Serialize, Clone, Debug, Default, PartialEq)]
#[serde(tag = "type", rename_all = "snake_case")]
pub enum PolicyDimension {
    #[default]
    All,
    AnyValue {
        dimension: DimensionName,
    },
    Exact {
        dimension: DimensionName,
        value: DimensionValue,
    },
    Pattern {
        dimension: DimensionName,
        pattern: DimensionPattern,
    },
    Unrecognized {
        raw: String,
    },
}

impl fmt::Display for PolicyDimension {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::All => write!(f, "*"),
            Self::AnyValue { dimension } => write!(f, "{}:*", **dimension),
            Self::Exact { dimension, value } => {
                let json = match value {
                    DimensionValue::String(s) => Value::from(s.as_str()),
                    DimensionValue::Number(n) => Value::Number(n.clone()),
                    DimensionValue::Bool(b) => Value::Bool(*b),
                };
                write!(f, "{}:", **dimension)?;
                json.to_string().chars().try_for_each(|c| {
                    if c == '\\' || DimensionPattern::GLOB_CHARS.contains(&c) {
                        write!(f, "\\")?;
                    }
                    write!(f, "{c}")
                })
            }
            Self::Pattern { dimension, pattern } => {
                write!(f, "{}:\"{}\"", **dimension, **pattern)
            }
            Self::Unrecognized { raw } => write!(f, "{raw}"),
        }
    }
}

impl From<&str> for PolicyDimension {
    fn from(dim: &str) -> Self {
        let unrecognized = || Self::Unrecognized {
            raw: dim.to_string(),
        };
        if dim == "*" {
            return Self::All;
        }
        let Some((dimension, rest)) = dim.split_once(':') else {
            return unrecognized();
        };
        let Ok(dimension) = DimensionName::try_from(dimension.to_string()) else {
            return unrecognized();
        };
        if rest == "*" {
            return Self::AnyValue { dimension };
        }
        let mut literal = String::new();
        let mut has_glob = false;
        let mut chars = rest.chars();
        while let Some(c) = chars.next() {
            if c == '\\' {
                let Some(next) = chars.next() else {
                    return unrecognized();
                };
                literal.push(next);
            } else {
                has_glob |= DimensionPattern::GLOB_CHARS.contains(&c);
                literal.push(c);
            }
        }
        if has_glob {
            return rest
                .strip_prefix('"')
                .and_then(|r| r.strip_suffix('"'))
                .and_then(|p| DimensionPattern::try_from(p.to_string()).ok())
                .map_or_else(unrecognized, |pattern| Self::Pattern {
                    dimension,
                    pattern,
                });
        }
        match serde_json::from_str(&literal) {
            Ok(value) => Self::Exact { dimension, value },
            Err(_) => unrecognized(),
        }
    }
}

#[derive(Deserialize, Serialize, Clone, Debug, PartialEq, AsRef, Deref, Into)]
#[serde(try_from = "String")]
pub struct DimensionPattern(String);

impl DimensionPattern {
    pub const GLOB_CHARS: [char; 6] = ['*', '?', '[', ']', '{', '}'];
}

impl TryFrom<String> for DimensionPattern {
    type Error = String;
    fn try_from(value: String) -> Result<Self, Self::Error> {
        if value.contains(Self::GLOB_CHARS) && !value.contains(['"', '\\']) {
            Ok(Self(value))
        } else {
            Err(format!(
                "{value} is not a valid dimension pattern, it must contain a glob character and no quotes or backslashes"
            ))
        }
    }
}

#[derive(Deserialize, Serialize, Clone, Debug, PartialEq)]
#[serde(untagged)]
pub enum DimensionValue {
    String(String),
    Number(Number),
    Bool(bool),
}

#[derive(Deserialize, Serialize, Clone, Debug, PartialEq)]
pub struct Policy {
    pub sub: String,
    pub domain: String,
    pub obj: String,
    pub act: String,
    pub attr: String,
    #[serde(default)]
    pub dimension: PolicyDimension,
}

impl TryFrom<Policy> for PolicyRequest {
    type Error = String;

    fn try_from(policy: Policy) -> Result<Self, Self::Error> {
        let obj = policy.obj.parse()?;
        Ok(Self {
            sub: NonEmptyString::try_from(policy.sub)
                .map_err(|_| "Rule has no subject".to_string())?,
            obj,
            act: NonEmptyString::try_from(policy.act)
                .map_err(|_| "Rule has no action".to_string())?,
            attr: NonEmptyString::try_from(policy.attr).ok(),
            dimension: policy.dimension,
        })
    }
}

#[derive(Deserialize, Serialize)]
pub struct GroupingPolicyRequest {
    pub user: NonEmptyString,
    pub role: NonEmptyString,
}

impl TryFrom<Link> for GroupingPolicyRequest {
    type Error = String;

    fn try_from(link: Link) -> Result<Self, Self::Error> {
        Ok(Self {
            user: NonEmptyString::try_from(link.user)
                .map_err(|_| "Link has no user".to_string())?,
            role: NonEmptyString::try_from(link.role)
                .map_err(|_| "Link has no role".to_string())?,
        })
    }
}

#[derive(
    Deserialize,
    Serialize,
    Clone,
    Copy,
    Debug,
    PartialEq,
    strum_macros::Display,
    strum_macros::EnumString,
)]
#[serde(rename_all = "lowercase")]
#[strum(serialize_all = "lowercase")]
pub enum CollectiveKind {
    Group,
    Role,
}

#[derive(Deserialize, Serialize)]
pub struct CollectiveRequest {
    pub name: NonEmptyString,
    pub kind: CollectiveKind,
}

#[derive(Deserialize, Serialize, QueryParam)]
pub struct CollectiveCreateQuery {
    /// Define a name already used by links or policies (an existing group or role).
    #[serde(default)]
    pub adopt: bool,
}

#[derive(Deserialize, Serialize, Clone, Debug, PartialEq)]
pub struct Collective {
    pub name: String,
    pub domain: String,
    pub kind: CollectiveKind,
}

impl Collective {
    const EVERYONE: &'static str = "*";

    pub fn everyone() -> Self {
        Self {
            name: Self::EVERYONE.to_string(),
            domain: "*".to_string(),
            kind: CollectiveKind::Group,
        }
    }

    pub fn is_builtin(name: &str) -> bool {
        name == Self::EVERYONE
    }
}

impl TryFrom<Vec<String>> for Collective {
    type Error = String;

    fn try_from(mut row: Vec<String>) -> Result<Self, Self::Error> {
        row.truncate(3);
        let [name, domain, kind] = <[String; 3]>::try_from(row)
            .map_err(|row| format!("Malformed collective row {row:?}"))?;
        let kind = kind
            .parse()
            .map_err(|_| format!("Unknown collective kind '{kind}'"))?;
        Ok(Self { name, domain, kind })
    }
}

impl From<Collective> for Vec<String> {
    fn from(collective: Collective) -> Self {
        vec![
            collective.name,
            collective.domain,
            collective.kind.to_string(),
        ]
    }
}

/// A `g` row: `user` gets `role` in `domain`.
#[derive(Deserialize, Serialize, Clone, Debug, PartialEq)]
pub struct Link {
    pub user: String,
    pub role: String,
    pub domain: String,
}

impl TryFrom<Vec<String>> for Link {
    type Error = String;

    fn try_from(mut row: Vec<String>) -> Result<Self, Self::Error> {
        row.truncate(3);
        let [user, role, domain] = <[String; 3]>::try_from(row)
            .map_err(|row| format!("Malformed link row {row:?}"))?;
        Ok(Self { user, role, domain })
    }
}

impl From<Link> for Vec<String> {
    fn from(link: Link) -> Self {
        vec![link.user, link.role, link.domain]
    }
}

/// A `g` row or a `p` row.
#[derive(Deserialize, Serialize, Clone, Debug, PartialEq)]
pub enum CasbinRule {
    Link(Link),
    Policy(Policy),
}

impl CasbinRule {
    pub fn domain(&self) -> &str {
        match self {
            Self::Link(link) => &link.domain,
            Self::Policy(policy) => &policy.domain,
        }
    }

    /// Who the rule is about: the link's user or the policy's subject.
    pub fn holder(&self) -> &str {
        match self {
            Self::Link(link) => &link.user,
            Self::Policy(policy) => &policy.sub,
        }
    }

    /// What the holder gets: the link's role, or the policy's subject.
    pub fn target(&self) -> &str {
        match self {
            Self::Link(link) => &link.role,
            Self::Policy(policy) => &policy.sub,
        }
    }

    pub fn mentions(&self, name: &str) -> bool {
        match self {
            Self::Link(link) => link.user == name || link.role == name,
            Self::Policy(policy) => policy.sub == name,
        }
    }
}

impl fmt::Display for CasbinRule {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Link(l) => write!(f, "{} -> {} at {}", l.user, l.role, l.domain),
            Self::Policy(p) => {
                write!(f, "allow {} on {} at {}", p.act, p.obj, p.domain)
            }
        }
    }
}

/// An action in an action group; `domain` is `None` for global groups.
#[derive(Deserialize, Serialize, Clone, Debug, PartialEq)]
pub struct ActionGroupMember {
    pub resource: Resource,
    pub action: String,
    pub action_group: String,
    pub domain: Option<String>,
}

impl ActionGroupMember {
    /// Reads a global action group row (`g3`): `resource:action, group`.
    pub fn from_global_row(row: Vec<String>) -> Result<Self, String> {
        let [pair, action_group] = <[String; 2]>::try_from(row)
            .map_err(|row| format!("Malformed action group row {row:?}"))?;
        Self::new(&pair, action_group, None)
    }

    /// Reads a domain action group row (`g2`): `resource:action, domain, group`.
    pub fn from_domain_row(row: Vec<String>) -> Result<Self, String> {
        let [pair, domain, action_group] = <[String; 3]>::try_from(row)
            .map_err(|row| format!("Malformed action group row {row:?}"))?;
        Self::new(&pair, action_group, Some(domain))
    }

    fn new(
        pair: &str,
        action_group: String,
        domain: Option<String>,
    ) -> Result<Self, String> {
        let (resource, action) = pair
            .split_once(':')
            .ok_or_else(|| format!("Malformed resource action '{pair}'"))?;
        let resource = resource
            .parse()
            .map_err(|_| format!("Unknown resource '{resource}'"))?;
        Ok(Self {
            resource,
            action: action.to_string(),
            action_group,
            domain,
        })
    }
}

impl fmt::Display for ActionGroupMember {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{} {}", self.action, self.resource)
    }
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

#[cfg(test)]
mod tests {
    use serde_json::json;

    use super::{PolicyDimension, PolicyRequest};

    fn dimension(value: serde_json::Value) -> PolicyDimension {
        serde_json::from_value(value).unwrap()
    }

    #[test]
    fn dimensions_encode_and_decode() {
        for (input, encoded) in [
            (json!({"type": "all"}), "*"),
            (
                json!({"type": "any_value", "dimension": "country"}),
                "country:*",
            ),
            (
                json!({"type": "exact", "dimension": "country", "value": "IN"}),
                r#"country:"IN""#,
            ),
            (
                json!({"type": "exact", "dimension": "build", "value": 1}),
                "build:1",
            ),
            (
                json!({"type": "exact", "dimension": "beta", "value": true}),
                "beta:true",
            ),
            (
                json!({"type": "exact", "dimension": "path", "value": "/a*b"}),
                r#"path:"/a\*b""#,
            ),
            (
                json!({"type": "exact", "dimension": "path", "value": "a\\b"}),
                r#"path:"a\\\\b""#,
            ),
            (
                json!({"type": "pattern", "dimension": "app", "pattern": "v1*"}),
                r#"app:"v1*""#,
            ),
        ] {
            let s = dimension(input);
            assert_eq!(s.to_string(), encoded);
            assert_eq!(PolicyDimension::from(encoded), s);
        }
        for raw in ["*:*", "country", r#"app:v1\*x*"#, "build:1x"] {
            assert_eq!(
                PolicyDimension::from(raw),
                PolicyDimension::Unrecognized {
                    raw: raw.to_string()
                }
            );
        }
        assert_eq!(
            serde_json::from_value::<PolicyRequest>(
                json!({"sub": "bob", "obj": "context", "act": "create"})
            )
            .unwrap()
            .dimension,
            PolicyDimension::All
        );
    }

    #[test]
    fn malformed_dimensions_fail_to_deserialize() {
        for s in [
            json!({"type": "any_value", "dimension": "a:b"}),
            json!({"type": "pattern", "dimension": "app", "pattern": "v1"}),
            json!({"type": "pattern", "dimension": "app", "pattern": "a\"*"}),
            json!({"type": "pattern", "dimension": "app", "pattern": "a\\*"}),
            json!({"type": "exact", "dimension": "d", "value": {"a": 1}}),
        ] {
            assert!(serde_json::from_value::<PolicyDimension>(s).is_err());
        }
    }
}
