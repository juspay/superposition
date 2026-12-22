use std::{collections::HashSet, fmt};

use casbin::{Enforcer, MgmtApi};
use superposition_types::{
    api::authz::casbin::{
        CasbinRule, Collective, CollectiveKind, Link, Policy, PolicyDimension,
    },
    result::AppError,
};

use super::domain_matcher;

pub const COLLECTIVE_POLICY_TYPE: &str = "p2";
const MAX_LINK_DEPTH: usize = 5;

#[derive(Clone, Copy)]
pub enum Reach {
    Visible,
    AtOrBelow,
    Path,
}

impl Reach {
    fn includes(self, domain: &str, row_domain: &str) -> bool {
        match self {
            Self::Visible => domain_matcher(domain, row_domain),
            Self::AtOrBelow => domain_matcher(row_domain, domain),
            Self::Path => {
                domain_matcher(domain, row_domain) || domain_matcher(row_domain, domain)
            }
        }
    }
}

struct Usages<'a>(&'a [CasbinRule]);

impl fmt::Display for Usages<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        const SHOWN: usize = 5;
        for (i, usage) in self.0.iter().take(SHOWN).enumerate() {
            if i > 0 {
                f.write_str("; ")?;
            }
            write!(f, "{usage}")?;
        }
        if self.0.len() > SHOWN {
            write!(f, " and {} more", self.0.len() - SHOWN)?;
        }
        Ok(())
    }
}

#[derive(Debug, thiserror::Error)]
pub enum CollectiveError {
    #[error("'{0}' is built in; it cannot be deleted or given members")]
    BuiltIn(String),
    #[error("'{}' is already defined as a {} at {}", .0.name, .0.kind, .0.domain)]
    AlreadyDefined(Collective),
    #[error("'{}' is not a {} defined at {}", .0.name, .0.kind, .0.domain)]
    NotDefined(Collective),
    #[error("'{}' is a {} defined at {}; it cannot be used here", .0.name, .0.kind, .0.domain)]
    DefinedBelow(Collective),
    #[error("'{0}' is not a group or role defined at this level or above")]
    UnknownTarget(String),
    #[error("'{name}' is in use: {}", Usages(uses))]
    InUse { name: String, uses: Vec<CasbinRule> },
    #[error("A role cannot be a member of a group")]
    RoleInGroup,
    #[error("'{}' -> '{}' would create a cycle", .0.user, .0.role)]
    Cycle(Link),
    #[error("'{}' -> '{}' would make a chain of {1} links; the limit is {MAX_LINK_DEPTH}", .0.user, .0.role)]
    TooDeep(Link, usize),
}

impl From<CollectiveError> for AppError {
    fn from(error: CollectiveError) -> Self {
        AppError::BadArgument(error.to_string())
    }
}

#[derive(Clone, Copy)]
enum Direction {
    Roles,
    Members,
}

struct LinkGraph(Vec<Link>);

impl LinkGraph {
    fn next<'a>(
        &'a self,
        node: &'a str,
        direction: Direction,
    ) -> impl Iterator<Item = &'a str> {
        self.0.iter().filter_map(move |link| match direction {
            Direction::Roles if link.user == node => Some(link.role.as_str()),
            Direction::Members if link.role == node => Some(link.user.as_str()),
            _ => None,
        })
    }

    fn reaches(&self, from: &str, to: &str) -> bool {
        let mut seen = HashSet::new();
        let mut stack = vec![from];
        while let Some(node) = stack.pop() {
            if node == to {
                return true;
            }
            if seen.insert(node) {
                stack.extend(self.next(node, Direction::Roles));
            }
        }
        false
    }

    fn depth<'a>(
        &'a self,
        node: &'a str,
        direction: Direction,
        visiting: &mut HashSet<&'a str>,
    ) -> usize {
        if !visiting.insert(node) {
            return 0;
        }
        let depth = self
            .next(node, direction)
            .map(|next| 1 + self.depth(next, direction, visiting))
            .max()
            .unwrap_or(0);
        visiting.remove(node);
        depth
    }

    fn chain_through(&self, link: &Link) -> usize {
        self.depth(&link.user, Direction::Members, &mut HashSet::new())
            + 1
            + self.depth(&link.role, Direction::Roles, &mut HashSet::new())
    }
}

pub trait Collectives {
    fn collectives(&self) -> impl Iterator<Item = Collective>;
    fn links(&self) -> impl Iterator<Item = Link>;
    fn policies(&self) -> impl Iterator<Item = Policy>;

    /// returns the collectives visible at the domain
    fn get_collectives(&self, domain: &str) -> Vec<Collective> {
        self.collectives()
            .filter(|c| Reach::Visible.includes(domain, &c.domain))
            .collect()
    }

    /// returns the kind of the collective, if visible
    fn collective_kind(&self, name: &str, domain: &str) -> Option<CollectiveKind> {
        self.collectives()
            .find(|c| c.name == name && Reach::Visible.includes(domain, &c.domain))
            .map(|c| c.kind)
    }

    fn ensure_name_unused(
        &self,
        name: &str,
        domain: &str,
        reach: Reach,
    ) -> Result<(), CollectiveError> {
        let uses: Vec<CasbinRule> = self
            .links()
            .map(CasbinRule::Link)
            .chain(self.policies().map(CasbinRule::Policy))
            .filter(|u| u.mentions(name) && reach.includes(domain, u.domain()))
            .collect();

        if uses.is_empty() {
            Ok(())
        } else {
            Err(CollectiveError::InUse {
                name: name.to_string(),
                uses,
            })
        }
    }

    /// Rejects a group or role defined at a level below `domain`, since that definition is not
    /// visible here.
    fn ensure_no_collective_below(
        &self,
        name: &str,
        domain: &str,
    ) -> Result<(), CollectiveError> {
        match self.collectives().find(|c| {
            c.name == name
                && c.domain != domain
                && Reach::AtOrBelow.includes(domain, &c.domain)
        }) {
            Some(collective) => Err(CollectiveError::DefinedBelow(collective)),
            None => Ok(()),
        }
    }

    fn ensure_creatable(
        &self,
        collective: &Collective,
        adopt: bool,
    ) -> Result<(), CollectiveError> {
        if let Some(existing) = self.collectives().find(|c| {
            c.name == collective.name
                && Reach::Path.includes(&collective.domain, &c.domain)
        }) {
            return Err(CollectiveError::AlreadyDefined(existing));
        }
        if adopt {
            Ok(())
        } else {
            self.ensure_name_unused(&collective.name, &collective.domain, Reach::Path)
        }
    }

    fn ensure_deletable(&self, collective: &Collective) -> Result<(), CollectiveError> {
        if Collective::is_builtin(&collective.name) {
            return Err(CollectiveError::BuiltIn(collective.name.clone()));
        }
        if !self.collectives().any(|c| &c == collective) {
            return Err(CollectiveError::NotDefined(collective.clone()));
        }
        self.ensure_name_unused(&collective.name, &collective.domain, Reach::AtOrBelow)
    }

    fn ensure_linkable(&self, link: &Link) -> Result<(), CollectiveError> {
        if Collective::is_builtin(&link.role) {
            return Err(CollectiveError::BuiltIn(link.role.clone()));
        }
        self.ensure_no_collective_below(&link.user, &link.domain)?;
        self.ensure_no_collective_below(&link.role, &link.domain)?;
        let target = self
            .collective_kind(&link.role, &link.domain)
            .ok_or_else(|| CollectiveError::UnknownTarget(link.role.clone()))?;
        if target == CollectiveKind::Group
            && self.collective_kind(&link.user, &link.domain)
                == Some(CollectiveKind::Role)
        {
            return Err(CollectiveError::RoleInGroup);
        }
        let graph = LinkGraph(
            self.links()
                .filter(|l| Reach::Path.includes(&link.domain, &l.domain))
                .collect(),
        );
        if link.user == link.role || graph.reaches(&link.role, &link.user) {
            return Err(CollectiveError::Cycle(link.clone()));
        }
        match graph.chain_through(link) {
            depth if depth > MAX_LINK_DEPTH => {
                Err(CollectiveError::TooDeep(link.clone(), depth))
            }
            _ => Ok(()),
        }
    }
}

impl Collectives for Enforcer {
    fn collectives(&self) -> impl Iterator<Item = Collective> {
        std::iter::once(Collective::everyone()).chain(
            self.get_named_policy(COLLECTIVE_POLICY_TYPE)
                .into_iter()
                .filter_map(|row| Collective::try_from(row).ok()),
        )
    }

    fn links(&self) -> impl Iterator<Item = Link> {
        self.get_grouping_policy()
            .into_iter()
            .filter_map(|row| Link::try_from(row).ok())
    }

    fn policies(&self) -> impl Iterator<Item = Policy> {
        self.get_policy().into_iter().map(|row| {
            let mut fields = row.into_iter();
            let mut field = || fields.next().unwrap_or_default();
            Policy {
                sub: field(),
                domain: field(),
                obj: field(),
                act: field(),
                attr: field(),
                dimension: PolicyDimension::from(field().as_str()),
            }
        })
    }
}

#[cfg(test)]
mod tests {
    use casbin::{CoreApi, DefaultModel, Enforcer, MemoryAdapter, MgmtApi};
    use superposition_types::api::authz::casbin::{Collective, CollectiveKind};

    use superposition_types::api::authz::casbin::Link;

    use super::{COLLECTIVE_POLICY_TYPE, CollectiveError, Collectives};
    use crate::middlewares::auth_z::casbin::MODEL_CONF;

    fn collective(name: &str, domain: &str, kind: CollectiveKind) -> Collective {
        Collective {
            name: name.to_string(),
            domain: domain.to_string(),
            kind,
        }
    }

    fn link(user: &str, role: &str, domain: &str) -> Link {
        Link {
            user: user.to_string(),
            role: role.to_string(),
            domain: domain.to_string(),
        }
    }

    async fn enforcer(
        collectives: &[Collective],
        links: &[Link],
        rules: &[[&str; 4]],
    ) -> Enforcer {
        let model = DefaultModel::from_str(MODEL_CONF).await.unwrap();
        let mut e = Enforcer::new(model, MemoryAdapter::default())
            .await
            .unwrap();
        for c in collectives {
            e.add_named_policy(COLLECTIVE_POLICY_TYPE, c.clone().into())
                .await
                .unwrap();
        }
        for l in links {
            e.add_grouping_policy(l.clone().into()).await.unwrap();
        }
        for r in rules {
            let mut rule = r.map(String::from).to_vec();
            rule.resize(6, "*".to_string());
            e.add_policy(rule).await.unwrap();
        }
        e
    }

    use CollectiveKind::{Group, Role};

    #[tokio::test]
    async fn collectives_listed_where_visible_with_everyone() {
        let e = enforcer(
            &[
                collective("admin", "*", Role),
                collective("payments", "acme_*", Group),
                collective("app_team", "acme_app", Group),
                collective("beta_team", "beta_*", Group),
            ],
            &[],
            &[],
        )
        .await;
        let names = |dom| {
            e.get_collectives(dom)
                .into_iter()
                .map(|c| c.name)
                .collect::<Vec<_>>()
        };
        assert_eq!(names("*"), ["*", "admin"]);
        assert_eq!(names("acme_*"), ["*", "admin", "payments"]);
        assert_eq!(names("acme_app"), ["*", "admin", "payments", "app_team"]);
        assert_eq!(names("acme_other"), ["*", "admin", "payments"]);
        assert_eq!(e.get_collectives("*")[0].kind, Group);
    }

    #[tokio::test]
    async fn create_rejects_clashes_along_the_path() {
        let e = enforcer(
            &[
                collective("payments", "acme_*", Group),
                collective("app_team", "acme_app", Group),
            ],
            &[link("alice@x.com", "payments", "acme_app")],
            &[["bob@x.com", "acme_other", "config", "read"]],
        )
        .await;
        let create = |name, dom| e.ensure_creatable(&collective(name, dom, Group), false);
        let adopt = |name, dom| e.ensure_creatable(&collective(name, dom, Group), true);
        assert!(create("*", "acme_app").is_err());
        assert!(create("payments", "acme_app").is_err());
        assert!(create("payments", "*").is_err());
        assert!(create("app_team", "acme_*").is_err());
        assert!(create("app_team", "acme_other").is_ok());
        assert!(create("payments", "beta_*").is_ok());
        assert!(create("alice@x.com", "acme_*").is_err());
        assert!(create("bob@x.com", "acme_*").is_err());
        assert!(adopt("alice@x.com", "acme_*").is_ok());
        assert!(adopt("payments", "acme_app").is_err());
        assert!(create("editors", "acme_app").is_ok());
    }

    #[tokio::test]
    async fn delete_needs_a_definition_unused_at_its_level_or_below() {
        let e = enforcer(
            &[
                collective("maker", "acme_*", Role),
                collective("unused", "acme_*", Role),
                collective("payments", "acme_*", Group),
            ],
            &[link("payments", "maker", "acme_*")],
            &[["maker", "acme_app", "experiment", "create"]],
        )
        .await;
        let delete = |name, dom, kind| e.ensure_deletable(&collective(name, dom, kind));
        assert!(delete("maker", "acme_*", Role).is_err());
        assert!(delete("payments", "acme_*", Group).is_err());
        assert!(delete("unused", "acme_*", Role).is_ok());
        assert!(matches!(
            delete("unused", "acme_*", Group),
            Err(CollectiveError::NotDefined(_))
        ));
        assert!(matches!(
            delete("unused", "acme_app", Role),
            Err(CollectiveError::NotDefined(_))
        ));
        assert!(delete("*", "*", Group).is_err());
    }

    #[tokio::test]
    async fn links_need_a_defined_target_and_valid_kinds() {
        let e = enforcer(
            &[
                collective("admin", "*", Role),
                collective("maker", "acme_*", Role),
                collective("payments", "acme_*", Group),
                collective("app_team", "acme_app", Group),
            ],
            &[],
            &[],
        )
        .await;
        let check = |user, role, dom| e.ensure_linkable(&link(user, role, dom));
        assert!(check("alice@x.com", "payments", "acme_app").is_ok());
        assert!(check("alice@x.com", "maker", "acme_app").is_ok());
        assert!(check("alice@x.com", "admin", "acme_*").is_ok());
        assert!(check("payments", "maker", "acme_*").is_ok());
        assert!(check("app_team", "payments", "acme_app").is_ok());
        assert!(check("maker", "admin", "acme_*").is_ok());
        assert!(check("alice@x.com", "bob@x.com", "acme_app").is_err());
        assert!(check("alice@x.com", "app_team", "acme_*").is_err());
        assert!(check("alice@x.com", "maker", "beta_app").is_err());
        assert!(check("maker", "payments", "acme_*").is_err());
        assert!(check("*", "maker", "acme_*").is_ok());
        assert!(check("alice@x.com", "*", "acme_*").is_err());
        assert!(check("app_team", "maker", "acme_*").is_err());
    }

    #[tokio::test]
    async fn links_reject_cycles_and_long_chains() {
        let e = enforcer(
            &[
                collective("g1", "acme_*", Group),
                collective("g2", "acme_*", Group),
                collective("g3", "acme_*", Group),
                collective("r1", "acme_*", Role),
                collective("r2", "acme_*", Role),
            ],
            &[
                link("g1", "g2", "acme_*"),
                link("g2", "g3", "acme_*"),
                link("r1", "r2", "acme_app"),
            ],
            &[],
        )
        .await;
        let check = |user, role, dom| e.ensure_linkable(&link(user, role, dom));
        assert!(check("g3", "g1", "acme_*").is_err());
        assert!(check("g1", "g1", "acme_*").is_err());
        assert!(check("r2", "r1", "acme_app").is_err());
        assert!(check("r2", "r1", "acme_*").is_err());
        assert!(check("r2", "r1", "acme_other").is_ok());
        assert!(check("alice@x.com", "g1", "acme_*").is_ok());
        assert!(check("g3", "r1", "acme_app").is_ok());

        let e = enforcer(
            &[
                collective("g1", "acme_*", Group),
                collective("g2", "acme_*", Group),
                collective("r1", "acme_*", Role),
                collective("r2", "acme_*", Role),
                collective("r3", "acme_*", Role),
                collective("r4", "acme_*", Role),
            ],
            &[
                link("alice@x.com", "g1", "acme_*"),
                link("g1", "g2", "acme_*"),
                link("g2", "r1", "acme_*"),
                link("r1", "r2", "acme_*"),
                link("r3", "r4", "acme_*"),
            ],
            &[],
        )
        .await;
        assert!(e.ensure_linkable(&link("r2", "r3", "acme_*")).is_err());
        assert!(e.ensure_linkable(&link("r2", "r4", "acme_*")).is_ok());
    }

    #[tokio::test]
    async fn names_defined_below_cannot_be_used_above() {
        let e = enforcer(&[collective("app_team", "acme_app", Group)], &[], &[]).await;
        assert!(e.ensure_no_collective_below("app_team", "acme_app").is_ok());
        assert!(
            e.ensure_no_collective_below("app_team", "acme_other")
                .is_ok()
        );
        assert!(e.ensure_no_collective_below("app_team", "acme_*").is_err());
        assert!(e.ensure_no_collective_below("app_team", "*").is_err());
        assert!(e.ensure_no_collective_below("alice@x.com", "*").is_ok());
    }
}
