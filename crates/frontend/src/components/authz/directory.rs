use std::collections::{BTreeMap, BTreeSet, VecDeque};

use serde::{Deserialize, Serialize};
use serde_json::json;
use superposition_types::api::authz::casbin::{
    CasbinRule, Collective, CollectiveKind, Link, PolicyDimension,
};

use crate::api::casbin::AuthzScope;

fn dimension_label(dimension: PolicyDimension) -> String {
    match dimension {
        PolicyDimension::All => "*".to_string(),
        PolicyDimension::AnyValue { dimension } => format!("{} = any_value", *dimension),
        PolicyDimension::Exact { dimension, value } => {
            format!("{} = {}", *dimension, json!(value))
        }
        PolicyDimension::Pattern { dimension, pattern } => {
            format!("{} ~ {}", *dimension, *pattern)
        }
        PolicyDimension::Unrecognized { raw } => raw,
    }
}

/// Shows a placeholder in previews while an input is blank.
pub(super) fn or_blank(value: &str, fallback: &str) -> String {
    match value.trim() {
        "" => fallback,
        value => value,
    }
    .to_string()
}

pub(super) trait RuleView {
    fn sentence(&self) -> String;
    fn inherited_from(&self, scope: &AuthzScope) -> Option<&'static str>;
}

impl RuleView for CasbinRule {
    fn sentence(&self) -> String {
        match self {
            Self::Link(link) => {
                format!("{} has the {} role", role_label(&link.user), link.role)
            }
            Self::Policy(p) => {
                policy_head(&p.sub, &p.act, &p.obj)
                    + &join_where(&where_clauses(&p.attr, &p.dimension))
            }
        }
    }

    fn inherited_from(&self, scope: &AuthzScope) -> Option<&'static str> {
        inherited_from(self.domain(), scope)
    }
}

pub(super) fn inherited_from(domain: &str, scope: &AuthzScope) -> Option<&'static str> {
    if domain == scope.to_string() {
        None
    } else if domain == "*" {
        Some("from global")
    } else if domain.ends_with("_*") {
        Some("from organisation")
    } else {
        Some("from another scope")
    }
}

/// Who can change a row at `domain`, worded for someone viewing `scope`.
pub(super) fn control_note(domain: &str, scope: &AuthzScope) -> &'static str {
    match scope {
        _ if domain == scope.to_string() => match scope {
            AuthzScope::Admin => "added globally",
            AuthzScope::Org(_) => "added in this organisation",
            AuthzScope::Workspace(..) => "added in this workspace",
        },
        _ if domain == "*" => "set globally · ask an admin",
        _ if domain.ends_with("_*") => "set by the organisation · ask an org admin",
        _ => "set in another scope",
    }
}

pub(super) fn policy_head(sub: &str, act: &str, obj: &str) -> String {
    let who = if sub == "*" { "Everyone" } else { sub };
    let what = match (act, obj) {
        ("*", "*") => "do anything on everything".to_string(),
        ("*", obj) => format!("do anything on {obj}"),
        (act, "*") => format!("{act} everything"),
        (act, obj) => format!("{act} {obj}"),
    };
    format!("{who} can {what}")
}

pub(super) fn where_clauses(attr: &str, dimension: &PolicyDimension) -> Vec<String> {
    let mut clauses = Vec::new();
    if !matches!(attr, "" | "*") {
        clauses.push(format!("key matches {attr}"));
    }
    if *dimension != PolicyDimension::All {
        clauses.push(dimension_label(dimension.clone()));
    }
    clauses
}

fn join_where(clauses: &[String]) -> String {
    if clauses.is_empty() {
        String::new()
    } else {
        format!(" where {}", clauses.join(" and "))
    }
}

pub(super) fn scope_label(scope: &AuthzScope) -> String {
    match scope {
        AuthzScope::Admin => "every organisation and workspace".to_string(),
        AuthzScope::Org(org) => format!("all workspaces of {org}"),
        AuthzScope::Workspace(org, workspace) => format!("{org} / {workspace}"),
    }
}

/// One link in a "how … gets access" tree; `depth` 0 starts from the root.
pub(super) struct TreeLine {
    pub(super) depth: usize,
    pub(super) link: Link,
}

#[derive(Clone, Default, Serialize, Deserialize)]
pub(super) struct Directory {
    pub(super) rules: Vec<CasbinRule>,
    pub(super) collectives: Vec<Collective>,
}

impl Directory {
    pub(super) fn kind(&self, name: &str) -> Option<CollectiveKind> {
        self.collectives
            .iter()
            .find(|c| c.name == name)
            .map(|c| c.kind)
    }

    pub(super) fn of_kind(&self, kind: CollectiveKind) -> Vec<Collective> {
        self.collectives
            .iter()
            .filter(|c| c.kind == kind)
            .cloned()
            .collect()
    }

    /// Names assigned like a group or role that have no definition yet.
    pub(super) fn undefined(&self) -> BTreeSet<String> {
        self.rules
            .iter()
            .filter_map(|r| match r {
                CasbinRule::Link(Link { role, .. }) if self.kind(role).is_none() => {
                    Some(role.clone())
                }
                _ => None,
            })
            .collect()
    }

    pub(super) fn people(&self) -> BTreeSet<String> {
        let undefined = self.undefined();
        self.rules
            .iter()
            .map(|r| r.holder().to_string())
            .filter(|name| self.kind(name).is_none() && !undefined.contains(name))
            .collect()
    }

    pub(super) fn links_from(&self, name: &str) -> Vec<CasbinRule> {
        self.rules
            .iter()
            .filter(|r| matches!(r, CasbinRule::Link(Link { user, .. }) if user == name))
            .cloned()
            .collect()
    }

    pub(super) fn links_to(&self, name: &str) -> Vec<CasbinRule> {
        self.rules
            .iter()
            .filter(|r| matches!(r, CasbinRule::Link(Link { role, .. }) if role == name))
            .cloned()
            .collect()
    }

    pub(super) fn policies_of(&self, subjects: &BTreeSet<String>) -> Vec<CasbinRule> {
        self.rules
            .iter()
            .filter(|r| matches!(r, CasbinRule::Policy(p) if subjects.contains(&p.sub)))
            .cloned()
            .collect()
    }

    fn links(&self) -> impl Iterator<Item = &Link> {
        self.rules.iter().filter_map(|r| match r {
            CasbinRule::Link(link) => Some(link),
            CasbinRule::Policy(_) => None,
        })
    }

    /// Links followed from `name`, depth first.
    pub(super) fn tree(&self, name: &str) -> Vec<TreeLine> {
        let mut lines = Vec::new();
        self.walk(name, 0, &mut BTreeSet::from([name.to_string()]), &mut lines);
        lines
    }

    fn walk(
        &self,
        name: &str,
        depth: usize,
        path: &mut BTreeSet<String>,
        lines: &mut Vec<TreeLine>,
    ) {
        for link in self.links().filter(|l| l.user == name) {
            lines.push(TreeLine {
                depth,
                link: link.clone(),
            });
            if path.insert(link.role.clone()) {
                self.walk(&link.role, depth + 1, path, lines);
                path.remove(&link.role);
            }
        }
    }

    /// Shortest chain of links from one of `start` to `name`, both ends included.
    pub(super) fn chain(&self, start: &[&str], name: &str) -> Option<Vec<String>> {
        let mut queue = start.iter().map(|s| s.to_string()).collect::<VecDeque<_>>();
        let mut seen = queue.iter().cloned().collect::<BTreeSet<_>>();
        let mut parent = BTreeMap::new();
        while let Some(node) = queue.pop_front() {
            if node == name {
                let mut chain = vec![node];
                while let Some(p) = chain.last().and_then(|n| parent.get(n)) {
                    chain.push(String::clone(p));
                }
                chain.reverse();
                return Some(chain);
            }
            for link in self.links().filter(|l| l.user == node) {
                if seen.insert(link.role.clone()) {
                    parent.insert(link.role.clone(), node.clone());
                    queue.push_back(link.role.clone());
                }
            }
        }
        None
    }

    pub(super) fn reachable(&self, start: &[&str]) -> BTreeSet<String> {
        let mut found = start.iter().map(|s| s.to_string()).collect::<BTreeSet<_>>();
        loop {
            let before = found.len();
            for rule in &self.rules {
                if let CasbinRule::Link(Link { user, role, .. }) = rule
                    && found.contains(user)
                {
                    found.insert(role.clone());
                }
            }
            if found.len() == before {
                return found;
            }
        }
    }

    /// Groups and roles a person gets through a group or through Everyone, labelled with the source.
    pub(super) fn inherited(&self, name: &str) -> BTreeSet<String> {
        let direct = self
            .links_from(name)
            .iter()
            .map(|r| r.target().to_string())
            .collect::<BTreeSet<_>>();
        let direct = &direct;
        direct
            .iter()
            .map(String::as_str)
            .chain(["*"])
            .flat_map(|source| {
                self.reachable(&[source])
                    .into_iter()
                    .filter(move |r| r != source && r != "*" && !direct.contains(r))
                    .map(move |r| format!("{r} via {}", role_label(source)))
            })
            .collect()
    }

    pub(super) fn mentions(&self, name: &str, term: &str) -> bool {
        role_label(name).to_lowercase().contains(term)
            || self
                .rules
                .iter()
                .any(|r| r.mentions(name) && r.sentence().to_lowercase().contains(term))
    }
}

pub(super) fn role_label(role: &str) -> &str {
    if role == "*" { "Everyone" } else { role }
}
