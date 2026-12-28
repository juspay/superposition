use std::collections::BTreeSet;

use leptos::*;
use superposition_types::api::authz::casbin::{
    CasbinRule, Collective, CollectiveKind, Link,
};

use crate::{
    api::casbin::AuthzScope,
    components::{
        badge::{Pill, PillColor},
        button::IconButton,
        collapsible::Collapsible,
        tooltip::TooltipPosition,
    },
};

use super::{
    Prefill, Removal,
    directory::{
        Directory, RuleView, TreeLine, control_note, inherited_from, role_label,
        where_clauses,
    },
};

fn count(n: usize, one: &str, many: &str) -> String {
    format!("{n} {}", if n == 1 { one } else { many })
}

/// "from maker (via payments-team)" for a rule `person` gets through links.
fn source(dir: &Directory, person: &str, sub: &str) -> Option<String> {
    if sub == person {
        return None;
    }
    let chain = dir.chain(&[person, "*"], sub)?;
    let via = chain[..chain.len() - 1]
        .iter()
        .filter(|n| *n != person)
        .map(|n| role_label(n))
        .collect::<Vec<_>>();
    Some(match via.as_slice() {
        [] => format!("from {}", role_label(sub)),
        via => format!("from {} (via {})", role_label(sub), via.join(" › ")),
    })
}

fn link_phrase(dir: &Directory, line: &TreeLine, top: bool) -> String {
    let user = role_label(&line.link.user);
    let role = &line.link.role;
    match (dir.kind(role), top) {
        (Some(CollectiveKind::Group), true) => format!("Member of {role}"),
        (Some(CollectiveKind::Group), false) => format!("{user} is a member of {role}"),
        (_, true) => format!("Has role {role}"),
        (_, false) => format!("{user} has role {role}"),
    }
}

#[component]
fn AccessTree(
    dir: Directory,
    person: String,
    scope: AuthzScope,
    #[prop(into)] on_remove: Callback<CasbinRule>,
) -> impl IntoView {
    let everyone = dir.tree("*");
    let everyone_grants = !everyone.is_empty()
        || !dir
            .policies_of(&BTreeSet::from(["*".to_string()]))
            .is_empty();
    let line = |text: String, depth: usize, icon: &'static str, note: &'static str| {
        view! {
            <span
                class="flex items-center gap-2 grow"
                style=format!("padding-left: {}rem", depth * 2)
            >
                {(depth > 0).then(|| view! { <span class="text-gray-400">"└─"</span> })}
                <i class=format!("{icon} text-gray-500") />
                <span>{text}</span>
            </span>
            <span class="text-xs text-gray-500 whitespace-nowrap">{note}</span>
        }
    };
    let rows = |lines: Vec<TreeLine>, shift: usize, top: bool| {
        lines
            .into_iter()
            .map(|l| {
                let icon = match dir.kind(&l.link.role) {
                    Some(CollectiveKind::Group) => "ri-team-line",
                    _ => "ri-shield-user-line",
                };
                let own = top && l.depth == 0;
                let text = link_phrase(&dir, &l, own);
                let domain = l.link.domain.clone();
                let editable = own && inherited_from(&domain, &scope).is_none();
                let rule = CasbinRule::Link(l.link);
                view! {
                    <li class="flex items-center gap-4 py-2">
                        {line(text, l.depth + shift, icon, control_note(&domain, &scope))}
                        <div class="w-10 flex justify-end">
                            {editable
                                .then(|| {
                                    view! {
                                        <IconButton
                                            icon_class="ri-delete-bin-6-line ri-lg text-red-600"
                                            tooltip="Remove"
                                            tooltip_position=TooltipPosition::Left
                                            on_click=move |_| on_remove.call(rule.clone())
                                        />
                                    }
                                })}
                        </div>
                    </li>
                }
            })
            .collect_view()
    };
    let own = dir.tree(&person);
    view! {
        <ul class="divide-y divide-base-200">
            {own
                .is_empty()
                .then(|| {
                    view! {
                        <li class="py-2 text-sm text-gray-500">"Not in any group or role here"</li>
                    }
                })} {rows(own, 0, true)}
            {everyone_grants
                .then(|| {
                    view! {
                        <li class="flex items-center gap-4 py-2">
                            {line(
                                "Everyone".to_string(),
                                0,
                                "ri-global-line",
                                "applies to all users",
                            )} <div class="w-10" />
                        </li>
                        {rows(everyone, 1, false)}
                    }
                })}
        </ul>
    }
}

fn pill_color(kind: Option<CollectiveKind>) -> PillColor {
    match kind {
        Some(CollectiveKind::Group) => PillColor::Amber,
        Some(CollectiveKind::Role) => PillColor::Blue,
        None => PillColor::Gray,
    }
}

#[component]
fn MemberChip(
    rule: CasbinRule,
    #[prop(into)] label: String,
    kind: Option<CollectiveKind>,
    scope: AuthzScope,
    #[prop(into)] on_remove: Callback<CasbinRule>,
) -> impl IntoView {
    let inherited = rule.inherited_from(&scope);
    let title = format!(
        "{} level{}",
        level_label(rule.domain()),
        inherited
            .map(|note| format!(", {note}, read-only"))
            .unwrap_or_default()
    );
    view! {
        <Pill
            data=role_label(&label).to_string()
            color=if inherited.is_some() { PillColor::Muted } else { pill_color(kind) }
            title
            deletable=inherited.is_none()
            on_delete=move |_: String| on_remove.call(rule.clone())
        />
    }
}

#[component]
pub(super) fn PeopleTab(
    dir: Directory,
    people: Vec<String>,
    scope: AuthzScope,
    #[prop(into)] on_remove: Callback<Removal>,
    #[prop(into)] on_assign: Callback<Prefill>,
) -> impl IntoView {
    if people.is_empty() {
        return view! { <p class="text-sm text-gray-500">"No people found."</p> }
            .into_view();
    }
    let remove_rule = Callback::new(move |r| on_remove.call(Removal::Rule(r)));
    view! {
        <div class="flex flex-col gap-2">
            {people
                .into_iter()
                .map(|person| {
                    let direct = dir.links_from(&person);
                    let via = dir.inherited(&person);
                    let access = dir.policies_of(&dir.reachable(&[&person, "*"]));
                    let summary = count(access.len(), "rule", "rules");
                    let prefill = Prefill::assign_to(&person);
                    let add_rule = Prefill::rule_for(&person);
                    let body = view! {
                        <div class="flex flex-col gap-4">
                            <div class="flex flex-col gap-1">
                                <span class="text-xs font-bold uppercase text-gray-500">
                                    {format!("How {person} gets access")}
                                </span>
                                <AccessTree
                                    dir=dir.clone()
                                    person=person.clone()
                                    scope=scope.clone()
                                    on_remove=remove_rule
                                />
                            </div>
                            <div class="flex flex-col gap-1">
                                <span class="text-xs font-bold uppercase text-gray-500">
                                    {format!("What {person} can do")}
                                </span>
                                {access
                                    .is_empty()
                                    .then(|| {
                                        view! {
                                            <span class="text-sm text-gray-500">"No rules yet"</span>
                                        }
                                    })}
                                <ul class="divide-y divide-base-200">
                                    {access
                                        .into_iter()
                                        .map(|rule| {
                                            let source = source(&dir, &person, rule.holder());
                                            if rule.holder() == person {
                                                view! {
                                                    <AccessRow rule scope=scope.clone() on_remove=remove_rule />
                                                }
                                            } else {
                                                view! { <AccessRow rule scope=scope.clone() source /> }
                                            }
                                        })
                                        .collect_view()}
                                </ul>
                            </div>
                        </div>
                    }
                        .into_view();
                    view! {
                        <Collapsible
                            title=view! {
                                <span class="font-medium">{person.clone()}</span>
                                <div class="max-w-2xl flex flex-wrap items-center gap-2">
                                    {direct
                                        .into_iter()
                                        .map(|m| {
                                            let label = m.target().to_string();
                                            let kind = dir.kind(&label);
                                            view! {
                                                <MemberChip
                                                    rule=m
                                                    label
                                                    kind
                                                    scope=scope.clone()
                                                    on_remove=remove_rule
                                                />
                                            }
                                        })
                                        .collect_view()}
                                    {via
                                        .into_iter()
                                        .map(|label| {
                                            view! {
                                                <Pill
                                                    data=label
                                                    color=PillColor::Muted
                                                    title="Inherited, read-only"
                                                    deletable=false
                                                    on_delete=Callback::new(|_: String| {})
                                                />
                                            }
                                        })
                                        .collect_view()}
                                </div>
                            }
                                .into_view()
                            aside=view! { <span class="text-xs text-gray-500">{summary}</span> }
                                .into_view()
                            actions=view! {
                                <IconButton
                                    icon_class="ri-user-add-line"
                                    tooltip="Add to a group or give a role"
                                    tooltip_position=TooltipPosition::Left
                                    on_click=move |_| on_assign.call(prefill.clone())
                                />
                                <IconButton
                                    icon_class="ri-add-line"
                                    tooltip="Add a rule"
                                    tooltip_position=TooltipPosition::Left
                                    on_click=move |_| on_assign.call(add_rule.clone())
                                />
                            }
                                .into_view()
                        >
                            {body}
                        </Collapsible>
                    }
                })
                .collect_view()}
        </div>
    }
    .into_view()
}

#[component]
pub(super) fn CollectivesTab(
    dir: Directory,
    kind: CollectiveKind,
    collectives: Vec<Collective>,
    #[prop(optional)] undefined: Vec<String>,
    scope: AuthzScope,
    #[prop(into)] on_remove: Callback<Removal>,
    #[prop(into)] on_assign: Callback<Prefill>,
    #[prop(into)] on_define: Callback<(String, CollectiveKind)>,
) -> impl IntoView {
    let remove_rule = Callback::new(move |r| on_remove.call(Removal::Rule(r)));
    let section = |text: &'static str| {
        view! { <span class="text-xs font-bold uppercase text-gray-500 w-24">{text}</span> }
    };
    let chips = |links: Vec<CasbinRule>,
                 side: fn(&CasbinRule) -> &str,
                 scope: AuthzScope| {
        links
            .into_iter()
            .map(|m| {
                let label = side(&m).to_string();
                let kind = dir.kind(&label);
                view! { <MemberChip rule=m label kind scope=scope.clone() on_remove=remove_rule /> }
            })
            .collect_view()
    };
    view! {
        <div class="flex flex-col gap-2">
            {collectives
                .is_empty()
                .then(|| {
                    view! { <p class="text-sm text-gray-500">{format!("No {kind}s found.")}</p> }
                })}
            {collectives
                .into_iter()
                .map(|c| {
                    let everyone = Collective::is_builtin(&c.name);
                    let inherited = inherited_from(&c.domain, &scope);
                    let members = dir.links_to(&c.name);
                    let targets = dir.links_from(&c.name);
                    let policies = dir.policies_of(&BTreeSet::from([c.name.clone()]));
                    let through = dir
                        .policies_of(
                            &dir
                                .reachable(&[&c.name])
                                .into_iter()
                                .filter(|n| *n != c.name)
                                .collect(),
                        );
                    let rules = count(policies.len(), "rule", "rules");
                    let summary = match (kind, everyone) {
                        (_, true) => format!("every user · {rules}"),
                        (CollectiveKind::Group, false) => {
                            format!(
                                "{} · {} · {rules}",
                                count(members.len(), "member", "members"),
                                count(targets.len(), "role", "roles"),
                            )
                        }
                        (CollectiveKind::Role, false) => {
                            let groups = members
                                .iter()
                                .filter(|m| dir.kind(m.holder()) == Some(CollectiveKind::Group))
                                .count();
                            format!(
                                "{} · {} · {rules}",
                                count(members.len() - groups, "person", "people"),
                                count(groups, "group", "groups"),
                            )
                        }
                    };
                    let level_title = format!(
                        "Defined at {} level{}",
                        level_label(&c.domain).to_lowercase(),
                        inherited.map(|note| format!(", {note}")).unwrap_or_default(),
                    );
                    let name = c.name.clone();
                    let holders = Prefill::holders_of(&name);
                    let assign_role = Prefill::assign_to(&name);
                    let add_rule = Prefill::rule_for(&name);
                    let removable = !everyone && inherited.is_none();
                    let collective = StoredValue::new(c);
                    let body = view! {
                        <div class="flex flex-col gap-3">
                            <div class="flex flex-wrap items-center gap-2">
                                {section("Members")}
                                {if everyone {
                                    view! {
                                        <span class="text-sm text-gray-500">"Every user"</span>
                                    }
                                        .into_view()
                                } else if members.is_empty() {
                                    view! {
                                        <span class="text-sm text-gray-500">"No one yet"</span>
                                    }
                                        .into_view()
                                } else {
                                    chips(members, CasbinRule::holder, scope.clone())
                                }}
                            </div>
                            <div class="flex flex-wrap items-center gap-2">
                                {section(
                                    match kind {
                                        CollectiveKind::Group => "Roles",
                                        CollectiveKind::Role => "Also gets",
                                    },
                                )}
                                {if targets.is_empty() {
                                    view! { <span class="text-sm text-gray-500">"None"</span> }
                                        .into_view()
                                } else {
                                    chips(targets, CasbinRule::target, scope.clone())
                                }}
                            </div>
                            <div class="flex flex-col gap-1">
                                {section("Rules")}
                                {if policies.is_empty() {
                                    view! {
                                        <span class="text-sm text-gray-500">"No rules yet"</span>
                                    }
                                        .into_view()
                                } else {
                                    view! {
                                        <ul class="divide-y divide-base-200">
                                            {policies
                                                .into_iter()
                                                .map(|rule| {
                                                    view! {
                                                        <AccessRow rule scope=scope.clone() on_remove=remove_rule />
                                                    }
                                                })
                                                .collect_view()}
                                        </ul>
                                    }
                                        .into_view()
                                }}
                            </div>
                            {(!through.is_empty())
                                .then(|| {
                                    view! {
                                        <div class="flex flex-col gap-1">
                                            {section("Through roles")}
                                            <ul class="divide-y divide-base-200">
                                                {through
                                                    .into_iter()
                                                    .map(|rule| {
                                                        view! { <AccessRow rule scope=scope.clone() /> }
                                                    })
                                                    .collect_view()}
                                            </ul>
                                        </div>
                                    }
                                })}
                        </div>
                    }
                        .into_view();
                    view! {
                        <Collapsible
                            title=view! {
                                <span class="font-medium">{role_label(&name).to_string()}</span>
                                <span class="badge badge-outline badge-sm" title=level_title>
                                    {level_label(&collective.with_value(|c| c.domain.clone()))}
                                </span>
                            }
                                .into_view()
                            aside=view! { <span class="text-xs text-gray-500">{summary}</span> }
                                .into_view()
                            actions=view! {
                                {(!everyone)
                                    .then(|| {
                                        let title = match kind {
                                            CollectiveKind::Group => "Add a member",
                                            CollectiveKind::Role => "Assign to a person or group",
                                        };
                                        view! {
                                            <IconButton
                                                icon_class="ri-user-add-line"
                                                tooltip=title
                                                tooltip_position=TooltipPosition::Left
                                                on_click=move |_| on_assign.call(holders.clone())
                                            />
                                        }
                                    })}
                                <IconButton
                                    icon_class="ri-shield-user-line"
                                    tooltip="Give a role"
                                    tooltip_position=TooltipPosition::Left
                                    on_click=move |_| on_assign.call(assign_role.clone())
                                />
                                <IconButton
                                    icon_class="ri-add-line"
                                    tooltip="Add a rule"
                                    tooltip_position=TooltipPosition::Left
                                    on_click=move |_| on_assign.call(add_rule.clone())
                                />
                                {removable
                                    .then(|| {
                                        view! {
                                            <IconButton
                                                icon_class="ri-delete-bin-6-line"
                                                tooltip=format!("Delete this {kind}")
                                                tooltip_position=TooltipPosition::Left
                                                on_click=move |_| {
                                                    on_remove.call(Removal::Collective(collective.get_value()))
                                                }
                                            />
                                        }
                                    })}
                            }
                                .into_view()
                        >
                            {body}
                        </Collapsible>
                    }
                })
                .collect_view()}
            {(!undefined.is_empty())
                .then(|| {
                    view! {
                        <div class="flex flex-col gap-1 pt-4">
                            <span class="text-xs font-bold uppercase text-gray-500">
                                "Not yet defined"
                            </span>
                            <p class="text-xs text-gray-500">
                                "Assigned like a group or role, but not defined as one yet."
                            </p>
                            <ul class="divide-y divide-base-200">
                                {undefined
                                    .into_iter()
                                    .map(|name| {
                                        let define = |kind: CollectiveKind| {
                                            let name = name.clone();
                                            move |_| on_define.call((name.clone(), kind))
                                        };
                                        view! {
                                            <li class="flex items-center gap-2 py-2">
                                                <span class="font-medium grow">{name.clone()}</span>
                                                <button
                                                    class="btn btn-sm btn-outline"
                                                    on:click=define(CollectiveKind::Role)
                                                >
                                                    "Define as role"
                                                </button>
                                                <button
                                                    class="btn btn-sm btn-outline"
                                                    on:click=define(CollectiveKind::Group)
                                                >
                                                    "Define as group"
                                                </button>
                                            </li>
                                        }
                                    })
                                    .collect_view()}
                            </ul>
                        </div>
                    }
                })}
        </div>
    }
}

#[component]
pub(super) fn PoliciesTab(
    policies: Vec<CasbinRule>,
    scope: AuthzScope,
    #[prop(into)] on_remove: Callback<Removal>,
) -> impl IntoView {
    if policies.is_empty() {
        return view! { <p class="text-sm text-gray-500">"No rules found."</p> }
            .into_view();
    }

    view! {
        <ul class="divide-y divide-base-200">
            {policies
                .into_iter()
                .map(|rule| {
                    view! {
                        <AccessRow
                            rule
                            scope=scope.clone()
                            on_remove=move |r| on_remove.call(Removal::Rule(r))
                        />
                    }
                })
                .collect_view()}
        </ul>
    }
    .into_view()
}

fn level_label(domain: &str) -> &'static str {
    if domain == "*" {
        "Global"
    } else if domain.ends_with("_*") {
        "Organisation"
    } else {
        "Workspace"
    }
}

#[component]
pub(super) fn AccessRow(
    rule: CasbinRule,
    scope: AuthzScope,
    #[prop(optional, into)] on_remove: Option<Callback<CasbinRule>>,
    #[prop(optional_no_strip)] source: Option<String>,
) -> impl IntoView {
    let inherited = rule.inherited_from(&scope);
    let level = level_label(rule.domain());
    let remove_tip = match rule {
        CasbinRule::Link(_) => "Remove this role assignment",
        CasbinRule::Policy(_) => "Remove this rule",
    };
    let (badge, badge_class) = match &rule {
        CasbinRule::Link(_) => ("Role", "bg-blue-50 text-blue-700"),
        CasbinRule::Policy(_) => ("Allow", "bg-green-50 text-green-700"),
    };
    let pill = |text: String, color: PillColor| {
        view! { <Pill data=text color deletable=false on_delete=Callback::new(|_: String| {}) /> }
    };
    let token = move |text: String| pill(text, PillColor::Gray);
    let action_token = move |text: String| pill(text, PillColor::Sky);
    let resource_token = move |text: String| pill(text, PillColor::Violet);
    let (main, clauses) = match &rule {
        CasbinRule::Link(Link { user, role, .. }) => (
            view! { <>{token(user.clone())} <span>"has role"</span> {token(role.clone())}</> },
            Vec::new(),
        ),
        CasbinRule::Policy(p) => {
            let who = if p.sub == "*" {
                "Everyone".to_string()
            } else {
                p.sub.clone()
            };
            let obj = if p.obj == "*" {
                "everything".to_string()
            } else {
                p.obj.clone()
            };
            let action = if p.act == "*" {
                view! {
                    <>
                        <span>"can"</span>
                        {action_token("do anything".to_string())}
                        <span>"on"</span>
                    </>
                }
            } else {
                view! {
                    <>
                        <span>"can"</span>
                        {action_token(p.act.clone())}
                    </>
                }
            };
            (
                view! { <>{token(who)} {action} {resource_token(obj)}</> },
                where_clauses(&p.attr, &p.dimension),
            )
        }
    };
    let connector = |text: &'static str| {
        view! { <span class="text-xs font-bold uppercase text-gray-500">{text}</span> }
    };

    view! {
        <li class=format!(
            "py-3 flex items-start justify-between gap-4 {}",
            if inherited.is_some() { "opacity-60" } else { "" },
        )>
            <div class="grid grid-cols-[auto_1fr] items-center gap-2">
                <span class=format!(
                    "badge badge-sm {badge_class} w-14 font-semibold uppercase border-0",
                )>{badge}</span>
                <div class="flex flex-wrap items-center gap-2">{main}</div>
                {source
                    .map(|source| {
                        view! { <span class="col-start-2 text-xs text-gray-500">{source}</span> }
                    })}
                {(!clauses.is_empty())
                    .then(|| {
                        view! {
                            <div class="col-start-2 flex flex-wrap items-center gap-2">
                                {connector("where")}
                                {clauses
                                    .into_iter()
                                    .enumerate()
                                    .map(|(i, clause)| {
                                        view! {
                                            <>
                                                {(i > 0).then(|| connector("and"))}
                                                <code class="badge badge-outline">{clause}</code>
                                            </>
                                        }
                                    })
                                    .collect_view()}
                            </div>
                        }
                    })}
            </div>
            <div class="flex items-center gap-2">
                <span
                    class="badge badge-outline badge-sm whitespace-nowrap"
                    title=inherited.map(|note| format!("{note}, read-only")).unwrap_or_default()
                >
                    {level}
                </span>
                <div class="w-10 flex justify-end">
                    {on_remove
                        .filter(|_| inherited.is_none())
                        .map(|on_remove| {
                            view! {
                                <IconButton
                                    icon_class="ri-delete-bin-6-line ri-lg text-red-600"
                                    tooltip=remove_tip
                                    tooltip_position=TooltipPosition::Left
                                    on_click=move |_| on_remove.call(rule.clone())
                                />
                            }
                        })}
                </div>
            </div>
        </li>
    }
}
