use leptos::{Resource as LeptosResource, *};
use serde::Deserialize;
use strum::IntoEnumIterator;
use superposition_derives::{IsEmpty, QueryParam};
use superposition_types::{
    IsEmpty,
    api::authz::casbin::{ActionResponse, CasbinRule, Collective, CollectiveKind},
    custom_query::{CustomQuery, Query, QueryParam},
};

use crate::{
    api::casbin::{self, AuthzScope},
    components::{
        alert::AlertType,
        button::Button,
        delete_modal::DeleteModal,
        drawer::PortalDrawer,
        modal::PortalModal,
        skeleton::{Skeleton, SkeletonVariant},
        tabs::{Tab, Tabs},
    },
    providers::alert_provider::enqueue_alert,
    query_updater::use_signal_from_query,
    types::AdminPageParams,
    utils::to_title_case,
};

mod action_groups;
mod add_access;
mod directory;
mod tabs;

use self::{
    action_groups::ActionGroups,
    add_access::{AccessKind, AddAccess},
    directory::{Directory, RuleView},
    tabs::{CollectivesTab, PeopleTab, PoliciesTab},
};

#[derive(Clone)]
enum Removal {
    Rule(CasbinRule),
    Collective(Collective),
}

impl Removal {
    fn heading(&self) -> &'static str {
        match self {
            Self::Rule(_) => "Remove access",
            Self::Collective(_) => "Delete",
        }
    }

    fn sentence(&self) -> String {
        match self {
            Self::Rule(rule) => rule.sentence(),
            Self::Collective(c) => format!("The {} {} will be deleted.", c.kind, c.name),
        }
    }

    async fn perform(self, scope: AuthzScope) -> Result<ActionResponse, String> {
        match self {
            Self::Rule(CasbinRule::Link(link)) => casbin::role::delete(link, scope).await,
            Self::Rule(CasbinRule::Policy(p)) => casbin::policy::delete(p, scope).await,
            Self::Collective(c) => {
                casbin::collective::delete(c.name, c.kind, scope).await
            }
        }
    }
}

/// What an add button fills in; `kind: None` lets the user pick, and filled fields are locked.
#[derive(Clone, Default)]
struct Prefill {
    kind: Option<AccessKind>,
    who: String,
    target: String,
}

impl Prefill {
    fn assign_to(who: &str) -> Self {
        Self {
            kind: Some(AccessKind::Role),
            who: who.to_string(),
            ..Self::default()
        }
    }

    fn holders_of(target: &str) -> Self {
        Self {
            kind: Some(AccessKind::Role),
            target: target.to_string(),
            ..Self::default()
        }
    }

    fn rule_for(who: &str) -> Self {
        Self {
            kind: Some(AccessKind::Allow),
            who: who.to_string(),
            ..Self::default()
        }
    }

    fn title(&self) -> String {
        match (self.kind, self.who.as_str(), self.target.as_str()) {
            (None, _, _) => "Add person".to_string(),
            (Some(AccessKind::Allow), "", _) => "Add rule".to_string(),
            (Some(AccessKind::Allow), who, _) => format!("Add a rule for {who}"),
            (Some(AccessKind::Role), "", target) => format!("Add to {target}"),
            (Some(AccessKind::Role), who, _) => {
                format!("Add {who} to a group or role")
            }
        }
    }
}

#[derive(
    Clone,
    Copy,
    Default,
    PartialEq,
    Deserialize,
    strum_macros::Display,
    strum_macros::EnumIter,
)]
#[serde(rename_all = "lowercase")]
#[strum(serialize_all = "lowercase")]
enum AccessTab {
    #[default]
    People,
    Groups,
    Roles,
    Policies,
}

impl AccessTab {
    fn description(self) -> &'static str {
        match self {
            Self::People => {
                "Everyone with access here, the groups and roles they hold, and the rules that apply to them."
            }
            Self::Groups => {
                "Sets of people. Everyone in a group gets the rules and roles given to it."
            }
            Self::Roles => "Named sets of rules that can be given to people or groups.",
            Self::Policies => "Every rule visible here, with who it belongs to.",
        }
    }
}

#[derive(Clone, Default, PartialEq, Deserialize, IsEmpty, QueryParam)]
struct AccessPageParams {
    tab: AccessTab,
}

#[component]
fn AccessList(
    authz_scope: StoredValue<AuthzScope>,
    #[prop(into)] admin_params_rws: Signal<AdminPageParams>,
    page_params_rws: RwSignal<AccessPageParams>,
) -> impl IntoView {
    let search = RwSignal::new(String::new());
    let tab = move || page_params_rws.with(|p| p.tab);
    let assign = RwSignal::new(None as Option<(Prefill, Directory)>);
    let creating = RwSignal::new(None as Option<CollectiveKind>);
    let removal: RwSignal<Option<Removal>> = RwSignal::new(None as Option<Removal>);

    let resource_action_map_resource = create_blocking_resource(
        move || (),
        move |_| async move {
            casbin::get_resource_action_map(authz_scope.get_value())
                .await
                .unwrap_or_default()
        },
    );

    let directory_resource: LeptosResource<(), Result<Directory, String>> =
        create_blocking_resource(
            move || (),
            move |_| async move {
                let scope = authz_scope.get_value();
                let (roles, policies, collectives) = futures::join!(
                    casbin::role::list(scope.clone()),
                    casbin::policy::list(scope.clone()),
                    casbin::collective::list(scope.clone()),
                );
                let members = roles?.into_iter().map(CasbinRule::Link);
                let mut rules = members
                    .chain(policies?.into_iter().map(CasbinRule::Policy))
                    .collect::<Vec<_>>();
                rules.sort_by_key(|r| r.inherited_from(&scope).is_some());
                Ok(Directory {
                    rules,
                    collectives: collectives?,
                })
            },
        );

    let on_done =
        Callback::new(move |result: Result<ActionResponse, String>| match result {
            Ok(resp) => {
                directory_resource.refetch();
                resource_action_map_resource.refetch();
                removal.set(None);
                creating.set(None);
                enqueue_alert(resp.message, AlertType::Success, 4000);
            }
            Err(e) => enqueue_alert(e, AlertType::Error, 5000),
        });

    let on_define = Callback::new(move |(name, kind): (String, CollectiveKind)| {
        spawn_local(async move {
            on_done.call(
                casbin::collective::add(name, kind, true, authz_scope.get_value()).await,
            )
        })
    });

    let new_collective = move |kind: CollectiveKind| {
        view! {
            <Button
                text=format!("New {kind}")
                icon_class="ri-add-line"
                on_click=move |_| creating.set(Some(kind))
            />
        }
    };

    view! {
        <div class="card bg-base-100 shadow">
            <div class="card-body gap-4">
                <input
                    class="input input-bordered w-96"
                    placeholder="Search people, groups, roles or rules"
                    on:input=move |ev| search.set(event_target_value(&ev))
                />
                <Suspense fallback=move || {
                    view! { <Skeleton variant=SkeletonVariant::Block style_class="h-40 w-full" /> }
                }>
                    {move || {
                        directory_resource
                            .get()
                            .map(|res| match res {
                                Err(e) => {
                                    view! { <div class="text-sm text-red-600">{e}</div> }
                                        .into_view()
                                }
                                Ok(dir) => {
                                    let term = search.get().to_lowercase();
                                    let open = Callback::new({
                                        let dir = dir.clone();
                                        move |prefill: Prefill| {
                                            assign.set(Some((prefill, dir.clone())))
                                        }
                                    });
                                    let people = dir
                                        .people()
                                        .into_iter()
                                        .filter(|p| dir.mentions(p, &term))
                                        .collect::<Vec<_>>();
                                    let [groups, roles] = [
                                        CollectiveKind::Group,
                                        CollectiveKind::Role,
                                    ]
                                        .map(|kind| {
                                            dir.of_kind(kind)
                                                .into_iter()
                                                .filter(|c| dir.mentions(&c.name, &term))
                                                .collect::<Vec<_>>()
                                        });
                                    let policies = dir
                                        .rules
                                        .iter()
                                        .filter(|r| {
                                            matches!(r, CasbinRule::Policy(_))
                                                && r.sentence().to_lowercase().contains(&term)
                                        })
                                        .cloned()
                                        .collect::<Vec<_>>();
                                    let labels = AccessTab::iter()
                                        .map(|t| {
                                            let n = match t {
                                                AccessTab::People => people.len(),
                                                AccessTab::Groups => groups.len(),
                                                AccessTab::Roles => roles.len(),
                                                AccessTab::Policies => policies.len(),
                                            };
                                            Tab::new(
                                                t,
                                                format!("{} ({n})", to_title_case(&t.to_string())),
                                            )
                                        })
                                        .collect::<Vec<_>>();

                                    view! {
                                        <div class="flex flex-col gap-1">
                                            <div class="flex items-center justify-between gap-4">
                                                <Tabs
                                                    tabs=labels
                                                    selected=Signal::derive(tab)
                                                    on_select=move |t| page_params_rws.update(|p| p.tab = t)
                                                />
                                                {move || match tab() {
                                                    AccessTab::People => {
                                                        view! {
                                                            <Button
                                                                text="Add person"
                                                                icon_class="ri-user-add-line"
                                                                on_click=move |_| open.call(Prefill::default())
                                                            />
                                                        }
                                                    }
                                                    AccessTab::Groups => new_collective(CollectiveKind::Group),
                                                    AccessTab::Roles => new_collective(CollectiveKind::Role),
                                                    AccessTab::Policies => {
                                                        view! {
                                                            <Button
                                                                text="Add rule"
                                                                icon_class="ri-add-line"
                                                                on_click=move |_| open.call(Prefill::rule_for(""))
                                                            />
                                                        }
                                                    }
                                                }}
                                            </div>
                                            <p class="text-xs text-gray-500">
                                                {move || tab().description()}
                                            </p>
                                        </div>
                                        {move || match tab() {
                                            AccessTab::People => {
                                                view! {
                                                    <PeopleTab
                                                        dir=dir.clone()
                                                        people=people.clone()
                                                        scope=authz_scope.get_value()
                                                        on_remove=move |r| removal.set(Some(r))
                                                        on_assign=open
                                                    />
                                                }
                                            }
                                            AccessTab::Groups => {
                                                view! {
                                                    <CollectivesTab
                                                        dir=dir.clone()
                                                        kind=CollectiveKind::Group
                                                        collectives=groups.clone()
                                                        scope=authz_scope.get_value()
                                                        on_remove=move |r| removal.set(Some(r))
                                                        on_assign=open
                                                        on_define
                                                    />
                                                }
                                            }
                                            AccessTab::Roles => {
                                                let undefined = dir
                                                    .undefined()
                                                    .into_iter()
                                                    .filter(|n| dir.mentions(n, &term))
                                                    .collect::<Vec<_>>();
                                                view! {
                                                    <CollectivesTab
                                                        dir=dir.clone()
                                                        kind=CollectiveKind::Role
                                                        collectives=roles.clone()
                                                        undefined
                                                        scope=authz_scope.get_value()
                                                        on_remove=move |r| removal.set(Some(r))
                                                        on_assign=open
                                                        on_define
                                                    />
                                                }
                                            }
                                            AccessTab::Policies => {
                                                view! {
                                                    <PoliciesTab
                                                        policies=policies.clone()
                                                        scope=authz_scope.get_value()
                                                        on_remove=move |r| removal.set(Some(r))
                                                    />
                                                }
                                            }
                                        }}
                                    }
                                        .into_view()
                                }
                            })
                    }}
                </Suspense>
                <Show when=move || {
                    tab() == AccessTab::Policies
                        && matches!(authz_scope.get_value(), AuthzScope::Admin)
                        || admin_params_rws.with(|p| p.admin.unwrap_or_default())
                }>
                    <div class="divider">"Action groups"</div>
                    <ActionGroups authz_scope resource_action_map_resource />
                </Show>
            </div>
        </div>
        {move || {
            assign
                .get()
                .map(|(prefill, dir)| {
                    view! {
                        <PortalDrawer title=prefill.title() handle_close=move |_| assign.set(None)>
                            <AddAccess
                                authz_scope
                                resource_action_map_resource
                                dir=dir.clone()
                                prefill=prefill.clone()
                                on_saved=move |_| {
                                    directory_resource.refetch();
                                    resource_action_map_resource.refetch();
                                    assign.set(None);
                                }
                            />
                        </PortalDrawer>
                    }
                })
        }}
        {move || {
            creating
                .get()
                .map(|kind| {
                    let name = RwSignal::new(String::new());
                    let adopt = RwSignal::new(false);
                    view! {
                        <PortalModal
                            heading=format!("New {kind}")
                            handle_close=move |_| creating.set(None)
                        >
                            <input
                                class="input input-bordered w-full"
                                placeholder=format!("{kind} name")
                                on:input=move |ev| name.set(event_target_value(&ev))
                            />
                            <Show when=move || {
                                admin_params_rws.with(|p| p.admin.unwrap_or_default())
                            }>
                                <label class="label cursor-pointer justify-start gap-2">
                                    <input
                                        type="checkbox"
                                        class="checkbox checkbox-sm"
                                        on:change=move |ev| adopt.set(event_target_checked(&ev))
                                    />
                                    <span class="label-text">
                                        "Already in use (adopt its existing rules and links)"
                                    </span>
                                </label>
                            </Show>
                            <div class="modal-action">
                                <Button
                                    text="Cancel"
                                    icon_class="ri-close-line"
                                    on_click=move |_| creating.set(None)
                                />
                                <Button
                                    text="Create"
                                    icon_class="ri-check-line"
                                    on_click=move |_| {
                                        spawn_local(async move {
                                            on_done
                                                .call(
                                                    casbin::collective::add(
                                                            name.get_untracked(),
                                                            kind,
                                                            adopt.get_untracked(),
                                                            authz_scope.get_value(),
                                                        )
                                                        .await,
                                                )
                                        })
                                    }
                                />
                            </div>
                        </PortalModal>
                    }
                })
        }}
        <DeleteModal
            modal_visible=Signal::derive(move || removal.with(Option::is_some))
            on_close=move |_| removal.set(None)
            heading=Signal::derive(move || {
                removal.with(|r| r.as_ref().map(|r| r.heading().to_string()).unwrap_or_default())
            })
            header_text=Signal::derive(move || {
                removal.with(|r| r.as_ref().map(Removal::sentence).unwrap_or_default())
            })
            confirm_text="Remove"
            confirm_delete=move |_| {
                if let Some(item) = removal.get_untracked() {
                    spawn_local(async move {
                        on_done.call(item.perform(authz_scope.get_value()).await)
                    })
                }
            }
        />
    }
}

#[component]
pub fn AuthzEditor(
    #[prop(into)] title: String,
    #[prop(into)] description: String,
    authz_scope: AuthzScope,
) -> impl IntoView {
    let authz_scope = StoredValue::new(authz_scope);
    let (admin_params_rws, page_params_rws) =
        use_signal_from_query(move |query_string| {
            (
                Query::<AdminPageParams>::extract_non_empty(query_string).into_inner(),
                Query::<AccessPageParams>::extract_non_empty(query_string).into_inner(),
            )
        });

    view! {
        <div class="flex flex-col gap-6">
            <div class="card bg-base-100 shadow">
                <div class="card-body gap-3">
                    <h2 class="card-title">{title}</h2>
                    <p class="text-sm text-gray-600">{description}</p>
                </div>
            </div>
            <AccessList authz_scope admin_params_rws page_params_rws />
        </div>
    }
}
