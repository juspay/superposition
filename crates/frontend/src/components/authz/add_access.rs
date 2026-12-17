use std::collections::{BTreeSet, HashMap};

use leptos::{Resource as LeptosResource, *};
use serde_json::Value;
use strum::IntoEnumIterator;
use superposition_types::{
    Resource,
    api::authz::{
        ResourceActionType,
        casbin::{
            Collective, DimensionPattern, DimensionValue, PolicyDimension, PolicyObject,
        },
    },
    api::dimension::{DimensionName, DimensionResponse},
    custom_query::PaginationParams,
};

use crate::{
    api::{
        casbin::{self, AuthzScope},
        dimensions,
    },
    components::{
        alert::AlertType,
        button::Button,
        dropdown::{Dropdown, DropdownBtnType, DropdownDirection, utils::DropdownOption},
        form::label::Label,
        skeleton::{Skeleton, SkeletonVariant},
    },
    providers::alert_provider::enqueue_alert,
    types::Envs,
};

use super::{
    Prefill,
    directory::{Directory, or_blank, policy_head, scope_label, where_clauses},
    tabs::AccessRow,
};

impl DropdownOption for ResourceActionType {
    fn key(&self) -> String {
        self.get_name().to_string()
    }
    fn label(&self) -> String {
        match self {
            Self::Action(action) => action.to_string(),
            Self::Group(group) => format!("{} (group)", group),
        }
    }
}

#[component]
pub(super) fn ActionDropdown(
    resource_action_map_resource: LeptosResource<
        (),
        HashMap<Resource, Vec<ResourceActionType>>,
    >,
    action_rws: RwSignal<Option<ResourceActionType>>,
    #[prop(into)] resource_rs: Signal<PolicyObject>,
    #[prop(default = false)] allow_group: bool,
) -> impl IntoView {
    view! {
        <Suspense fallback=move || {
            view! { <Skeleton variant=SkeletonVariant::Block style_class="h-10 w-[28rem]" /> }
        }>
            {move || {
                let mut map = resource_action_map_resource.get().unwrap_or_default();
                let actions = match resource_rs.get() {
                    PolicyObject::Resource(resource) => map.remove(&resource).unwrap_or_default(),
                    PolicyObject::All => {
                        std::iter::once(ResourceActionType::Action("*".to_string()))
                            .chain(map.into_values().flatten().collect::<BTreeSet<_>>())
                            .collect()
                    }
                };
                let dropdown_options = actions
                    .into_iter()
                    .filter(|action| {
                        allow_group || !matches!(action, ResourceActionType::Group(_))
                    })
                    .collect::<Vec<ResourceActionType>>();
                view! {
                    <Dropdown
                        dropdown_width="w-80"
                        dropdown_text=action_rws
                            .get()
                            .map(|act| act.get_name().to_string())
                            .unwrap_or_default()
                        dropdown_direction=DropdownDirection::Down
                        dropdown_btn_type=DropdownBtnType::Select
                        dropdown_options
                        on_select=move |selected: ResourceActionType| {
                            action_rws.set(Some(selected));
                        }
                    />
                }
            }}
        </Suspense>
    }
}

#[derive(Clone, Copy, PartialEq, strum_macros::Display, strum_macros::EnumIter)]
enum DimensionKind {
    #[strum(to_string = "All dimensions")]
    All,
    #[strum(to_string = "Any value")]
    AnyValue,
    #[strum(to_string = "Exact value")]
    Exact,
    Pattern,
}

impl DropdownOption for DimensionKind {
    fn key(&self) -> String {
        self.to_string()
    }
    fn label(&self) -> String {
        self.to_string()
    }
}

fn policy_dimension(
    kind: DimensionKind,
    dimension: String,
    input: String,
) -> Result<PolicyDimension, String> {
    let dimension = DimensionName::try_from(dimension);
    Ok(match kind {
        DimensionKind::All => PolicyDimension::All,
        DimensionKind::AnyValue => PolicyDimension::AnyValue {
            dimension: dimension?,
        },
        DimensionKind::Exact => {
            let value = match serde_json::from_str::<Value>(&input) {
                Ok(Value::String(s)) => DimensionValue::String(s),
                Ok(Value::Number(n)) => DimensionValue::Number(n),
                Ok(Value::Bool(b)) => DimensionValue::Bool(b),
                Ok(_) => {
                    return Err(
                        "Exact value must be a string, number or boolean".to_string()
                    );
                }
                Err(_) => DimensionValue::String(input),
            };
            PolicyDimension::Exact {
                dimension: dimension?,
                value,
            }
        }
        DimensionKind::Pattern => PolicyDimension::Pattern {
            dimension: dimension?,
            pattern: DimensionPattern::try_from(input)?,
        },
    })
}

fn dimension_preview(
    kind: DimensionKind,
    dimension: &str,
    input: &str,
) -> Option<String> {
    let dimension = or_blank(dimension, "…");
    let value = || {
        if input.is_empty() {
            "…".to_string()
        } else {
            serde_json::from_str::<Value>(input)
                .unwrap_or(Value::String(input.to_string()))
                .to_string()
        }
    };
    match kind {
        DimensionKind::All => None,
        DimensionKind::AnyValue => Some(format!("{dimension} = any_value")),
        DimensionKind::Exact => Some(format!("{dimension} = {}", value())),
        DimensionKind::Pattern => Some(format!("{dimension} ~ {}", or_blank(input, "…"))),
    }
}

impl DropdownOption for Resource {
    fn key(&self) -> String {
        self.to_string()
    }
    fn label(&self) -> String {
        self.to_string()
    }
}

impl DropdownOption for PolicyObject {
    fn key(&self) -> String {
        self.to_string()
    }
    fn label(&self) -> String {
        match self {
            Self::All => "every resource".to_string(),
            Self::Resource(resource) => resource.to_string(),
        }
    }
}

#[derive(Clone, Copy, PartialEq, Default)]
pub(super) enum AccessKind {
    #[default]
    Role,
    Allow,
}

#[component]
pub(super) fn AddAccess(
    authz_scope: StoredValue<AuthzScope>,
    resource_action_map_resource: LeptosResource<
        (),
        HashMap<Resource, Vec<ResourceActionType>>,
    >,
    dir: Directory,
    prefill: Prefill,
    #[prop(into)] on_saved: Callback<()>,
) -> impl IntoView {
    let capabilities = use_context::<Envs>()
        .map(|envs| envs.authz_capabilities)
        .unwrap_or_default();
    let choosable = prefill.kind.is_none();
    let (who_locked, target_locked) =
        (!prefill.who.is_empty(), !prefill.target.is_empty());
    let kind = RwSignal::new(prefill.kind.unwrap_or_default());
    let who = RwSignal::new(prefill.who);
    let role = RwSignal::new(prefill.target);
    let dir = StoredValue::new(dir);
    let suggestions = move |targets_only: bool| {
        let names = dir.with_value(|dir| {
            let collectives = dir
                .collectives
                .iter()
                .filter(|c| !Collective::is_builtin(&c.name))
                .map(|c| c.name.clone());
            if targets_only {
                collectives.collect::<BTreeSet<_>>()
            } else {
                collectives.chain(dir.people()).collect()
            }
        });
        names
            .into_iter()
            .map(|name| view! { <option value=name /> })
            .collect_view()
    };

    let obj = RwSignal::new(PolicyObject::Resource(Resource::Context));
    let act = RwSignal::new(None as Option<ResourceActionType>);
    let keys = RwSignal::new(String::new());
    let dim_kind = RwSignal::new(DimensionKind::All);
    let dim_name = RwSignal::new(String::new());
    let dim_value = RwSignal::new(String::new());

    let dimensions_resource = create_local_resource(
        move || (),
        move |_| async move {
            match authz_scope.get_value() {
                AuthzScope::Workspace(org_id, workspace)
                    if capabilities.dimension_rules =>
                {
                    dimensions::list(
                        &PaginationParams::all_entries(),
                        &workspace,
                        &org_id,
                    )
                    .await
                    .map(|res| res.data)
                    .unwrap_or_default()
                }
                _ => Vec::new(),
            }
        },
    );

    let dimension = move || {
        policy_dimension(
            dim_kind.get(),
            dim_name.get().trim().to_string(),
            dim_value.get().trim().to_string(),
        )
    };

    let preview = move || {
        let scope = scope_label(&authz_scope.get_value());
        match kind.get() {
            AccessKind::Role => view! {
                <span>
                    {format!(
                        "{} will have the {} role in {scope}.",
                        or_blank(&who.get(), "Someone"),
                        or_blank(&role.get(), "…"),
                    )}
                </span>
            }
            .into_view(),
            AccessKind::Allow => {
                let act = or_blank(act.get().as_ref().map_or("", |a| a.get_name()), "…");
                let head = policy_head(
                    &or_blank(&who.get(), "Someone"),
                    &act,
                    &obj.get().to_string(),
                );
                let mut clauses = where_clauses(&keys.get(), &PolicyDimension::All);
                clauses.extend(dimension_preview(
                    dim_kind.get(),
                    dim_name.get().trim(),
                    dim_value.get().trim(),
                ));
                view! {
                    <div class="flex flex-col gap-2">
                        <span>{format!("{head} in {scope}")}</span>
                        <Show when={
                            let empty = clauses.is_empty();
                            move || !empty
                        }>
                            <div class="flex flex-col gap-1 pl-3 border-l-2 border-primary">
                                {clauses
                                    .iter()
                                    .enumerate()
                                    .map(|(i, clause)| {
                                        view! {
                                            <div class="flex items-baseline gap-2">
                                                <span class="text-xs font-bold uppercase text-primary w-12">
                                                    {if i == 0 { "where" } else { "and" }}
                                                </span>
                                                <code class="font-semibold">{clause.clone()}</code>
                                            </div>
                                        }
                                    })
                                    .collect_view()}
                            </div>
                        </Show>
                    </div>
                }
                .into_view()
            }
        }
    };

    let req_inprogress_rws = RwSignal::new(false);
    let save = move || async move {
        let scope = authz_scope.get_value();
        match kind.get_untracked() {
            AccessKind::Role => {
                casbin::role::add(who.get_untracked(), role.get_untracked(), scope).await
            }
            AccessKind::Allow => {
                casbin::policy::add(
                    who.get_untracked(),
                    obj.get_untracked(),
                    act.get_untracked()
                        .map(|a| a.get_name().to_string())
                        .unwrap_or_default(),
                    keys.get_untracked(),
                    dimension()?,
                    scope,
                )
                .await
            }
        }
    };
    let on_submit = Callback::new(move |_| {
        req_inprogress_rws.set(true);
        spawn_local(async move {
            let result = save().await;
            req_inprogress_rws.set(false);
            match result {
                Ok(resp) => {
                    enqueue_alert(resp.message, AlertType::Success, 4000);
                    on_saved.call(());
                }
                Err(e) => enqueue_alert(e, AlertType::Error, 5000),
            }
        });
    });

    let radio = move |value: AccessKind, label: &'static str| {
        view! {
            <label class="label cursor-pointer justify-start gap-2">
                <input
                    type="radio"
                    name="access-kind"
                    class="radio radio-sm"
                    checked=move || kind.get() == value
                    on:change=move |_| kind.set(value)
                />
                <span class="label-text">{label}</span>
            </label>
        }
    };

    view! {
        <div class="flex flex-col gap-5">
            {choosable
                .then(|| {
                    view! {
                        <div class="form-control">
                            <Label title="What do you want to do?" />
                            <div class="flex flex-wrap gap-4">
                                {radio(AccessKind::Role, "Add to a group or give a role")}
                                {radio(AccessKind::Allow, "Allow an action")}
                            </div>
                        </div>
                    }
                })}
            <div class="form-control">
                <Label title="Who" description="A user's email, a group or a role" />
                <input
                    class="input input-bordered w-full"
                    placeholder="name@example.com or payments"
                    list="authz-subjects"
                    disabled=who_locked
                    prop:value=move || who.get()
                    on:input=move |ev| who.set(event_target_value(&ev))
                />
                <datalist id="authz-subjects">{suggestions(false)}</datalist>
            </div>
            <Show
                when=move || kind.get() == AccessKind::Role
                fallback=move || {
                    view! {
                        <div class="form-control">
                            <Label title="Resource" />
                            <Dropdown
                                dropdown_width="w-full"
                                dropdown_text=obj.get().label()
                                dropdown_direction=DropdownDirection::Down
                                dropdown_btn_type=DropdownBtnType::Select
                                dropdown_options=std::iter::once(PolicyObject::All)
                                    .chain(Resource::iter().map(PolicyObject::Resource))
                                    .collect()
                                on_select=move |selected| obj.set(selected)
                            />
                        </div>
                        <div class="form-control">
                            <Label
                                title="Action"
                                description="An action, or a group of actions like read"
                            />
                            <ActionDropdown
                                resource_action_map_resource
                                action_rws=act
                                resource_rs=obj
                                allow_group=true
                            />
                        </div>
                        <div class="form-control">
                            <Label
                                title="Keys"
                                description="Leave empty for all keys, or use a pattern like payments.*"
                            />
                            <input
                                class="input input-bordered w-full"
                                placeholder="all keys"
                                on:input=move |ev| keys.set(event_target_value(&ev))
                            />
                        </div>
                        <Show when=move || capabilities.dimension_rules>
                            <div class="form-control">
                                <Label
                                    title="Dimension"
                                    description="Limit to contexts where a dimension matches"
                                />
                                <Dropdown
                                    dropdown_width="w-full"
                                    dropdown_text=dim_kind.get().to_string()
                                    dropdown_direction=DropdownDirection::Down
                                    dropdown_btn_type=DropdownBtnType::Select
                                    dropdown_options=DimensionKind::iter().collect()
                                    on_select=move |selected| dim_kind.set(selected)
                                />
                            </div>
                            <Show when=move || dim_kind.get() != DimensionKind::All>
                                <div class="form-control">
                                    <Label title="Dimension name" />
                                    {move || match authz_scope.get_value() {
                                        AuthzScope::Workspace(_, _) => {
                                            view! {
                                                <Suspense fallback=move || {
                                                    view! {
                                                        <Skeleton
                                                            variant=SkeletonVariant::Block
                                                            style_class="h-10 w-full"
                                                        />
                                                    }
                                                }>
                                                    {move || {
                                                        view! {
                                                            <Dropdown
                                                                dropdown_width="w-full"
                                                                dropdown_text=dim_name.get()
                                                                dropdown_direction=DropdownDirection::Down
                                                                dropdown_btn_type=DropdownBtnType::Select
                                                                dropdown_options=dimensions_resource
                                                                    .get()
                                                                    .unwrap_or_default()
                                                                on_select=move |selected: DimensionResponse| {
                                                                    dim_name.set(selected.dimension)
                                                                }
                                                            />
                                                        }
                                                    }}
                                                </Suspense>
                                            }
                                                .into_view()
                                        }
                                        AuthzScope::Org(_) | AuthzScope::Admin => {
                                            view! {
                                                <input
                                                    class="input input-bordered w-full"
                                                    placeholder="country"
                                                    on:input=move |ev| dim_name.set(event_target_value(&ev))
                                                />
                                            }
                                                .into_view()
                                        }
                                    }}
                                </div>
                            </Show>
                            <Show when=move || {
                                matches!(
                                    dim_kind.get(),
                                    DimensionKind::Exact | DimensionKind::Pattern
                                )
                            }>
                                <div class="form-control">
                                    <Label
                                        title="Value"
                                        description="Exact: a value like IN, 1 or true. Pattern: a glob like v1*"
                                    />
                                    <input
                                        class="input input-bordered w-full"
                                        placeholder="IN"
                                        on:input=move |ev| dim_value.set(event_target_value(&ev))
                                    />
                                </div>
                            </Show>
                        </Show>
                    }
                }
            >
                <div class="form-control">
                    <Label
                        title="Group or role"
                        description="A defined group or role, like payments or reader"
                    />
                    <input
                        class="input input-bordered w-full"
                        placeholder="reader"
                        list="authz-targets"
                        disabled=target_locked
                        prop:value=move || role.get()
                        on:input=move |ev| role.set(event_target_value(&ev))
                    />
                    <datalist id="authz-targets">{suggestions(true)}</datalist>
                </div>
            </Show>
            <div class="alert items-start">
                <i class="ri-information-line ri-lg" />
                <div>{preview}</div>
            </div>
            {move || {
                view! {
                    <Button
                        text="Save"
                        icon_class="ri-check-line"
                        class="self-end"
                        loading=req_inprogress_rws.get()
                        on_click=move |_| on_submit.call(())
                    />
                }
            }}
            <Show when=move || {
                kind.get() == AccessKind::Role && !role.get().trim().is_empty()
            }>
                {move || {
                    let role_name = role.get().trim().to_string();
                    let scope = authz_scope.get_value();
                    let grants = dir
                        .with_value(|dir| {
                            dir.rules
                                .iter()
                                .filter(|rule| rule.holder() == role_name)
                                .cloned()
                                .collect::<Vec<_>>()
                        });
                    view! {
                        <div class="flex flex-col gap-2">
                            <span class="text-sm font-semibold">
                                {format!("What the {role_name} role gives")}
                            </span>
                            {if grants.is_empty() {
                                view! {
                                    <p class="text-sm text-gray-500">
                                        {format!(
                                            "{role_name} has no rules here yet. Check the name, or add rules for it after assigning.",
                                        )}
                                    </p>
                                }
                                    .into_view()
                            } else {
                                view! {
                                    <ul class="divide-y divide-base-200">
                                        {grants
                                            .into_iter()
                                            .map(|rule| {
                                                view! { <AccessRow rule scope=scope.clone() /> }
                                            })
                                            .collect_view()}
                                    </ul>
                                }
                                    .into_view()
                            }}
                        </div>
                    }
                }}
            </Show>
        </div>
    }
}
