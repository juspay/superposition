use std::collections::{BTreeMap, HashMap};

use leptos::{Resource as LeptosResource, *};
use strum::IntoEnumIterator;
use superposition_types::{
    Resource,
    api::authz::{
        ResourceActionType,
        casbin::{ActionGroupMember, PolicyObject},
    },
};

use crate::{
    api::casbin::{self, AuthzScope},
    components::{
        alert::AlertType,
        badge::{Pill, PillColor},
        button::Button,
        delete_modal::DeleteModal,
        drawer::PortalDrawer,
        dropdown::{Dropdown, DropdownBtnType, DropdownDirection},
        form::label::Label,
        skeleton::{Skeleton, SkeletonVariant},
    },
    providers::alert_provider::enqueue_alert,
};

use super::{
    add_access::ActionDropdown,
    directory::{inherited_from, or_blank, scope_label},
};

#[component]
pub(super) fn ActionGroups(
    authz_scope: StoredValue<AuthzScope>,
    resource_action_map_resource: LeptosResource<
        (),
        HashMap<Resource, Vec<ResourceActionType>>,
    >,
) -> impl IntoView {
    let search = RwSignal::new(String::new());
    let show_add = RwSignal::new(false);
    let delete_item_rws = RwSignal::new(None as Option<ActionGroupMember>);

    let groups_resource = create_blocking_resource(
        move || (),
        move |_| async move { casbin::action_group::list(authz_scope.get_value()).await },
    );

    let on_delete = Callback::new(move |member: ActionGroupMember| {
        spawn_local(async move {
            let result = casbin::action_group::delete(
                member.resource,
                member.action,
                member.action_group,
                authz_scope.get_value(),
            )
            .await;
            match result {
                Ok(resp) => {
                    groups_resource.refetch();
                    resource_action_map_resource.refetch();
                    delete_item_rws.set(None);
                    enqueue_alert(resp.message, AlertType::Success, 4000);
                }
                Err(e) => {
                    enqueue_alert(
                        format!("Failed to remove: {e}"),
                        AlertType::Error,
                        5000,
                    );
                }
            }
        })
    });

    view! {
        <div class="flex flex-col gap-4">
            <div class="flex flex-wrap items-center justify-between gap-4">
                <input
                    class="input input-bordered w-96"
                    placeholder="Search by group, action or resource"
                    on:input=move |ev| search.set(event_target_value(&ev))
                />
                <Button
                    text="Add to group"
                    icon_class="ri-add-line"
                    on_click=move |_| show_add.set(true)
                />
            </div>
            <Suspense fallback=move || {
                view! { <Skeleton variant=SkeletonVariant::Block style_class="h-24 w-full" /> }
            }>
                {move || {
                    groups_resource
                        .get()
                        .map(|res| match res {
                            Err(e) => {
                                view! { <div class="text-sm text-red-600">{e}</div> }.into_view()
                            }
                            Ok(members) => {
                                let term = search.get().to_lowercase();
                                let scope = authz_scope.get_value();
                                let mut groups: BTreeMap<String, Vec<ActionGroupMember>> = BTreeMap::new();
                                for member in members {
                                    if member.action_group.to_lowercase().contains(&term)
                                        || member.to_string().to_lowercase().contains(&term)
                                    {
                                        groups
                                            .entry(member.action_group.clone())
                                            .or_default()
                                            .push(member);
                                    }
                                }
                                if groups.is_empty() {
                                    view! {
                                        <p class="text-sm text-gray-500">
                                            "No action groups found."
                                        </p>
                                    }
                                        .into_view()
                                } else {
                                    view! {
                                        <ul class="divide-y divide-base-200">
                                            {groups
                                                .into_iter()
                                                .map(|(group, members)| {
                                                    view! {
                                                        <li class="flex items-start gap-4 py-3">
                                                            <span class="font-medium min-w-32">{group}</span>
                                                            <div class="flex flex-wrap gap-2">
                                                                {members
                                                                    .into_iter()
                                                                    .map(|member| {
                                                                        let renderer = Callback::new(|m: ActionGroupMember| {
                                                                            view! {
                                                                                <span class="text-sky-800">{m.action}</span>
                                                                                <span class="text-violet-800">
                                                                                    {m.resource.to_string()}
                                                                                </span>
                                                                            }
                                                                                .into_view()
                                                                        });
                                                                        let inherited = member
                                                                            .domain
                                                                            .as_deref()
                                                                            .and_then(|d| inherited_from(d, &scope));
                                                                        view! {
                                                                            <Pill
                                                                                data=member
                                                                                renderer=Some(renderer)
                                                                                color=if inherited.is_some() {
                                                                                    PillColor::Muted
                                                                                } else {
                                                                                    PillColor::Gray
                                                                                }
                                                                                title=inherited
                                                                                    .map(|note| format!("{note}, read-only"))
                                                                                    .unwrap_or("Remove from group".to_string())
                                                                                deletable=inherited.is_none()
                                                                                on_delete=move |m| delete_item_rws.set(Some(m))
                                                                            />
                                                                        }
                                                                    })
                                                                    .collect_view()}
                                                            </div>
                                                        </li>
                                                    }
                                                })
                                                .collect_view()}
                                        </ul>
                                    }
                                        .into_view()
                                }
                            }
                        })
                }}
            </Suspense>
        </div>
        <Show when=move || show_add.get()>
            <PortalDrawer title="Add to group" handle_close=move |_| show_add.set(false)>
                <AddToGroup
                    authz_scope
                    resource_action_map_resource
                    on_saved=move |_| {
                        groups_resource.refetch();
                        resource_action_map_resource.refetch();
                        show_add.set(false);
                    }
                />
            </PortalDrawer>
        </Show>
        <DeleteModal
            modal_visible=Signal::derive(move || delete_item_rws.with(Option::is_some))
            on_close=move |_| delete_item_rws.set(None)
            heading="Remove from group"
            header_text=Signal::derive(move || {
                delete_item_rws
                    .with(|m| {
                        m.as_ref()
                            .map(|m| {
                                format!(
                                    "\"{m}\" will be removed from the {} group.",
                                    m.action_group,
                                )
                            })
                            .unwrap_or_default()
                    })
            })
            confirm_text="Remove"
            confirm_delete=move |_| {
                if let Some(member) = delete_item_rws.get_untracked() {
                    on_delete.call(member)
                }
            }
        />
    }
}

#[component]
fn AddToGroup(
    authz_scope: StoredValue<AuthzScope>,
    resource_action_map_resource: LeptosResource<
        (),
        HashMap<Resource, Vec<ResourceActionType>>,
    >,
    #[prop(into)] on_saved: Callback<()>,
) -> impl IntoView {
    let resource = RwSignal::new(Resource::Context);
    let action = RwSignal::new(None as Option<ResourceActionType>);
    let group = RwSignal::new(String::new());

    let preview = move || {
        let action = or_blank(action.get().as_ref().map_or("", |a| a.get_name()), "…");
        let group = or_blank(&group.get(), "…");
        format!(
            "\"{action} {}\" will be part of the {group} group in {}.",
            resource.get(),
            scope_label(&authz_scope.get_value()),
        )
    };

    let req_inprogress_rws = RwSignal::new(false);
    let save = move || async move {
        let resource = resource.get_untracked();
        let action = action
            .get_untracked()
            .map(|a| a.get_name().to_string())
            .unwrap_or_default();
        casbin::action_group::add(
            resource,
            action,
            group.get_untracked(),
            authz_scope.get_value(),
        )
        .await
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

    view! {
        <div class="flex flex-col gap-5">
            <div class="form-control">
                <Label title="Resource" />
                <Dropdown
                    dropdown_width="w-full"
                    dropdown_text=resource.get().to_string()
                    dropdown_direction=DropdownDirection::Down
                    dropdown_btn_type=DropdownBtnType::Select
                    dropdown_options=Resource::iter().collect()
                    on_select=move |selected| resource.set(selected)
                />
            </div>
            <div class="form-control">
                <Label title="Action" />
                <ActionDropdown
                    resource_action_map_resource
                    action_rws=action
                    resource_rs=Signal::derive(move || PolicyObject::Resource(resource.get()))
                />
            </div>
            <div class="form-control">
                <Label title="Group" description="An existing group like write, or a new name" />
                <input
                    class="input input-bordered w-full"
                    placeholder="write"
                    on:input=move |ev| group.set(event_target_value(&ev))
                />
            </div>
            <div class="alert">
                <i class="ri-information-line ri-lg" />
                <span>{preview}</span>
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
        </div>
    }
}
