use leptos::*;
use superposition_types::custom_query::PaginationParams;
use web_sys::MouseEvent;

use crate::{
    api::workspaces,
    components::{alert::AlertType, button::Button, modal::PortalModal},
    providers::alert_provider::enqueue_alert,
    types::OrganisationId,
};

#[derive(Clone, Debug, PartialEq)]
pub enum MigrationTarget {
    Workspace(String),
    AllWorkspaces,
}

async fn migrate_all(org_id: &str, progress_ws: WriteSignal<Option<(usize, usize)>>) {
    let workspace_list =
        match workspaces::list(&PaginationParams::all_entries(), org_id).await {
            Ok(list) => list.data,
            Err(e) => {
                logging::error!("Error fetching workspaces for migration: {:?}", e);
                enqueue_alert(
                    format!("Failed to fetch workspaces: {e}"),
                    AlertType::Error,
                    8000,
                );
                return;
            }
        };

    let total = workspace_list.len();
    let mut failed = Vec::new();
    // Migrate one at a time: each call re-runs the workspace template inside a
    // transaction, so running them in parallel would only add DB contention.
    for (index, workspace) in workspace_list.into_iter().enumerate() {
        progress_ws.set(Some((index, total)));
        if let Err(e) = workspaces::migrate(&workspace.workspace_name, org_id).await {
            logging::error!(
                "Error migrating workspace {}: {:?}",
                workspace.workspace_name,
                e
            );
            failed.push(workspace.workspace_name);
        }
    }
    progress_ws.set(Some((total, total)));

    if failed.is_empty() {
        enqueue_alert(
            format!("Migrated all {total} workspace(s) successfully"),
            AlertType::Success,
            8000,
        );
    } else {
        enqueue_alert(
            format!(
                "Migrated {} of {total} workspace(s). Failed: {}",
                total - failed.len(),
                failed.join(", ")
            ),
            AlertType::Error,
            15000,
        );
    }
}

async fn migrate_one(workspace: &str, org_id: &str) {
    match workspaces::migrate(workspace, org_id).await {
        Ok(_) => enqueue_alert(
            format!("Workspace {workspace} migrated successfully"),
            AlertType::Success,
            5000,
        ),
        Err(e) => {
            logging::error!("Error migrating workspace {workspace}: {:?}", e);
            enqueue_alert(
                format!("Failed to migrate workspace {workspace}: {e}"),
                AlertType::Error,
                8000,
            );
        }
    }
}

#[component]
pub fn WorkspaceMigrateModal(
    target: MigrationTarget,
    #[prop(into)] on_close: Callback<()>,
    #[prop(into)] on_complete: Callback<()>,
) -> impl IntoView {
    let org_id = use_context::<Signal<OrganisationId>>().unwrap();
    let target = StoredValue::new(target);
    let (req_inprogress_rs, req_inprogress_ws) = create_signal(false);
    let (progress_rs, progress_ws) = create_signal::<Option<(usize, usize)>>(None);

    let description = StoredValue::new(match target.get_value() {
        MigrationTarget::Workspace(name) => format!(
            "This will run the schema migration for workspace \"{name}\", applying the latest workspace template to its schema."
        ),
        MigrationTarget::AllWorkspaces => String::from(
            "This will run the schema migration for every workspace in this organisation, one after another, applying the latest workspace template to each schema.",
        ),
    });

    let on_migrate = move |_: MouseEvent| {
        if req_inprogress_rs.get_untracked() {
            return;
        }
        req_inprogress_ws.set(true);
        let org = org_id.get_untracked().0;
        spawn_local(async move {
            match target.get_value() {
                MigrationTarget::Workspace(name) => migrate_one(&name, &org).await,
                MigrationTarget::AllWorkspaces => migrate_all(&org, progress_ws).await,
            }
            req_inprogress_ws.set(false);
            on_complete.call(());
        });
    };

    // Closing mid-run would hide progress while requests keep going, so block it.
    let handle_close = Callback::new(move |_| {
        if !req_inprogress_rs.get_untracked() {
            on_close.call(());
        }
    });

    view! {
        <PortalModal class="p-6 flex flex-col gap-6" handle_close>
            <div class="flex items-start gap-3">
                <i class="ri-database-2-line text-4xl text-purple-500" />
                <div class="flex-1 flex flex-col gap-1">
                    <h3 class="text-xl font-bold text-gray-900">"Run Schema Migration"</h3>
                    <p class="text-sm text-gray-600">{description.get_value()}</p>
                </div>
            </div>

            <div class="p-4 flex flex-col gap-2 bg-yellow-50 border border-yellow-200 rounded-lg">
                <h4 class="flex items-center gap-2 font-semibold text-yellow-900">
                    <i class="ri-alert-line" />
                    "Important Information"
                </h4>
                <ul class="flex flex-col gap-1 text-sm text-yellow-800 list-disc list-inside">
                    <li>"The migration is safe to run more than once"</li>
                    <li>"Each workspace is migrated in its own transaction"</li>
                    <li>
                        "A missing workspace encryption key is generated if a master key is configured"
                    </li>
                </ul>
            </div>

            {move || {
                progress_rs
                    .get()
                    .map(|(done, total)| {
                        view! {
                            <div class="flex flex-col gap-1 text-sm text-gray-700">
                                <span>{format!("Migrated {done} of {total} workspace(s)")}</span>
                                <progress
                                    class="progress progress-primary w-full"
                                    value=done.to_string()
                                    max=total.max(1).to_string()
                                />
                            </div>
                        }
                    })
            }}

            {move || {
                let in_progress = req_inprogress_rs.get();
                view! {
                    <div class="pt-4 flex justify-end gap-3 border-t">
                        <Button
                            class="btn-ghost"
                            icon_class="ri-forbid-line"
                            text="Cancel"
                            disabled=in_progress
                            on_click=move |_| handle_close.call(())
                        />
                        <Button
                            text="Yes, Run Migration"
                            icon_class="ri-arrow-right-line"
                            on_click=on_migrate
                            loading=in_progress
                        />
                    </div>
                }
            }}
        </PortalModal>
    }
}
