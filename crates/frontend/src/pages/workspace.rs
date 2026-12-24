use leptos::*;
use leptos_router::A;
use serde_json::{Map, Value, json};
use superposition_types::{
    custom_query::{CustomQuery, PaginationParams, Query},
    database::models::{Metrics, WorkspaceStatus},
};
use web_sys::MouseEvent;

use crate::components::{
    button::Button,
    datetime::DatetimeStr,
    drawer::{Drawer, DrawerBtn, close_drawer, open_drawer},
    key_rotation_modal::WorkspaceKeyRotationModal,
    skeleton::Skeleton,
    stat::Stat,
    table::{
        Table,
        types::{
            Column, ColumnSortable, Expandable, TablePaginationProps,
            default_column_formatter,
        },
    },
    workspace_form::{WorkspaceForm, types::RowData},
    workspace_migrate_modal::{MigrationTarget, WorkspaceMigrateModal},
};
use crate::query_updater::use_signal_from_query;
use crate::types::OrganisationId;
use crate::{api::workspaces, types::AdminPageParams};

#[component]
pub fn Workspace() -> impl IntoView {
    let org_id = use_context::<Signal<OrganisationId>>().unwrap();
    let (pagination_params_rws, admin_params_rws) =
        use_signal_from_query(move |query_string| {
            (
                Query::<PaginationParams>::extract_non_empty(query_string).into_inner(),
                Query::<AdminPageParams>::extract_non_empty(query_string).into_inner(),
            )
        });

    let workspace_resource = create_blocking_resource(
        move || (pagination_params_rws.get(), org_id.get().0),
        |(pagination_params, org_id)| async move {
            workspaces::list(&pagination_params, &org_id)
                .await
                .unwrap_or_default()
        },
    );
    let selected_workspace = create_rw_signal::<Option<RowData>>(None);
    let key_rotation_workspace_rws = RwSignal::new(None);
    let migration_target_rws = RwSignal::new(None::<MigrationTarget>);

    let handle_page_change = Callback::new(move |page: i64| {
        pagination_params_rws.update(|f| f.page = Some(page));
    });

    let handle_close = move || {
        selected_workspace.set(None);
        close_drawer("workspace_drawer");
    };

    let table_columns = create_memo(move |_| {
        let actions_col_formatter = move |_: &str, row: &Map<String, Value>| {
            let workspace_name = row["workspace_name"].to_string().replace('"', "");
            let workspace_schema_name =
                row["workspace_schema_name"].to_string().replace('"', "");
            let workspace_status = row["workspace_status"]
                .to_string()
                .replace('"', "")
                .parse::<WorkspaceStatus>()
                .unwrap();
            let workspace_admin_email =
                row["workspace_admin_email"].to_string().replace('"', "");
            let config_version = row["config_version"].as_str().map(|s| s.to_string());
            let mandatory_dimensions = match row["mandatory_dimensions"].clone() {
                Value::Array(arr) => arr
                    .into_iter()
                    .filter_map(|v| match v {
                        Value::String(s) => Some(s),
                        _ => None,
                    })
                    .collect(),
                _ => Vec::new(),
            };
            let created_by = row["created_by"].to_string().to_string().replace('"', "");
            let created_at = row["created_at"].to_string().replace('"', "");
            let metrics: Metrics =
                serde_json::from_value(row["metrics"].clone()).unwrap_or_default();

            let allow_experiment_self_approval = row["allow_experiment_self_approval"]
                .as_bool()
                .unwrap_or_default();

            let auto_populate_control =
                row["auto_populate_control"].as_bool().unwrap_or_default();

            let enable_context_validation = row["enable_context_validation"]
                .as_bool()
                .unwrap_or_default();

            let enable_change_reason_validation = row["enable_change_reason_validation"]
                .as_bool()
                .unwrap_or_default();

            let enable_auto_reduce =
                row["enable_auto_reduce"].as_bool().unwrap_or_default();

            let workspace_name_clone = workspace_name.clone();
            let workspace_name_for_migrate = workspace_name.clone();

            let edit_click_handler = move |_| {
                let row_data = RowData {
                    workspace_name: workspace_name.clone(),
                    workspace_schema_name: workspace_schema_name.clone(),
                    workspace_status,
                    workspace_admin_email: workspace_admin_email.clone(),
                    config_version: config_version
                        .clone()
                        .map_or(String::from("-"), |x| x.to_string()),
                    mandatory_dimensions: Some(mandatory_dimensions.clone()),
                    created_by: created_by.clone(),
                    created_at: created_at.clone(),
                    metrics: metrics.clone(),
                    allow_experiment_self_approval,
                    auto_populate_control,
                    enable_context_validation,
                    enable_change_reason_validation,
                    enable_auto_reduce,
                };
                logging::log!("{:?}", row_data);
                selected_workspace.set(Some(row_data));
                open_drawer("workspace_drawer");
            };

            let rotate_key_click_handler = Callback::new(move |_| {
                key_rotation_workspace_rws.set(Some(workspace_name_clone.clone()));
            });

            let migrate_click_handler = Callback::new(move |_| {
                migration_target_rws.set(Some(MigrationTarget::Workspace(
                    workspace_name_for_migrate.clone(),
                )));
            });

            view! {
                <div class="flex gap-2">
                    <span class="cursor-pointer" on:click=edit_click_handler title="Edit Workspace">
                        <i class="ri-pencil-line ri-xl text-blue-500" />
                    </span>
                    <Show when=move || admin_params_rws.with(|p| p.admin.unwrap_or_default())>
                        <span
                            class="cursor-pointer"
                            on:click=move |_| rotate_key_click_handler.call(())
                            title="Rotate Encryption Key"
                        >
                            <i class="ri-key-2-line ri-xl text-yellow-600" />
                        </span>
                        <span
                            class="cursor-pointer"
                            on:click=move |_| migrate_click_handler.call(())
                            title="Run Schema Migration"
                        >
                            <i class="ri-database-2-line ri-xl text-purple-600" />
                        </span>
                    </Show>
                </div>
            }
            .into_view()
        };

        let navigate = move |value: &str, _row: &Map<String, Value>| {
            let workspace_name = value.to_string();
            view! {
                <A
                    class="text-blue-500 underline underline-offset-2"
                    href=format!("../{workspace_name}/default-config")
                >
                    {workspace_name}
                </A>
            }
            .into_view()
        };

        vec![
            Column::new(
                "workspace_name".to_string(),
                false,
                navigate,
                ColumnSortable::No,
                Expandable::Disabled,
                default_column_formatter,
            ),
            Column::default("workspace_admin_email".to_string()),
            Column::default("config_version".to_string()),
            Column::default("mandatory_dimensions".to_string()),
            Column::default("created_by".to_string()),
            Column::default_with_cell_formatter("created_at".to_string(), |value, _| {
                view! {
                    <DatetimeStr datetime=value.into() />
                }
            }),
            Column::default_with_cell_formatter(
                "actions".to_string(),
                actions_col_formatter,
            ),
        ]
    });

    view! {
        <Suspense fallback=move || {
            view! { <Skeleton /> }
        }>
            {move || {
                if let Some(selected_workspace_data) = selected_workspace.get() {
                    let config_version = if selected_workspace_data.config_version == "-" {
                        Value::Null
                    } else {
                        Value::String(selected_workspace_data.config_version.clone())
                    };
                    view! {
                        <Drawer
                            id="workspace_drawer"
                            header="Edit Workspace"
                            handle_close=handle_close
                        >
                            <WorkspaceForm
                                edit=true
                                org_id=org_id
                                workspace_admin_email=selected_workspace_data.workspace_admin_email
                                config_version
                                workspace_name=selected_workspace_data.workspace_name
                                workspace_status=selected_workspace_data.workspace_status
                                mandatory_dimensions=selected_workspace_data
                                    .mandatory_dimensions
                                    .unwrap_or_default()
                                metrics=selected_workspace_data.metrics
                                allow_experiment_self_approval=selected_workspace_data
                                    .allow_experiment_self_approval
                                auto_populate_control=selected_workspace_data.auto_populate_control
                                enable_context_validation=selected_workspace_data
                                    .enable_context_validation
                                enable_change_reason_validation=selected_workspace_data
                                    .enable_change_reason_validation
                                enable_auto_reduce=selected_workspace_data.enable_auto_reduce
                                handle_submit=move |_| {
                                    workspace_resource.refetch();
                                    selected_workspace.set(None);
                                    close_drawer("workspace_drawer");
                                }
                            />
                        </Drawer>
                    }
                } else {
                    view! {
                        <Drawer
                            id="workspace_drawer"
                            header="Create Workspace"
                            handle_close=handle_close
                        >
                            <WorkspaceForm
                                org_id=org_id
                                handle_submit=move |_| {
                                    pagination_params_rws.update(|f| f.reset_page());
                                    workspace_resource.refetch();
                                    selected_workspace.set(None);
                                    close_drawer("workspace_drawer");
                                }
                            />
                        </Drawer>
                    }
                }
            }}
            {move || {
                let workspaces = workspace_resource.get().unwrap_or_default();
                let table_rows = workspaces
                    .data
                    .into_iter()
                    .map(|workspace| json!(workspace).as_object().unwrap().to_owned())
                    .collect::<Vec<Map<String, Value>>>();
                let total_workspaces = workspaces.total_items.to_string();
                let pagination_params = pagination_params_rws.get();
                let (current_page, total_pages) = (
                    pagination_params.page.unwrap_or_default(),
                    workspaces.total_pages,
                );
                let pagination_props = TablePaginationProps {
                    enabled: true,
                    count: pagination_params.count.unwrap_or_default(),
                    current_page,
                    total_pages,
                    on_page_change: handle_page_change,
                };
                view! {
                    <div class="h-full flex flex-col gap-4">
                        <div class="flex justify-between">
                            <Stat
                                heading="Workspaces"
                                icon="ri-briefcase-fill"
                                number=total_workspaces
                            />
                            <div class="flex items-end gap-4">
                                <Show when=move || {
                                    admin_params_rws.with(|p| p.admin.unwrap_or_default())
                                }>
                                    <Button
                                        text="Migrate All Workspaces"
                                        icon_class="ri-database-2-line"
                                        on_click=move |ev: MouseEvent| {
                                            ev.prevent_default();
                                            migration_target_rws
                                                .set(Some(MigrationTarget::AllWorkspaces));
                                        }
                                    />
                                </Show>
                                <DrawerBtn
                                    drawer_id="workspace_drawer"
                                    text="Create Workspace"
                                    icon_class="ri-add-line"
                                />
                            </div>
                        </div>
                        <div class="card w-full bg-base-100 rounded-xl overflow-hidden shadow">
                            <div class="card-body overflow-y-auto overflow-x-visible">
                                <Table
                                    class="!overflow-y-auto"
                                    rows=table_rows
                                    key_column="workspace_name"
                                    columns=table_columns.get()
                                    pagination=pagination_props
                                />
                            </div>
                        </div>
                    </div>
                }
            }}
        </Suspense>

        {move || match key_rotation_workspace_rws.get() {
            Some(workspace_name) => {
                view! {
                    <WorkspaceKeyRotationModal
                        on_close=move |_| key_rotation_workspace_rws.set(None)
                        on_success=move |_| {
                            logging::log!("Key rotation completed successfully");
                            key_rotation_workspace_rws.set(None);
                            workspace_resource.refetch();
                        }
                        workspace_name
                    />
                }
            }
            None => ().into_view(),
        }}

        {move || match migration_target_rws.get() {
            Some(target) => {
                view! {
                    <WorkspaceMigrateModal
                        target
                        on_close=move |_| migration_target_rws.set(None)
                        on_complete=move |_| {
                            migration_target_rws.set(None);
                            workspace_resource.refetch();
                        }
                    />
                }
            }
            None => ().into_view(),
        }}
    }
}
