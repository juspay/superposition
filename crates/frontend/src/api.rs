use reqwest::header::HeaderMap;
use serde_json::{Map, Value};
use superposition_types::{
    Config, PaginatedResponse,
    api::{
        config::{ConfigQuery, ResolveConfigQuery},
        context::ContextListFilters,
        experiments::{
            ExperimentListFilters, ExperimentResponse, ExperimentStateChangeRequest,
        },
        functions::{
            FunctionEnvironment, FunctionExecutionRequest, FunctionExecutionResponse,
            KeyType, ListFunctionFilters, Stage,
        },
        webhook::{CreateWebhookRequest, UpdateWebhookRequest, WebhookName},
    },
    custom_query::{DimensionQuery, PaginationParams, QueryMap, QueryParam},
    database::models::{
        ChangeReason, Description, Metrics, NonEmptyString,
        cac::{Context, Function, TypeTemplate},
        others::{CustomHeaders, HttpMethod, PayloadVersion, Webhook, WebhookEvent},
    },
};

use crate::utils::{
    construct_request_headers, parse_json_response, request,
    request_with_workspace_lock_retry, use_host_server,
};

pub mod casbin {
    use std::{collections::HashMap, fmt::Display};

    use superposition_types::{
        Resource,
        api::authz::{ResourceActionType, casbin::ActionResponse},
    };

    use super::*;

    #[derive(Clone, PartialEq, Eq)]
    pub enum AuthzScope {
        Admin,
        Org(String),
        Workspace(String, String),
    }

    impl Display for AuthzScope {
        fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            match self {
                AuthzScope::Admin => write!(f, "*"),
                AuthzScope::Org(org_id) => write!(f, "{org_id}_*"),
                AuthzScope::Workspace(org_id, workspace) => {
                    write!(f, "{org_id}_{workspace}")
                }
            }
        }
    }

    fn required(value: String, field: &str) -> Result<NonEmptyString, String> {
        NonEmptyString::try_from(value.trim().to_string())
            .map_err(|_| format!("{field} is required"))
    }

    fn casbin_url_and_headers(
        endpoint: &str,
        scope: AuthzScope,
    ) -> Result<(String, HeaderMap), String> {
        let host = use_host_server();
        match scope {
            AuthzScope::Admin => Ok((
                format!("{host}/authz/admin/casbin/{endpoint}"),
                construct_request_headers(&[])?,
            )),
            AuthzScope::Org(org_id) => Ok((
                format!("{host}/authz/org/casbin/{endpoint}"),
                construct_request_headers(&[("x-org-id", &org_id)])?,
            )),
            AuthzScope::Workspace(org_id, workspace) => Ok((
                format!("{host}/authz/workspace/casbin/{endpoint}"),
                construct_request_headers(&[
                    ("x-workspace", &workspace),
                    ("x-org-id", &org_id),
                ])?,
            )),
        }
    }

    pub mod policy {
        use superposition_types::api::authz::casbin::{
            Policy, PolicyDimension, PolicyObject, PolicyRequest,
        };

        use super::*;

        pub async fn list(scope: AuthzScope) -> Result<Vec<Policy>, String> {
            let (url, headers) = casbin_url_and_headers("policy", scope)?;

            let response =
                request(url, reqwest::Method::GET, None::<()>, headers).await?;
            parse_json_response(response).await
        }

        pub async fn add(
            sub: String,
            obj: PolicyObject,
            act: String,
            attr: String,
            dimension: PolicyDimension,
            scope: AuthzScope,
        ) -> Result<ActionResponse, String> {
            let payload = PolicyRequest {
                sub: required(sub, "Who")?,
                obj,
                act: required(act, "Action")?,
                attr: NonEmptyString::try_from(attr.trim().to_string()).ok(),
                dimension,
            };
            let (url, headers) = casbin_url_and_headers("policy", scope)?;

            let response =
                request(url, reqwest::Method::POST, Some(payload), headers).await?;
            parse_json_response(response).await
        }

        pub async fn delete(
            policy: Policy,
            scope: AuthzScope,
        ) -> Result<ActionResponse, String> {
            let payload = PolicyRequest::try_from(policy)?;
            let (url, headers) = casbin_url_and_headers("policy", scope)?;

            let response =
                request(url, reqwest::Method::DELETE, Some(payload), headers).await?;
            parse_json_response(response).await
        }
    }

    pub mod role {
        use superposition_types::api::authz::casbin::{GroupingPolicyRequest, Link};

        use super::*;

        pub async fn list(scope: AuthzScope) -> Result<Vec<Link>, String> {
            let (url, headers) = casbin_url_and_headers("roles", scope)?;

            let response =
                request(url, reqwest::Method::GET, None::<()>, headers).await?;
            parse_json_response(response).await
        }

        pub async fn add(
            user: String,
            role: String,
            scope: AuthzScope,
        ) -> Result<ActionResponse, String> {
            let payload = GroupingPolicyRequest {
                user: required(user, "Who")?,
                role: required(role, "Role")?,
            };
            let (url, headers) = casbin_url_and_headers("roles", scope)?;

            let response =
                request(url, reqwest::Method::POST, Some(payload), headers).await?;
            parse_json_response(response).await
        }

        pub async fn delete(
            link: Link,
            scope: AuthzScope,
        ) -> Result<ActionResponse, String> {
            let payload = GroupingPolicyRequest::try_from(link)?;
            let (url, headers) = casbin_url_and_headers("roles", scope)?;

            let response =
                request(url, reqwest::Method::DELETE, Some(payload), headers).await?;
            parse_json_response(response).await
        }
    }

    pub mod collective {
        use superposition_types::{
            api::authz::casbin::{
                Collective, CollectiveCreateQuery, CollectiveKind, CollectiveRequest,
            },
            custom_query::QueryParam,
        };

        use super::*;

        pub async fn list(scope: AuthzScope) -> Result<Vec<Collective>, String> {
            let (url, headers) = casbin_url_and_headers("collectives", scope)?;

            let response =
                request(url, reqwest::Method::GET, None::<()>, headers).await?;
            parse_json_response(response).await
        }

        pub async fn add(
            name: String,
            kind: CollectiveKind,
            adopt: bool,
            scope: AuthzScope,
        ) -> Result<ActionResponse, String> {
            let payload = CollectiveRequest {
                name: required(name, "Name")?,
                kind,
            };
            let query = CollectiveCreateQuery { adopt };
            let (url, headers) = casbin_url_and_headers(
                &format!("collectives?{}", query.to_query_param()),
                scope,
            )?;

            let response =
                request(url, reqwest::Method::POST, Some(payload), headers).await?;
            parse_json_response(response).await
        }

        pub async fn delete(
            name: String,
            kind: CollectiveKind,
            scope: AuthzScope,
        ) -> Result<ActionResponse, String> {
            let payload = CollectiveRequest {
                name: required(name, "Name")?,
                kind,
            };
            let (url, headers) = casbin_url_and_headers("collectives", scope)?;

            let response =
                request(url, reqwest::Method::DELETE, Some(payload), headers).await?;
            parse_json_response(response).await
        }
    }

    pub mod action_group {
        use superposition_types::api::authz::casbin::{
            ActionGroupMember, ActionGroupPolicyRequest,
        };

        use super::*;

        /// Admin scope uses the global action groups; other scopes use their domain's.
        fn url_and_headers(scope: AuthzScope) -> Result<(String, HeaderMap), String> {
            match scope {
                AuthzScope::Admin => casbin_url_and_headers("action-groups", scope),
                scope => casbin_url_and_headers("domain-action-groups", scope),
            }
        }

        fn payload(
            resource: Resource,
            action: String,
            action_group: String,
        ) -> Result<ActionGroupPolicyRequest, String> {
            Ok(ActionGroupPolicyRequest {
                resource,
                action: required(action, "Action")?,
                action_group: required(action_group, "Group")?,
            })
        }

        pub async fn list(scope: AuthzScope) -> Result<Vec<ActionGroupMember>, String> {
            let (url, headers) = url_and_headers(scope)?;

            let response =
                request(url, reqwest::Method::GET, None::<()>, headers).await?;
            parse_json_response(response).await
        }

        pub async fn add(
            resource: Resource,
            action: String,
            action_group: String,
            scope: AuthzScope,
        ) -> Result<ActionResponse, String> {
            let payload = payload(resource, action, action_group)?;
            let (url, headers) = url_and_headers(scope)?;

            let response =
                request(url, reqwest::Method::POST, Some(payload), headers).await?;
            parse_json_response(response).await
        }

        pub async fn delete(
            resource: Resource,
            action: String,
            action_group: String,
            scope: AuthzScope,
        ) -> Result<ActionResponse, String> {
            let payload = payload(resource, action, action_group)?;
            let (url, headers) = url_and_headers(scope)?;

            let response =
                request(url, reqwest::Method::DELETE, Some(payload), headers).await?;
            parse_json_response(response).await
        }
    }

    pub async fn get_resource_action_map(
        scope: AuthzScope,
    ) -> Result<HashMap<Resource, Vec<ResourceActionType>>, String> {
        let (url, headers) = casbin_url_and_headers("resource-action-map", scope)?;

        let response = request(url, reqwest::Method::GET, None::<()>, headers).await?;
        parse_json_response(response).await
    }
}

pub mod snapshots {
    use superposition_types::database::models::cac::{
        ConfigVersion, ConfigVersionListItem,
    };

    use super::*;

    pub async fn list(
        filters: &PaginationParams,
        workspace: &str,
        org_id: &str,
    ) -> Result<PaginatedResponse<ConfigVersionListItem>, String> {
        let host = use_host_server();
        let url = format!("{host}/config/versions?{}", filters.to_query_param());

        let response = request(
            url,
            reqwest::Method::GET,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn get(
        id: &str,
        workspace: &str,
        org_id: &str,
    ) -> Result<ConfigVersion, String> {
        let host = use_host_server();
        let url = format!("{host}/config/version/{id}");

        let response = request(
            url,
            reqwest::Method::GET,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }
}

pub mod dimensions {
    use superposition_types::{
        ExtendedMap,
        api::dimension::{
            CreateRequest, DimensionName, DimensionResponse, UpdateRequest,
        },
        database::models::cac::{DimensionType, Position},
    };

    use super::*;

    pub async fn list(
        filters: &PaginationParams,
        workspace: &str,
        org_id: &str,
    ) -> Result<PaginatedResponse<DimensionResponse>, String> {
        let host = use_host_server();
        let url = format!("{}/dimension?{}", host, filters.to_query_param());

        let response = request(
            url,
            reqwest::Method::GET,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn get(
        name: &str,
        workspace: &str,
        org_id: &str,
    ) -> Result<DimensionResponse, String> {
        let host = use_host_server();
        let url = format!("{host}/dimension/{name}");

        let response = request(
            url,
            reqwest::Method::GET,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    #[allow(clippy::too_many_arguments)]
    pub async fn create(
        dimension: String,
        position: u32,
        schema: Value,
        value_validation_function_name: Option<String>,
        value_compute_function_name: Option<String>,
        description: String,
        change_reason: String,
        dimension_type: DimensionType,
        workspace: &str,
        org_id: &str,
    ) -> Result<DimensionResponse, String> {
        let payload = CreateRequest {
            dimension: DimensionName::try_from(dimension)?,
            position: Position::from(position),
            schema: ExtendedMap::try_from(schema)?,
            value_validation_function_name,
            value_compute_function_name,
            description: Description::try_from(description)?,
            change_reason: ChangeReason::try_from(change_reason)?,
            dimension_type,
        };

        let host = use_host_server();
        let url = format!("{host}/dimension");

        let response = request_with_workspace_lock_retry(
            url,
            reqwest::Method::POST,
            Some(payload),
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn update(
        dimension_name: String,
        payload: UpdateRequest,
        workspace: &str,
        org_id: &str,
    ) -> Result<DimensionResponse, String> {
        let host = use_host_server();
        let url = format!("{host}/dimension/{dimension_name}");

        let response = request_with_workspace_lock_retry(
            url,
            reqwest::Method::PATCH,
            Some(payload),
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn delete(
        name: String,
        workspace: &str,
        org_id: &str,
    ) -> Result<(), String> {
        let host = use_host_server();
        let url = format!("{host}/dimension/{name}");

        request_with_workspace_lock_retry(
            url,
            reqwest::Method::DELETE,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        Ok(())
    }
}

pub async fn delete_context(
    context_id: String,
    workspace: &str,
    org_id: &str,
) -> Result<(), String> {
    let host = use_host_server();
    let url = format!("{}/context/{}", host, context_id);

    request_with_workspace_lock_retry(
        url,
        reqwest::Method::DELETE,
        None::<()>,
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    Ok(())
}

pub async fn fetch_experiments(
    filters: &ExperimentListFilters,
    pagination: &PaginationParams,
    dimension_params: &DimensionQuery<QueryMap>,
    workspace: &str,
    org_id: &str,
) -> Result<PaginatedResponse<ExperimentResponse>, String> {
    let host = use_host_server();
    let url = format!(
        "{}/experiments?{}&{}&{}",
        host,
        filters.to_query_param(),
        pagination.to_query_param(),
        dimension_params.to_query_param()
    );

    let response = request(
        url,
        reqwest::Method::GET,
        None::<()>,
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

pub async fn fetch_functions(
    pagination: &PaginationParams,
    filters: &ListFunctionFilters,
    workspace: &str,
    org_id: &str,
) -> Result<PaginatedResponse<Function>, String> {
    let host = use_host_server();
    let url = format!(
        "{}/function?{}&{}",
        host,
        filters.to_query_param(),
        pagination.to_query_param()
    );

    let response = request(
        url,
        reqwest::Method::GET,
        None::<()>,
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

pub async fn fetch_function(
    function_name: String,
    workspace: &str,
    org_id: &str,
) -> Result<Function, String> {
    let host = use_host_server();
    let url = format!("{}/function/{}", host, function_name);

    let response = request(
        url,
        reqwest::Method::GET,
        None::<()>,
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

// #[server(GetConfig, "/fxn", "GetJson")]
pub async fn fetch_config(
    context: &DimensionQuery<QueryMap>,
    config_params: &ConfigQuery,
    workspace: &str,
    org_id: &str,
) -> Result<Config, String> {
    let host = use_host_server();
    let url = format!(
        "{host}/config?{}&{}",
        context.to_query_param(),
        config_params.to_query_param()
    );

    let response = request(
        url,
        reqwest::Method::GET,
        None::<()>,
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

pub async fn fetch_context(
    pagination: &PaginationParams,
    context_filters: &ContextListFilters,
    dimension_params: &DimensionQuery<QueryMap>,
    workspace: &str,
    org_id: &str,
) -> Result<PaginatedResponse<Context>, String> {
    let host = use_host_server();
    let url = format!(
        "{host}/context?{}&{}&{}",
        pagination.to_query_param(),
        context_filters.to_query_param(),
        dimension_params.to_query_param()
    );

    let response = request(
        url,
        reqwest::Method::GET,
        None::<()>,
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

// #[server(GetExperiment, "/fxn", "GetJson")]
pub async fn fetch_experiment(
    exp_id: String,
    workspace: &str,
    org_id: &str,
) -> Result<ExperimentResponse, String> {
    let host = use_host_server();
    let url = format!("{}/experiments/{}", host, exp_id);

    let response = request(
        url,
        reqwest::Method::GET,
        None::<()>,
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

pub mod default_configs {
    use superposition_types::{
        api::default_config::{DefaultConfigFilters, ListDefaultConfigResponse},
        database::models::cac::DefaultConfig,
    };

    use super::*;

    pub async fn get(
        key_name: &str,
        workspace: &str,
        org_id: &str,
    ) -> Result<DefaultConfig, String> {
        let host = use_host_server();
        let url = format!("{host}/default-config/{key_name}");

        let response = request(
            url,
            reqwest::Method::GET,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn delete(
        key: String,
        workspace: &str,
        org_id: &str,
    ) -> Result<(), String> {
        let host = use_host_server();
        let url = format!("{host}/default-config/{key}");

        request_with_workspace_lock_retry(
            url,
            reqwest::Method::DELETE,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        Ok(())
    }

    pub async fn list(
        pagination: &PaginationParams,
        filters: &DefaultConfigFilters,
        workspace: &str,
        org_id: &str,
    ) -> Result<PaginatedResponse<DefaultConfig>, String> {
        let host = use_host_server();
        let url = format!(
            "{}/default-config?{}&{}",
            host,
            pagination.to_query_param(),
            filters.to_query_param()
        );

        let response = request(
            url,
            reqwest::Method::GET,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn list_grouped(
        pagination: &PaginationParams,
        filters: DefaultConfigFilters,
        workspace: &str,
        org_id: &str,
    ) -> Result<PaginatedResponse<ListDefaultConfigResponse>, String> {
        let grouped = filters.grouped.unwrap_or_default();
        let host = use_host_server();
        let url = format!(
            "{}/default-config?{}&{}",
            host,
            pagination.to_query_param(),
            filters.to_query_param()
        );

        let response = request(
            url,
            reqwest::Method::GET,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        if grouped {
            parse_json_response(response).await
        } else {
            let default_configs: PaginatedResponse<DefaultConfig> =
                parse_json_response(response).await?;

            Ok(PaginatedResponse {
                total_pages: default_configs.total_pages,
                total_items: default_configs.total_items,
                data: default_configs
                    .data
                    .into_iter()
                    .map(ListDefaultConfigResponse::Config)
                    .collect(),
            })
        }
    }
}

pub async fn fetch_organisations() -> Result<Vec<String>, String> {
    let host = use_host_server();
    let url = format!("{host}/organisations");

    let response =
        request(url, reqwest::Method::GET, None::<()>, HeaderMap::new()).await?;

    parse_json_response(response).await
}

pub async fn fetch_types(
    filters: &PaginationParams,
    workspace: &str,
    org_id: &str,
) -> Result<PaginatedResponse<TypeTemplate>, String> {
    let host = use_host_server();
    let url = format!("{host}/types?{}", filters.to_query_param());

    let response = request::<()>(
        url,
        reqwest::Method::GET,
        None,
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

pub mod workspaces {
    use superposition_types::{
        api::workspace::{
            CreateWorkspaceRequest, KeyRotationResponse, UpdateWorkspaceRequest,
            WorkspaceResponse,
        },
        database::models::WorkspaceStatus,
    };

    use super::*;

    pub async fn list(
        filters: &PaginationParams,
        org_id: &str,
    ) -> Result<PaginatedResponse<WorkspaceResponse>, String> {
        let host = use_host_server();
        let url = format!("{}/workspaces?{}", host, filters.to_query_param());

        let response = request::<()>(
            url,
            reqwest::Method::GET,
            None,
            construct_request_headers(&[("x-org-id", org_id)])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn create(
        payload: CreateWorkspaceRequest,
        org_id: &str,
    ) -> Result<serde_json::Value, String> {
        let host = use_host_server();
        let url = format!("{}/workspaces", host);

        let response = request(
            url,
            reqwest::Method::POST,
            Some(payload),
            construct_request_headers(&[("x-org-id", org_id)])?,
        )
        .await?;

        parse_json_response(response).await
    }

    #[allow(clippy::too_many_arguments)]
    pub fn try_update_payload(
        workspace_admin_email: String,
        config_version: Value,
        workspace_status: WorkspaceStatus,
        mandatory_dimensions: Vec<String>,
        metrics: Metrics,
        allow_experiment_self_approval: bool,
        auto_populate_control: bool,
        enable_context_validation: bool,
        enable_change_reason_validation: bool,
    ) -> Result<UpdateWorkspaceRequest, String> {
        Ok(UpdateWorkspaceRequest {
            workspace_admin_email: Some(workspace_admin_email),
            config_version: Some(
                serde_json::from_value(config_version)
                    .map_err(|e| format!("Invalid config version: {}", e))?,
            ),
            workspace_status: Some(workspace_status),
            mandatory_dimensions: Some(mandatory_dimensions),
            metrics: Some(metrics),
            allow_experiment_self_approval: Some(allow_experiment_self_approval),
            auto_populate_control: Some(auto_populate_control),
            enable_context_validation: Some(enable_context_validation),
            enable_change_reason_validation: Some(enable_change_reason_validation),
        })
    }

    pub async fn update(
        workspace_key: &str,
        payload: UpdateWorkspaceRequest,
        org_id: &str,
    ) -> Result<serde_json::Value, String> {
        let host = use_host_server();
        let url = format!("{}/workspaces/{}", host, workspace_key);

        let response = request(
            url,
            reqwest::Method::PATCH,
            Some(payload),
            construct_request_headers(&[("x-org-id", org_id)])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn rotate_key(
        workspace: &str,
        org_id: &str,
    ) -> Result<KeyRotationResponse, String> {
        let host = use_host_server();
        let url = format!("{host}/workspaces/{workspace}/rotate-encryption-key");

        let response = request(
            url,
            reqwest::Method::POST,
            None::<()>,
            construct_request_headers(&[("x-org-id", org_id)])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn migrate(
        workspace: &str,
        org_id: &str,
    ) -> Result<WorkspaceResponse, String> {
        let host = use_host_server();
        let url = format!("{host}/workspaces/{workspace}/db/migrate");

        let response = request(
            url,
            reqwest::Method::POST,
            None::<()>,
            construct_request_headers(&[("x-org-id", org_id)])?,
        )
        .await?;

        parse_json_response(response).await
    }
}

#[allow(clippy::too_many_arguments)]
pub async fn create_webhook(
    name: String,
    description: String,
    enabled: bool,
    url: String,
    method: HttpMethod,
    payload_version: PayloadVersion,
    custom_headers: CustomHeaders,
    events: Vec<WebhookEvent>,
    max_retries: i32,
    change_reason: String,
    workspace: &str,
    org_id: &str,
) -> Result<Webhook, String> {
    let payload = CreateWebhookRequest {
        name: WebhookName::try_from(name)?,
        description: Description::try_from(description)?,
        enabled,
        url: NonEmptyString::try_from(url)?,
        method,
        payload_version: Some(payload_version),
        custom_headers: Some(custom_headers),
        events,
        max_retries: Some(max_retries),
        change_reason: ChangeReason::try_from(change_reason)?,
    };
    let host = use_host_server();
    let url = format!("{host}/webhook");

    let response = request_with_workspace_lock_retry(
        url,
        reqwest::Method::POST,
        Some(payload),
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

pub async fn update_webhook(
    webhook_name: String,
    payload: UpdateWebhookRequest,
    workspace: &str,
    org_id: &str,
) -> Result<Webhook, String> {
    let host = use_host_server();
    let url = format!("{host}/webhook/{webhook_name}");

    let response = request_with_workspace_lock_retry(
        url,
        reqwest::Method::PATCH,
        Some(payload),
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

pub async fn fetch_webhooks(
    filters: &PaginationParams,
    workspace: &str,
    org_id: &str,
) -> Result<PaginatedResponse<Webhook>, String> {
    let host = use_host_server();
    let url = format!("{}/webhook?{}", host, filters.to_query_param());

    let response = request(
        url,
        reqwest::Method::GET,
        None::<()>,
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

pub async fn delete_webhooks(
    name: String,
    workspace: &str,
    org_id: &str,
) -> Result<(), String> {
    let host = use_host_server();
    let url = format!("{host}/webhook/{name}");

    request_with_workspace_lock_retry(
        url,
        reqwest::Method::DELETE,
        None::<()>,
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    Ok(())
}

pub async fn resolve_config(
    context: &DimensionQuery<QueryMap>,
    resolve_params: &ResolveConfigQuery,
    workspace: &str,
    org_id: &str,
) -> Result<Map<String, Value>, String> {
    let host = use_host_server();
    let url = format!(
        "{host}/config/resolve?{}&{}",
        context.to_query_param(),
        resolve_params.to_query_param()
    );

    let response = request(
        url,
        reqwest::Method::GET,
        None::<()>,
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

pub async fn pause_experiment(
    exp_id: &str,
    change_reason: String,
    workspace: &str,
    org_id: &str,
) -> Result<ExperimentResponse, String> {
    let payload = ExperimentStateChangeRequest {
        change_reason: ChangeReason::try_from(change_reason)?,
    };

    let host = use_host_server();
    let url = format!("{host}/experiments/{exp_id}/pause");

    let response = request(
        url,
        reqwest::Method::PATCH,
        Some(payload),
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

pub async fn resume_experiment(
    exp_id: &str,
    change_reason: String,
    workspace: &str,
    org_id: &str,
) -> Result<ExperimentResponse, String> {
    let payload = ExperimentStateChangeRequest {
        change_reason: ChangeReason::try_from(change_reason)?,
    };

    let host = use_host_server();
    let url = format!("{host}/experiments/{exp_id}/resume");

    let response = request(
        url,
        reqwest::Method::PATCH,
        Some(payload),
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

pub async fn discard_experiment(
    exp_id: &str,
    change_reason: String,
    workspace: &str,
    org_id: &str,
) -> Result<ExperimentResponse, String> {
    let payload = ExperimentStateChangeRequest {
        change_reason: ChangeReason::try_from(change_reason)?,
    };

    let host = use_host_server();
    let url = format!("{host}/experiments/{exp_id}/discard");

    let response = request(
        url,
        reqwest::Method::PATCH,
        Some(payload),
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

pub async fn get_context(
    context_id: &str,
    workspace: &str,
    org_id: &str,
) -> Result<Context, String> {
    let host = use_host_server();
    let url = format!("{host}/context/{context_id}");

    let response = request(
        url,
        reqwest::Method::GET,
        None::<()>,
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

pub async fn get_context_from_condition(
    condition: &Map<String, Value>,
    workspace: &str,
    org_id: &str,
) -> Result<Context, String> {
    let host = use_host_server();
    let url = format!("{host}/context/get");

    let response = request(
        url,
        reqwest::Method::POST,
        Some(condition),
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

pub async fn execute_value_compute_function(
    name: String,
    value: String,
    r#type: KeyType,
    environment: FunctionEnvironment,
    fn_name: &str,
    workspace: &str,
    org_id: &str,
) -> Result<Vec<String>, String> {
    let host = use_host_server();
    let url = format!("{}/function/{}/{}/test", host, fn_name, Stage::Published);
    let payload = FunctionExecutionRequest::ValueComputeFunctionRequest {
        name,
        prefix: value,
        r#type,
        environment,
    };
    let resp = request(
        url,
        reqwest::Method::POST,
        Some(payload),
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    let function_execution_response =
        parse_json_response::<FunctionExecutionResponse>(resp).await?;

    let result = function_execution_response
        .fn_output
        .as_array()
        .unwrap_or(&Vec::new())
        .iter()
        .map(|v| {
            v.as_str()
                .unwrap_or("Could not parse function execution response")
                .to_string()
        })
        .collect();
    Ok(result)
}

pub async fn get_type_template(
    name: &str,
    workspace: &str,
    org_id: &str,
) -> Result<TypeTemplate, String> {
    let host = use_host_server();
    let url = format!("{host}/types/{name}");

    let response = request(
        url,
        reqwest::Method::GET,
        None::<()>,
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

pub async fn get_webhook(
    name: &str,
    workspace: &str,
    org_id: &str,
) -> Result<Webhook, String> {
    let host = use_host_server();
    let url = format!("{host}/webhook/{name}");

    let response = request(
        url,
        reqwest::Method::GET,
        None::<()>,
        construct_request_headers(&[("x-workspace", workspace), ("x-org-id", org_id)])?,
    )
    .await?;

    parse_json_response(response).await
}

pub mod variables {
    use superposition_types::{
        api::variables::{CreateVariableRequest, UpdateVariableRequest, VariableFilters},
        database::models::others::{Variable, VariableName},
    };

    use super::*;

    pub async fn list(
        filters: &VariableFilters,
        pagination_params: &PaginationParams,
        workspace: &str,
        org_id: &str,
    ) -> Result<PaginatedResponse<Variable>, String> {
        let host = use_host_server();
        let url = format!(
            "{host}/variables?{}&{}",
            filters.to_query_param(),
            pagination_params.to_query_param()
        );

        let response = request(
            url,
            reqwest::Method::GET,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn create(
        name: String,
        value: String,
        description: String,
        change_reason: String,
        workspace: &str,
        org_id: &str,
    ) -> Result<Variable, String> {
        let payload = CreateVariableRequest {
            name: VariableName::try_from(name)?,
            value,
            description: Description::try_from(description)?,
            change_reason: ChangeReason::try_from(change_reason)?,
        };

        let host = use_host_server();
        let url = format!("{host}/variables");

        let response = request_with_workspace_lock_retry(
            url,
            reqwest::Method::POST,
            Some(payload),
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn get(
        variable_name: &str,
        workspace: &str,
        org_id: &str,
    ) -> Result<Variable, String> {
        let host = use_host_server();
        let url = format!("{host}/variables/{}", variable_name);

        let response = request(
            url,
            reqwest::Method::GET,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn update(
        variable_name: String,
        payload: UpdateVariableRequest,
        workspace: &str,
        org_id: &str,
    ) -> Result<Variable, String> {
        let host = use_host_server();
        let url = format!("{host}/variables/{variable_name}");

        let response = request_with_workspace_lock_retry(
            url,
            reqwest::Method::PATCH,
            Some(payload),
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn delete(
        variable_name: String,
        workspace: &str,
        org_id: &str,
    ) -> Result<(), String> {
        let host = use_host_server();
        let url = format!("{host}/variables/{variable_name}");

        request_with_workspace_lock_retry(
            url,
            reqwest::Method::DELETE,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        Ok(())
    }
}

pub mod secrets {
    use superposition_types::{
        api::secrets::{
            CreateSecretRequest, SecretFilters, SecretResponse, UpdateSecretRequest,
        },
        database::models::others::SecretName,
    };

    use super::*;

    pub async fn list(
        filters: &SecretFilters,
        pagination_params: &PaginationParams,
        workspace: &str,
        org_id: &str,
    ) -> Result<PaginatedResponse<SecretResponse>, String> {
        let host = use_host_server();
        let url = format!(
            "{host}/secrets?{}&{}",
            filters.to_query_param(),
            pagination_params.to_query_param()
        );

        let response = request(
            url,
            reqwest::Method::GET,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn create(
        name: String,
        value: String,
        description: String,
        change_reason: String,
        workspace: &str,
        org_id: &str,
    ) -> Result<SecretResponse, String> {
        let payload = CreateSecretRequest {
            name: SecretName::try_from(name)?,
            value,
            description: Description::try_from(description)?,
            change_reason: ChangeReason::try_from(change_reason)?,
        };

        let host = use_host_server();
        let url = format!("{host}/secrets");

        let response = request_with_workspace_lock_retry(
            url,
            reqwest::Method::POST,
            Some(payload),
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn get(
        secret_name: &str,
        workspace: &str,
        org_id: &str,
    ) -> Result<SecretResponse, String> {
        let host = use_host_server();
        let url = format!("{host}/secrets/{}", secret_name);

        let response = request(
            url,
            reqwest::Method::GET,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn update(
        secret_name: String,
        payload: UpdateSecretRequest,
        workspace: &str,
        org_id: &str,
    ) -> Result<SecretResponse, String> {
        let host = use_host_server();
        let url = format!("{host}/secrets/{secret_name}");

        let response = request_with_workspace_lock_retry(
            url,
            reqwest::Method::PATCH,
            Some(payload),
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn delete(
        secret_name: String,
        workspace: &str,
        org_id: &str,
    ) -> Result<SecretResponse, String> {
        let host = use_host_server();
        let url = format!("{host}/secrets/{secret_name}");

        let response = request_with_workspace_lock_retry(
            url,
            reqwest::Method::DELETE,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }
}

pub mod experiment_groups {
    use superposition_types::{
        Condition, Exp,
        api::experiment_groups::{
            ExpGroupCreateRequest, ExpGroupFilters, ExpGroupMemberRequest,
            ExpGroupUpdateRequest,
        },
        database::models::experimentation::{ExperimentGroup, TrafficPercentage},
    };

    use crate::logic::Conditions;

    use super::*;

    pub async fn list(
        filters: &ExpGroupFilters,
        pagination: &PaginationParams,
        dimension_params: &DimensionQuery<QueryMap>,
        workspace: &str,
        org_id: &str,
    ) -> Result<PaginatedResponse<ExperimentGroup>, String> {
        let host = use_host_server();

        let url = format!(
            "{}/experiment-groups?{}&{}&{}",
            host,
            filters.to_query_param(),
            pagination.to_query_param(),
            dimension_params.to_query_param()
        );
        let response = request::<()>(
            url,
            reqwest::Method::GET,
            None,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn get(
        group_id: &str,
        workspace: &str,
        org_id: &str,
    ) -> Result<ExperimentGroup, String> {
        let host = use_host_server();
        let url = format!("{}/experiment-groups/{}", host, group_id);

        let headers = construct_request_headers(&[
            ("x-workspace", workspace),
            ("x-org-id", org_id),
        ])?;

        let response = request(url, reqwest::Method::GET, None::<()>, headers).await?;

        parse_json_response(response).await
    }

    #[allow(clippy::too_many_arguments)]
    pub async fn create(
        name: String,
        description: String,
        change_reason: String,
        traffic_percentage: i32,
        member_experiment_ids: Option<Vec<i64>>,
        conditions: Conditions,
        workspace: &str,
        org_id: &str,
    ) -> Result<ExperimentGroup, String> {
        let payload = ExpGroupCreateRequest {
            name,
            description: Description::try_from(description)?,
            change_reason: ChangeReason::try_from(change_reason)?,
            traffic_percentage: TrafficPercentage::try_from(traffic_percentage)?,
            member_experiment_ids,
            context: Exp::<Condition>::try_from(Map::from(conditions))
                .map_err(|e| e.to_string())?,
        };
        let host = use_host_server();
        let url = format!("{host}/experiment-groups");

        let response = request(
            url,
            reqwest::Method::POST,
            Some(payload),
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub fn try_update_payload(
        traffic_percentage: i32,
        description: String,
        change_reason: String,
    ) -> Result<ExpGroupUpdateRequest, String> {
        Ok(ExpGroupUpdateRequest {
            traffic_percentage: Some(TrafficPercentage::try_from(traffic_percentage)?),
            description: Some(Description::try_from(description)?),
            change_reason: ChangeReason::try_from(change_reason)?,
        })
    }

    pub async fn update(
        group_id: &str,
        payload: ExpGroupUpdateRequest,
        workspace: &str,
        org_id: &str,
    ) -> Result<ExperimentGroup, String> {
        let host = use_host_server();
        let url = format!("{}/experiment-groups/{}", host, group_id);

        let response = request(
            url,
            reqwest::Method::PATCH,
            Some(payload),
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn delete(
        group_id: &str,
        workspace: &str,
        org_id: &str,
    ) -> Result<ExperimentGroup, String> {
        let host = use_host_server();
        let url = format!("{}/experiment-groups/{}", host, group_id);

        let response = request(
            url,
            reqwest::Method::DELETE,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn add_members(
        group_id: &str,
        payload: ExpGroupMemberRequest,
        workspace: &str,
        org_id: &str,
    ) -> Result<ExperimentGroup, String> {
        let host = use_host_server();
        let url = format!("{}/experiment-groups/{}/add-members", host, group_id);

        let response = request(
            url,
            reqwest::Method::PATCH,
            Some(payload),
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }

    pub async fn remove_members(
        group_id: &str,
        payload: &ExpGroupMemberRequest,
        workspace: &str,
        org_id: &str,
    ) -> Result<ExperimentGroup, String> {
        let host = use_host_server();
        let url = format!("{}/experiment-groups/{}/remove-members", host, group_id);

        let response = request(
            url,
            reqwest::Method::PATCH,
            Some(payload),
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }
}

pub mod audit_log {
    use superposition_types::{
        api::audit_log::AuditQueryFilters, database::models::cac::EventLog,
    };

    use super::*;

    pub async fn list(
        filters: &AuditQueryFilters,
        dimension_params: &DimensionQuery<QueryMap>,
        pagination: &PaginationParams,
        workspace: &str,
        org_id: &str,
    ) -> Result<PaginatedResponse<EventLog>, String> {
        let host = use_host_server();
        let url = format!(
            "{}/audit?{}&{}&{}",
            host,
            filters.to_query_param(),
            dimension_params.to_query_param(),
            pagination.to_query_param(),
        );

        let response = request(
            url,
            reqwest::Method::GET,
            None::<()>,
            construct_request_headers(&[
                ("x-workspace", workspace),
                ("x-org-id", org_id),
            ])?,
        )
        .await?;

        parse_json_response(response).await
    }
}

pub mod master_encryption_key {
    use super::*;
    use superposition_types::api::secrets::MasterEncryptionKeyRotationResponse;

    pub async fn rotate() -> Result<MasterEncryptionKeyRotationResponse, String> {
        let host = use_host_server();
        let url = format!("{host}/master-encryption-key/rotate");

        let response =
            request(url, reqwest::Method::POST, None::<()>, HeaderMap::new()).await?;

        parse_json_response(response).await
    }
}
