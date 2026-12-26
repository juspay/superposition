use std::ops::Deref;

use actix_web::{
    Either, HttpResponse, Scope, delete, get, post, routes,
    web::{Data, Json, Path},
};
use chrono::Utc;
use diesel::{
    Connection, ExpressionMethods, OptionalExtension, PgTextExpressionMethods, QueryDsl,
    RunQueryDsl, SelectableHelper,
};
use jsonschema::ValidationError;
use serde_json::Value;
use service_utils::{
    helpers::{WebhookData, execute_webhook_call, parse_config_tags},
    service::types::{
        AppHeader, AppState, CustomHeaders, DbConnection, EncryptionKey, SchemaName,
        WorkspaceContext, WorkspaceWritePermit,
    },
};
use superposition_core::validations::{try_into_jsonschema, validation_err_to_str};
use superposition_derives::{authorized, declare_resource};
use superposition_macros::{
    bad_argument, db_error, not_found, unexpected_error, validation_error,
};
use superposition_types::{
    DBConnection, PaginatedResponse, Resource, SortBy, User,
    api::{
        default_config::{
            DefaultConfigCreateRequest, DefaultConfigFilters, DefaultConfigKey,
            DefaultConfigUpdateRequest, ListDefaultConfigResponse, SortOn,
        },
        functions::{FunctionEnvironment, FunctionExecutionRequest, KeyType},
        webhook::Action,
    },
    custom_query::{self as superposition_query, CustomQuery, PaginationParams},
    database::{
        models::{
            Description,
            cac::{self as models, Context, DefaultConfig, FunctionType},
            others::WebhookEvent,
        },
        schema::{self, contexts::dsl::contexts, default_configs::dsl},
    },
    result as superposition,
};

use crate::{
    api::{
        context::helpers::validation_function_executor,
        default_config::grouped_config,
        functions::{
            helpers::{check_fn_published, get_published_function_code},
            types::FunctionInfo,
        },
    },
    helpers::{add_config_version, put_config_in_redis, validate_change_reason},
};

declare_resource!(DefaultConfig);

pub fn endpoints() -> Scope {
    Scope::new("")
        .service(create_handler)
        .service(update_handler)
        .service(get_handler)
        .service(list_handler)
        .service(delete_handler)
}

#[authorized]
#[post("")]
async fn create_handler(
    workspace_context: WorkspaceContext,
    state: Data<AppState>,
    custom_headers: CustomHeaders,
    request: Json<DefaultConfigCreateRequest>,
    mut write_permit: WorkspaceWritePermit,
    user: User,
) -> superposition::Result<HttpResponse> {
    let req = request.into_inner();
    _auth_z.authorized(&[req.key.deref()]).await?;
    let conn = write_permit.connection();

    let key = req.key;
    let tags = parse_config_tags(custom_headers.config_tags)?;

    if req.schema.is_empty() {
        return Err(bad_argument!("Schema cannot be empty."));
    }

    validate_change_reason(
        &workspace_context,
        &req.change_reason,
        conn,
        &state.master_encryption_key,
    )
    .await?;

    let value = req.value;

    let default_config = DefaultConfig {
        key: key.to_owned(),
        value,
        schema: req.schema,
        value_validation_function_name: req.value_validation_function_name,
        created_by: user.get_email(),
        created_at: Utc::now(),
        last_modified_at: Utc::now(),
        last_modified_by: user.get_email(),
        description: req.description,
        change_reason: req.change_reason.clone(),
        value_compute_function_name: req.value_compute_function_name,
    };

    let schema = Value::from(&default_config.schema);

    let schema_compile_result = try_into_jsonschema(&schema);
    let jschema = match schema_compile_result {
        Ok(jschema) => jschema,
        Err(e) => {
            log::info!("Failed to compile as a Draft-7 JSON schema: {e}");
            return Err(bad_argument!("Invalid JSON schema (failed to compile)"));
        }
    };

    if let Err(e) = jschema.validate(&default_config.value) {
        let verrors = e.collect::<Vec<ValidationError>>();
        log::info!(
            "Validation for value with given JSON schema failed: {:?}",
            verrors
        );
        return Err(validation_error!(
            "Schema validation failed: {}",
            &validation_err_to_str(verrors)
                .first()
                .unwrap_or(&String::new())
        ));
    }

    validate_default_config_with_function(
        &workspace_context,
        conn,
        &default_config.value_validation_function_name,
        &default_config.key,
        &default_config.value,
        &state.master_encryption_key,
    )
    .await?;

    validate_fn_published(
        &default_config.value_compute_function_name,
        FunctionType::ValueCompute,
        conn,
        &workspace_context.schema_name,
    )?;

    let config_version =
        conn.transaction::<_, superposition::AppError, _>(|transaction_conn| {
            diesel::insert_into(dsl::default_configs)
                .values(&default_config)
                .returning(DefaultConfig::as_returning())
                .schema_name(&workspace_context.schema_name)
                .execute(transaction_conn)?;

            let config_version = add_config_version(
                &state,
                tags,
                req.change_reason.into(),
                transaction_conn,
                &workspace_context.schema_name,
            )?;
            Ok(config_version)
        })?;

    let _ = put_config_in_redis(
        &config_version,
        &state,
        &workspace_context.schema_name,
        conn,
    )
    .await;

    let data = WebhookData {
        payload: &default_config,
        resource: Resource::DefaultConfig,
        event: WebhookEvent::ConfigChanged,
        config_version_opt: Some(config_version.id.to_string()),
        action: Action::Create,
    };

    let webhook_status =
        execute_webhook_call(data, &workspace_context, &state, conn).await;

    let mut http_resp = if webhook_status {
        HttpResponse::Ok()
    } else {
        HttpResponse::build(
            actix_web::http::StatusCode::from_u16(512)
                .unwrap_or(actix_web::http::StatusCode::INTERNAL_SERVER_ERROR),
        )
    };

    http_resp.insert_header((
        AppHeader::XConfigVersion.to_string(),
        config_version.id.to_string(),
    ));

    Ok(http_resp.json(default_config))
}

#[authorized]
#[get("/{key}")]
async fn get_handler(
    workspace_context: WorkspaceContext,
    key: Path<DefaultConfigKey>,
    db_conn: DbConnection,
) -> superposition::Result<Json<DefaultConfig>> {
    let DbConnection(mut conn) = db_conn;
    let res = fetch_default_key(&key, &mut conn, &workspace_context.schema_name)?;
    Ok(Json(res))
}

#[allow(clippy::too_many_arguments)]
#[authorized]
#[routes]
#[put("/{key}")]
#[patch("/{key}")]
async fn update_handler(
    workspace_context: WorkspaceContext,
    state: Data<AppState>,
    key: Path<DefaultConfigKey>,
    custom_headers: CustomHeaders,
    request: Json<DefaultConfigUpdateRequest>,
    mut write_permit: WorkspaceWritePermit,
    user: User,
) -> superposition::Result<HttpResponse> {
    let key = key.into_inner();
    _auth_z.authorized(&[key.deref()]).await?;

    let req = request.into_inner();
    let key_str = key.into();
    let tags = parse_config_tags(custom_headers.config_tags)?;

    let conn = write_permit.connection();

    validate_change_reason(
        &workspace_context,
        &req.change_reason,
        conn,
        &state.master_encryption_key,
    )
    .await?;

    if let Some(ref validation_function_name) = req.value_validation_function_name {
        let value =
            match req.value.clone() {
                Some(v) => v,
                None => fetch_default_key(&key_str, conn, &workspace_context.schema_name)
                    .map_err(|e| match e {
                        superposition::AppError::DbError(diesel::NotFound) => {
                            bad_argument!(
                                "No record found for {}. Use create endpoint instead.",
                                key_str
                            )
                        }
                        _ => {
                            log::error!("Failed to fetch {key_str}: {e}");
                            unexpected_error!("Something went wrong.")
                        }
                    })?
                    .value,
            };

        validate_default_config_with_function(
            &workspace_context,
            conn,
            validation_function_name,
            &key_str,
            &value,
            &state.master_encryption_key,
        )
        .await?
    }

    let (db_row, config_version) =
        conn.transaction::<_, superposition::AppError, _>(|transaction_conn| {
            let existing = fetch_default_key_for_update(
                &key_str,
                transaction_conn,
                &workspace_context.schema_name,
            )
            .map_err(|e| match e {
                superposition::AppError::DbError(diesel::NotFound) => {
                    bad_argument!(
                        "No record found for {}. Use create endpoint instead.",
                        key_str
                    )
                }
                _ => {
                    log::error!("Failed to fetch {key_str}: {e}");
                    unexpected_error!("Something went wrong.")
                }
            })?;

            let value = req.value.clone().unwrap_or_else(|| existing.value.clone());

            if let Some(ref schema) = req.schema {
                let schema = Value::from(schema);

                let jschema = try_into_jsonschema(&schema).map_err(|e| {
                    log::info!("Failed to compile JSON schema: {e}");
                    bad_argument!("Invalid JSON schema.")
                })?;

                jschema.validate(&value).map_err(|e| {
                    let verrors = e.collect::<Vec<ValidationError>>();
                    validation_error!(
                        "Schema validation failed: {}",
                        &validation_err_to_str(verrors)
                            .first()
                            .unwrap_or(&String::new())
                    )
                })?;
            }

            if let Some(ref value_compute_function_name) = req.value_compute_function_name
            {
                validate_fn_published(
                    value_compute_function_name,
                    FunctionType::ValueCompute,
                    transaction_conn,
                    &workspace_context.schema_name,
                )?;
            }

            let change_reason = req.change_reason.clone();
            let val = diesel::update(dsl::default_configs)
                .filter(dsl::key.eq(key_str.clone()))
                .set((
                    req,
                    dsl::last_modified_at.eq(Utc::now()),
                    dsl::last_modified_by.eq(user.get_email()),
                ))
                .schema_name(&workspace_context.schema_name)
                .get_result::<DefaultConfig>(transaction_conn)?;

            let config_version = add_config_version(
                &state,
                tags.clone(),
                change_reason.into(),
                transaction_conn,
                &workspace_context.schema_name,
            )?;

            Ok((val, config_version))
        })?;

    let _ = put_config_in_redis(
        &config_version,
        &state,
        &workspace_context.schema_name,
        conn,
    )
    .await;

    let data = WebhookData {
        payload: &db_row,
        resource: Resource::DefaultConfig,
        event: WebhookEvent::ConfigChanged,
        config_version_opt: Some(config_version.id.to_string()),
        action: Action::Update,
    };

    let webhook_status =
        execute_webhook_call(data, &workspace_context, &state, conn).await;

    let mut http_resp = if webhook_status {
        HttpResponse::Ok()
    } else {
        HttpResponse::build(
            actix_web::http::StatusCode::from_u16(512)
                .unwrap_or(actix_web::http::StatusCode::INTERNAL_SERVER_ERROR),
        )
    };
    http_resp.insert_header((
        AppHeader::XConfigVersion.to_string(),
        config_version.id.to_string(),
    ));
    Ok(http_resp.json(db_row))
}

fn validate_fn_published(
    function: &Option<String>,
    f_type: FunctionType,
    conn: &mut DBConnection,
    schema_name: &SchemaName,
) -> superposition::Result<()> {
    let Some(func_name) = function else {
        return Ok(());
    };
    check_fn_published(func_name, f_type, conn, schema_name)
}

async fn validate_default_config_with_function(
    workspace_context: &WorkspaceContext,
    conn: &mut DBConnection,
    function_name: &Option<String>,
    key: &str,
    value: &Value,
    master_encryption_key: &Option<EncryptionKey>,
) -> superposition::Result<()> {
    if let Some(f_name) = function_name {
        let FunctionInfo {
            published_code: function_code,
            published_runtime_version: function_version,
            ..
        } = get_published_function_code(
            conn,
            f_name,
            FunctionType::ValueValidation,
            &workspace_context.schema_name,
        )
        .map_err(|_| {
            bad_argument!("Function {}'s published code does not exist.", f_name)
        })?;
        if let (Some(f_code), Some(f_version)) = (function_code, function_version) {
            validation_function_executor(
                workspace_context,
                f_name.as_str(),
                &f_code,
                &FunctionExecutionRequest::ValueValidationFunctionRequest {
                    key: key.to_string(),
                    value: value.clone(),
                    r#type: KeyType::ConfigKey,
                    environment: FunctionEnvironment::default(),
                },
                f_version,
                conn,
                master_encryption_key,
            )
            .await?;
        }
    };
    Ok(())
}

fn fetch_default_key(
    key: &String,
    conn: &mut DBConnection,
    schema_name: &SchemaName,
) -> superposition::Result<models::DefaultConfig> {
    let res = dsl::default_configs
        .filter(schema::default_configs::key.eq(key))
        .select(models::DefaultConfig::as_select())
        .schema_name(schema_name)
        .get_result(conn)?;
    Ok(res)
}

fn fetch_default_key_for_update(
    key: &String,
    conn: &mut DBConnection,
    schema_name: &SchemaName,
) -> superposition::Result<models::DefaultConfig> {
    let res = dsl::default_configs
        .filter(schema::default_configs::key.eq(key))
        .select(models::DefaultConfig::as_select())
        .schema_name(schema_name)
        .for_update()
        .get_result(conn)?;
    Ok(res)
}

#[authorized]
#[get("")]
async fn list_handler(
    workspace_context: WorkspaceContext,
    db_conn: DbConnection,
    pagination: superposition_query::Query<PaginationParams>,
    filters: superposition_query::Query<DefaultConfigFilters>,
) -> superposition::Result<
    Either<
        Json<PaginatedResponse<DefaultConfig>>,
        Json<PaginatedResponse<ListDefaultConfigResponse>>,
    >,
> {
    let DbConnection(mut conn) = db_conn;

    let filters = filters.into_inner();

    let page = pagination.page.unwrap_or(1);
    let count = pagination.count.unwrap_or(10);
    let show_all = pagination.all.unwrap_or_default();
    let offset = count * (page - 1);

    if filters.grouped.unwrap_or_default() {
        let resp = grouped_config::list(
            &workspace_context.schema_name,
            &mut conn,
            &filters,
            offset,
            count,
            show_all,
        )?;
        return Ok(Either::Right(Json(resp)));
    }

    let query_builder = |filters: &DefaultConfigFilters| {
        let mut builder = dsl::default_configs
            .schema_name(&workspace_context.schema_name)
            .into_boxed();

        if let Some(ref config_names) = filters.name {
            builder = builder.filter(dsl::key.eq_any(config_names.0.clone()));
        }

        if let Some(ref search) = filters.search {
            let pattern = format!("%{search}%");
            builder = builder.filter(dsl::key.ilike(pattern));
        }

        if let Some(ref prefix) = filters.prefix {
            let pattern = format!("{prefix}%");
            builder = builder.filter(dsl::key.ilike(pattern));
        }

        builder
    };

    let sort_on = filters.sort_on.unwrap_or_default();
    let sort_by = filters.sort_by.unwrap_or_default();

    let query = query_builder(&filters);
    let base_query = match (sort_on, sort_by) {
        (SortOn::Key, SortBy::Asc) => query.order(dsl::key.asc()),
        (SortOn::Key, SortBy::Desc) => query.order(dsl::key.desc()),
        (SortOn::CreatedAt, SortBy::Asc) => query.order(dsl::created_at.asc()),
        (SortOn::CreatedAt, SortBy::Desc) => query.order(dsl::created_at.desc()),
        (SortOn::LastModifiedAt, SortBy::Asc) => query.order(dsl::last_modified_at.asc()),
        (SortOn::LastModifiedAt, SortBy::Desc) => {
            query.order(dsl::last_modified_at.desc())
        }
    };

    if show_all {
        let result = base_query.get_results::<DefaultConfig>(&mut conn)?;
        return Ok(Either::Left(Json(PaginatedResponse::all(result))));
    }

    let count_query = query_builder(&filters);

    let n_default_configs: i64 = count_query.count().get_result(&mut conn)?;
    let result = base_query
        .limit(count)
        .offset(offset)
        .load::<DefaultConfig>(&mut conn)?;

    let total_pages = (n_default_configs as f64 / count as f64).ceil() as i64;

    Ok(Either::Left(Json(PaginatedResponse {
        total_pages,
        total_items: n_default_configs,
        data: result,
    })))
}

pub fn get_key_usage_context_ids(
    key: &str,
    conn: &mut DBConnection,
    schema_name: &SchemaName,
) -> superposition::Result<Vec<String>> {
    let result: Vec<Context> =
        contexts
            .schema_name(schema_name)
            .load(conn)
            .map_err(|err| {
                log::error!("failed to fetch contexts with error: {}", err);
                db_error!(err)
            })?;

    let mut context_ids = vec![];
    for context in result.iter() {
        context
            .override_
            .get(key)
            .map_or((), |_| context_ids.push(context.id.to_owned()))
    }
    Ok(context_ids)
}

#[authorized]
#[delete("/{key}")]
async fn delete_handler(
    workspace_context: WorkspaceContext,
    state: Data<AppState>,
    path: Path<DefaultConfigKey>,
    custom_headers: CustomHeaders,
    mut write_permit: WorkspaceWritePermit,
    user: User,
) -> superposition::Result<HttpResponse> {
    let key = path.into_inner();
    _auth_z.authorized(&[key.deref()]).await?;

    let tags = parse_config_tags(custom_headers.config_tags)?;

    let key: String = key.into();

    let conn = write_permit.connection();

    let context_ids =
        get_key_usage_context_ids(&key, conn, &workspace_context.schema_name)
            .map_err(|_| unexpected_error!("Something went wrong"))?;
    if context_ids.is_empty() {
        let (config_version, default_config) = conn
            .transaction::<_, superposition::AppError, _>(|transaction_conn| {
                diesel::update(dsl::default_configs)
                    .filter(dsl::key.eq(&key))
                    .set((
                        dsl::last_modified_at.eq(Utc::now()),
                        dsl::last_modified_by.eq(user.get_email()),
                    ))
                    .schema_name(&workspace_context.schema_name)
                    .execute(transaction_conn)?;

                let deleted_row =
                    diesel::delete(dsl::default_configs.filter(dsl::key.eq(&key)))
                        .schema_name(&workspace_context.schema_name)
                        .get_result::<DefaultConfig>(transaction_conn)
                        .optional()?;
                match deleted_row {
                    None => {
                        Err(not_found!("default config key `{}` doesn't exists", key))?
                    }
                    Some(default_config) => {
                        let config_version_desc = Description::try_from(format!(
                            "Context Deleted by {}",
                            user.get_email()
                        ))
                        .map_err(|e| unexpected_error!(e))?;
                        let config_version = add_config_version(
                            &state,
                            tags,
                            config_version_desc,
                            transaction_conn,
                            &workspace_context.schema_name,
                        )?;
                        log::info!(
                            "default config key: {key} deleted by {}",
                            user.get_email()
                        );
                        Ok((config_version, default_config))
                    }
                }
            })?;

        let _ = put_config_in_redis(
            &config_version,
            &state,
            &workspace_context.schema_name,
            conn,
        )
        .await;

        let data = WebhookData {
            payload: &default_config,
            resource: Resource::DefaultConfig,
            event: WebhookEvent::ConfigChanged,
            config_version_opt: Some(config_version.id.to_string()),
            action: Action::Delete,
        };

        let webhook_status =
            execute_webhook_call(data, &workspace_context, &state, conn).await;

        let mut http_resp = if webhook_status {
            HttpResponse::Ok()
        } else {
            HttpResponse::build(
                actix_web::http::StatusCode::from_u16(512)
                    .unwrap_or(actix_web::http::StatusCode::INTERNAL_SERVER_ERROR),
            )
        };
        http_resp.insert_header((
            AppHeader::XConfigVersion.to_string(),
            config_version.id.to_string(),
        ));

        Ok(http_resp.finish())
    } else {
        Err(bad_argument!(
            "Given key already in use in contexts: {}",
            context_ids.join(",")
        ))
    }
}
