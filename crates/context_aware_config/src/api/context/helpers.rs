use std::collections::HashMap;
use std::str;

use chrono::Utc;
use diesel::{ExpressionMethods, QueryDsl, RunQueryDsl, SelectableHelper};
use serde_json::{Map, Value};
use service_utils::{
    helpers::fetch_dimensions_info_map,
    service::types::{EncryptionKey, SchemaName, WorkspaceContext},
};
use superposition_core::helpers::{calculate_context_weight, hash};
use superposition_macros::{unexpected_error, validation_error};
use superposition_types::{
    Cac, Condition, DBConnection, DimensionInfo, InternalUserContext, Overrides, User,
    api::{
        context::PutRequest,
        functions::{
            CONTEXT_VALIDATION_FN_NAME, ContextValidationTrigger, FunctionEnvironment,
            FunctionExecutionRequest, FunctionExecutionResponse, KeyType,
        },
    },
    database::{
        models::{
            Description,
            cac::{Context, FunctionCode, FunctionRuntimeVersion, FunctionType},
        },
        schema::{contexts, default_configs::dsl, dimensions},
    },
    logic::dimensions_to_start_from,
    result as superposition,
};

use crate::api::functions::helpers::{
    get_first_function_by_type, inject_secrets_and_variables_into_code,
};
use crate::{
    api::functions::{helpers::get_published_functions_by_names, types::FunctionInfo},
    validation_functions::run_js_function,
};

use super::validations::{validate_dimensions, validate_override_with_default_configs};

pub fn validate_condition_with_mandatory_dimensions(
    context_map: &Map<String, Value>,
    mandatory_dimensions: &Vec<String>,
) -> superposition::Result<()> {
    let dimensions_list: Vec<String> = context_map.keys().cloned().collect();
    let all_mandatory_present = mandatory_dimensions
        .iter()
        .all(|dimension| dimensions_list.contains(dimension));
    if !all_mandatory_present {
        return Err(validation_error!(
            "The context should contain all the mandatory dimensions : {:?}.",
            mandatory_dimensions,
        ));
    }
    Ok(())
}

/// Given a set of dimensions and a context map, validate that dependent dimensions,
///  of the given dimensions in context, are not present
fn validate_condition_with_dependent_dimensions(
    dimensions: &HashMap<String, DimensionInfo>,
    context_map: &Map<String, Value>,
) -> superposition::Result<()> {
    let required_dimensions = dimensions_to_start_from(dimensions, context_map);

    let invalid_dimensions = context_map
        .keys()
        .filter(|dimension_key| !required_dimensions.contains(dimension_key))
        .cloned()
        .collect::<Vec<_>>();

    let mut error_messages = Vec::new();
    for dim_key in required_dimensions {
        if let Some(dependents) = dimensions
            .get(&dim_key)
            .map(|d| d.dependency_graph.keys().cloned().collect::<Vec<_>>())
        {
            for invalid_dimension in &invalid_dimensions {
                if dependents.contains(invalid_dimension) {
                    error_messages.push(format!(
                        "{} can be derived from {} dimension",
                        invalid_dimension, dim_key
                    ));
                }
            }
        }
    }

    if !error_messages.is_empty() {
        return Err(validation_error!(
            "Cohort Dimension(s): [ {} ] using the cohort definitions. Hence, usage of this/these dimension(s) is not allowed.",
            error_messages.join(", ")
        ));
    }

    Ok(())
}

pub async fn validate_condition_with_functions(
    workspace_context: &WorkspaceContext,
    conn: &mut DBConnection,
    context_map: &Map<String, Value>,
    override_: &Map<String, Value>,
    is_context_validation_enabled: bool,
    master_encryption_key: &Option<EncryptionKey>,
    internal_user: &InternalUserContext,
) -> superposition::Result<()> {
    use dimensions::dsl;
    let dimensions_list: Vec<String> = context_map.keys().cloned().collect();
    let keys_function_array: Vec<(String, Option<String>)> = dsl::dimensions
        .filter(dsl::dimension.eq_any(dimensions_list))
        .select((dsl::dimension, dsl::value_validation_function_name))
        .schema_name(&workspace_context.schema_name)
        .load(conn)?;
    let new_keys_function_array: Vec<(String, String)> = keys_function_array
        .into_iter()
        .filter_map(|(key, f_name)| f_name.map(|func| (key, func)))
        .collect();

    let context_validation_function = get_first_function_by_type(
        FunctionType::ContextValidation,
        conn,
        &workspace_context.schema_name,
    )?;

    let environment = FunctionEnvironment {
        context: context_map.clone(),
        overrides: override_.clone(),
    };

    // workspace_setting check
    if is_context_validation_enabled {
        if let (Some(function_code), Some(published_runtime_version)) = (
            context_validation_function.published_code,
            context_validation_function.published_runtime_version,
        ) {
            validation_function_executor(
                workspace_context,
                CONTEXT_VALIDATION_FN_NAME,
                &function_code,
                &FunctionExecutionRequest::ContextValidationFunctionRequest {
                    environment: environment.clone(),
                    trigger_reason: if **internal_user {
                        ContextValidationTrigger::Experiment
                    } else {
                        ContextValidationTrigger::Context
                    },
                },
                published_runtime_version,
                conn,
                master_encryption_key,
            )
            .await?;
        }
    }

    let dimension_functions_map = get_functions_map(
        conn,
        new_keys_function_array,
        FunctionType::ValueValidation,
        &workspace_context.schema_name,
    )?;
    for (key, value) in context_map.iter() {
        if let Some(functions_map) = dimension_functions_map.get(key) {
            if let (function_name, Some(function_code), Some(published_runtime_version)) = (
                functions_map.function_name.clone(),
                functions_map.published_code.clone(),
                functions_map.published_runtime_version,
            ) {
                validation_function_executor(
                    workspace_context,
                    &function_name,
                    &function_code,
                    &FunctionExecutionRequest::ValueValidationFunctionRequest {
                        key: key.clone(),
                        value: value.to_owned(),
                        r#type: KeyType::Dimension,
                        environment: environment.clone(),
                    },
                    published_runtime_version,
                    conn,
                    master_encryption_key,
                )
                .await?;
            }
        }
    }
    Ok(())
}

pub async fn validate_override_with_functions(
    workspace_context: &WorkspaceContext,
    conn: &mut DBConnection,
    override_: &Map<String, Value>,
    context: &Map<String, Value>,
    master_encryption_key: &Option<EncryptionKey>,
) -> superposition::Result<()> {
    let default_config_keys: Vec<String> = override_.keys().cloned().collect();
    let keys_function_array: Vec<(String, Option<String>)> = dsl::default_configs
        .filter(dsl::key.eq_any(default_config_keys))
        .select((dsl::key, dsl::value_validation_function_name))
        .schema_name(&workspace_context.schema_name)
        .load(conn)?;
    let new_keys_function_array: Vec<(String, String)> = keys_function_array
        .into_iter()
        .filter_map(|(key_, f_name)| f_name.map(|func| (key_, func)))
        .collect();

    let default_config_functions_map = get_functions_map(
        conn,
        new_keys_function_array,
        FunctionType::ValueValidation,
        &workspace_context.schema_name,
    )?;
    for (key, value) in override_.iter() {
        if let Some(functions_map) = default_config_functions_map.get(key) {
            if let (function_name, Some(function_code), Some(published_runtime_version)) = (
                functions_map.function_name.clone(),
                functions_map.published_code.clone(),
                functions_map.published_runtime_version,
            ) {
                validation_function_executor(
                    workspace_context,
                    &function_name,
                    &function_code,
                    &FunctionExecutionRequest::ValueValidationFunctionRequest {
                        key: key.clone(),
                        value: value.to_owned(),
                        r#type: KeyType::ConfigKey,
                        environment: FunctionEnvironment {
                            context: context.clone(),
                            overrides: override_.clone(),
                        },
                    },
                    published_runtime_version,
                    conn,
                    master_encryption_key,
                )
                .await?;
            }
        }
    }
    Ok(())
}

fn get_functions_map(
    conn: &mut DBConnection,
    keys_function_array: Vec<(String, String)>,
    function_type: FunctionType,
    schema_name: &SchemaName,
) -> superposition::Result<HashMap<String, FunctionInfo>> {
    let functions_map: HashMap<String, FunctionInfo> = get_published_functions_by_names(
        conn,
        keys_function_array
            .iter()
            .map(|(_, f_name)| f_name.clone())
            .collect(),
        function_type,
        schema_name,
    )?
    .into_iter()
    .map(|functions_info| (functions_info.function_name.clone(), functions_info))
    .collect();

    // primitives here either imply dimensions or default configs based on who is calling it
    let function_to_primitives_map: HashMap<String, FunctionInfo> = keys_function_array
        .into_iter()
        .filter_map(|(key, function_name)| {
            functions_map
                .get(&function_name)
                .cloned()
                .map(|func_info| (key, func_info))
        })
        .collect();

    Ok(function_to_primitives_map)
}

pub async fn validation_function_executor(
    workspace_context: &WorkspaceContext,
    fun_name: &str,
    function: &FunctionCode,
    args: &FunctionExecutionRequest,
    runtime_version: FunctionRuntimeVersion,
    conn: &mut DBConnection,
    master_encryption_key: &Option<EncryptionKey>,
) -> superposition::Result<()> {
    let code = inject_secrets_and_variables_into_code(
        function,
        conn,
        workspace_context,
        master_encryption_key,
    )?;

    let args_owned = args.clone();
    let handle = rustyscript::tokio::runtime::Handle::current();
    let result = handle
        .spawn_blocking(move || run_js_function(code, args_owned, runtime_version))
        .await
        .map_err(|e| {
            log::error!("spawn_blocking join error: {:?}", e);
            unexpected_error!("Function execution task failed: {}", e)
        })?;

    match result {
        Err((err, stdout)) => {
            let stdout = stdout.unwrap_or_default();
            let key = args.function_identifier();
            log::error!("function validation failed for {key} with error: {err}");
            Err(validation_error!(
                "Function {fun_name} validation failed for {} with error {}. {}",
                key,
                err,
                stdout
            ))
        }
        Ok(FunctionExecutionResponse {
            fn_output, stdout, ..
        }) => {
            log::trace!("Function execution returned: {:?}", fn_output);
            if fn_output.as_bool().unwrap_or_default() {
                Ok(())
            } else {
                let key = args.function_identifier();
                log::error!(
                    "Validation function {fun_name} returned false for key {key}, with error: The function did not return a value that was expected. Check the return type and logic of the function\n. Function logs are {stdout}",
                );
                Err(validation_error!(
                    "Validation function {fun_name} returned false for key {key}, with error: The function did not return a value that was expected. Check the return type and logic of the function\n. ",
                ))
            }
        }
    }
}

pub fn query_description(
    context: Value,
    transaction_conn: &mut diesel::PgConnection,
    schema_name: &SchemaName,
) -> Result<Description, superposition::AppError> {
    use superposition_types::database::schema::contexts::dsl::{
        contexts as contexts_table, id as context_id,
    };

    let context_id_value = hash(&context);

    let existing_context = contexts_table
        .filter(context_id.eq(context_id_value))
        .schema_name(schema_name)
        .first::<Context>(transaction_conn)?;

    Ok(existing_context.description)
}

pub async fn create_ctx_from_put_req(
    req: PutRequest,
    req_description: Description,
    conn: &mut DBConnection,
    user: &User,
    workspace_context: &WorkspaceContext,
    master_encryption_key: &Option<EncryptionKey>,
    internal_user: &InternalUserContext,
) -> superposition::Result<Context> {
    let ctx_condition = req.context.to_owned().into_inner();
    let condition_val = Value::Object(ctx_condition.clone().into());
    let r_override = req.r#override.clone().into_inner();
    let ctx_override = Value::Object(r_override.clone().into());

    let dimension_data_map = validate_ctx(
        conn,
        workspace_context,
        ctx_condition.clone(),
        r_override.clone(),
        master_encryption_key,
        internal_user,
    )
    .await?;
    let change_reason = req.change_reason.clone();

    validate_override_with_default_configs(
        conn,
        &r_override,
        &workspace_context.schema_name,
    )?;
    validate_override_with_functions(
        workspace_context,
        conn,
        &r_override,
        &ctx_condition.clone(),
        master_encryption_key,
    )
    .await?;

    let weight = calculate_context_weight(&ctx_condition, &dimension_data_map)
        .map_err(|_| unexpected_error!("Something Went Wrong"))?;

    let context_id = hash(&condition_val);
    let override_id = hash(&ctx_override);
    Ok(Context {
        id: context_id,
        value: ctx_condition,
        override_id,
        override_: r_override,
        created_at: Utc::now(),
        created_by: user.get_email(),
        last_modified_at: Utc::now(),
        last_modified_by: user.get_email(),
        weight,
        description: req_description,
        change_reason,
    })
}

fn db_update_override(
    conn: &mut DBConnection,
    ctx: Context,
    user: &User,
    schema_name: &SchemaName,
) -> superposition::Result<Context> {
    use contexts::dsl;
    let update_resp = diesel::update(dsl::contexts)
        .filter(dsl::id.eq(ctx.id.clone()))
        .set((
            dsl::override_.eq(ctx.override_),
            dsl::override_id.eq(ctx.override_id),
            dsl::last_modified_at.eq(Utc::now()),
            dsl::last_modified_by.eq(user.get_email()),
            dsl::description.eq(ctx.description),
            dsl::change_reason.eq(ctx.change_reason),
        ))
        .returning(Context::as_returning())
        .schema_name(schema_name)
        .get_result::<Context>(conn)?;
    Ok(update_resp)
}

pub fn replace_override_of_existing_ctx(
    conn: &mut DBConnection,
    ctx: Context,
    user: &User,
    schema_name: &SchemaName,
) -> superposition::Result<Context> {
    let new_override = ctx.override_;
    let new_override_id = hash(&Value::Object(new_override.clone().into()));
    let new_ctx = Context {
        override_: new_override,
        override_id: new_override_id,
        ..ctx
    };
    db_update_override(conn, new_ctx, user, schema_name)
}

pub fn update_override_of_existing_ctx(
    conn: &mut DBConnection,
    ctx: Context,
    user: &User,
    schema_name: &SchemaName,
) -> superposition::Result<Context> {
    use contexts::dsl;
    let mut new_override: Value = dsl::contexts
        .filter(dsl::id.eq(ctx.id.clone()))
        .select(dsl::override_)
        .schema_name(schema_name)
        .for_update()
        .first(conn)?;
    superposition_core::merge(
        &mut new_override,
        Value::Object(ctx.override_.into_inner()),
    );
    let new_override_id = hash(&new_override);
    let new_ctx = Context {
        override_: Cac::<Overrides>::validate_db_data(
            new_override.as_object().cloned().unwrap_or(Map::new()),
        )
        .map_err(|err| {
            log::error!(
                "update_override_of_existing_ctx : failed to decode context from db {}",
                err
            );
            unexpected_error!(err)
        })?
        .into_inner(),
        override_id: new_override_id,
        ..ctx
    };
    db_update_override(conn, new_ctx, user, schema_name)
}

pub async fn validate_ctx(
    conn: &mut DBConnection,
    workspace_context: &WorkspaceContext,
    condition: Condition,
    override_: Overrides,
    master_encryption_key: &Option<EncryptionKey>,
    internal_user: &InternalUserContext,
) -> superposition::Result<HashMap<String, DimensionInfo>> {
    validate_condition_with_mandatory_dimensions(
        &condition,
        workspace_context
            .settings
            .mandatory_dimensions
            .as_ref()
            .unwrap_or(&vec![]),
    )?;

    let dimension_info_map =
        fetch_dimensions_info_map(conn, &workspace_context.schema_name)?;
    validate_condition_with_dependent_dimensions(&dimension_info_map, &condition)?;
    validate_dimensions(&condition, &dimension_info_map)?;
    validate_condition_with_functions(
        workspace_context,
        conn,
        &condition,
        &override_,
        workspace_context.settings.enable_context_validation,
        master_encryption_key,
        internal_user,
    )
    .await?;
    Ok(dimension_info_map)
}

pub fn changed_keys<'a>(
    old_values: &'a Map<String, Value>,
    new_values: &'a Map<String, Value>,
) -> Vec<&'a String> {
    let keys = old_values
        .keys()
        .chain(new_values.keys())
        .collect::<std::collections::HashSet<_>>();

    keys.into_iter()
        .filter(|key| {
            let old_value = old_values.get(*key).cloned();
            let new_value = new_values.get(*key).cloned();
            old_value != new_value
        })
        .collect()
}

#[cfg(test)]
mod race_tests {
    use super::*;
    use diesel::{
        Connection, PgConnection,
        r2d2::{ConnectionManager, Pool},
    };
    use std::sync::{Arc, Barrier};

    fn ctx(key: &str) -> Context {
        let value = |v: Value| v.as_object().cloned().unwrap();
        Context {
            id: "ctx1".into(),
            value: Cac::<Condition>::validate_db_data(value(
                serde_json::json!({"city": "Delhi"}),
            ))
            .unwrap()
            .into_inner(),
            override_id: "x".into(),
            override_: Cac::<Overrides>::validate_db_data(value(
                serde_json::json!({key: 1}),
            ))
            .unwrap()
            .into_inner(),
            created_at: Utc::now(),
            created_by: "u".into(),
            last_modified_at: Utc::now(),
            last_modified_by: "u".into(),
            weight: 1.into(),
            description: Description::try_from("d".to_string()).unwrap(),
            change_reason: superposition_types::database::models::ChangeReason::try_from(
                "c".to_string(),
            )
            .unwrap(),
        }
    }

    #[test]
    #[ignore = "requires RACE_DB PostgreSQL connection URL"]
    fn concurrent_puts_keep_both_keys() {
        let pool = Pool::builder()
            .max_size(3)
            .build(ConnectionManager::<PgConnection>::new(
                std::env::var("RACE_DB").unwrap(),
            ))
            .unwrap();
        let schema = SchemaName("ws".into());
        let (mut lost, rounds) = (0, 300);
        for _ in 0..rounds {
            let mut c = pool.get().unwrap();
            diesel::sql_query("delete from ws.contexts")
                .execute(&mut c)
                .unwrap();
            diesel::insert_into(contexts::dsl::contexts)
                .values(ctx("base"))
                .returning(Context::as_returning())
                .schema_name(&schema)
                .execute(&mut c)
                .unwrap();
            drop(c);
            let barrier = Arc::new(Barrier::new(2));
            let writers: Vec<_> = ["fee", "limit"]
                .into_iter()
                .map(|key| {
                    let (pool, barrier, schema) =
                        (pool.clone(), barrier.clone(), SchemaName("ws".into()));
                    std::thread::spawn(move || {
                        let mut conn = pool.get().unwrap();
                        conn.transaction::<_, superposition::AppError, _>(|t| {
                            diesel::sql_query("select 1").execute(t)?;
                            barrier.wait();
                            update_override_of_existing_ctx(
                                t,
                                ctx(key),
                                &User::default(),
                                &schema,
                            )
                        })
                        .unwrap();
                    })
                })
                .collect();
            writers.into_iter().for_each(|w| w.join().unwrap());
            let mut c = pool.get().unwrap();
            let saved: Context = contexts::dsl::contexts
                .filter(contexts::dsl::id.eq("ctx1"))
                .schema_name(&schema)
                .first(&mut c)
                .unwrap();
            if !(saved.override_.contains_key("fee")
                && saved.override_.contains_key("limit"))
            {
                lost += 1;
            }
        }
        println!("REAL CODE: key lost in {lost} of {rounds}");
        assert_eq!(lost, 0);
    }
}
