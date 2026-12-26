use std::collections::HashSet;

use actix_http::{StatusCode, header};
use actix_web::web::Data;
use cac_client::utils::json_to_sorted_string;
use chrono::{DateTime, Utc};
use diesel::{
    BoolExpressionMethods, ExpressionMethods, QueryDsl, RunQueryDsl, SelectableHelper,
    pg::PgConnection,
    r2d2::{ConnectionManager, PooledConnection},
};
use fred::{prelude::RedisPool, types::Expiration};
use serde_json::{Map, Value};
use service_utils::{
    helpers::get_from_env_or_default,
    redis::{
        EXPERIMENT_CONFIG_LAST_MODIFIED_KEY_SUFFIX, EXPERIMENTS_LAST_MODIFIED_KEY_SUFFIX,
        EXPERIMENTS_LIST_KEY_SUFFIX, redis_set_data,
    },
    service::types::{AppState, ExperimentationFlags, SchemaName, WorkspaceContext},
};
use superposition_macros::{bad_argument, response_error, unexpected_error};
use superposition_types::{
    Condition, Config, DBConnection, Exp, Overrides, PaginatedResponse, User,
    api::{
        I64Update,
        config::{ConfigQuery, ResolveConfigQuery},
        experiment_groups::ExpGroupMemberRequest,
        experiments::ExperimentResponse,
        functions::{
            CHANGE_REASON_VALIDATION_FN_NAME, FunctionExecutionRequest,
            FunctionExecutionResponse, Stage,
        },
    },
    custom_query::{DimensionQuery, QueryParam},
    database::{
        models::{
            ChangeReason, MetricSelection, Metrics,
            experimentation::{
                Experiment, ExperimentStatusType, GroupType, Variant, VariantType,
                Variants,
            },
        },
        schema::{event_log::dsl as event_log, experiments::dsl as experiments},
    },
    result as superposition,
};

use crate::api::experiment_groups::helpers::{
    add_members, create_system_generated_experiment_group, fetch_experiment_group,
    remove_members,
};

use super::cac_api::{
    construct_header_map, get_context_override, get_partial_resolve_config,
    get_resolved_config,
};

pub fn check_variant_types(variants: &Vec<Variant>) -> superposition::Result<()> {
    let mut experimental_variant_cnt = 0;
    let mut control_variant_cnt = 0;

    for variant in variants {
        match variant.variant_type {
            VariantType::CONTROL => {
                control_variant_cnt += 1;
            }
            VariantType::EXPERIMENTAL => {
                experimental_variant_cnt += 1;
            }
        }
    }

    if control_variant_cnt > 1 || control_variant_cnt == 0 {
        return Err(bad_argument!(
            "Experiment should have exactly 1 control variant. Ensure only one control variant is present"
        ));
    } else if experimental_variant_cnt < 1 {
        return Err(bad_argument!(
            "Experiment should have at least 1 experimental variant. Ensure only one control variant is present"
        ));
    }

    Ok(())
}

pub fn validate_override_keys(override_keys: &Vec<String>) -> superposition::Result<()> {
    let mut key_set: HashSet<&str> = HashSet::new();
    for key in override_keys {
        if !key_set.insert(key) {
            return Err(bad_argument!(
                "override_keys are not unique. Remove duplicate entries in override_keys"
            ));
        }
    }

    Ok(())
}

pub fn validate_metric_selection(
    selection: &MetricSelection,
    workspace_metrics: &Metrics,
) -> superposition::Result<()> {
    // Selections must draw from the workspace's list; when the workspace has
    // no list configured, per-experiment selection is not accepted.
    let Some(metric_names) = workspace_metrics.definitions.as_ref() else {
        log::error!(
            "validate_metric_selection : No metric list configured for this workspace"
        );
        return Err(bad_argument!(
            "A per-experiment metric selection can only be set when the workspace has a metric list configured"
        ));
    };

    selection.validate(metric_names).map_err(|e| {
        log::error!("validate_metric_selection : failed to validate metric selection with error {}", e);
        bad_argument!(e)
    })
}

pub fn hash(val: &Value) -> String {
    let sorted_str: String = json_to_sorted_string(val);
    blake3::hash(sorted_str.as_bytes()).to_string()
}

pub fn are_overlapping_contexts(
    context_a: &Condition,
    context_b: &Condition,
) -> superposition::Result<bool> {
    let dim_a_keys = context_a.keys();
    let dim_b_keys = context_b.keys();

    let ref_keys = if dim_a_keys.len() > dim_b_keys.len() {
        dim_b_keys
    } else {
        dim_a_keys
    };

    let mut is_overlapping = true;
    for key in ref_keys {
        let test = (context_a.contains_key(key) && context_b.contains_key(key))
            && (context_a[key] == context_b[key]);
        is_overlapping = is_overlapping && test;

        if !test {
            break;
        }
    }

    Ok(is_overlapping)
}

pub fn check_variant_override_coverage(
    variant_override: &Overrides,
    override_keys: &Vec<String>,
) -> bool {
    if variant_override.keys().len() != override_keys.len() {
        return false;
    }

    for override_key in override_keys {
        if variant_override.get(override_key).is_none() {
            return false;
        }
    }
    true
}

pub fn check_variants_override_coverage(
    variant_overrides: &Vec<Overrides>,
    override_keys: &Vec<String>,
) -> bool {
    for variant_override in variant_overrides {
        if !check_variant_override_coverage(variant_override, override_keys) {
            return false;
        }
    }

    true
}

fn validate_variants_delete_keys(
    control_variant_overrides: &Overrides,
    variant_delete_overrides: &[Overrides],
    override_keys: &[String],
) -> bool {
    let mut delete_keys = HashSet::new();

    for delete_variant in variant_delete_overrides.iter() {
        for key in delete_variant.keys() {
            if !override_keys.contains(key) {
                return false;
            }
            if !control_variant_overrides.contains_key(key) {
                return false;
            }

            delete_keys.insert(key);
        }
    }
    if delete_keys.len() != control_variant_overrides.len() {
        return false;
    }
    true
}

fn validate_keys_from_source(
    variant_override: &Overrides,
    source: &Map<String, Value>,
) -> bool {
    for (override_key, value) in variant_override.iter() {
        if let Some(val) = source.get(override_key) {
            if val != value {
                return false;
            }
        } else {
            return false;
        }
    }
    true
}

fn validate_variants_delete_override_value(
    delete_variant_overrides: &Vec<Overrides>,
    resolved_config: &Map<String, Value>,
) -> bool {
    for override_ in delete_variant_overrides {
        if !validate_keys_from_source(override_, resolved_config) {
            return false;
        }
    }
    true
}

fn validate_variants_control_override_value(
    control_variant_overrides: &Overrides,
    current_context_overrides: &Map<String, Value>,
) -> bool {
    validate_keys_from_source(control_variant_overrides, current_context_overrides)
}

pub async fn validate_delete_experiment_variants(
    user: &User,
    state: &Data<AppState>,
    exp_context: &Condition,
    context_id: &str,
    workspace_context: &WorkspaceContext,
    variants: &[Variant],
) -> superposition::Result<()> {
    let current_context =
        get_context_override(user, state, workspace_context, context_id.to_owned())
            .await?;

    let partial_resolved_config = get_partial_resolve_config(
        user,
        state,
        exp_context,
        context_id,
        workspace_context,
    )
    .await?;

    let control_variant_override = variants
        .iter()
        .find(|variant| variant.variant_type == VariantType::CONTROL)
        .map(|variant| variant.overrides.clone().into_inner())
        .ok_or_else(|| {
            log::error!("validate_delete_experiment : No control variant found");
            bad_argument!("No control variant found")
        })?;

    let other_variants_overrides = variants
        .iter()
        .filter(|variant| variant.variant_type != VariantType::CONTROL)
        .map(|variant| variant.overrides.clone().into_inner())
        .collect::<Vec<_>>();

    let are_valid_variants = validate_variants_delete_keys(
        &control_variant_override,
        &other_variants_overrides,
        &current_context
            .override_
            .keys()
            .cloned()
            .collect::<Vec<String>>(),
    );
    if !are_valid_variants {
        log::error!("validate_delete_experiment : Variant delete keys are not valid");
        return Err(bad_argument!(
            "Variant delete keys are not valid. Ensure the keys are present in the context"
        ));
    }

    if !(validate_variants_delete_override_value(
        &other_variants_overrides,
        &partial_resolved_config,
    )) {
        log::error!(
            "validate_delete_experiment: Inconsistent value for variant's overrides delete keys"
        );
        return Err(bad_argument!(
            "Inconsistent value for variant's overrides delete keys"
        ));
    }

    if !(validate_variants_control_override_value(
        &control_variant_override,
        &current_context.override_,
    )) {
        log::error!(
            "validate_delete_experiment: Inconsistent value for variant's overrides keys"
        );
        return Err(bad_argument!(
            "Inconsistent value for variant's overrides keys"
        ));
    }
    Ok(())
}
pub fn is_valid_experiment(
    context: &Condition,
    override_keys: &[String],
    flags: &ExperimentationFlags,
    active_experiments: &[Experiment],
) -> superposition::Result<(bool, String)> {
    let mut valid_experiment = true;
    let mut invalid_reason = String::new();
    if !flags.allow_same_keys_overlapping_ctx
        || !flags.allow_diff_keys_overlapping_ctx
        || !flags.allow_same_keys_non_overlapping_ctx
    {
        let override_keys_set = HashSet::<&String>::from_iter(override_keys);
        for active_experiment in active_experiments {
            let active_exp_context = Exp::<Condition>::validate_db_data(
                active_experiment.context.clone().into()
            )
            .map_err(|err| {
                log::error!("is_valid_experiment : failed to decode overrides from db with error {}", err);
                unexpected_error!(err)
            })?
            .into_inner();
            let are_overlapping =
                are_overlapping_contexts(context, &active_exp_context)
                    .map_err(|e| {
                        log::info!("experiment validation failed with error: {e}");
                        bad_argument!(
                            "Context overlap validation failed, given context overlaps with a running experiment's context. Overlapping contexts are not allowed currently as per your configuration"
                        )
                    })?;

            let have_intersecting_key_set = active_experiment
                .override_keys
                .iter()
                .any(|key| override_keys_set.contains(key));

            let same_key_set = active_experiment
                .override_keys
                .iter()
                .all(|key| override_keys_set.contains(key));

            if !flags.allow_diff_keys_overlapping_ctx {
                valid_experiment = valid_experiment && (!are_overlapping || same_key_set);
            }
            if !flags.allow_same_keys_overlapping_ctx {
                valid_experiment =
                    valid_experiment && !(are_overlapping && have_intersecting_key_set);
            }
            if !flags.allow_same_keys_non_overlapping_ctx {
                valid_experiment =
                    valid_experiment && (are_overlapping || !have_intersecting_key_set);
            }

            if !valid_experiment {
                invalid_reason.push_str("This current context overlaps with an existing experiment or the keys in the context are overlapping");
                break;
            }
        }
    }

    Ok((valid_experiment, invalid_reason))
}

pub fn validate_experiment(
    context: &Condition,
    override_keys: &[String],
    experiment_id: Option<i64>,
    flags: &ExperimentationFlags,
    schema_name: &SchemaName,
    conn: &mut PgConnection,
) -> superposition::Result<(bool, String)> {
    use superposition_types::database::schema::experiments::dsl as experiments_dsl;

    let active_experiments: Vec<Experiment> = experiments_dsl::experiments
        .filter(
            diesel::dsl::not(experiments_dsl::id.eq(experiment_id.unwrap_or_default()))
                .and(
                    experiments_dsl::status
                        .eq(ExperimentStatusType::CREATED)
                        .or(experiments_dsl::status.eq(ExperimentStatusType::INPROGRESS)),
                ),
        )
        .schema_name(schema_name)
        .load(conn)?;

    is_valid_experiment(context, override_keys, flags, &active_experiments)
}

pub fn add_variant_dimension_to_ctx(
    context: &Condition,
    variant: String,
) -> superposition::Result<Value> {
    let mut context_map: Map<String, Value> = context.clone().into();
    context_map.insert("variantIds".to_string(), Value::String(variant));
    Ok(Value::Object(context_map))
}

pub fn extract_override_keys(overrides: &Map<String, Value>) -> HashSet<String> {
    overrides.keys().map(String::from).collect()
}

pub async fn fetch_cac_config(
    state: &Data<AppState>,
    workspace_context: &WorkspaceContext,
    user: &User,
) -> superposition::Result<(Config, Option<String>)> {
    let http_client = reqwest::Client::new();
    let query_params = ConfigQuery {
        // Forced latest version to ensure we get the most recent config from CAC.
        // Without this, CAC falls back to the workspace's default version setting, which may cause issue.
        version: Some("latest".to_string()),
        prefix: None,
        exclude_prefix: None,
    };
    let url = format!(
        "{}/config?{}",
        state.cac_host,
        query_params.to_query_param(),
    );

    let user_str = serde_json::to_string(user).map_err(|err| {
        log::error!("Something went wrong, failed to stringify user data {err}");
        unexpected_error!(
            "Something went wrong, failed to stringify user data {}",
            err
        )
    })?;

    let headers_map =
        construct_header_map(workspace_context, vec![("x-user", user_str)])?;

    let response = http_client
        .get(&url)
        .headers(headers_map.into())
        .header(
            header::AUTHORIZATION,
            format!("Internal {}", state.superposition_token),
        )
        .send()
        .await;

    match response {
        Ok(res) => {
            let config_version = res
                .headers()
                .get("x-config-version")
                .and_then(|val| val.to_str().ok().map(String::from));
            let config = res.json::<Config>().await.map_err(|err| {
                log::error!("failed to parse cac config response with error: {}", err);
                unexpected_error!("Failed to parse cac config.")
            })?;
            Ok((config, config_version))
        }
        Err(error) => {
            log::error!("Failed to fetch cac config with error: {:?}", error);
            Err(unexpected_error!(error))
        }
    }
}

pub fn handle_experiment_group_membership(
    experiment: &Experiment,
    new_group_id: &Option<I64Update>,
    current_group_id: &Option<i64>,
    state: &Data<AppState>,
    transaction_conn: &mut PooledConnection<ConnectionManager<PgConnection>>,
    schema_name: &SchemaName,
    user: &User,
) -> superposition::Result<I64Update> {
    let experiment_id = experiment.id;

    fn create_member_request(
        action: &str,
        experiment_id: i64,
    ) -> superposition::Result<ExpGroupMemberRequest> {
        Ok(ExpGroupMemberRequest {
            change_reason: ChangeReason::try_from(format!(
                "{} experiment {} to/from the group, while updating the experiment.",
                action, experiment_id
            ))
            .map_err(|e| unexpected_error!(e))?,
            member_experiment_ids: vec![experiment_id],
        })
    }

    match (new_group_id, current_group_id) {
        // Case 1: Adding to a new group (group specified and experiment not currently in any group)
        (Some(I64Update::Add(experiment_group_id)), None) => {
            add_members(
                experiment_group_id,
                std::slice::from_ref(experiment),
                create_member_request("Adding", experiment_id)?,
                transaction_conn,
                schema_name,
                user,
            )?;
            Ok(I64Update::Add(*experiment_group_id))
        }

        // Case 2: Moving to a different group
        (Some(I64Update::Add(experiment_group_id)), Some(current_group_id))
            if experiment_group_id != current_group_id =>
        {
            // Remove from current group
            remove_members(
                current_group_id,
                create_member_request("Removing", experiment_id)?,
                transaction_conn,
                schema_name,
                user,
            )?;

            // Add to new group
            add_members(
                experiment_group_id,
                std::slice::from_ref(experiment),
                create_member_request("Adding", experiment_id)?,
                transaction_conn,
                schema_name,
                user,
            )?;
            Ok(I64Update::Add(*experiment_group_id))
        }

        // Case 3: Removing from group (explicitly set to None)
        (Some(I64Update::Remove), Some(current_group_id)) => {
            remove_members(
                current_group_id,
                create_member_request("Removing", experiment_id)?,
                transaction_conn,
                schema_name,
                user,
            )?;

            // Make a new group if Inprogress or Paused
            if experiment.status == ExperimentStatusType::INPROGRESS
                || experiment.status == ExperimentStatusType::PAUSED
            {
                let new_experiment_group = create_system_generated_experiment_group(
                    experiment,
                    &experiment.traffic_percentage,
                    state,
                    transaction_conn,
                    schema_name,
                    user,
                )?;
                Ok(I64Update::Add(new_experiment_group.id))
            } else {
                Ok(I64Update::Remove)
            }
        }
        // Case 4: All other cases (no change needed)
        _ => Ok(current_group_id
            .map(I64Update::Add)
            .unwrap_or(I64Update::Remove)),
    }
}

pub fn validate_and_add_experiment_group_id(
    member_experiments: &[Experiment],
    new_experiment_group_id: &i64,
    schema_name: &SchemaName,
    transaction_conn: &mut PooledConnection<ConnectionManager<PgConnection>>,
    user: &User,
) -> superposition::Result<()> {
    let now = Utc::now();

    for experiment in member_experiments {
        let experiment_id = experiment.id;

        if let Some(existing_group_id) = experiment.experiment_group_id {
            if existing_group_id != *new_experiment_group_id {
                return Err(bad_argument!(
                    "Experiment {} is already a part of a different experiment group {}",
                    experiment_id,
                    existing_group_id
                ));
            }
        }

        let change_reason = ChangeReason::try_from(format!(
            "Adding experiment {} to group {}",
            experiment_id, new_experiment_group_id
        ))
        .map_err(|e| unexpected_error!(e))?;

        // Update experiment
        diesel::update(experiments::experiments.find(experiment_id))
            .set((
                experiments::experiment_group_id
                    .eq(I64Update::Add(*new_experiment_group_id)),
                experiments::last_modified_by.eq(&user.get_email()),
                experiments::last_modified.eq(now),
                experiments::change_reason.eq(change_reason),
            ))
            .returning(Experiment::as_returning())
            .schema_name(schema_name)
            .execute(transaction_conn)?;
    }

    Ok(())
}

pub fn validate_and_remove_experiment_group_id(
    member_experiment_ids: &[i64],
    experiment_group_id: &i64,
    schema_name: &SchemaName,
    state: &Data<AppState>,
    conn: &mut PooledConnection<ConnectionManager<PgConnection>>,
    user: &User,
) -> superposition::Result<()> {
    let experiment_group =
        fetch_experiment_group(experiment_group_id, conn, schema_name)?;

    if experiment_group.group_type == GroupType::SystemGenerated {
        return Err(bad_argument!(
            "Cannot remove experiments from a system-generated experiment group"
        ));
    }

    let member_experiments: Vec<Experiment> = experiments::experiments
        .filter(experiments::id.eq_any(member_experiment_ids))
        .schema_name(schema_name)
        .get_results::<Experiment>(conn)?;

    ensure_experiments_exist(
        &HashSet::from_iter(member_experiment_ids.to_owned()),
        &member_experiments,
        "The following experiment IDs are not present in the database",
    )?;
    let now = Utc::now();

    for experiment in member_experiments {
        let new_experiment_group_id = match experiment.experiment_group_id {
            None => {
                return Err(bad_argument!(
                    "Experiment with id {} is not part of any experiment group",
                    experiment.id
                ));
            }
            Some(existing_group_id) if existing_group_id != *experiment_group_id => {
                return Err(bad_argument!(
                    "Experiment with id {} is part of a different experiment group: {}. Cannot remove from group {}",
                    experiment.id,
                    existing_group_id,
                    experiment_group_id
                ));
            }
            _ => {
                // Make a new group if Inprogress or Paused
                if experiment.status == ExperimentStatusType::INPROGRESS
                    || experiment.status == ExperimentStatusType::PAUSED
                {
                    let new_experiment_group = create_system_generated_experiment_group(
                        &experiment,
                        &experiment.traffic_percentage,
                        state,
                        conn,
                        schema_name,
                        user,
                    )?;
                    I64Update::Add(new_experiment_group.id)
                } else {
                    I64Update::Remove
                }
            }
        };

        let change_reason = ChangeReason::try_from(format!(
            "Removing experiment {} from group {}",
            experiment.id, experiment_group_id
        ))
        .map_err(|e| unexpected_error!(e))?;

        diesel::update(experiments::experiments.find(experiment.id))
            .set((
                experiments::experiment_group_id.eq(new_experiment_group_id),
                experiments::last_modified_by.eq(&user.get_email()),
                experiments::last_modified.eq(now),
                experiments::change_reason.eq(change_reason),
            ))
            .returning(Experiment::as_returning())
            .schema_name(schema_name)
            .execute(conn)?;
    }

    Ok(())
}

pub fn ensure_experiments_exist(
    requested_ids: &HashSet<i64>,
    found_experiments: &[Experiment],
    error_message: &str,
) -> superposition::Result<()> {
    let found_ids: HashSet<i64> = found_experiments.iter().map(|e| e.id).collect();
    let requested_ids: HashSet<i64> = requested_ids.iter().copied().collect();

    let missing_experiment_ids: Vec<i64> =
        requested_ids.difference(&found_ids).copied().collect();
    if !missing_experiment_ids.is_empty() {
        return Err(bad_argument!(
            "{}: {}",
            error_message,
            missing_experiment_ids
                .iter()
                .map(|id| id.to_string())
                .collect::<Vec<_>>()
                .join(", ")
        ));
    }
    Ok(())
}

pub fn fetch_experiment(
    experiment_id: &i64,
    conn: &mut DBConnection,
    schema_name: &SchemaName,
) -> superposition::Result<Experiment> {
    use superposition_types::database::schema::experiments::dsl::*;
    let result: Experiment = experiments
        .find(experiment_id)
        .schema_name(schema_name)
        .get_result::<Experiment>(conn)?;

    Ok(result)
}

/// Reads the experiment and locks its row until the transaction ends. Every
/// writer must decide on this row, not on one read before the transaction.
pub fn lock_experiment(
    experiment_id: &i64,
    transaction_conn: &mut DBConnection,
    schema_name: &SchemaName,
) -> superposition::Result<Experiment> {
    Ok(experiments::experiments
        .find(experiment_id)
        .schema_name(schema_name)
        .for_update()
        .get_result::<Experiment>(transaction_conn)?)
}

/// Fails with 409 when the experiment changed after the caller validated it.
pub fn ensure_status(
    experiment: &Experiment,
    allowed: bool,
    action: &str,
) -> superposition::Result<()> {
    if allowed {
        return Ok(());
    }
    Err(response_error!(
        StatusCode::CONFLICT,
        format!(
            "experiment {} is now {} and cannot be {action}",
            experiment.id, experiment.status
        )
    ))
}

pub async fn validate_control_overrides(
    control_overrides: &Exp<Overrides>,
    exp_context: &Condition,
    workspace_context: &WorkspaceContext,
    user: &User,
    state: &Data<AppState>,
) -> superposition::Result<()> {
    let context: &Map<String, Value> = exp_context;

    let resolved_config = get_resolved_config(
        user,
        state,
        &DimensionQuery::from(context.clone()),
        ResolveConfigQuery::default(),
        workspace_context,
    )
    .await?;
    let control_variant_overrides = control_overrides.clone().into_inner();
    let mismatched_overrides: Map<_, _> = control_variant_overrides
        .into_iter()
        .filter_map(|(key, value)| match resolved_config.get(&key) {
            Some(resolved_value) if *resolved_value == value => None,
            Some(resolved_value) => Some(Ok((key, resolved_value.clone()))),
            None => Some(Err(bad_argument!(
                "Control variant overrides do not match resolved config for key: {key}"
            ))),
        })
        .collect::<superposition::Result<_>>()?;

    if !mismatched_overrides.is_empty() {
        return Err(bad_argument!(
            "Outdated control variant overrides. Please update the control variant's overrides with: {}.",
            serde_json::to_string(&mismatched_overrides).unwrap_or_default()
        ));
    }

    Ok(())
}

pub async fn validate_change_reason_with_function(
    workspace_context: &WorkspaceContext,
    change_reason: &ChangeReason,
    state: &Data<AppState>,
    user: &User,
) -> superposition::Result<()> {
    if !workspace_context.settings.enable_change_reason_validation {
        return Ok(());
    }

    let http_client = reqwest::Client::new();
    let url = format!(
        "{}/function/{}/{}/test",
        state.cac_host,
        CHANGE_REASON_VALIDATION_FN_NAME,
        Stage::Published
    );

    let user_str = serde_json::to_string(user).map_err(|err| {
        log::error!("Something went wrong, failed to stringify user data {err}");
        unexpected_error!(
            "Something went wrong, failed to stringify user data {}",
            err
        )
    })?;

    let payload = FunctionExecutionRequest::ChangeReasonValidationFunctionRequest {
        change_reason: change_reason.clone(),
    };

    let headers_map =
        construct_header_map(workspace_context, vec![("x-user", user_str)])?;

    let response = http_client
        .post(&url)
        .headers(headers_map.into())
        .header(
            header::AUTHORIZATION,
            format!("Internal {}", state.superposition_token),
        )
        .json(&payload)
        .send()
        .await;

    match response {
        Ok(res) => match res.json::<FunctionExecutionResponse>().await {
            Ok(response) => {
                log::info!("Change reason validation function response: {:?}", response);
                Ok(())
            }
            Err(err) => {
                log::error!(
                    "Change reason validation function returned false for change reason: {:?} with error: {:?}",
                    change_reason,
                    err
                );
                Err(bad_argument!("Change reason validation failed."))
            }
        },
        Err(error) => {
            log::error!(
                "Failed to fetch change reason function response with error: {:?}",
                error
            );
            Err(unexpected_error!(error))
        }
    }
}

pub async fn put_experiments_in_redis(
    redis_pool: &Option<RedisPool>,
    conn: &mut DBConnection,
    schema_name: &SchemaName,
) -> superposition::Result<()> {
    let pool = match redis_pool {
        Some(pool) => pool,
        None => {
            log::debug!("Redis not configured, skipping experiments cache update");
            return Ok(());
        }
    };

    let active_statuses = ExperimentStatusType::active_list();

    let experiment_list: Vec<Experiment> = experiments::experiments
        .filter(experiments::status.eq_any(active_statuses))
        .order(experiments::last_modified.desc())
        .schema_name(schema_name)
        .load::<Experiment>(conn)?;

    let experiment_responses: Vec<ExperimentResponse> = experiment_list
        .into_iter()
        .map(ExperimentResponse::from)
        .collect();

    let paginated_response = PaginatedResponse::all(experiment_responses);

    let serialized = serde_json::to_string(&paginated_response).map_err(|e| {
        log::error!("Failed to serialize experiments for redis: {}", e);
        unexpected_error!("Failed to serialize experiments for redis: {}", e)
    })?;

    let last_modified: Option<DateTime<Utc>> = event_log::event_log
        .filter(event_log::table_name.eq("experiments"))
        .select(diesel::dsl::max(event_log::timestamp))
        .schema_name(schema_name)
        .first(conn)?;

    let key = format!("{}{EXPERIMENTS_LIST_KEY_SUFFIX}", **schema_name);
    let last_modified_at_key =
        format!("{}{EXPERIMENTS_LAST_MODIFIED_KEY_SUFFIX}", **schema_name,);
    let config_modified_at_key = format!(
        "{}{EXPERIMENT_CONFIG_LAST_MODIFIED_KEY_SUFFIX}",
        **schema_name,
    );

    let last_modified = last_modified.map(|dt| dt.to_rfc2822()).unwrap_or_default();
    let key_ttl: i64 = get_from_env_or_default("REDIS_KEY_TTL", 604800);
    let expiration = Some(Expiration::EX(key_ttl));

    redis_set_data(
        pool,
        config_modified_at_key,
        last_modified.clone(),
        expiration.clone(),
    )
    .await?;

    redis_set_data(
        pool,
        last_modified_at_key,
        last_modified,
        expiration.clone(),
    )
    .await?;

    redis_set_data(pool, key, serialized, expiration).await?;

    log::debug!("Successfully updated experiments cache in Redis");
    Ok(())
}

pub fn get_control_overrides_from_exp_id(
    exp_id: &i64,
    schema_name: &SchemaName,
    conn: &mut DBConnection,
) -> superposition::Result<Exp<Overrides>> {
    use superposition_types::database::schema::experiments::dsl as experiments_dsl;

    let variants = experiments_dsl::experiments
        .find(exp_id)
        .schema_name(schema_name)
        .select(experiments_dsl::variants)
        .get_result::<Variants>(conn)?;

    let control_overrides = variants
        .into_iter()
        .find(|variant| variant.variant_type == VariantType::CONTROL)
        .ok_or_else(|| {
            log::error!("No control variant found for experiment id {}", exp_id);
            bad_argument!("No control variant found for the given experiment id")
        })?;

    Ok(control_overrides.overrides)
}

#[cfg(test)]
mod metric_selection_tests {
    use super::validate_metric_selection;
    use superposition_types::database::models::{
        MetricDefinition, MetricDirection, MetricSelection, MetricSource, Metrics,
    };

    fn metric(name: &str, direction: MetricDirection) -> MetricDefinition {
        MetricDefinition {
            name: name.try_into().unwrap_or_default(),
            direction,
        }
    }

    fn workspace_metrics(enabled: bool) -> Metrics {
        Metrics {
            enabled,
            source: enabled.then(|| MetricSource::Grafana {
                base_url: "https://grafana.example.com".to_string(),
                dashboard_uid: "experiment-metrics".to_string(),
                dashboard_slug: "experiments".to_string(),
                variant_id_alias: None,
            }),
            definitions: enabled.then(|| {
                vec![
                    metric("conversion", MetricDirection::Maximize),
                    metric("latency", MetricDirection::Minimize),
                    metric("errors", MetricDirection::Minimize),
                ]
            }),
        }
    }

    fn selection() -> MetricSelection {
        MetricSelection {
            primary: metric("conversion", MetricDirection::Maximize),
            secondary: None,
            guardrail: metric("latency", MetricDirection::Minimize).name,
        }
    }

    #[test]
    fn rejects_selection_when_workspace_metrics_are_disabled() {
        assert!(
            validate_metric_selection(&selection(), &workspace_metrics(false)).is_err()
        );
    }

    #[test]
    fn rejects_blank_or_unknown_metric_names() {
        let mut blank = selection();
        blank.primary.name = " ".try_into().unwrap_or_default();
        assert!(validate_metric_selection(&blank, &workspace_metrics(true)).is_err());

        let mut unknown = selection();
        unknown.guardrail = "unknown".try_into().unwrap_or_default();
        assert!(validate_metric_selection(&unknown, &workspace_metrics(true)).is_err());
    }

    #[test]
    fn accepts_optional_secondary_and_cross_category_duplicates() {
        assert!(
            validate_metric_selection(&selection(), &workspace_metrics(true)).is_ok()
        );

        let mut duplicate = selection();
        duplicate.guardrail = duplicate.primary.clone().name;
        duplicate.secondary = Some(duplicate.primary.clone());
        assert!(validate_metric_selection(&duplicate, &workspace_metrics(true)).is_ok());
    }

    #[test]
    fn rejects_selection_when_workspace_has_no_list() {
        let mut ws = workspace_metrics(true);
        ws.definitions = None;
        assert!(validate_metric_selection(&selection(), &ws).is_err());
    }
}

#[cfg(test)]
mod status_guard_tests {
    use super::ensure_status;
    use actix_http::StatusCode;
    use chrono::Utc;
    use superposition_types::{
        database::models::{
            ChangeReason, Description,
            experimentation::{
                Experiment, ExperimentMetrics, ExperimentStatusType, ExperimentType,
                TrafficPercentage, Variants,
            },
        },
        result::AppError,
    };

    fn experiment_with_status(status: ExperimentStatusType) -> Experiment {
        Experiment {
            id: 42,
            created_at: Utc::now(),
            created_by: "tester@example.com".to_string(),
            last_modified: Utc::now(),
            name: "test-exp".to_string(),
            experiment_type: ExperimentType::Default,
            override_keys: vec!["k".to_string()],
            status,
            traffic_percentage: TrafficPercentage::default(),
            started_at: None,
            started_by: None,
            context: serde_json::from_value(serde_json::json!({})).unwrap(),
            variants: Variants::new(vec![]),
            last_modified_by: "tester@example.com".to_string(),
            chosen_variant: None,
            description: Description::try_from("desc".to_string()).unwrap(),
            change_reason: ChangeReason::try_from("reason".to_string()).unwrap(),
            metrics: ExperimentMetrics::default(),
            experiment_group_id: None,
            idempotency_key: None,
        }
    }

    #[test]
    fn allows_when_predicate_holds() {
        let exp = experiment_with_status(ExperimentStatusType::INPROGRESS);
        assert!(ensure_status(&exp, exp.status.pausable(), "paused").is_ok());
        assert!(ensure_status(&exp, exp.status.discardable(), "concluded").is_ok());
    }

    #[test]
    fn returns_conflict_when_status_changed_before_write() {
        let concluded = experiment_with_status(ExperimentStatusType::CONCLUDED);
        let err = ensure_status(
            &concluded,
            concluded.status == ExperimentStatusType::INPROGRESS,
            "ramped",
        )
        .unwrap_err();
        match err {
            AppError::ResponseError(resp) => {
                assert_eq!(resp.status_code, StatusCode::CONFLICT);
                assert!(resp.message.contains("42"));
                assert!(resp.message.contains("CONCLUDED"));
                assert!(resp.message.contains("ramped"));
            }
            other => panic!("expected 409 ResponseError, got {other:?}"),
        }

        let discarded = experiment_with_status(ExperimentStatusType::DISCARDED);
        let err =
            ensure_status(&discarded, discarded.status.pausable(), "paused").unwrap_err();
        match err {
            AppError::ResponseError(resp) => {
                assert_eq!(resp.status_code, StatusCode::CONFLICT);
                assert!(resp.message.contains("DISCARDED"));
                assert!(resp.message.contains("paused"));
            }
            other => panic!("expected 409 ResponseError, got {other:?}"),
        }
    }
}
