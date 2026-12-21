#[cfg(test)]
mod tests;

use std::collections::HashMap;

use serde_json::{Map, Value};

use crate::{database::models::cac::DimensionType, DimensionInfo};

/// Checks whether every condition dimension matches a value
/// returned by the supplied lookup function.
#[inline]
pub fn apply_with_lookup<'a>(
    condition: &Map<String, Value>,
    lookup: impl Fn(&str) -> Option<&'a Value>,
) -> bool {
    condition.iter().all(|(dimension, expected)| {
        let Some(actual) = lookup(dimension.as_str()) else {
            return false;
        };

        match (dimension.as_str(), actual) {
            ("variantIds", Value::Array(values)) => values.contains(expected),
            ("variantIds", _) => false,
            _ => actual == expected,
        }
    })
}

/// Core context application logic - checks if all dimensions in condition are satisfied by context
/// Only exact matches are considered valid, except for "variantIds" dimension where containment is checked
/// Returns true if condition is satisfied by context, false otherwise
pub fn apply(condition: &Map<String, Value>, context: &Map<String, Value>) -> bool {
    apply_with_lookup(condition, |dimension| context.get(dimension))
}

/// Filtering logic that allows partial matching of context
/// For dimensions present in context, performs the same checks as `apply`
/// For dimensions absent in context, skips the check (allows partial matching)
/// This is useful for matching contexts that may not have all dimensions defined
/// For array context values, checks for containment - added behaviour over `apply`
/// Returns false if there is a mismatch, true otherwise
pub fn partial_apply(
    condition: &Map<String, Value>,
    context: &Map<String, Value>,
) -> bool {
    for (dimension, value) in condition {
        let Some(context_value) = context.get(dimension) else {
            continue; // Skip dimensions not in context (partial matching)
        };

        // For array context values, check containment
        if let Value::Array(context_values) = context_value {
            if !context_values.contains(value) {
                return false;
            }
        } else if dimension == "variantIds" {
            // variantIds must always be an array - fail if scalar
            return false;
        } else if *context_value != *value {
            // For non-array values, check equality
            return false;
        }
    }
    true
}

mod local_cohort {
    use crate::database::models::cac::DependencyGraph;

    use super::*;

    const COHORT_OTHERWISE: &str = "otherwise";

    fn evaluate_dimension_jsonlogic(
        evaluation_data: &Value,
        schema: &Map<String, Value>,
    ) -> Option<String> {
        let definitions_object = schema.get("definitions")?.as_object()?;

        // Get the array of cohort names from the "enum" field and remove "otherwise"
        let cohort_enums = schema
            .get("enum")?
            .as_array()?
            .iter()
            .filter_map(|v| v.as_str())
            .filter(|s| *s != COHORT_OTHERWISE)
            .collect::<Vec<_>>();

        for cohort_option in cohort_enums {
            let jsonlogic = definitions_object.get(cohort_option)?;
            // Find the first matching cohort definition
            if jsonlogic::apply(jsonlogic, evaluation_data) == Ok(Value::Bool(true)) {
                return Some(cohort_option.to_string());
            }
        }

        None
    }

    pub(super) fn evaluate_dimension(
        cohort_based_on: String,
        cohort_based_on_value: Value,
        schema: &Map<String, Value>,
    ) -> String {
        let evaluation_data =
            Value::Object(Map::from_iter([(cohort_based_on, cohort_based_on_value)]));
        evaluate_dimension_jsonlogic(&evaluation_data, schema)
            .unwrap_or_else(|| COHORT_OTHERWISE.to_string())
    }

    /// Evaluates local cohort dependencies in a depth-first manner.
    fn evaluate_dependencies(
        dimension: &str,
        dependency_graph: &DependencyGraph,
        dimensions: &HashMap<String, DimensionInfo>,
        modified_context: &mut Map<String, Value>,
        query_data: &Map<String, Value>,
    ) {
        let Some(value) = modified_context.get(dimension) else {
            // This case is not possible, as the function is called only for dimensions that have been set in modified_context
            return;
        };

        let mut stack = dependency_graph
            .get(dimension)
            .cloned()
            .unwrap_or_default()
            .into_iter()
            .map(|d| (d, dimension.to_string(), value.clone()))
            .collect::<Vec<_>>();

        // Depth-first traversal of dependencies
        while let Some((cohort_dimension, based_on, based_on_val)) = stack.pop() {
            if let Some(dimension_info) = dimensions.get(&cohort_dimension) {
                match &dimension_info.dimension_type {
                    DimensionType::LocalCohort(_) => {
                        let cohort_value = Value::String(evaluate_dimension(
                            based_on,
                            based_on_val,
                            &dimension_info.schema,
                        ));
                        modified_context.insert(cohort_dimension.clone(), cohort_value);
                    }
                    _ => {
                        if let Some(value) = query_data.get(&cohort_dimension) {
                            modified_context
                                .insert(cohort_dimension.clone(), value.clone());
                        }
                    }
                }

                if let Some(cohort_val) = modified_context.get(&cohort_dimension) {
                    stack.extend(
                        dimension_info
                            .dependency_graph
                            .get(&cohort_dimension)
                            .cloned()
                            .unwrap_or_default()
                            .into_iter()
                            .map(|d| (d, cohort_dimension.clone(), cohort_val.clone()))
                            .collect::<Vec<_>>(),
                    );
                }
            }
        }
    }

    pub(super) fn evaluate_context(
        dimensions: &HashMap<String, DimensionInfo>,
        mut query_data: Map<String, Value>,
        skip_unresolved: bool,
    ) -> Map<String, Value> {
        if dimensions.is_empty() {
            return query_data;
        }

        let mut modified_context = Map::new();

        // Start from dimensions that are closest to root in each tree
        for dimension_key in dimensions_to_start_from(dimensions, &query_data) {
            if let Some(value) = query_data.remove(&dimension_key) {
                if let Some(dimension_info) = dimensions.get(&dimension_key) {
                    modified_context.insert(dimension_key.to_string(), value);
                    evaluate_dependencies(
                        &dimension_key,
                        &dimension_info.dependency_graph,
                        dimensions,
                        &mut modified_context,
                        &query_data,
                    );
                }
            }
        }

        if skip_unresolved {
            return modified_context;
        }

        // For any local cohort dimension not yet set, set it to "otherwise"
        for dimension_key in dimensions.keys() {
            if let Some(dimension_info) = dimensions.get(dimension_key) {
                if matches!(dimension_info.dimension_type, DimensionType::LocalCohort(_))
                    && !modified_context.contains_key(dimension_key)
                {
                    modified_context.insert(
                        dimension_key.to_string(),
                        Value::String(COHORT_OTHERWISE.to_string()),
                    );
                }
            }
        }

        modified_context
    }
}

/// Evaluates all local cohort dimensions based on the provided query data and dimension definitions
/// First all local cohorts which are computable from the query data are evaluated, then any remaining local cohorts are set to "otherwise"
/// Computation starts from such a point, such that dependencies can be resolved in a depth-first manner
///
/// Values of regular and remote cohort dimensions in query_data are retained as is.
/// Returned value, might have a different value for local cohort dimensions based on its based on dimensions,
/// if the value provided for the local cohort was incorrect in the query data.
pub fn evaluate_local_cohorts(
    dimensions: &HashMap<String, DimensionInfo>,
    query_data: Map<String, Value>,
) -> Map<String, Value> {
    local_cohort::evaluate_context(dimensions, query_data, false)
}

/// Same as evaluate_local_cohorts but does not set unresolved local cohorts to "otherwise"
pub fn evaluate_local_cohorts_skip_unresolved(
    dimensions: &HashMap<String, DimensionInfo>,
    query_data: Map<String, Value>,
) -> Map<String, Value> {
    local_cohort::evaluate_context(dimensions, query_data, true)
}

/// Identifies starting dimensions for evaluation based on query data and dimension definitions
/// For each tree in the dependency graph, picks the node closest to root from query_data for each branch of the tree.
/// If nothing is found and a local cohort is encountered, picks that local cohort as start point from that branch.
pub fn dimensions_to_start_from(
    dimensions: &HashMap<String, DimensionInfo>,
    query_data: &Map<String, Value>,
) -> Vec<String> {
    let mut start_dimensions = Vec::new();

    let regular_dimensions = dimensions
        .iter()
        .filter(|(_, data)| matches!(data.dimension_type, DimensionType::Regular {}))
        .map(|(dim_name, _)| dim_name.clone())
        .collect::<Vec<String>>();

    for root_dimension in regular_dimensions {
        let dependency_graph = dimensions
            .get(&root_dimension)
            .map(|data| &data.dependency_graph);

        let mut stack = vec![root_dimension];

        while let Some(current_dimension) = stack.pop() {
            if query_data.contains_key(&current_dimension) {
                start_dimensions.push(current_dimension);
                continue;
            }

            if let Some(data) = dimensions.get(&current_dimension) {
                if matches!(data.dimension_type, DimensionType::LocalCohort(_)) {
                    start_dimensions.push(current_dimension);
                    continue;
                }
            }

            stack.extend(
                dependency_graph
                    .and_then(|dg| dg.get(&current_dimension))
                    .cloned()
                    .unwrap_or_default(),
            );
        }
    }

    start_dimensions
}

#[cfg(test)]
mod lookup_regression_tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn lookup_matching_preserves_exact_semantics() {
        let cases = [
            (json!({}), json!({}), true),
            (json!({"country": "IN"}), json!({"country": "IN"}), true),
            (json!({"country": "IN"}), json!({"country": "US"}), false),
            (json!({"country": "IN"}), json!({}), false),
            (json!({"x": null}), json!({"x": null}), true),
            (json!({"x": null}), json!({}), false),
            (
                json!({"variantIds": "A"}),
                json!({"variantIds": ["A", "B"]}),
                true,
            ),
            (
                json!({"variantIds": "C"}),
                json!({"variantIds": ["A", "B"]}),
                false,
            ),
            (
                json!({"variantIds": "A"}),
                json!({"variantIds": "A"}),
                false,
            ),
            (json!({"tags": "A"}), json!({"tags": ["A", "B"]}), false),
            (
                json!({"tags": ["A", "B"]}),
                json!({"tags": ["A", "B"]}),
                true,
            ),
            (
                json!({"country": "IN", "premium": true}),
                json!({"country": "IN", "premium": false}),
                false,
            ),
        ];

        for (condition, context, expected) in cases {
            let condition = condition.as_object().unwrap();
            let context = context.as_object().unwrap();

            let lookup: HashMap<&str, &Value> = context
                .iter()
                .map(|(key, value)| (key.as_str(), value))
                .collect();

            assert_eq!(apply(condition, context), expected);

            assert_eq!(
                apply_with_lookup(condition, |key| { lookup.get(key).copied() }),
                expected
            );
        }
    }
}
