use chrono::{DateTime, Utc};
#[cfg(feature = "diesel_derives")]
use diesel::AsChangeset;
use serde::{Deserialize, Serialize};
use superposition_derives::{IsEmpty, QueryParam};

use crate::database::models::{Metrics, NonEmptyString, Workspace, WorkspaceStatus};
#[cfg(feature = "diesel_derives")]
use crate::database::superposition_schema::superposition::workspaces;
use crate::{custom_query::QueryParam, IsEmpty};

use super::{default_true, deserialize_option_i64, I64Update};

#[derive(Clone, Serialize, Deserialize, Debug)]
pub struct WorkspaceResponse {
    pub organisation_id: String,
    pub organisation_name: NonEmptyString,
    pub workspace_name: String,
    pub workspace_schema_name: String,
    pub workspace_status: WorkspaceStatus,
    pub workspace_admin_email: String,
    pub config_version: Option<String>,
    pub created_by: String,
    pub last_modified_by: String,
    pub last_modified_at: DateTime<Utc>,
    pub created_at: DateTime<Utc>,
    pub mandatory_dimensions: Option<Vec<String>>,
    pub metrics: Metrics,
    pub allow_experiment_self_approval: bool,
    pub auto_populate_control: bool,
    pub enable_context_validation: bool,
    pub enable_change_reason_validation: bool,
    pub allowed_function_hosts: Vec<String>,
    pub workspace_lock: Option<WorkspaceLock>,
}

#[derive(Clone, Serialize, Deserialize, Debug)]
pub struct WorkspaceLock {
    pub lock_id: String,
    pub operation: String,
    pub locked_by: String,
    pub acquired_at: DateTime<Utc>,
    pub expires_at: DateTime<Utc>,
}

impl WorkspaceLock {
    pub fn from_workspace(workspace: &Workspace) -> Option<Self> {
        let (
            Some(lock_id),
            Some(operation),
            Some(locked_by),
            Some(acquired_at),
            Some(expires_at),
        ) = (
            workspace.workspace_lock_id,
            workspace.workspace_lock_operation.clone(),
            workspace.workspace_locked_by.clone(),
            workspace.workspace_lock_acquired_at,
            workspace.workspace_lock_expires_at,
        )
        else {
            return None;
        };

        if expires_at <= Utc::now() {
            return None;
        }

        Some(Self {
            lock_id: lock_id.to_string(),
            operation,
            locked_by,
            acquired_at,
            expires_at,
        })
    }
}

impl From<Workspace> for WorkspaceResponse {
    fn from(workspace: Workspace) -> Self {
        let workspace_lock = WorkspaceLock::from_workspace(&workspace);

        Self {
            organisation_id: workspace.organisation_id,
            organisation_name: workspace.organisation_name,
            workspace_name: workspace.workspace_name,
            workspace_schema_name: workspace.workspace_schema_name,
            workspace_status: workspace.workspace_status,
            workspace_admin_email: workspace.workspace_admin_email,
            config_version: workspace.config_version.map(|v| v.to_string()),
            created_by: workspace.created_by,
            last_modified_by: workspace.last_modified_by,
            last_modified_at: workspace.last_modified_at,
            created_at: workspace.created_at,
            mandatory_dimensions: workspace.mandatory_dimensions,
            metrics: workspace.metrics,
            allow_experiment_self_approval: workspace.allow_experiment_self_approval,
            auto_populate_control: workspace.auto_populate_control,
            enable_context_validation: workspace.enable_context_validation,
            enable_change_reason_validation: workspace.enable_change_reason_validation,
            allowed_function_hosts: workspace.allowed_function_hosts,
            workspace_lock,
        }
    }
}

#[derive(Debug, Deserialize, Serialize)]
pub struct CreateWorkspaceRequest {
    pub workspace_admin_email: String,
    pub workspace_name: String,
    pub workspace_status: Option<WorkspaceStatus>,
    pub metrics: Option<Metrics>,
    #[serde(default)]
    pub allow_experiment_self_approval: bool,
    #[serde(default = "default_true")]
    pub auto_populate_control: bool,
    #[serde(default)]
    pub enable_context_validation: bool,
    #[serde(default)]
    pub enable_change_reason_validation: bool,
    #[serde(default)]
    pub allowed_function_hosts: Vec<String>,
}

#[derive(Debug, Deserialize, Serialize, Clone)]
#[cfg_attr(feature = "diesel_derives", derive(AsChangeset))]
#[cfg_attr(feature = "diesel_derives", diesel(table_name = workspaces))]
pub struct UpdateWorkspaceRequest {
    pub workspace_admin_email: Option<String>,
    pub workspace_status: Option<WorkspaceStatus>,
    pub mandatory_dimensions: Option<Vec<String>>,
    #[serde(default, deserialize_with = "deserialize_option_i64")]
    pub config_version: Option<I64Update>,
    pub metrics: Option<Metrics>,
    pub allow_experiment_self_approval: Option<bool>,
    pub auto_populate_control: Option<bool>,
    pub enable_context_validation: Option<bool>,
    pub enable_change_reason_validation: Option<bool>,
    pub allowed_function_hosts: Option<Vec<String>>,
}

#[derive(Deserialize, Debug, IsEmpty, QueryParam, Default, Clone)]
pub struct WorkspaceListFilters {
    #[query_param(skip_if_empty)]
    pub workspace_name: Option<String>,
}

/// Maximum number of entries in a workspace's `allowed_function_hosts`.
pub const MAX_ALLOWED_FUNCTION_HOSTS: usize = 100;

/// Validates and normalises a workspace's `allowed_function_hosts`: the hosts
/// its functions may `fetch`. Each entry is either an exact hostname
/// (`api.example.com`) or a wildcard for its subdomains (`*.example.com`,
/// which does not match `example.com` itself). Entries are lowercased, a
/// trailing dot is dropped and duplicates are removed.
///
/// IP addresses, schemes, ports, paths and single-label names (`localhost`,
/// `*.com`) are rejected.
pub fn validate_allowed_function_hosts(
    hosts: Vec<String>,
) -> Result<Vec<String>, String> {
    if hosts.len() > MAX_ALLOWED_FUNCTION_HOSTS {
        return Err(format!(
            "allowed_function_hosts can have at most {MAX_ALLOWED_FUNCTION_HOSTS} entries"
        ));
    }
    let mut normalised: Vec<String> = Vec::with_capacity(hosts.len());
    for entry in hosts {
        let host = normalise_allowed_function_host(&entry).ok_or_else(|| {
            format!(
                "Invalid allowed function host '{entry}': expected a hostname such as \
                 'api.example.com' or a wildcard such as '*.example.com'"
            )
        })?;
        if !normalised.contains(&host) {
            normalised.push(host);
        }
    }
    Ok(normalised)
}

fn normalise_allowed_function_host(entry: &str) -> Option<String> {
    let host = entry.trim().trim_end_matches('.').to_ascii_lowercase();
    let name = host.strip_prefix("*.").unwrap_or(&host);
    let labels: Vec<&str> = name.split('.').collect();
    let valid_label = |label: &&str| {
        (1..=63).contains(&label.len())
            && label
                .bytes()
                .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')
            && !label.starts_with('-')
            && !label.ends_with('-')
    };
    let is_ip = name.parse::<std::net::IpAddr>().is_ok()
        || labels
            .last()
            .is_some_and(|tld| tld.bytes().all(|b| b.is_ascii_digit()));
    (name.len() <= 253 && labels.len() >= 2 && labels.iter().all(valid_label) && !is_ip)
        .then_some(host)
}

/// Whether `host` matches an entry of an allowlist produced by
/// [`validate_allowed_function_hosts`]. `host` is compared case-insensitively
/// and without a trailing dot.
pub fn is_function_host_allowed(allowed_hosts: &[String], host: &str) -> bool {
    let host = host.trim_end_matches('.').to_ascii_lowercase();
    allowed_hosts
        .iter()
        .any(|entry| match entry.strip_prefix("*.") {
            Some(domain) => host
                .strip_suffix(domain)
                .is_some_and(|sub| sub.len() > 1 && sub.ends_with('.')),
            None => *entry == host,
        })
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct KeyRotationResponse {
    pub total_secrets_re_encrypted: i64,
}

#[cfg(test)]
mod tests {
    use super::*;

    fn validate(hosts: &[&str]) -> Result<Vec<String>, String> {
        validate_allowed_function_hosts(hosts.iter().map(|h| h.to_string()).collect())
    }

    #[test]
    fn allowed_function_hosts_are_normalised() {
        assert_eq!(
            validate(&[" API.Example.com. ", "*.Example.com", "api.example.com"])
                .unwrap(),
            vec!["api.example.com", "*.example.com"]
        );
        assert_eq!(validate(&[]).unwrap(), Vec::<String>::new());
    }

    #[test]
    fn invalid_allowed_function_hosts_are_rejected() {
        for entry in [
            "",
            "*",
            "*.com",
            "localhost",
            "https://example.com",
            "example.com/path",
            "example.com:8080",
            "a.*.example.com",
            "*example.com",
            "-bad.example.com",
            "bad_label.example.com",
            "169.254.169.254",
            "1.2.3.4.5",
            "[::1]",
            "::1",
            "exa mple.com",
        ] {
            assert!(validate(&[entry]).is_err(), "{entry:?} should be rejected");
        }
        let too_many: Vec<String> = (0..=MAX_ALLOWED_FUNCTION_HOSTS)
            .map(|i| format!("h{i}.example.com"))
            .collect();
        assert!(validate_allowed_function_hosts(too_many).is_err());
    }

    #[test]
    fn function_host_matching() {
        let allowed = validate(&["api.example.com", "*.partner.io"]).unwrap();
        for host in [
            "api.example.com",
            "API.EXAMPLE.COM.",
            "a.partner.io",
            "a.b.partner.io",
        ] {
            assert!(is_function_host_allowed(&allowed, host), "{host}");
        }
        for host in [
            "example.com",
            "evil-api.example.com",
            "api.example.com.evil.io",
            "partner.io",
            "evilpartner.io",
            ".partner.io",
            "",
        ] {
            assert!(!is_function_host_allowed(&allowed, host), "{host}");
        }
        assert!(!is_function_host_allowed(&[], "api.example.com"));
    }
}
