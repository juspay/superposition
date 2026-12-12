//! Sandbox for user-defined JS functions.
//!
//! Functions run in-process with the server. This module takes away the parts
//! of the Deno runtime that let a function open connections or load code on
//! its own:
//!
//! - Raw socket / DNS / TLS / custom HTTP client ops (`Deno.connect`,
//!   `Deno.resolveDns`, `Deno.createHttpClient`, ...) are disabled in Rust
//!   ([`disable_raw_network_op`]). The function wrapper in
//!   `validation_functions` also removes the `Deno` global.
//! - Module imports are denied ([`DenyImports`]); rustyscript's loader would
//!   otherwise fetch URLs with its own HTTP client and read local files.
//!
//! `fetch` is left as it is; restricting where it can go is handled separately.

use std::time::Duration;

use rustyscript::{
    RuntimeOptions,
    deno_core::{
        Extension, ModuleSpecifier, OpDecl, ResolutionKind, error::ModuleLoaderError,
    },
    module_loader::ImportProvider,
};

/// Runtime options for running untrusted function code.
pub fn runtime_options(timeout: Duration) -> RuntimeOptions {
    RuntimeOptions {
        timeout,
        import_provider: Some(Box::new(DenyImports)),
        extensions: vec![Extension {
            name: "function_sandbox",
            middleware_fn: Some(Box::new(disable_raw_network_op)),
            ..Default::default()
        }],
        ..Default::default()
    }
}

/// Op middleware that disables raw sockets, DNS lookups, TLS upgrades and
/// custom HTTP clients. deno_core applies it to the ops of every extension,
/// so they throw "op is disabled" however JS reaches them. `fetch` uses
/// `op_fetch*`, which stays enabled.
fn disable_raw_network_op(op: OpDecl) -> OpDecl {
    const DISABLED: &[&str] = &[
        "op_net_",
        "op_dns_",
        "op_tls_start",
        "op_tls_handshake",
        "op_fetch_custom_client",
    ];
    if DISABLED.iter().any(|prefix| op.name.starts_with(prefix)) {
        op.disable()
    } else {
        op
    }
}

/// Allows only the module loaded from Rust (referrer `"."`); every `import`
/// or `import()` from JS is rejected.
#[derive(Debug)]
pub struct DenyImports;

impl ImportProvider for DenyImports {
    fn resolve(
        &mut self,
        specifier: &ModuleSpecifier,
        referrer: &str,
        _kind: ResolutionKind,
    ) -> Option<Result<ModuleSpecifier, ModuleLoaderError>> {
        (referrer != ".").then(|| {
            Err(ModuleLoaderError::type_error(format!(
                "Importing modules ('{specifier}') is not allowed from functions"
            )))
        })
    }
}

#[cfg(test)]
mod tests {
    use std::net::TcpListener;

    use rustyscript::{Module, Runtime, json_args};

    use super::*;

    /// Loads `module` and returns `execute()`'s result, or the load error.
    fn run(module: &str) -> Result<String, String> {
        let mut runtime = Runtime::new(runtime_options(Duration::from_secs(5)))
            .map_err(|e| e.to_string())?;
        let handle = runtime
            .load_module(&Module::new("test.js", module))
            .map_err(|e| e.to_string())?;
        let tokio = runtime.tokio_runtime();
        let out: serde_json::Value = tokio
            .block_on(runtime.call_function_async(Some(&handle), "execute", json_args!()))
            .map_err(|e| e.to_string())?;
        Ok(out.as_str().map_or_else(|| out.to_string(), str::to_owned))
    }

    /// Runs `body` inside a sandboxed `execute`, returning "ALLOWED" or the
    /// thrown error.
    fn try_js(body: &str) -> String {
        run(&format!(
            r#"export async function execute() {{
                try {{ {body}; return "ALLOWED"; }}
                catch (e) {{ return "BLOCKED: " + e.message; }}
            }}"#
        ))
        .unwrap()
    }

    #[test]
    fn raw_network_ops_are_disabled_even_with_deno_global() {
        // A real listener, so a connect would succeed if the op were enabled.
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let port = listener.local_addr().unwrap().port();
        for call in [
            format!("await Deno.connect({{ hostname: '127.0.0.1', port: {port} }})"),
            format!(
                "await Deno.core.ops.op_net_connect_tcp({{ hostname: '127.0.0.1', port: {port} }})"
            ),
            "await Deno.connectTls({ hostname: '169.254.169.254', port: 443 })".into(),
            "Deno.listen({ port: 0 })".into(),
            "await Deno.resolveDns('metadata.google.internal', 'A')".into(),
            "Deno.createHttpClient({})".into(),
        ] {
            // `Deno` is still present here: the ops themselves are disabled.
            let out = run(&format!(
                r#"export async function execute() {{
                    try {{ {call}; return "ALLOWED"; }} catch (e) {{ return e.message; }}
                }}"#
            ))
            .unwrap();
            assert_eq!(out, "op is disabled", "{call}");
        }
    }

    #[test]
    fn imports_are_denied() {
        for spec in [
            "http://169.254.169.254/",
            "https://example.com/m.js",
            "file:///etc/passwd",
        ] {
            for call in [
                format!("await import({spec:?})"),
                format!("await import({spec:?}, {{ with: {{ type: 'json' }} }})"),
            ] {
                let out = try_js(&call);
                assert!(out.contains("Importing modules"), "{call}: {out}");
            }
        }
        let err =
            run("import x from 'https://example.com/m.js'; export function execute() {}")
                .unwrap_err();
        assert!(err.contains("Importing modules"), "{err}");
    }
}
