//! Sandbox for user-defined JS functions.
//!
//! Functions run in-process with the server, so without this they could reach
//! cloud metadata (`169.254.169.254`), loopback and internal services. The
//! sandbox lets `fetch` reach only the hosts a workspace has allowlisted:
//!
//! - [`EgressPolicy`] holds the workspace's `allowed_function_hosts`. An empty
//!   list means functions have no network access.
//! - [`PolicyResolver`] is `fetch`'s DNS resolver. A hostname must be on the
//!   allowlist, and every IP it resolves to must be outside [`BLOCKED_NETS`].
//!   deno_fetch connects only to the addresses the resolver returned, so the
//!   checked IPs are the ones used (no DNS rebinding). The IP check stops an
//!   allowlisted name that points inside our network (dangling CNAME,
//!   subdomain takeover, split-horizon DNS).
//! - [`check_request`] runs on every `fetch` request and redirect hop. It
//!   allows only `http`/`https` and refuses IP-literal hosts, which skip DNS
//!   resolution; the allowlist holds hostnames only.
//! - Raw socket / DNS / custom HTTP client ops (`Deno.connect`,
//!   `Deno.resolveDns`, `Deno.createHttpClient`, ...) are disabled in Rust
//!   ([`disable_raw_network_op`]). The function wrapper in
//!   `validation_functions` also removes the `Deno` global.
//! - Module imports are denied ([`DenyImports`]); rustyscript's loader would
//!   otherwise fetch URLs with its own HTTP client and read local files.
//!
//! rustyscript's `WebPermissions` can't do this on our rustyscript fork: it is
//! turned into a one-time allow-all / deny-all decision when the runtime
//! starts and is never consulted per request.

use std::{
    io,
    net::{IpAddr, Ipv4Addr},
    sync::{Arc, LazyLock},
    time::Duration,
};

use deno_error::JsErrorBox;
use deno_fetch::{
    ReqBody,
    dns::{Resolve, Resolver, Resolving},
};
use hyper_util::client::legacy::connect::dns::Name;
use ipnet::IpNet;
use rustyscript::{
    ExtensionOptions, RuntimeOptions, WebOptions,
    deno_core::{
        Extension, ModuleSpecifier, OpDecl, ResolutionKind, error::ModuleLoaderError,
    },
    module_loader::ImportProvider,
};
use superposition_types::api::workspace::is_function_host_allowed;

/// Network destinations a workspace's functions may contact.
#[derive(Debug, Clone, Default)]
pub struct EgressPolicy {
    /// Validated `allowed_function_hosts` of the workspace.
    allowed_hosts: Arc<[String]>,
    /// Lets tests reach a local HTTP server.
    #[cfg(test)]
    allow_loopback: bool,
}

impl EgressPolicy {
    /// Allows the given hosts (a workspace's `allowed_function_hosts`).
    pub fn new(allowed_hosts: &[String]) -> Self {
        Self {
            allowed_hosts: allowed_hosts.into(),
            #[cfg(test)]
            allow_loopback: false,
        }
    }

    /// No network access.
    pub fn deny_all() -> Self {
        Self::default()
    }

    fn allows_hostname(&self, host: &str) -> bool {
        is_function_host_allowed(&self.allowed_hosts, host)
    }

    fn allows_ip(&self, ip: IpAddr) -> bool {
        #[cfg(test)]
        if self.allow_loopback && ip.is_loopback() {
            return true;
        }
        let ip = embedded_ipv4(ip);
        !BLOCKED_NETS.iter().any(|net| net.contains(&ip))
    }
}

/// Non-public and metadata ranges. Checked on every resolved address, even for
/// allowlisted hosts.
static BLOCKED_NETS: LazyLock<Vec<IpNet>> = LazyLock::new(|| {
    [
        "0.0.0.0/8",        // "this network"; 0.0.0.0 reaches localhost
        "10.0.0.0/8",       // private
        "100.64.0.0/10",    // CGNAT; Alibaba metadata 100.100.100.200
        "127.0.0.0/8",      // loopback
        "169.254.0.0/16",   // link-local; AWS/GCP/Azure/OCI metadata, ECS creds
        "172.16.0.0/12",    // private
        "192.0.0.0/24",     // IETF; Oracle metadata 192.0.0.192
        "192.0.2.0/24",     // documentation
        "192.88.99.0/24",   // 6to4 relay
        "192.168.0.0/16",   // private
        "198.18.0.0/15",    // benchmarking
        "198.51.100.0/24",  // documentation
        "203.0.113.0/24",   // documentation
        "224.0.0.0/4",      // multicast
        "240.0.0.0/4",      // reserved, broadcast
        "168.63.129.16/32", // Azure WireServer (a public IP)
        "::/96",            // unspecified, loopback, IPv4-compatible
        "64:ff9b:1::/48",   // local-use NAT64
        "100::/64",         // discard
        "2001::/32",        // Teredo
        "2001:db8::/32",    // documentation
        "2002::/16",        // 6to4
        "fc00::/7",         // unique local; AWS metadata fd00:ec2::254
        "fe80::/10",        // link-local
        "fec0::/10",        // site-local
        "ff00::/8",         // multicast
    ]
    .iter()
    .map(|net| net.parse().expect("valid CIDR"))
    .collect()
});

/// Unwraps IPv4-mapped (`::ffff:a.b.c.d`) and NAT64 (`64:ff9b::a.b.c.d`)
/// addresses so they are checked as the IPv4 address they reach.
fn embedded_ipv4(ip: IpAddr) -> IpAddr {
    let IpAddr::V6(v6) = ip else { return ip };
    if let Some(v4) = v6.to_ipv4_mapped() {
        return v4.into();
    }
    match v6.octets() {
        [0, 0x64, 0xff, 0x9b, 0, 0, 0, 0, 0, 0, 0, 0, a, b, c, d] => {
            Ipv4Addr::new(a, b, c, d).into()
        }
        _ => ip,
    }
}

fn denied(target: &str) -> String {
    format!("Network access to '{target}' is not allowed from functions")
}

fn not_allowlisted(host: &str) -> String {
    format!(
        "Network access to '{host}' is not allowed from functions: add it to the \
         workspace's allowed function hosts"
    )
}

/// Runtime options for running untrusted function code under `policy`.
pub fn runtime_options(policy: EgressPolicy, timeout: Duration) -> RuntimeOptions {
    RuntimeOptions {
        timeout,
        extension_options: ExtensionOptions {
            web: WebOptions {
                request_builder_hook: Some(check_request),
                resolver: Resolver::custom(Arc::new(PolicyResolver(policy))),
                ..Default::default()
            },
            ..Default::default()
        },
        import_provider: Some(Box::new(DenyImports)),
        extensions: vec![Extension {
            name: "function_sandbox",
            middleware_fn: Some(Box::new(disable_raw_network_op)),
            ..Default::default()
        }],
        ..Default::default()
    }
}

/// `fetch` request hook, called for every request and redirect hop. Allows
/// only `http`/`https` URLs with a hostname: IP literals skip DNS resolution,
/// so [`PolicyResolver`] would never see them. Hostnames are checked by the
/// resolver, which holds the workspace's allowlist (this hook is a plain `fn`
/// and can't).
fn check_request(req: &mut http::Request<ReqBody>) -> Result<(), JsErrorBox> {
    let uri = req.uri();
    let host = uri.host().unwrap_or_default();
    let is_http = matches!(uri.scheme_str(), Some("http" | "https"));
    let is_ip_literal = host
        .trim_start_matches('[')
        .trim_end_matches(']')
        .parse::<IpAddr>()
        .is_ok();
    if is_http && !host.is_empty() && !is_ip_literal {
        Ok(())
    } else {
        Err(JsErrorBox::type_error(denied(host)))
    }
}

/// `fetch` DNS resolver. Refuses a hostname that is not allowlisted, or any of
/// whose addresses is in [`BLOCKED_NETS`].
#[derive(Debug)]
pub struct PolicyResolver(EgressPolicy);

impl Resolve for PolicyResolver {
    fn resolve(&self, name: Name) -> Resolving {
        let policy = self.0.clone();
        let host = name.as_str().to_owned();
        Box::pin(async move {
            if !policy.allows_hostname(&host) {
                return Err(io::Error::new(
                    io::ErrorKind::PermissionDenied,
                    not_allowlisted(&host),
                ));
            }
            let addrs: Vec<_> = rustyscript::tokio::net::lookup_host((host.as_str(), 0))
                .await?
                .collect();
            if addrs.iter().all(|addr| policy.allows_ip(addr.ip())) {
                Ok(addrs.into_iter())
            } else {
                Err(io::Error::new(
                    io::ErrorKind::PermissionDenied,
                    denied(&host),
                ))
            }
        })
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
    use std::{
        io::{Read, Write},
        net::TcpListener,
    };

    use rustyscript::{Module, Runtime, json_args};

    use super::*;

    fn allow(hosts: &[&str]) -> EgressPolicy {
        EgressPolicy::new(&hosts.iter().map(|h| h.to_string()).collect::<Vec<_>>())
    }

    /// Allows `localhost` and loopback addresses, for a local HTTP server.
    fn local_server_policy() -> EgressPolicy {
        EgressPolicy {
            allow_loopback: true,
            ..allow(&["localhost"])
        }
    }

    /// Loads `module` under `policy` and returns `execute()`'s result, or the
    /// load error.
    fn run(policy: EgressPolicy, module: &str) -> Result<String, String> {
        let mut runtime = Runtime::new(runtime_options(policy, Duration::from_secs(5)))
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
    /// thrown error (with its cause, where DNS errors end up).
    fn try_js(policy: EgressPolicy, body: &str) -> String {
        run(
            policy,
            &format!(
                r#"export async function execute() {{
                    try {{ {body}; return "ALLOWED"; }}
                    catch (e) {{ return "BLOCKED: " + e.message + " | " + e.cause?.message; }}
                }}"#
            ),
        )
        .unwrap()
    }

    fn fetch(policy: EgressPolicy, url: &str) -> String {
        try_js(policy, &format!("await fetch({url:?})"))
    }

    /// Local server: `/ok` returns 200, anything else redirects to `location`.
    fn redirect_server(location: &'static str) -> u16 {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let port = listener.local_addr().unwrap().port();
        std::thread::spawn(move || {
            for mut stream in listener.incoming().flatten() {
                let mut buf = [0u8; 4096];
                let n = stream.read(&mut buf).unwrap_or(0);
                let resp = if buf[..n].starts_with(b"GET /ok ") {
                    "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n".to_string()
                } else {
                    format!(
                        "HTTP/1.1 302 Found\r\nLocation: {location}\r\nContent-Length: 0\r\n\r\n"
                    )
                };
                let _ = stream.write_all(resp.as_bytes());
            }
        });
        port
    }

    #[test]
    fn ip_blocklist() {
        let policy = EgressPolicy::deny_all();
        for ip in [
            "169.254.169.254",
            "169.254.170.2",
            "100.100.100.200",
            "192.0.0.192",
            "168.63.129.16",
            "127.1.2.3",
            "0.0.0.0",
            "10.0.0.1",
            "172.31.255.255",
            "192.168.1.1",
            "224.0.0.1",
            "255.255.255.255",
            "::",
            "::1",
            "fd00:ec2::254",
            "fe80::1",
            "ff02::1",
            "::ffff:169.254.169.254",
            "::a9fe:a9fe",
            "64:ff9b::a9fe:a9fe",
            "2002:a9fe:a9fe::1",
        ] {
            assert!(
                !policy.allows_ip(ip.parse().unwrap()),
                "{ip} should be blocked"
            );
        }
        for ip in [
            "8.8.8.8",
            "172.32.0.1",
            "169.255.0.1",
            "168.63.129.17",
            "2606:4700:4700::1111",
            "::ffff:8.8.8.8",
            "64:ff9b::808:808",
        ] {
            assert!(
                policy.allows_ip(ip.parse().unwrap()),
                "{ip} should be allowed"
            );
        }
    }

    #[test]
    fn hosts_not_on_the_allowlist_are_blocked() {
        let policy = allow(&["api.example.com", "*.partner.io"]);
        for url in [
            "https://example.com/",
            "https://evil.io/",
            "https://partner.io/",
            "http://metadata.google.internal/computeMetadata/v1/",
            "http://localhost:8080/",
            "http://postgres:5432/",
        ] {
            let out = fetch(policy.clone(), url);
            assert!(out.contains("allowed function hosts"), "{url}: {out}");
        }
        // Empty allowlist: no network access at all.
        let out = fetch(EgressPolicy::deny_all(), "https://api.example.com/");
        assert!(out.contains("allowed function hosts"), "{out}");
    }

    #[test]
    fn ip_literals_are_blocked() {
        for url in [
            "http://169.254.169.254/latest/meta-data/",
            "http://[fd00:ec2::254]/",
            "http://2852039166/",          // decimal 169.254.169.254
            "http://0xa9fea9fe/",          // hex
            "http://0251.0376.0251.0376/", // octal
            "http://[::ffff:a9fe:a9fe]/",
            "http://127.0.0.1:5432/",
            "http://8.8.8.8/", // public IPs too: the allowlist holds hostnames
        ] {
            let out = fetch(local_server_policy(), url);
            assert!(out.contains("not allowed from functions"), "{url}: {out}");
        }
        // Refused by deno's file fetch handler rather than the policy.
        let out = fetch(local_server_policy(), "file:///etc/passwd");
        assert!(out.starts_with("BLOCKED"), "{out}");
    }

    #[test]
    fn allowlisted_host_resolving_to_internal_ip_is_blocked() {
        // `localhost` is allowlisted but resolves to loopback.
        let port = redirect_server("/ok");
        let out = fetch(
            allow(&["localhost"]),
            &format!("http://localhost:{port}/ok"),
        );
        assert!(
            out.contains("'localhost' is not allowed from functions"),
            "{out}"
        );
    }

    #[test]
    fn redirects_are_checked() {
        let port = redirect_server("http://169.254.169.254/latest/meta-data/");
        assert_eq!(
            fetch(
                local_server_policy(),
                &format!("http://localhost:{port}/ok")
            ),
            "ALLOWED"
        );
        let out = fetch(local_server_policy(), &format!("http://localhost:{port}/r"));
        assert!(out.contains("'169.254.169.254' is not allowed"), "{out}");

        let port = redirect_server("http://not-allowlisted.example/");
        let out = fetch(local_server_policy(), &format!("http://localhost:{port}/r"));
        assert!(out.contains("allowed function hosts"), "{out}");
    }

    #[test]
    fn raw_network_ops_are_disabled_even_with_deno_global() {
        let port = redirect_server("http://169.254.169.254/");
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
            let out = run(
                local_server_policy(),
                &format!(
                    r#"export async function execute() {{
                        try {{ {call}; return "ALLOWED"; }} catch (e) {{ return e.message; }}
                    }}"#
                ),
            )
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
                let out = try_js(allow(&["example.com"]), &call);
                assert!(out.contains("Importing modules"), "{call}: {out}");
            }
        }
        let err = run(
            allow(&["example.com"]),
            "import x from 'https://example.com/m.js'; export function execute() {}",
        )
        .unwrap_err();
        assert!(err.contains("Importing modules"), "{err}");
    }

    #[test]
    #[ignore = "requires internet access"]
    fn allowlisted_public_fetch_works_and_dns_tricks_are_blocked() {
        assert_eq!(
            fetch(allow(&["example.com"]), "https://example.com/"),
            "ALLOWED"
        );
        // Allowlisted wildcard, but the names resolve to internal IPs.
        for url in ["http://169.254.169.254.nip.io/", "http://127.0.0.1.nip.io/"] {
            let out = fetch(allow(&["*.nip.io"]), url);
            assert!(
                out.contains("is not allowed from functions"),
                "{url}: {out}"
            );
            assert!(!out.contains("allowed function hosts"), "{url}: {out}");
        }
    }
}
