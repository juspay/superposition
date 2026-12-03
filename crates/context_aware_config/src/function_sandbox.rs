//! Sandbox for user-defined JS functions.
//!
//! Functions run in-process with the server, so without this they could reach
//! cloud metadata (`169.254.169.254`), loopback and internal services. The
//! sandbox keeps `fetch` to the public internet working and blocks the rest:
//!
//! - [`EgressPolicy`] decides which hosts/IPs are reachable. It is enforced on
//!   every `fetch` request and redirect hop ([`check_request`]) and again on
//!   the IPs a hostname resolves to ([`PolicyResolver`], defeats DNS tricks
//!   such as `169.254.169.254.nip.io` and rebinding).
//! - Raw socket / DNS / custom HTTP client ops (`Deno.connect`,
//!   `Deno.resolveDns`, `Deno.createHttpClient`, ...) are disabled in Rust
//!   ([`disable_raw_network_op`]), and the `Deno` global is removed
//!   ([`JS_SANDBOX_PRELUDE`]).
//! - Module imports are denied ([`DenyImports`]); rustyscript's loader would
//!   otherwise fetch URLs with its own HTTP client and read local files.

use std::{
    fmt::Debug,
    io,
    marker::PhantomData,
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

/// JS run before user code. Fails closed if `Deno` cannot be removed.
pub const JS_SANDBOX_PRELUDE: &str = r#"
delete globalThis.Deno;
if (typeof globalThis.Deno !== "undefined") {
    throw new Error("function sandbox: failed to remove Deno namespace");
}
"#;

/// Decides which network destinations functions may contact.
pub trait EgressPolicy: Debug + Send + Sync + 'static {
    fn allows_ip(ip: IpAddr) -> bool;

    /// `host` is lowercase, without brackets or a trailing dot.
    fn allows_hostname(host: &str) -> bool;

    /// Checks a URL host, which may be a hostname or an IP literal.
    fn allows_host(host: &str) -> bool {
        let host = host
            .trim_start_matches('[')
            .trim_end_matches(']')
            .trim_end_matches('.')
            .to_ascii_lowercase();
        match host.parse::<IpAddr>() {
            Ok(ip) => Self::allows_ip(ip),
            Err(_) => Self::allows_hostname(&host),
        }
    }
}

/// Default policy: public internet only.
#[derive(Debug)]
pub struct PublicInternetOnly;

/// Non-public and metadata ranges.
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

const BLOCKED_HOSTNAMES: &[&str] = &[
    "localhost",
    "metadata",
    "metadata.google.internal",
    "metadata.goog",
    "instance-data",
    "kubernetes.default",
];

const BLOCKED_HOST_SUFFIXES: &[&str] = &[
    ".localhost",
    ".internal",
    ".local",
    ".localdomain",
    ".svc",
    ".home.arpa",
];

impl EgressPolicy for PublicInternetOnly {
    fn allows_ip(ip: IpAddr) -> bool {
        let ip = embedded_ipv4(ip);
        !BLOCKED_NETS.iter().any(|net| net.contains(&ip))
    }

    fn allows_hostname(host: &str) -> bool {
        // Single-label names (`postgres`, `redis`) resolve via search domains.
        host.contains('.')
            && !BLOCKED_HOSTNAMES.contains(&host)
            && !BLOCKED_HOST_SUFFIXES.iter().any(|s| host.ends_with(s))
    }
}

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

/// Runtime options for running untrusted function code under policy `P`.
pub fn runtime_options<P: EgressPolicy>(timeout: Duration) -> RuntimeOptions {
    RuntimeOptions {
        timeout,
        extension_options: ExtensionOptions {
            web: WebOptions {
                request_builder_hook: Some(check_request::<P>),
                resolver: Resolver::custom(Arc::new(PolicyResolver::<P>(PhantomData))),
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

/// `fetch` request hook, called for every request and redirect hop. Needed
/// besides [`PolicyResolver`] because IP literals skip DNS resolution.
fn check_request<P: EgressPolicy>(
    req: &mut http::Request<ReqBody>,
) -> Result<(), JsErrorBox> {
    let uri = req.uri();
    let host = uri.host().unwrap_or_default();
    let is_http = matches!(uri.scheme_str(), Some("http" | "https"));
    if is_http && P::allows_host(host) {
        Ok(())
    } else {
        Err(JsErrorBox::type_error(denied(host)))
    }
}

/// `fetch` DNS resolver that refuses a hostname if any of its addresses is
/// disallowed.
#[derive(Debug)]
pub struct PolicyResolver<P>(PhantomData<P>);

impl<P: EgressPolicy> Resolve for PolicyResolver<P> {
    fn resolve(&self, name: Name) -> Resolving {
        let host = name.as_str().to_owned();
        Box::pin(async move {
            let addrs: Vec<_> = rustyscript::tokio::net::lookup_host((host.as_str(), 0))
                .await?
                .collect();
            if addrs.iter().all(|addr| P::allows_ip(addr.ip())) {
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

    /// Test policy that additionally allows loopback, for a local HTTP server.
    #[derive(Debug)]
    struct AllowLoopback;

    impl EgressPolicy for AllowLoopback {
        fn allows_ip(ip: IpAddr) -> bool {
            ip.is_loopback() || PublicInternetOnly::allows_ip(ip)
        }
        fn allows_hostname(host: &str) -> bool {
            PublicInternetOnly::allows_hostname(host)
        }
    }

    /// Loads `module` under policy `P` and returns `execute()`'s result, or
    /// the load error.
    fn run<P: EgressPolicy>(module: &str) -> Result<String, String> {
        let mut runtime = Runtime::new(runtime_options::<P>(Duration::from_secs(5)))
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
    fn try_js<P: EgressPolicy>(body: &str) -> String {
        run::<P>(&format!(
            r#"{JS_SANDBOX_PRELUDE}
            export async function execute() {{
                try {{ {body}; return "ALLOWED"; }}
                catch (e) {{ return "BLOCKED: " + e.message + " | " + e.cause?.message; }}
            }}"#
        ))
        .unwrap()
    }

    fn fetch<P: EgressPolicy>(url: &str) -> String {
        try_js::<P>(&format!("await fetch({url:?})"))
    }

    fn assert_fetch_blocked(url: &str) {
        let out = fetch::<PublicInternetOnly>(url);
        assert!(out.contains("not allowed from functions"), "{url}: {out}");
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
    fn policy_blocks_internal_and_allows_public() {
        let allowed = PublicInternetOnly::allows_host;
        for host in [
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
            "[::]",
            "[::1]",
            "[fd00:ec2::254]",
            "[fe80::1]",
            "[ff02::1]",
            "[::ffff:169.254.169.254]",
            "[::a9fe:a9fe]",
            "[64:ff9b::a9fe:a9fe]",
            "[2002:a9fe:a9fe::1]",
            "metadata.google.internal",
            "METADATA.GOOGLE.INTERNAL.",
            "metadata",
            "localhost",
            "foo.localhost",
            "kubernetes.default.svc",
            "postgres",
            "redis.default.svc.cluster.local",
            "",
        ] {
            assert!(!allowed(host), "{host} should be blocked");
        }
        for host in [
            "8.8.8.8",
            "172.32.0.1",
            "169.255.0.1",
            "168.63.129.17",
            "[2606:4700:4700::1111]",
            "[::ffff:8.8.8.8]",
            "[64:ff9b::808:808]",
            "example.com",
            "api.github.com",
        ] {
            assert!(allowed(host), "{host} should be allowed");
        }
    }

    #[test]
    fn fetch_to_internal_destinations_is_blocked() {
        for url in [
            "http://169.254.169.254/latest/meta-data/",
            "http://metadata.google.internal/computeMetadata/v1/",
            "http://[fd00:ec2::254]/",
            "http://2852039166/",          // decimal 169.254.169.254
            "http://0xa9fea9fe/",          // hex
            "http://0251.0376.0251.0376/", // octal
            "http://[::ffff:a9fe:a9fe]/",
            "http://169.254.169.254./",
            "http://localhost:8080/",
            "http://127.0.0.1:5432/",
            "http://postgres:5432/",
        ] {
            assert_fetch_blocked(url);
        }
        // Refused by deno's file fetch handler rather than the policy.
        let out = fetch::<PublicInternetOnly>("file:///etc/passwd");
        assert!(out.starts_with("BLOCKED"), "{out}");
    }

    #[test]
    fn redirect_to_metadata_is_blocked() {
        let port = redirect_server("http://169.254.169.254/latest/meta-data/");
        // The first hop is reachable, the redirect hop is not.
        assert_eq!(
            fetch::<AllowLoopback>(&format!("http://127.0.0.1:{port}/ok")),
            "ALLOWED"
        );
        let out = fetch::<AllowLoopback>(&format!("http://127.0.0.1:{port}/redirect"));
        assert!(out.contains("'169.254.169.254' is not allowed"), "{out}");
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
            // No prelude: `Deno` is still present.
            let out = run::<AllowLoopback>(&format!(
                r#"export async function execute() {{
                    try {{ {call}; return "ALLOWED"; }} catch (e) {{ return e.message; }}
                }}"#
            ))
            .unwrap();
            assert_eq!(out, "op is disabled", "{call}");
        }
    }

    #[test]
    fn prelude_removes_deno_and_keeps_web_apis() {
        let out = run::<PublicInternetOnly>(&format!(
            r#"{JS_SANDBOX_PRELUDE}
            export async function execute() {{
                await new Promise(r => setTimeout(r, 1));
                return [typeof Deno, typeof fetch, typeof URL, typeof TextEncoder].join();
            }}"#
        ))
        .unwrap();
        assert_eq!(out, "undefined,function,function,function");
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
                let out = try_js::<PublicInternetOnly>(&call);
                assert!(out.contains("Importing modules"), "{call}: {out}");
            }
        }
        let err = run::<PublicInternetOnly>(
            "import x from 'https://example.com/m.js'; export function execute() {}",
        )
        .unwrap_err();
        assert!(err.contains("Importing modules"), "{err}");
    }

    #[test]
    #[ignore = "requires internet access"]
    fn public_fetch_allowed_and_dns_tricks_blocked() {
        assert_eq!(
            fetch::<PublicInternetOnly>("https://example.com/"),
            "ALLOWED"
        );
        assert_fetch_blocked("http://169.254.169.254.nip.io/");
        assert_fetch_blocked("http://127.0.0.1.nip.io/");
    }
}
