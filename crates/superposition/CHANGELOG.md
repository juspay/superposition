# Changelog
All notable changes to this project will be documented in this file. See [conventional commits](https://www.conventionalcommits.org/) for commit guidelines.

- - -
## superposition-v0.1.2 - 2026-12-23
#### Bug Fixes
- **(superposition_types)** disable default actix-web features (#1215) - (6ecf5e7) - Rob Ede

- - -

## superposition-v0.1.1 - 2026-12-09
#### Bug Fixes
- **(redis)** use replicas in reads (#1204) - (61212be) - Datron
- request/response header logging in dev environment (#1202) - (8073b86) - Ayush Jain

- - -

## superposition-v0.1.0 - 2026-12-08
#### Bug Fixes
- **(UI)** Default redirection while using prefix (#794) - (75deabb) - Ayush Jain
- **(cohort)** Update cohort related restrictions (#740) - (f4f96dc) - Ayush Jain
- add superposition server to cog.toml (#1201) - (ee49fba) - Datron
- casbin org matching logic with glob (#1193) - (bf73140) - Ayush Jain
- prevent sqli injection through workspace parameters (#1187) - (05a5356) - Datron
- remove legacy client from rust sdk (#1181) - (396e449) - Ayush Jain
- kronos dev mode (#1133) - (e817f4f) - Ankit Kumar Mahato
- add separate kronos dispatch token (#1089) - (8e7bebd) - Ankit Kumar Mahato
- superposition_host (#1082) - (4b04dc1) - Ankit Kumar Mahato
- re-use x-request-id if sent in request (#992) - (4f57a97) - Datron
- extract org and workspace for cache friendly paths (#987) - (b0b460d) - Datron
- RemoteProvider cleanup (#932) - (6d09519) - Ayush Jain
- Add domain context to route (#934) - (acfe37e) - Ayush Jain
- added mandatory check in the delete handler (#900) - (5194bb5) - sauraww
- Spec for list exp and get config endpoints (#916) - (330279e) - Ayush Jain
- smithy and minor refactor (#862) - (fd427fe) - Ayush Jain
- exp and config partial apply (#831) - (0fceab3) - Ayush Jain
- compilation error in high-performance-mode and update build check (#834) - (8355849) - Ayush Jain
- workspace settings usage for change reason validation (#814) - (73fe5af) - Ayush Jain
- package.json (#811) - (1880d0a) - Ayush Jain
- Function payload structure (#804) - (b22c28f) - Ankit Kumar Mahato
- Modified validation and autocomplete functions (#732) - (3808aff) - Ankit Kumar Mahato
- update docker image (#767) - (9e00c4f) - Datron
- let number of workers come from env (#750) - (702b69f) - Datron
- Smithy fixes (#742) - (c942cb6) - Ayush Jain
- use log_level to decide req/resp logging - (4c401dc) - Natarajan Kannan
- use log_level to decide req/resp logging - (24e2545) - Natarajan Kannan
- Make host related ENVs non mandatory (#667) - (c1b697a) - Ayush Jain
- Use workspace superposition_types in frontend crate (#650) - (613abce) - Ayush Jain
- Frontend formatting - (92a5835) - ayush.jain@juspay.in
- custom headers parsing for webhook (#506) - (04133a2) - Ankit Kumar Mahato
- webhook implementation (#503) - (1ffd6eb) - Ankit Kumar Mahato
- Fixed clippy warnings - (88bbfe9) - ShreyBana
- tenant config - (416f066) - Ankit Kumar Mahato
- Resolving general pending issues (#375) - (d3e2e34) - Ayush Jain
- Fixed update w/ accurate verbage. - (82e7466) - Shrey Bana
- resolved comments - (09ea160) - Shubhranshu Sanjeev
- workspace template SQL and workspace update handler - (fb68d3b) - Kartik
- experiment handlers to send org_id - (571f201) - Kartik
- read from workspaces table when showing the dropdown - (1594218) - Kartik
- Redirect to workspaces after selecting org_id in local - (1ed5a3f) - ayush.jain@juspay.in
- webhook kms decrypt auth key (#332) - (09ebc29) - Ankit Kumar Mahato
- fixed and improved webhooks (#283) - (4864849) - Ankit Kumar Mahato
- locust files - (2a1e4fe) - Kartik
- Dependency pruning (#250) - (8b68900) - Ayush Jain
- optimised wasm file size (#222) - (a044706) - sauraww
- changing aws kms library to aws-sdk-kms to rusto (#203) - (a455f93) - namit goel
- newtypes for entity fields (#199) - (49562b7) - PRATIK MISHRA
- jsonschema for dimension and remove default_config's jsonsschema check (#197) - (89a23af) - PRATIK MISHRA
- unify actions column for default_config and custom_types - (bdcc902) - Kartik
#### Build system
- setup msrv and edition consistently in all Cargo.toml (#706) - (8c6e51a) - Natarajan Kannan
#### Features
- **(observability)** OpenTelemetry golden-signals middleware (#998) - (bbce801) - Natarajan Kannan
- **(redis)** support read replicas and command timeouts (#1195) - (ea61373) - Datron
- dummy commit (#1200) - (bb7b227) - Datron
- headless superposition build via HEADLESS_SUPERPOSITION (#1163) - (8e1d6e4) - Datron
- add workspace-defined metric selections with cleanups (#1145) - (948faaa) - Ayush Jain
- add GCP Cloud KMS and OpenBao/Vault as pluggable KMS backends (#1142) - (476b461) - Harshvardhan Bahukhandi
- extend workspace lock to CAC write entities (#1069) - (dc5c98f) - sauraww
- add ignore-prefix filter for resolve api (#1115) - (889de8d) - sauraww
- kronos implementation (#1001) - (417a557) - Ankit Kumar Mahato
- dynamic log level capabilities (#1030) - (680f07d) - Datron
- add breadcrumbs and superposition platform links (#970) - (e937add) - Datron
- Add workspace locking using lease metadata inside workspace to serialize write operations (#817) - (83dac07) - Natarajan Kannan
- move from nodeJS to rustyscript (#840) - (a3ede33) - Datron
- Add casbin as AuthZ provider option (#908) - (29dcef7) - Ayush Jain
- introduce redis for caching configurations (#797) - (e1ca4f6) - Datron
- added ConfigChanged webhook event for config mutation notifications (#877) - (07cea38) - sauraww
- add toml parsing to superposition_core (#796) - (512da7b) - Natarajan Kannan
- better logging for API services (#842) - (453b3fa) - Datron
- secrets support for functions/webhooks (#773) - (2d99a0a) - sauraww
- AuthZ setup (#543) - (08b03e0) - Ayush Jain
- full fledged evaluation endpoint (#760) - (332fc78) - Ankit Kumar Mahato
- added variables (#741) - (fb51c6a) - sauraww
- Move jsonlogic behind compile time flag - (328671c) - ayush.jain@juspay.in
- simplify workspace migration with an API endpoint (#585) - (0f58aed) - Datron
- control population - (aa9d23d) - Ankit.Mahato
- publish rust libraries through crates.io - (8b62d45) - datron
- Extend A tag usage, wasm download related changes - (f27efd4) - ayush.jain@juspay.in
- Rust Version Bump + Uniffi + Java OpenFeature SDK (#553) - (1aba4b4) - ShreyBana
- experiment group integration (#526) - (73d0950) - Ankit Kumar Mahato
- Workspace setting for allowing experiment self approval (#552) - (472f03e) - Ayush Jain
- add experiment groups API - (c09cef1) - Kartik
- set config version (#512) - (bc662bd) - PRATIK MISHRA
- Metrics initial setup - (530586d) - ayush.jain@juspay.in
- add strict mode support for workspaces (#470) - (63e17f8) - Datron
- webhook cruds (#313) - (292689e) - Ankit Kumar Mahato
- Paginate Context overrides page (#457) - (72a74b1) - Ayush Jain
- smithy models - (2958cce) - PRATIK MISHRA
- auth path prefix support and org_user authentication - (919de10) - ayush.jain@juspay.in
- Redirect to workspaces after selecting org_id - (2cafa61) - ayush.jain@juspay.in
- workspace-ui - (4ccd9c6) - Ankit.Mahato
- added workspaces table and workspace management APIs - (5910f3e) - Kartik
- added schema and crl apis for organisation (#322) - (c333f3a) - sauraww
- Add auth via OAUTH2 (#321) - (f5092f8) - Ayush Jain
- Renaming - (e987e40) - ayush.jain@juspay.in
- Webhook trigger for experiments (#265) - (585ee1e) - Ankit Kumar Mahato
- add high performance mode with redis - (adc2712) - Kartik
- Tenant specific config support via .cac.toml (#246) - (ffc247e) - Ayush Jain
- Mandatory dimensions feature (#173) - (8d95a30) - Ankit Kumar Mahato
- monaco as a component (#184) - (5233f1a) - Datron
- add custom types API endpoints - (c63192d) - Kartik
- snapshot changes - apis - (69588f6) - Pratik Mishra
#### Miscellaneous Chores
- **(logs)** enable access log for each actix request (#584) - (5928cb2) - Natarajan Kannan
- **(smithy)** Add improvements (#717) - (15c3556) - Ayush Jain
- email consistency across the repo (#891) - (01372a3) - Ayush Jain
- deprecate jsonlogic context (#827) - (1236863) - Ayush Jain
- Flake update (#775) - (4a2eaa2) - Datron
- remove re-orders and keep rest of code intact - (e2e44b2) - Natarajan Kannan
- remove default call for unit struct - (29206fb) - Natarajan Kannan
- address review comments and PR check issues - (4b7af6e) - Natarajan Kannan
- add request/response middleware - (502fbfe) - Natarajan Kannan
- Rename auth to auth_n (#542) - (fbf4e1a) - Ayush Jain
- Remove dead code (#536) - (621b516) - Ayush Jain
- add example app and release scripts - (41073fc) - Kartik
- address some clippy lints (#85) - (001b8d4) - Sanchith Hegde
- simplify module structure and follow Rust 2018 edition module naming convention (#86) - (403ea59) - Sanchith Hegde
#### Refactoring
- remove unnecessary clone from eval logic (#857) - (41c7a5d) - Ayush Jain
- OrgId, WorkspaceId, SchemaName cleanup and refactor (#379) - (470ab48) - Ayush Jain
- workspace ui & form (#373) - (9dca3aa) - Shubhranshu Sanjeev

- - -

## v0.45.0 - 2026-12-08
#### Bug Fixes
- add cache control headers for all routes (#68) - (3666bd8) - PRATIK MISHRA
- for the first page redirect to default config page - (361054b) - ankit.mahato
- resolve page failing when any type other than string is used (#21) - (f496634) - Datron
#### Features
- ready for open source! - (f48db35) - Kartik
#### Miscellaneous Chores
- open source superposition - (b85a0a8) - Kartik

- - -

Changelog generated by [cocogitto](https://github.com/cocogitto/cocogitto).