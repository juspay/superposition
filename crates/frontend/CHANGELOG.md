# Changelog
All notable changes to this project will be documented in this file. See [conventional commits](https://www.conventionalcommits.org/) for commit guidelines.

- - -
## frontend-v0.59.1 - 2026-12-23
#### Bug Fixes
- **(db)** add event_log partitions for 2027 and 2028 (#1219) - (c5d3645) - sauraww

- - -

## frontend-v0.59.0 - 2026-11-19
#### Features
- support search, filtering and grouping for list default configs (#879) - (2e85645) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.118.2 [skip ci] - (c926c91) - Superposition Bot
- pin versions across all usages (#1183) - (6002d60) - Ayush Jain
- update smithy version (#1077) - (04207ff) - Ayush Jain

- - -

## frontend-v0.58.2 - 2026-10-13
#### Bug Fixes
- support anyOf/type-less JSON schemas in key/config creation UI (#1152) - (86ecf23) - Natarajan Kannan
#### Miscellaneous Chores
- **(version)** v0.118.1 [skip ci] - (65ef921) - Superposition Bot

- - -

## frontend-v0.58.1 - 2026-09-16
#### Bug Fixes
- workspaces page hydration panic (MetricsForm SSR/CSR id drift) (#1148) - (a79d326) - Natarajan Kannan
#### Miscellaneous Chores
- **(version)** v0.118.0 [skip ci] - (9f8783d) - Superposition Bot

- - -

## frontend-v0.58.0 - 2026-09-05
#### Features
- add workspace-defined metric selections with cleanups (#1145) - (948faaa) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.117.0 [skip ci] - (ff782ff) - Superposition Bot

- - -

## frontend-v0.57.0 - 2026-08-13
#### Features
- added retry functionality in frontend (#1121) - (9650063) - sauraww
#### Miscellaneous Chores
- **(version)** v0.115.5 [skip ci] - (3cffb2b) - Superposition Bot

- - -

## frontend-v0.56.2 - 2026-07-17
#### Bug Fixes
- fmt (#1092) - (b71e629) - Ankit Kumar Mahato
#### Miscellaneous Chores
- **(version)** v0.115.2 [skip ci] - (6cdf263) - Superposition Bot

- - -

## frontend-v0.56.1 - 2026-07-07
#### Bug Fixes
- treat same-value experiment ramp as a no-op instead of a 400 (#1080) - (9de7878) - Avinash
#### Miscellaneous Chores
- **(version)** v0.115.0 [skip ci] - (d07f1da) - Superposition Bot

- - -

## frontend-v0.56.0 - 2026-07-02
#### Features
- kronos implementation (#1001) - (417a557) - Ankit Kumar Mahato
#### Miscellaneous Chores
- **(version)** v0.111.0 [skip ci] - (d78c5d3) - Superposition Bot

- - -

## frontend-v0.55.0 - 2026-06-08
#### Features
- Move create, edit, clone and view overrides into a new page (#974) - (a7f074d) - Datron
#### Miscellaneous Chores
- **(version)** v0.110.0 [skip ci] - (2d7f9a5) - Superposition Bot

- - -

## frontend-v0.54.0 - 2026-05-24
#### Features
- support json query filters for audit tables (#1013) - (dddd1c6) - sauraww
#### Miscellaneous Chores
- **(version)** v0.107.0 [skip ci] - (f5121d8) - Superposition Bot

- - -

## frontend-v0.53.0 - 2026-05-12
#### Features
- add breadcrumbs and superposition platform links (#970) - (e937add) - Datron
#### Miscellaneous Chores
- **(version)** v0.105.0 [skip ci] - (972948b) - Superposition Bot

- - -

## frontend-v0.52.0 - 2026-04-27
#### Bug Fixes
- New provider spec for python (#951) - (22078fc) - Ayush Jain
#### Features
- move from nodeJS to rustyscript (#840) - (a3ede33) - Datron
- add diff highlighting to changelog confirmation popup (#954) - (80cff1e) - Ankit Kumar Mahato
#### Miscellaneous Chores
- **(version)** v0.102.0 [skip ci] - (9f610ad) - Superposition Bot

- - -

## frontend-v0.51.1 - 2026-03-25
#### Bug Fixes
- Spec for list exp and get config endpoints (#916) - (330279e) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.100.0 [skip ci] - (d7cc300) - Superposition Bot

- - -

## frontend-v0.51.0 - 2026-03-17
#### Features
- **(authz)** ABAC for default_config, context and experiment (#910) - (453266d) - Ayush Jain
- Support trigger reason for context validation (#913) - (eb00e04) - Ayush Jain
- Add casbin as AuthZ provider option (#908) - (29dcef7) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.99.0 [skip ci] - (ce74bf1) - Superposition Bot

- - -

## frontend-v0.50.0 - 2026-02-18
#### Bug Fixes
- **(UI)** Improve query params auto-updation behaviour (#866) - (54eafba) - Ayush Jain
#### Features
- **(UI)** allow variant ids as array for resolve/filter (#835) - (d6fc574) - Ayush Jain
- **(UI)** Standalone page for create and edit default config key (#853) - (6683d9b) - Ayush Jain
- add toml parsing to superposition_core (#796) - (512da7b) - Natarajan Kannan
#### Miscellaneous Chores
- **(version)** v0.98.0 [skip ci] - (c1e4625) - Superposition Bot

- - -

## frontend-v0.49.0 - 2026-02-09
#### Bug Fixes
- **(UI)** move secrets related admin actions behind param (#863) - (91104d6) - Ayush Jain
- **(UI)** Minor enchancements and sercets related fixes (#854) - (96fdcc7) - Ayush Jain
- smithy and minor refactor (#862) - (fd427fe) - Ayush Jain
#### Build system
- setup msrv and edition consistently in all Cargo.toml (#706) - (8c6e51a) - Natarajan Kannan
#### Features
- secrets support for functions/webhooks (#773) - (2d99a0a) - sauraww
#### Miscellaneous Chores
- **(version)** v0.97.1 [skip ci] - (578b46e) - Superposition Bot
#### Refactoring
- **(frontend)** Convert all Leptos component function names to PascalCase (#822) - (8e5abf5) - Natarajan Kannan

- - -

## frontend-v0.48.1 - 2026-01-21
#### Bug Fixes
- **(UI)** Cohort enum update behaviour (#836) - (f7da361) - Ayush Jain
- function attachment logic for dimension and default config (#832) - (c950770) - Ayush Jain
- workspace settings usage for change reason validation (#814) - (73fe5af) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.97.0 [skip ci] - (23c354d) - Superposition Bot
- deprecate jsonlogic context (#827) - (1236863) - Ayush Jain

- - -

## frontend-v0.48.0 - 2026-01-07
#### Features
- **(UI)** use browser locale time (#815) - (450b010) - Ayush Jain
- AuthZ setup (#543) - (08b03e0) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.96.0 [skip ci] - (e0ea254) - Superposition Bot
#### Refactoring
- **(frontend)** Rename tenant to workspace (#816) - (e7a0eda) - Ayush Jain

- - -

## frontend-v0.47.2 - 2025-12-27
#### Bug Fixes
- Function payload structure (#804) - (b22c28f) - Ankit Kumar Mahato
- functions changes (#785) - (efab6a8) - Ankit Kumar Mahato
- Function editor page (#779) - (b885d35) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.95.2 [skip ci] - (55f72ef) - Superposition Bot

- - -

## frontend-v0.47.1 - 2025-12-11
#### Bug Fixes
- Modified validation and autocomplete functions (#732) - (3808aff) - Ankit Kumar Mahato
#### Miscellaneous Chores
- **(version)** v0.95.0 [skip ci] - (b2a9dd2) - Superposition Bot
- Flake update (#775) - (4a2eaa2) - Datron

- - -

## frontend-v0.47.0 - 2025-11-27
#### Features
- added variables (#741) - (fb51c6a) - sauraww
#### Miscellaneous Chores
- **(version)** v0.94.3 [skip ci] - (537ca09) - Superposition Bot

- - -

## frontend-v0.46.3 - 2025-11-19
#### Bug Fixes
- fetch orgs in FE and support redirect to requested url from keycloak (#752) - (8293a27) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.93.2 [skip ci] - (49705df) - Superposition Bot

- - -

## frontend-v0.46.2 - 2025-11-07
#### Bug Fixes
- **(cohort)** Update cohort related restrictions (#740) - (f4f96dc) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.93.1 [skip ci] - (c7b9df1) - Superposition Bot

- - -

## frontend-v0.46.1 - 2025-11-05
#### Bug Fixes
- Smithy fixes (#742) - (c942cb6) - Ayush Jain
- Read orgs from db in no_auth (#739) - (f3318d3) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.93.0 [skip ci] - (e13da8c) - Superposition Bot

- - -

## frontend-v0.46.0 - 2025-11-04
#### Features
- **(frontend)** better UI for cohort schema (#724) - (fbc7bc0) - Ayush Jain
- Support multi value query params as repeated keys (#737) - (f267ff5) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.92.0 [skip ci] - (30c3eea) - Superposition Bot

- - -

## frontend-v0.45.0 - 2025-10-23
#### Features
- **(audit-log)** add UI for Audit Log API (#594) - (1288eac) - Natarajan Kannan
#### Miscellaneous Chores
- **(smithy)** Add improvements (#717) - (15c3556) - Ayush Jain
- **(version)** v0.91.1 [skip ci] - (1018c17) - Superposition Bot

- - -

## frontend-v0.44.1 - 2025-09-30
#### Bug Fixes
- **(cohorts)** eval logic and update providers (#715) - (e99aa25) - Ayush Jain
- use dimension prefix for context in get and resolve config (#713) - (f9df4d7) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.91.0 [skip ci] - (87c956e) - Superposition Bot

- - -

## frontend-v0.44.0 - 2025-09-25
#### Features
- Cohort resolution (#712) - (21bbf39) - Ankit Kumar Mahato
- introduce cohort dimensions (#709) - (dea0d81) - Datron
#### Miscellaneous Chores
- **(version)** v0.90.0 [skip ci] - (c98c27f) - Superposition Bot

- - -

## frontend-v0.43.0 - 2025-09-16
#### Features
- Exact match option for context and experiment filter (#700) - (0944a86) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.89.0 [skip ci] - (d68f44e) - Superposition Bot

- - -

## frontend-v0.42.0 - 2025-09-09
#### Bug Fixes
- Snapshot page and apis - (36fd9b6) - ayush.jain@juspay.in
- UX Improvements - (1c03605) - ayush.jain@juspay.in
- Make host related ENVs non mandatory (#667) - (c1b697a) - Ayush Jain
#### Features
- Add option to fetch global experiments only (#691) - (c65dd9a) - Ayush Jain
- Add QueryString proc_macro_derive (#656) - (30b4584) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.88.1 [skip ci] - (09863b1) - Superposition Bot
#### Refactoring
- Context Form page - (7672b04) - ayush.jain@juspay.in

- - -

## frontend-v0.41.1 - 2025-08-22
#### Bug Fixes
- Base url used for redirection in organisation list page (#673) - (b7fcaf4) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.88.0 [skip ci] - (e23bb63) - Superposition Bot

- - -

## frontend-v0.41.0 - 2025-08-19
#### Features
- Move jsonlogic behind compile time flag - (328671c) - ayush.jain@juspay.in
#### Miscellaneous Chores
- **(version)** v0.86.0 [skip ci] - (f11fc97) - Superposition Bot

- - -

## frontend-v0.40.0 - 2025-08-12
#### Bug Fixes
- Dependent dimensions UI while creating context in strict mode - (7b527fd) - ayush.jain@juspay.in
#### Features
- control population - (aa9d23d) - Ankit.Mahato
#### Miscellaneous Chores
- **(version)** v0.85.1 [skip ci] - (ab6070f) - Superposition Bot

- - -

## frontend-v0.39.1 - 2025-08-08
#### Bug Fixes
- Use workspace superposition_types in frontend crate (#650) - (613abce) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.83.0 [skip ci] - (2e2d48c) - Superposition Bot

- - -

## frontend-v0.39.0 - 2025-08-04
#### Features
- publish rust libraries through crates.io - (8b62d45) - datron

- - -

## frontend-v0.36.1 - 2025-07-31
#### Bug Fixes
- View detailed default config UX (#630) - (2f6a6a8) - Ayush Jain

- - -

## frontend-v0.36.0 - 2025-07-30
#### Features
- experiment bucketing - (274afdf) - Ankit.Mahato

- - -

## frontend-v0.35.0 - 2025-07-28
#### Features
- Standalone page for dimensions, default-configs, type-templates, webhooks (#614) - (f2f7d1a) - Ayush Jain

- - -

## frontend-v0.34.1 - 2025-07-24
#### Bug Fixes
- Change log related UX issues (#620) - (d888894) - Ayush Jain
- Dimension api types unification (#609) - (65e64a6) - Ayush Jain

- - -

## frontend-v0.34.0 - 2025-07-18
#### Bug Fixes
- docusaurus - (74222bf) - ayush.jain@juspay.in
#### Features
- Extend A tag usage, wasm download related changes - (f27efd4) - ayush.jain@juspay.in
- Side nav collapsible and layout changes - (e87341d) - ayush.jain@juspay.in
#### Miscellaneous Chores
- Combine discard form with action form - (2fffe80) - ayush.jain@juspay.in

- - -

## frontend-v0.33.0 - 2025-07-10
#### Bug Fixes
- Revive Function Page UI - (6e77ed5) - ayush.jain@juspay.in
- Default Config schema custom option - (4d17273) - ayush.jain@juspay.in
- Experiment list group id filter - (588e469) - ayush.jain@juspay.in
- Strict Mode use == instead of IS - (aefc504) - ayush.jain@juspay.in
- Change page layout - (35d6400) - ayush.jain@juspay.in
- Forn fixes - (b63b288) - ayush.jain@juspay.in
- Improve compare page UI - (dd2a560) - ayush.jain@juspay.in
- Redirect url behaviour with prefix (#581) - (b64ea2a) - Ayush Jain
- remove warnings from wasm-bindgen-macro (#578) - (de2e5ad) - Datron
#### Features
- Add change log popup for override, default-config, dimension, type-template, webhook and experiment changes (#532) - (aeb1bf3) - Ayush Jain

- - -

## frontend-v0.32.0 - 2025-07-03
#### Bug Fixes
- Show filters in all pages - (8ba1619) - ayush.jain@juspay.in
- Show experiment filters - (a6a0e7e) - ayush.jain@juspay.in
- Table consistency across pages - (05993cb) - ayush.jain@juspay.in
- Table header UI - (6831986) - ayush.jain@juspay.in
- Make forms look consistent - (024478d) - ayush.jain@juspay.in
- Change is operator to == in strict mode - (d09baf5) - ayush.jain@juspay.in
- Experiment filter status colour - (f68c92b) - ayush.jain@juspay.in
- Navigation via anchor - (eec8019) - ayush.jain@juspay.in
- Frontend formatting - (92a5835) - ayush.jain@juspay.in
- Sidenav height issue - (4a53ccb) - ayush.jain@juspay.in
- Remove font-mono - (c1c720d) - ayush.jain@juspay.in
- Experiment page pagination reset - (0563a43) - ayush.jain@juspay.in
- Override page infinite reload - (270b8ad) - ayush.jain@juspay.in
- Default Config page UX issues - (939505e) - ayush.jain@juspay.in
- Resolve page load (#556) - (f76d0ff) - Ayush Jain
#### Features
- Add input option in pagination - (7c0496a) - ayush.jain@juspay.in
- added a CRUD for experiment groups (#540) - (6eedef2) - Datron
- Rust Version Bump + Uniffi + Java OpenFeature SDK (#553) - (1aba4b4) - ShreyBana
- experiment group integration (#526) - (73d0950) - Ankit Kumar Mahato
- Workspace setting for allowing experiment self approval (#552) - (472f03e) - Ayush Jain
#### Miscellaneous Chores
- introduce docusaurus - (ff9b76d) - Kartik

- - -

## frontend-v0.31.0 - 2025-06-23
#### Bug Fixes
- Show context filters (#531) - (a0ad626) - Ayush Jain
- Function name prefill issue (#529) - (9e91d4f) - Ayush Jain
- Fix UI issues (#521) - (5df9aaa) - Ayush Jain
#### Features
- set config version (#512) - (bc662bd) - PRATIK MISHRA
- add support for predicting inputs in forms - (fc4e63c) - Kartik
- add support to link autocomplete functions to default configs - (e6f5ffa) - Kartik
- add support to link autocomplete functions to dimensions - (ae6bbaa) - Kartik

- - -

## frontend-v0.30.0 - 2025-05-22
#### Bug Fixes
- Fixing usage of default (#518) - (bc936a7) - vraghunandhan
- Override update/clone/experiment after key filter (#516) - (43cd292) - Ayush Jain
#### Features
- Frontend changes for delete experiment (#511) - (792c4cd) - Ayush Jain

- - -

## frontend-v0.29.0 - 2025-05-16
#### Bug Fixes
- String splice in table component (#507) - (2950f3d) - Ayush Jain
#### Features
- delete overrides by experiment (#500) - (51a20e3) - PRATIK MISHRA
- add pause experiment (#509) - (36defc9) - Ankit Kumar Mahato

- - -

## frontend-v0.28.0 - 2025-05-12
#### Features
- Metrics initial setup - (530586d) - ayush.jain@juspay.in

- - -

## frontend-v0.27.0 - 2025-05-09
#### Bug Fixes
- webhook implementation (#503) - (1ffd6eb) - Ankit Kumar Mahato
- table key overflow issue (#502) - (049fd00) - Ayush Jain
- Make last_modified non-mandatory in experiments/list and fix UI behaviour - (507d716) - ayush.jain@juspay.in
#### Features
- introduce compare UI (#495) - (dff7e2c) - Datron
- DefaultConfig type unification and conclude/exp contract fix (#497) - (395e6eb) - Ayush Jain
- webhooks ui - (e0257dc) - Ankit.Mahato
- added conclude changeform , change_reason propogation to overrides , fixed context move (#499) - (dea0626) - sauraww
- Update override using context id - (6c2543d) - Ayush Jain
- added info modal and change form for description and change reason (#437) - (4352eb3) - sauraww
- add strict mode support for workspaces (#470) - (63e17f8) - Datron
- add support to link autocomplete functions to dimensions - (2d5540c) - Kartik

- - -

## frontend-v0.26.1 - 2025-04-29
#### Bug Fixes
- Page reset issue in frontend (#491) - (b9a0659) - Ayush Jain
- Empty check for keys of struct - (8d3b709) - ayush.jain@juspay.in
- Auto query reader for service prefix (#487) - (534958c) - Ayush Jain

- - -

## frontend-v0.26.0 - 2025-04-24
#### Bug Fixes
- Update experiment restrictions and default value of sort_by (#485) - (f7542f4) - Ayush Jain
- set a sensible min for experiments date filter - (581bff4) - Kartik
#### Features
- Add Pagination Params to frontend url (#476) - (9ba464b) - Ayush Jain
- Paginate Context overrides page (#457) - (72a74b1) - Ayush Jain

- - -

## frontend-v0.25.0 - 2025-04-17
#### Bug Fixes
- executing set_timeout only on wasm32 targets - (005b7c2) - Shubhranshu Sanjeev
#### Features
- Add dimension form support for dependent dimensions - (3929049) - Ankit.Mahato
- dependent-dimensions-ui - (8b87186) - Ankit.Mahato
- smithy models - (2958cce) - PRATIK MISHRA
- Add types for experiment apis in superposition_types - (219a2eb) - Ayush Jain

- - -

## frontend-v0.24.0 - 2025-04-03
#### Bug Fixes
- Create experiment - (34b80cc) - ayush.jain@juspay.in
#### Features
- add autocomplete functions - (1f39003) - Kartik

- - -

## frontend-v0.23.0 - 2025-03-26
#### Bug Fixes
- removing `and` block if context is empty - (dfd5cc2) - Shubhranshu Sanjeev
- Default value for dimensions while using in operator - (08614ad) - ayush.jain@juspay.in
#### Features
- experiment filters in UI - (d4604e4) - Kartik
- Create Experiments From Overrides - (25617d7) - yuvrajjsingh0

- - -

## frontend-v0.22.0 - 2025-03-10
#### Bug Fixes
- z-index of delete modal - (7daded3) - ayush.jain@juspay.in
- Params being sent in resolve page (#435) - (2bdcb2a) - Ayush Jain
- horizontal scroll - (5eaa6b9) - Ankit Kumar Mahato
#### Features
- add key filter for default config - (d29bc18) - Datron
- Added support for completions in monaco editor. - (b840133) - Shrey Bana

- - -

## frontend-v0.21.1 - 2025-02-28
#### Bug Fixes
- optimize db query for update (#390) - (258933f) - PRATIK MISHRA
- removed err as a default value for schema type and enum variants - (3a01314) - Shubhranshu Sanjeev
- Fixed clippy warnings - (88bbfe9) - ShreyBana
- Disable monaco edit on override update (#425) - (1037d3e) - Ayush Jain

- - -

## frontend-v0.21.0 - 2025-02-14
#### Bug Fixes
- Update experiments page - (d0c8d4e) - ayush.jain@juspay.in
- show delete modal for delete actions and remove duplicate form fields - (699d504) - Kartik
- update rust-monaco version (#411) - (47c0fc6) - Datron
- using schema_name in redis key - (e910b8f) - Kartik
- workspace dropdown and UI misalignment (#408) - (82dde7f) - Datron
- function page alignment (#405) - (8959077) - Datron
- prefix grouping was not redirecting to the correct URL - (7da15c3) - Kartik
#### Features
- Discard experiment - (42ac967) - ayush.jain@juspay.in

- - -

## frontend-v0.20.0 - 2025-01-23
#### Bug Fixes
- Add success alerts and remove divider - (2387b75) - Ankit.Mahato
- Resolving general pending issues (#375) - (d3e2e34) - Ayush Jain
- set toggle length and default monaco strings - (1b30494) - Kartik
- resolved comments - (09ea160) - Shubhranshu Sanjeev
- revert experiment list pagination bug - (df94849) - Kartik
- experiment handlers to send org_id - (571f201) - Kartik
- read from workspaces table when showing the dropdown - (1594218) - Kartik
- Formatting - (c68d5fb) - ayush.jain@juspay.in
- update Tenant and org in all frontend pages - (396b02b) - Kartik
- added missing returning DSLs - (c6735b3) - Shubhranshu Sanjeev
- JSONSchema generated forms for contexts - (839abe6) - Shubhranshu Sanjeev
#### Features
- auth path prefix support and org_user authentication - (919de10) - ayush.jain@juspay.in
- update UI to accept org ID - (0db5577) - Kartik
- workspace-ui - (4ccd9c6) - Ankit.Mahato
- added description and comment (#284) - (4e0006c) - sauraww
- JsonLogic algebraic representation - (1ac1a5b) - Shubhranshu Sanjeev
- Add auth via OAUTH2 (#321) - (f5092f8) - Ayush Jain
- Use Common db model types in frontend (#291) - (e68782d) - Ayush Jain
- added update api for default config (#310) - (e6ca4de) - sauraww
#### Refactoring
- workspace ui & form (#373) - (9dca3aa) - Shubhranshu Sanjeev
- merge cac and experimentation schemas - (51367a6) - Kartik

- - -

## frontend-v0.19.1 - 2025-01-22
#### Bug Fixes
- webhook ui failure handling - (7f1b273) - Ankit.Mahato

- - -

## frontend-v0.19.0 - 2025-01-06
#### Bug Fixes
- Experiment create config list (#324) - (28e3b7c) - Ayush Jain
#### Features
- Replace priority with position (#299) - (61e052a) - PRATIK MISHRA
- search and sort experiments - (95b87c5) - Datron
#### Refactoring
- make default config page's code more clean and use the Input component (#278) - (5b8410e) - Datron

- - -

## frontend-v0.18.1 - 2024-11-22
#### Bug Fixes
- mandatory dimension UI - (eee9165) - Ankit Mahato

- - -

## frontend-v0.18.0 - 2024-11-20
#### Bug Fixes
- properly parsing numbers that are strings - (331b793) - Kartik
- Add pagination to list APIs (#209) - (c155bb0) - Ankit Kumar Mahato
- Override dimension input for in operator (#274) - (1117ef2) - Ayush Jain
#### Features
- update inputs in default config - (3f59418) - Kartik
- use new input type for json schema inputs as well - (e7075be) - Kartik

- - -

## frontend-v0.17.0 - 2024-10-23
#### Bug Fixes
- added base for single config version page - (160070a) - Saurav Suman
#### Features
- Search contexts by dimension values (#264) - (12743af) - Ayush Jain
- add high performance mode with redis - (adc2712) - Kartik

- - -

## frontend-v0.16.0 - 2024-10-17
#### Bug Fixes
- using HtmlDisplay trait to show json in html (#245) - (2860245) - Shubhranshu Sanjeev
#### Features
- added config-versions UI (#249) - (f3e946a) - sauraww

- - -

## frontend-v0.15.2 - 2024-09-30
#### Bug Fixes
- Dependency pruning (#250) - (8b68900) - Ayush Jain
- case-insensitive dropdown search - (e571480) - Shubhranshu Sanjeev
- Frontend related issues and warnings (#243) - (1a54fd2) - Ayush Jain
- SideNav initial hydration delay issue (#239) - (0667967) - Ayush Jain
- temp fix for override clone operation (#236) - (606099a) - Shubhranshu Sanjeev

- - -

## frontend-v0.15.1 - 2024-09-09
#### Bug Fixes
- using ExperimentResponse type for single experiment get response - (2906966) - Shubhranshu Sanjeev

- - -

## frontend-v0.15.0 - 2024-09-06
#### Bug Fixes
- removed edit option for experiment contexts (#229) - (a9b01a6) - Shubhranshu Sanjeev
- display unsupported operators in overrides UI and enhance context_form (#217) - (c615b77) - sauraww
- resolved comments - (527e698) - Shubhranshu Sanjeev
- removed horizontal arrangement of conditions and overrides - (a8f8d75) - Shubhranshu Sanjeev
- preveting multiple event handler register - (b510756) - Shubhranshu Sanjeev
- horizontal scroll for big conditions - (0be0c60) - Shubhranshu Sanjeev
- override-page-empty-prompt-text (#216) - (1adf631) - PRATIK MISHRA
#### Features
- add button loader when network requests are in progress - (acef03c) - Kartik
- JsonSchema generated forms (#221) - (3c02248) - Shubhranshu Sanjeev
- delete dimension api and ui (#213) - (01cdc18) - PRATIK MISHRA

- - -

## frontend-v0.14.0 - 2024-08-14
#### Bug Fixes
- dropdown search (#202) - (f78ddbc) - Ankit Kumar Mahato
#### Features
- Mandatory dimensions feature (#173) - (8d95a30) - Ankit Kumar Mahato

- - -

## frontend-v0.13.0 - 2024-08-08
#### Bug Fixes
- out-of-sync TemplateType struct (#201) - (68d9204) - Shubhranshu Sanjeev
- resolve page issue (#180) - (73b5dbc) - Ankit Kumar Mahato
- remove process, filter env variables (#174) - (710c69d) - PRATIK MISHRA
#### Features
- monaco as a component (#184) - (5233f1a) - Datron

- - -

## frontend-v0.12.1 - 2024-07-17
#### Bug Fixes
- Improve form inputs - (ebd2f57) - Ankit Mahato

- - -

## frontend-v0.12.0 - 2024-07-11
#### Bug Fixes
- modify the default dropdown message for types during edits - (08b4de5) - Kartik
- remove null from type template form when no input is provided - (f0d2990) - Kartik
- Fix context parsing (#145) - (cdd6607) - Ankit Kumar Mahato
#### Features
- added delete override modal (#130) - (a3d498e) - sauraww

- - -

## frontend-v0.11.3 - 2024-07-01
#### Bug Fixes
- handled parsing for multiple possible types (#134) - (9518737) - Shubhranshu Sanjeev

- - -

## frontend-v0.11.2 - 2024-06-27
#### Bug Fixes
- allow positive i32 number for dimension priority in dimension create (#135) - (5e79ad8) - Ayush Jain
- align inputs in override form (#100) - (3a40973) - Datron
- display order of override keys (#99) - (7db3437) - Datron

- - -

## frontend-v0.11.1 - 2024-06-20
#### Bug Fixes
- reset experiment form after closing drawer (#125) - (5b091a9) - Shubhranshu Sanjeev
- display order of override keys - (1745d63) - Shubhranshu Sanjeev

- - -

## frontend-v0.11.0 - 2024-06-11
#### Bug Fixes
- unify actions column for default_config and custom_types - (bdcc902) - Kartik
#### Features
- Support relative path for frontend - (5ed0e46) - ayush.jain@juspay.in
- integrate type templates in forms - (3954d21) - Kartik
- add type templates UI - (c8f2e3a) - Kartik
#### Miscellaneous Chores
- address some clippy lints (#85) - (001b8d4) - Sanchith Hegde
- simplify module structure and follow Rust 2018 edition module naming convention (#86) - (403ea59) - Sanchith Hegde

- - -

## frontend-v0.10.0 - 2024-05-31
#### Features
- Add local storage support (#78) - (9eee7f0) - Ankit Kumar Mahato
- delete support for default config in UI (#63) - (c94fc57) - Shubhranshu Sanjeev

- - -

## frontend-v0.9.0 - 2024-05-29
#### Bug Fixes
- row numbering in paginated table (#72) - (999581a) - Shubhranshu Sanjeev
- creating experiments for default-config (no context) (#38) - (4f6b92c) - Sauravcv98
- reject experiment contexts with `variantIds` (#29) - (092e568) - Shubhranshu Sanjeev
- fixed condition parsing and display (#37) - (023bc6b) - Shubhranshu Sanjeev
- fixed override_flow (#49) - (1130f25) - sauraww
#### Features
- added support for update , create and clone of override - (ebf38bd) - Saurav Suman
#### Miscellaneous Chores
- Add CI check to lint the .sql files based on rules defined in .editorconfig - (16bf460) - Hao

- - -

## frontend-v0.8.1 - 2024-05-10
#### Bug Fixes
- added skeleton loader (#25) - (6d4fb66) - Shubhranshu Sanjeev
- sorted grouped config keys (#40) - (62a712d) - Ankit Kumar Mahato

- - -

## frontend-v0.8.0 - 2024-05-06
#### Bug Fixes
- resolve page failing when any type other than string is used (#21) - (f496634) - Datron
- fixed function template (#16) - (bb2df67) - Ankit Kumar Mahato
- Do not lowercase dmension inputs while resolving (#11) - (8536a84) - Ayush Jain
-  function route fix - (afae0d2) - Pratik Mishra
-  added type for condition - (70914b6) - Saurav CV
-  ui bug fix for contexts - (abe2911) - Saurav CV
- adding min-width settings for table component - (65f71b4) - Kartik
- added drawer, improved UX & single click override addition to variants - (f96d14a) - Shubhranshu Sanjeev
-  transpose columns in single experiment page for variants - (df72896) - Kartik
-  add traffic percentage to experiments table - (c7f4146) - Kartik
-  fix copy of experiment ID - (283b5c3) - Kartik
- using SERVICE_NAME in is_server instead of SERVER_NAME(wrong var name) - (ef028a8) - Shubhranshu Sanjeev
- fixing error message for experiment create and bulk context api - (85cb360) - Jenkins
- refactored experiment page and fixed experiment edit flow - (8af924a) - Shubhranshu Sanjeev
- getting api hostname from env for frontend - (b8dbbe9) - Shubhranshu Sanjeev
- fixed host resolve issue for internal calls in SSR. - (d2189f6) - Shubhranshu Sanjeev
- error resolving pages with internal call to server - (61c3909) - Shubhranshu Sanjeev
- refactored DefaultConfig component + fixed edit flow - (a589c61) - Shubhranshu Sanjeev
- fixed dimension form edit flow + fixed table component CellFormatter to accept move closures - (82a8c2f) - Shubhranshu Sanjeev
- frontend build process - (3036d77) - Shubhranshu Sanjeev
- fixed tenant hydration bug - (11e7705) - Saurav Suman
- fixed ci-test to support multi-tenant setup - (9ad6aa5) - Shubhranshu Sanjeev
- cleanup code - (c98f00d) - Kartik Gajendra
- UI fixes for demo - (e9b3825) - Kartik Gajendra
- frontend multi-tenancy support + config and dimension page - (a632054) - Shubhranshu Sanjeev
- fixed experiment list page feedback - (4fa25e6) - Shubhranshu Sanjeev
- context parsing - (743fdcd) - Kartik Gajendra
- resolve UI bugs - (f4b7912) - Kartik Gajendra
- dimensions page updates - (392cdf6) - ankit.mahato
#### Features
- improved error communication on frontend, with toast component - (51838eb) - Shubhranshu Sanjeev
- Added grouping in default_config page (#9) - (9f4a46a) - Ankit Kumar Mahato
- ready for open source! - (f48db35) - Kartik
-  Add function support in dimension and default config form - (f4542c1) - ankit.mahato
-  added decimal support in context and override form and fixed dimension modal - (a6834b4) - Saurav Suman
-  added support for dynamic json schema in frontend - (16b6556) - Saurav Suman
-  function ui - (7f15a62) - Pratik Mishra
-  refactor resolve page - (98a6aae) - Kartik
-  url click and text wrap fixes - (fa2004d) - Saurav CV
- support for service prefix - (f34705a) - Shubhranshu Sanjeev
- added bool, i64 and decimal in default config form - (81c9717) - Saurav Suman
-  added authentication header for frontend apis - (83ba631) - Saurav Suman
- added between in frontend - (b6043ce) - Akhilesh Bhadauriya
- added validation inside default config form , formatted dates , added disable feature of edit - (cf3beee) - Saurav Suman
- resolve page with unified UI - (f7b759d) - Kartik Gajendra
- working resolve page - (b3096ac) - Kartik Gajendra
- fixed experiment suspense block , added generic button - (a3c63cc) - Saurav Suman
- experiment create form - (0fccb5d) - Shubhranshu Sanjeev
- fixed theme + ui changes + form validation + context validation error handling - (dc8b7e5) - Saurav Suman
- working resolve page - (ed844f1) - Kartik Gajendra
- added state changes in the form - (815b13e) - Saurav Suman
- testing create form - (f6fa783) - Kartik Gajendra
- working experiments page - (35179c4) - Kartik Gajendra
- experiment UI - (e40619f) - Kartik Gajendra
- added default config and override screen - (2e13520) - Saurav Suman
- added default config page - (59ac86b) - Saurav Suman
- working experiments page - (1df7dc2) - Kartik Gajendra
- override and context form - (96dbb81) - Shubhranshu Sanjeev
- dimensions - (8ea5510) - ankit.mahato
- added experiment-list page - (3a51c7c) - Shubhranshu Sanjeev
- experiment UI - (80af3ab) - Kartik Gajendra
- ui for cac and exp - (10932a1) - Shubhranshu Sanjeev
- added frontend crate,combined frontend and backend binaries () - (dcf18a6) - Saurav Suman
#### Miscellaneous Chores
- **(version)** v0.42.0 [skip ci] - (e4bc080) - Superposition Bot
- **(version)** v0.41.0 [skip ci] - (ceefd83) - Superposition Bot
- **(version)** v0.40.0 [skip ci] - (836b769) - Jenkins
- **(version)** v0.38.2 [skip ci] - (577bccb) - Jenkins
- **(version)** v0.38.0 [skip ci] - (80f47d5) - Jenkins
- **(version)** v0.36.0 [skip ci] - (ae95229) - Jenkins
- **(version)** v0.35.0 [skip ci] - (faf984e) - Jenkins
- **(version)** v0.34.0 [skip ci] - (dd35ac6) - Jenkins
- **(version)** v0.33.0 [skip ci] - (c2ba364) - Jenkins
- **(version)** v0.30.1 [skip ci] - (4fc303f) - Jenkins
- **(version)** v0.29.0 [skip ci] - (eeb03e7) - Jenkins
- add PR testing workflows (#6) - (d6bb8d4) - Datron
- formatted code + cleanup - (1658102) - Shubhranshu Sanjeev
- formatted frontend code - (b1ce60c) - Shubhranshu Sanjeev
#### Refactoring
-  refactored service to use new error type and better error handling - (267cda1) - Shubhranshu Sanjeev
- using snake case for component fxn names - (dc773a7) - Shubhranshu Sanjeev
- fixed warnings, added redirection for home page and script for setting up the project - (8a70e77) - Saurav Suman

- - -

## frontend-v0.8.0 - 2024-05-06
#### Bug Fixes
- resolve page failing when any type other than string is used (#21) - (f496634) - Datron
- fixed function template (#16) - (bb2df67) - Ankit Kumar Mahato
- Do not lowercase dmension inputs while resolving (#11) - (8536a84) - Ayush Jain
-  function route fix - (afae0d2) - Pratik Mishra
-  added type for condition - (70914b6) - Saurav CV
-  ui bug fix for contexts - (abe2911) - Saurav CV
- adding min-width settings for table component - (65f71b4) - Kartik
- added drawer, improved UX & single click override addition to variants - (f96d14a) - Shubhranshu Sanjeev
-  transpose columns in single experiment page for variants - (df72896) - Kartik
-  add traffic percentage to experiments table - (c7f4146) - Kartik
-  fix copy of experiment ID - (283b5c3) - Kartik
- using SERVICE_NAME in is_server instead of SERVER_NAME(wrong var name) - (ef028a8) - Shubhranshu Sanjeev
- fixing error message for experiment create and bulk context api - (85cb360) - Jenkins
- refactored experiment page and fixed experiment edit flow - (8af924a) - Shubhranshu Sanjeev
- getting api hostname from env for frontend - (b8dbbe9) - Shubhranshu Sanjeev
- fixed host resolve issue for internal calls in SSR. - (d2189f6) - Shubhranshu Sanjeev
- error resolving pages with internal call to server - (61c3909) - Shubhranshu Sanjeev
- refactored DefaultConfig component + fixed edit flow - (a589c61) - Shubhranshu Sanjeev
- fixed dimension form edit flow + fixed table component CellFormatter to accept move closures - (82a8c2f) - Shubhranshu Sanjeev
- frontend build process - (3036d77) - Shubhranshu Sanjeev
- fixed tenant hydration bug - (11e7705) - Saurav Suman
- fixed ci-test to support multi-tenant setup - (9ad6aa5) - Shubhranshu Sanjeev
- cleanup code - (c98f00d) - Kartik Gajendra
- UI fixes for demo - (e9b3825) - Kartik Gajendra
- frontend multi-tenancy support + config and dimension page - (a632054) - Shubhranshu Sanjeev
- fixed experiment list page feedback - (4fa25e6) - Shubhranshu Sanjeev
- context parsing - (743fdcd) - Kartik Gajendra
- resolve UI bugs - (f4b7912) - Kartik Gajendra
- dimensions page updates - (392cdf6) - ankit.mahato
#### Features
- improved error communication on frontend, with toast component - (51838eb) - Shubhranshu Sanjeev
- Added grouping in default_config page (#9) - (9f4a46a) - Ankit Kumar Mahato
- ready for open source! - (f48db35) - Kartik
-  Add function support in dimension and default config form - (f4542c1) - ankit.mahato
-  added decimal support in context and override form and fixed dimension modal - (a6834b4) - Saurav Suman
-  added support for dynamic json schema in frontend - (16b6556) - Saurav Suman
-  function ui - (7f15a62) - Pratik Mishra
-  refactor resolve page - (98a6aae) - Kartik
-  url click and text wrap fixes - (fa2004d) - Saurav CV
- support for service prefix - (f34705a) - Shubhranshu Sanjeev
- added bool, i64 and decimal in default config form - (81c9717) - Saurav Suman
-  added authentication header for frontend apis - (83ba631) - Saurav Suman
- added between in frontend - (b6043ce) - Akhilesh Bhadauriya
- added validation inside default config form , formatted dates , added disable feature of edit - (cf3beee) - Saurav Suman
- resolve page with unified UI - (f7b759d) - Kartik Gajendra
- working resolve page - (b3096ac) - Kartik Gajendra
- fixed experiment suspense block , added generic button - (a3c63cc) - Saurav Suman
- experiment create form - (0fccb5d) - Shubhranshu Sanjeev
- fixed theme + ui changes + form validation + context validation error handling - (dc8b7e5) - Saurav Suman
- working resolve page - (ed844f1) - Kartik Gajendra
- added state changes in the form - (815b13e) - Saurav Suman
- testing create form - (f6fa783) - Kartik Gajendra
- working experiments page - (35179c4) - Kartik Gajendra
- experiment UI - (e40619f) - Kartik Gajendra
- added default config and override screen - (2e13520) - Saurav Suman
- added default config page - (59ac86b) - Saurav Suman
- working experiments page - (1df7dc2) - Kartik Gajendra
- override and context form - (96dbb81) - Shubhranshu Sanjeev
- dimensions - (8ea5510) - ankit.mahato
- added experiment-list page - (3a51c7c) - Shubhranshu Sanjeev
- experiment UI - (80af3ab) - Kartik Gajendra
- ui for cac and exp - (10932a1) - Shubhranshu Sanjeev
- added frontend crate,combined frontend and backend binaries () - (dcf18a6) - Saurav Suman
#### Miscellaneous Chores
- **(version)** v0.41.0 [skip ci] - (ceefd83) - Superposition Bot
- **(version)** v0.40.0 [skip ci] - (836b769) - Jenkins
- **(version)** v0.38.2 [skip ci] - (577bccb) - Jenkins
- **(version)** v0.38.0 [skip ci] - (80f47d5) - Jenkins
- **(version)** v0.36.0 [skip ci] - (ae95229) - Jenkins
- **(version)** v0.35.0 [skip ci] - (faf984e) - Jenkins
- **(version)** v0.34.0 [skip ci] - (dd35ac6) - Jenkins
- **(version)** v0.33.0 [skip ci] - (c2ba364) - Jenkins
- **(version)** v0.30.1 [skip ci] - (4fc303f) - Jenkins
- **(version)** v0.29.0 [skip ci] - (eeb03e7) - Jenkins
- add PR testing workflows (#6) - (d6bb8d4) - Datron
- formatted code + cleanup - (1658102) - Shubhranshu Sanjeev
- formatted frontend code - (b1ce60c) - Shubhranshu Sanjeev
#### Refactoring
-  refactored service to use new error type and better error handling - (267cda1) - Shubhranshu Sanjeev
- using snake case for component fxn names - (dc773a7) - Shubhranshu Sanjeev
- fixed warnings, added redirection for home page and script for setting up the project - (8a70e77) - Saurav Suman

- - -

## frontend-v0.7.0 - 2024-04-24
#### Features
- ready for open source! - (5f7af15) - Kartik
#### Miscellaneous Chores
- **(version)** v0.40.0 [skip ci] - (cdfe3f4) - Jenkins
- add PR testing workflows (#6) - (6085588) - Datron

- - -

## v0.38.2 - 2024-04-24
#### Bug Fixes
-  function route fix - (6735635) - Pratik Mishra
#### Miscellaneous Chores
- **(version)** v0.38.2 [skip ci] - (64560fb) - Jenkins

- - -

## v0.38.0 - 2024-04-24
#### Features
-  Add function support in dimension and default config form - (59ecc4c) - ankit.mahato
#### Miscellaneous Chores
- **(version)** v0.38.0 [skip ci] - (9208b3e) - Jenkins
#### Refactoring
-  refactored service to use new error type and better error handling - (a99f4af) - Shubhranshu Sanjeev

- - -

## v0.36.0 - 2024-04-24
#### Features
-  added decimal support in context and override form and fixed dimension modal - (c86b89a) - Saurav Suman
#### Miscellaneous Chores
- **(version)** v0.36.0 [skip ci] - (cdc46ce) - Jenkins

- - -

## v0.35.0 - 2024-04-24
#### Features
-  added support for dynamic json schema in frontend - (e5164de) - Saurav Suman
-  function ui - (7e859fc) - Pratik Mishra
#### Miscellaneous Chores
- **(version)** v0.35.0 [skip ci] - (233bf7d) - Jenkins

- - -

## v0.34.0 - 2024-04-24
#### Bug Fixes
-  added type for condition - (fb14036) - Saurav CV
-  ui bug fix for contexts - (7856b95) - Saurav CV
#### Miscellaneous Chores
- **(version)** v0.34.0 [skip ci] - (bd807ec) - Jenkins

- - -

## v0.33.0 - 2024-04-24
#### Features
-  refactor resolve page - (3005cfc) - Kartik
#### Miscellaneous Chores
- **(version)** v0.33.0 [skip ci] - (693a023) - Jenkins

- - -

## v0.30.1 - 2024-04-24
#### Bug Fixes
- adding min-width settings for table component - (6f70186) - Kartik
#### Miscellaneous Chores
- **(version)** v0.30.1 [skip ci] - (fd38192) - Jenkins

- - -

## v0.29.0 - 2024-04-24
#### Bug Fixes
- added drawer, improved UX & single click override addition to variants - (50c8a96) - Shubhranshu Sanjeev
-  transpose columns in single experiment page for variants - (f3bfcc0) - Kartik
-  add traffic percentage to experiments table - (a270dee) - Kartik
-  fix copy of experiment ID - (f039558) - Kartik
- using SERVICE_NAME in is_server instead of SERVER_NAME(wrong var name) - (b018117) - Shubhranshu Sanjeev
- fixing error message for experiment create and bulk context api - (3d64762) - Jenkins
- refactored experiment page and fixed experiment edit flow - (1c678b9) - Shubhranshu Sanjeev
- getting api hostname from env for frontend - (8141696) - Shubhranshu Sanjeev
- fixed host resolve issue for internal calls in SSR. - (5c0ebc3) - Shubhranshu Sanjeev
- error resolving pages with internal call to server - (46ca970) - Shubhranshu Sanjeev
- refactored DefaultConfig component + fixed edit flow - (dfd8abb) - Shubhranshu Sanjeev
- fixed dimension form edit flow + fixed table component CellFormatter to accept move closures - (a297aca) - Shubhranshu Sanjeev
- frontend build process - (c937b68) - Shubhranshu Sanjeev
- fixed tenant hydration bug - (3311c5e) - Saurav Suman
- fixed ci-test to support multi-tenant setup - (cad8e7f) - Shubhranshu Sanjeev
- cleanup code - (00c36a6) - Kartik Gajendra
- UI fixes for demo - (caa9739) - Kartik Gajendra
- frontend multi-tenancy support + config and dimension page - (adafb49) - Shubhranshu Sanjeev
- fixed experiment list page feedback - (41905a6) - Shubhranshu Sanjeev
- context parsing - (ba2d33b) - Kartik Gajendra
- resolve UI bugs - (8b0d0a3) - Kartik Gajendra
- dimensions page updates - (b04d3f5) - ankit.mahato
#### Features
-  url click and text wrap fixes - (6553e30) - Saurav CV
- support for service prefix - (19223be) - Shubhranshu Sanjeev
- added bool, i64 and decimal in default config form - (adad811) - Saurav Suman
-  added authentication header for frontend apis - (e1ab466) - Saurav Suman
- added between in frontend - (4bf9ac8) - Akhilesh Bhadauriya
- added validation inside default config form , formatted dates , added disable feature of edit - (97f7f1b) - Saurav Suman
- resolve page with unified UI - (83d0f03) - Kartik Gajendra
- working resolve page - (27fbb99) - Kartik Gajendra
- fixed experiment suspense block , added generic button - (93a3abd) - Saurav Suman
- experiment create form - (588d15a) - Shubhranshu Sanjeev
- fixed theme + ui changes + form validation + context validation error handling - (6376194) - Saurav Suman
- working resolve page - (c651e4a) - Kartik Gajendra
- added state changes in the form - (3843763) - Saurav Suman
- testing create form - (c697e4d) - Kartik Gajendra
- working experiments page - (ba2eb38) - Kartik Gajendra
- experiment UI - (3ce29f0) - Kartik Gajendra
- added default config and override screen - (27f1236) - Saurav Suman
- added default config page - (c8bcfcc) - Saurav Suman
- working experiments page - (bf94e31) - Kartik Gajendra
- override and context form - (3a6036c) - Shubhranshu Sanjeev
- dimensions - (24b4cbf) - ankit.mahato
- added experiment-list page - (d00db1c) - Shubhranshu Sanjeev
- experiment UI - (1f4bd77) - Kartik Gajendra
- ui for cac and exp - (7e87921) - Shubhranshu Sanjeev
- added frontend crate,combined frontend and backend binaries () - (345b4af) - Saurav Suman
#### Miscellaneous Chores
- **(version)** v0.29.0 [skip ci] - (53a20b5) - Jenkins
- formatted code + cleanup - (ec7aecc) - Shubhranshu Sanjeev
- formatted frontend code - (4db1f16) - Shubhranshu Sanjeev
#### Refactoring
- using snake case for component fxn names - (8a5b1b1) - Shubhranshu Sanjeev
- fixed warnings, added redirection for home page and script for setting up the project - (0ee0618) - Saurav Suman

- - -

## frontend-v0.6.0 - 2024-04-18
#### Features
- ready for open source! - (b7d36be) - Kartik

- - -

## frontend-v0.5.1 - 2024-04-12
#### Bug Fixes
- [PICAF-26529] function route fix - (aba54da) - Pratik Mishra

- - -

## frontend-v0.5.0 - 2024-04-10
#### Features
- PICAF-26529 Add function support in dimension and default config form - (6a942fe) - ankit.mahato
#### Refactoring
- [PICAF-26558] refactored service to use new error type and better error handling - (741f391) - Shubhranshu Sanjeev

- - -

## frontend-v0.4.0 - 2024-04-05
#### Features
- [PICAF-26360] added decimal support in context and override form and fixed dimension modal - (3f1f998) - Saurav Suman

- - -

## frontend-v0.3.0 - 2024-04-05
#### Features
- [PICAF-26522] added support for dynamic json schema in frontend - (b02f08f) - Saurav Suman
- [PICAF-26346] function ui - (9360aca) - Pratik Mishra

- - -

## frontend-v0.2.1 - 2024-03-21
#### Bug Fixes
- PICAF-26324 added type for condition - (3607336) - Saurav CV
- PICAF-26324 ui bug fix for contexts - (7ec15ec) - Saurav CV

- - -

## frontend-v0.2.0 - 2024-03-21
#### Features
- [PICAF-26197] refactor resolve page - (acc763a) - Kartik

- - -

## frontend-v0.1.1 - 2024-03-07
#### Bug Fixes
- adding min-width settings for table component - (0fcd0c1) - Kartik

- - -

## frontend-v0.1.0 - 2024-03-06
#### Bug Fixes
- added drawer, improved UX & single click override addition to variants - (14a1ead) - Shubhranshu Sanjeev
- [PICAF-26199] transpose columns in single experiment page for variants - (a1a8ac8) - Kartik
- [PICAF-26196] add traffic percentage to experiments table - (5fb0221) - Kartik
- [PICAF-26195] fix copy of experiment ID - (37e4c24) - Kartik
- using SERVICE_NAME in is_server instead of SERVER_NAME(wrong var name) - (efe97f0) - Shubhranshu Sanjeev
- fixing error message for experiment create and bulk context api - (bc0d7be) - Jenkins
- refactored experiment page and fixed experiment edit flow - (b153486) - Shubhranshu Sanjeev
- getting api hostname from env for frontend - (837899d) - Shubhranshu Sanjeev
- fixed host resolve issue for internal calls in SSR. - (3cc9d6e) - Shubhranshu Sanjeev
- error resolving pages with internal call to server - (084d08b) - Shubhranshu Sanjeev
- refactored DefaultConfig component + fixed edit flow - (f2d38cc) - Shubhranshu Sanjeev
- fixed dimension form edit flow + fixed table component CellFormatter to accept move closures - (9c3a364) - Shubhranshu Sanjeev
- frontend build process - (cbdad01) - Shubhranshu Sanjeev
- fixed tenant hydration bug - (cf0e633) - Saurav Suman
- fixed ci-test to support multi-tenant setup - (916b75d) - Shubhranshu Sanjeev
- cleanup code - (4820f31) - Kartik Gajendra
- UI fixes for demo - (4927766) - Kartik Gajendra
- frontend multi-tenancy support + config and dimension page - (a1689a1) - Shubhranshu Sanjeev
- fixed experiment list page feedback - (f406264) - Shubhranshu Sanjeev
- context parsing - (d46ca42) - Kartik Gajendra
- resolve UI bugs - (98695a8) - Kartik Gajendra
- dimensions page updates - (5220b36) - ankit.mahato
#### Features
- PICAF-26266 url click and text wrap fixes - (643c54d) - Saurav CV
- support for service prefix - (a2915b4) - Shubhranshu Sanjeev
- added bool, i64 and decimal in default config form - (fca1ca6) - Saurav Suman
- [PICAF-25817] added authentication header for frontend apis - (3f90592) - Saurav Suman
- added between in frontend - (0eb60e5) - Akhilesh Bhadauriya
- added validation inside default config form , formatted dates , added disable feature of edit - (cacf20f) - Saurav Suman
- resolve page with unified UI - (e84eb41) - Kartik Gajendra
- working resolve page - (803dfbd) - Kartik Gajendra
- fixed experiment suspense block , added generic button - (117bfc8) - Saurav Suman
- experiment create form - (91371c0) - Shubhranshu Sanjeev
- fixed theme + ui changes + form validation + context validation error handling - (6cf5929) - Saurav Suman
- working resolve page - (81c83d4) - Kartik Gajendra
- added state changes in the form - (b64a227) - Saurav Suman
- testing create form - (d0a5aea) - Kartik Gajendra
- working experiments page - (81b17dc) - Kartik Gajendra
- experiment UI - (72e19e6) - Kartik Gajendra
- added default config and override screen - (cd4267e) - Saurav Suman
- added default config page - (95e909d) - Saurav Suman
- working experiments page - (9a1d74c) - Kartik Gajendra
- override and context form - (553e3ad) - Shubhranshu Sanjeev
- dimensions - (c5e94fa) - ankit.mahato
- added experiment-list page - (ee462fd) - Shubhranshu Sanjeev
- experiment UI - (24e1b56) - Kartik Gajendra
- ui for cac and exp - (41f884f) - Shubhranshu Sanjeev
- added frontend crate,combined frontend and backend binaries (PICAF-24540) - (ee084ba) - Saurav Suman
#### Miscellaneous Chores
- formatted code + cleanup - (6d4874b) - Shubhranshu Sanjeev
- formatted frontend code - (70f873f) - Shubhranshu Sanjeev
#### Refactoring
- using snake case for component fxn names - (19e9aca) - Shubhranshu Sanjeev
- fixed warnings, added redirection for home page and script for setting up the project - (6b21fb9) - Saurav Suman

- - -

Changelog generated by [cocogitto](https://github.com/cocogitto/cocogitto).