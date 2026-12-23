# Changelog
All notable changes to this project will be documented in this file. See [conventional commits](https://www.conventionalcommits.org/) for commit guidelines.

- - -
## superposition_types-v0.52.1 - 2026-12-23
#### Bug Fixes
- **(db)** generate event_log partitions in a loop and add public partitions migration (#1220) - (26a0ed0) - sauraww
- **(db)** add event_log partitions for 2027 and 2028 (#1219) - (c5d3645) - sauraww

- - -

## superposition_types-v0.52.0 - 2026-11-19
#### Features
- support search, filtering and grouping for list default configs (#879) - (2e85645) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.118.2 [skip ci] - (c926c91) - Superposition Bot
- update smithy version (#1077) - (04207ff) - Ayush Jain

- - -

## superposition_types-v0.51.2 - 2026-10-13
#### Bug Fixes
- let Casbin run against a read-only replica (#1159) - (7d1d081) - sauraww
- stop logging ERROR for overrides dropped by prefix filter (#1161) - (6170743) - sauraww
#### Miscellaneous Chores
- **(version)** v0.118.1 [skip ci] - (65ef921) - Superposition Bot

- - -

## superposition_types-v0.51.1 - 2026-09-16
#### Bug Fixes
- resolve-detailed (#1150) - (770603a) - Ankit Kumar Mahato
#### Miscellaneous Chores
- **(version)** v0.118.0 [skip ci] - (9f8783d) - Superposition Bot

- - -

## superposition_types-v0.51.0 - 2026-09-05
#### Features
- add workspace-defined metric selections with cleanups (#1145) - (948faaa) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.116.0 [skip ci] - (4bad497) - Superposition Bot
#### Performance Improvements
- **(core)** avoid config clones in prefix-filtered resolution (#1091) - (ca02a21) - sauraww
#### Refactoring
- remove unnecessary clone from eval logic (#857) - (41c7a5d) - Ayush Jain

- - -

## superposition_types-v0.50.0 - 2026-08-03
#### Bug Fixes
- **(exp)** Ramp at 0 (#1119) - (8beba19) - Ayush Jain
#### Features
- add ignore-prefix filter for resolve api (#1115) - (889de8d) - sauraww
#### Miscellaneous Chores
- **(version)** v0.115.4 [skip ci] - (314914f) - Superposition Bot

- - -

## superposition_types-v0.49.2 - 2026-07-13
#### Bug Fixes
- add separate kronos dispatch token (#1089) - (8e7bebd) - Ankit Kumar Mahato
#### Miscellaneous Chores
- **(version)** v0.115.2 [skip ci] - (6cdf263) - Superposition Bot

- - -

## superposition_types-v0.49.1 - 2026-07-07
#### Bug Fixes
- treat same-value experiment ramp as a no-op instead of a 400 (#1080) - (9de7878) - Avinash
#### Miscellaneous Chores
- **(version)** v0.115.0 [skip ci] - (d07f1da) - Superposition Bot

- - -

## superposition_types-v0.49.0 - 2026-07-02
#### Features
- kronos implementation (#1001) - (417a557) - Ankit Kumar Mahato
- dynamic log level capabilities (#1030) - (680f07d) - Datron
#### Miscellaneous Chores
- **(version)** v0.114.0 [skip ci] - (5727fec) - Superposition Bot

- - -

## superposition_types-v0.48.1 - 2026-06-29
#### Bug Fixes
- add description field to SuperTOML/JSON dimension and default-config export (#1037) - (f255be9) - Natarajan Kannan
#### Miscellaneous Chores
- **(version)** v0.113.0 [skip ci] - (c11202e) - Superposition Bot

- - -

## superposition_types-v0.48.0 - 2026-06-12
#### Features
- add detailed config resolution endpoint and removing unnecessary metadata field from config/resolve (#1040) - (e3a9880) - sauraww
#### Miscellaneous Chores
- **(version)** v0.112.0 [skip ci] - (83d4693) - Superposition Bot

- - -

## superposition_types-v0.47.0 - 2026-06-11
#### Features
- add filter to get global overrides with non conflicting overrides (#1044) - (fb4146d) - sauraww
#### Miscellaneous Chores
- **(version)** v0.111.0 [skip ci] - (d78c5d3) - Superposition Bot

- - -

## superposition_types-v0.46.0 - 2026-06-08
#### Features
- experiment idempotency (#982) - (800f36a) - Ankit Kumar Mahato
#### Miscellaneous Chores
- **(version)** v0.108.0 [skip ci] - (e9b1dba) - Superposition Bot

- - -

## superposition_types-v0.45.0 - 2026-05-20
#### Bug Fixes
- send a more user friendly message on unique constraint violation (#1007) - (5f98ada) - Datron
#### Features
- add AnyMatch filter to get contexts based on query permutations (#1008) - (3bdee15) - sauraww
#### Miscellaneous Chores
- **(version)** v0.107.1 [skip ci] - (ff59a77) - Superposition Bot

- - -

## superposition_types-v0.44.1 - 2026-05-15
#### Bug Fixes
- fixing formatting (#1004) - (2c079cf) - sauraww
#### Miscellaneous Chores
- **(version)** v0.107.0 [skip ci] - (f5121d8) - Superposition Bot

- - -

## superposition_types-v0.44.0 - 2026-05-12
#### Bug Fixes
- relax serde version for provider (#1000) - (72d7e2f) - Ayush Jain
#### Features
- Add workspace locking using lease metadata inside workspace to serialize write operations (#817) - (83dac07) - Natarajan Kannan
#### Miscellaneous Chores
- **(version)** v0.104.0 [skip ci] - (857fe77) - Superposition Bot

- - -

## superposition_types-v0.43.1 - 2026-03-31
#### Bug Fixes
- make identifier query param optional (#946) - (8873c09) - Datron
#### Miscellaneous Chores
- **(version)** v0.103.0 [skip ci] - (43c17f5) - Superposition Bot

- - -

## superposition_types-v0.43.0 - 2026-03-27
#### Bug Fixes
- RemoteProvider cleanup (#932) - (6d09519) - Ayush Jain
#### Features
- added WebhookOperation mixin to all config mutation operations and experimentation (#899) - (e50d84b) - sauraww
#### Miscellaneous Chores
- **(version)** v0.102.0 [skip ci] - (9f610ad) - Superposition Bot

- - -

## superposition_types-v0.42.0 - 2026-03-25
#### Bug Fixes
- Spec for list exp and get config endpoints (#916) - (330279e) - Ayush Jain
#### Features
- add local/remote provider implementations following new structure (#930) - (ba5d518) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.100.2 [skip ci] - (c56fea0) - Superposition Bot

- - -

## superposition_types-v0.41.2 - 2026-03-20
#### Bug Fixes
- Filtering for list context and experiments (#924) - (63eb506) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.100.1 [skip ci] - (331e333) - Superposition Bot

- - -

## superposition_types-v0.41.1 - 2026-03-18
#### Bug Fixes
- filter logic (#920) - (e54cd89) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.100.0 [skip ci] - (d7cc300) - Superposition Bot

- - -

## superposition_types-v0.41.0 - 2026-03-17
#### Features
- **(authz)** ABAC for default_config, context and experiment (#910) - (453266d) - Ayush Jain
- Support trigger reason for context validation (#913) - (eb00e04) - Ayush Jain
- Add casbin as AuthZ provider option (#908) - (29dcef7) - Ayush Jain
- introduce redis for caching configurations (#797) - (e1ca4f6) - Datron
- added ConfigChanged webhook event for config mutation notifications (#877) - (07cea38) - sauraww
#### Miscellaneous Chores
- **(version)** v0.99.0 [skip ci] - (ce74bf1) - Superposition Bot
- email consistency across the repo (#891) - (01372a3) - Ayush Jain

- - -

## superposition_types-v0.40.0 - 2026-02-18
#### Features
- **(UI)** allow variant ids as array for resolve/filter (#835) - (d6fc574) - Ayush Jain
- add toml parsing to superposition_core (#796) - (512da7b) - Natarajan Kannan
#### Miscellaneous Chores
- **(version)** v0.98.0 [skip ci] - (c1e4625) - Superposition Bot

- - -

## superposition_types-v0.39.0 - 2026-02-09
#### Bug Fixes
- smithy and minor refactor (#862) - (fd427fe) - Ayush Jain
#### Features
- secrets support for functions/webhooks (#773) - (2d99a0a) - sauraww
#### Miscellaneous Chores
- **(version)** v0.97.2 [skip ci] - (b6f916b) - Superposition Bot

- - -

## superposition_types-v0.38.2 - 2026-01-29
#### Bug Fixes
- exp and config partial apply (#831) - (0fceab3) - Ayush Jain
#### Build system
- setup msrv and edition consistently in all Cargo.toml (#706) - (8c6e51a) - Natarajan Kannan
#### Miscellaneous Chores
- **(version)** v0.97.1 [skip ci] - (578b46e) - Superposition Bot

- - -

## superposition_types-v0.38.1 - 2026-01-21
#### Bug Fixes
- workspace settings usage for change reason validation (#814) - (73fe5af) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.97.0 [skip ci] - (23c354d) - Superposition Bot
- deprecate jsonlogic context (#827) - (1236863) - Ayush Jain

- - -

## superposition_types-v0.38.0 - 2026-01-07
#### Features
- AuthZ setup (#543) - (08b03e0) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.96.0 [skip ci] - (e0ea254) - Superposition Bot

- - -

## superposition_types-v0.37.2 - 2025-12-27
#### Bug Fixes
- Function payload structure (#804) - (b22c28f) - Ankit Kumar Mahato
- functions changes (#785) - (efab6a8) - Ankit Kumar Mahato
- Function editor page (#779) - (b885d35) - Ayush Jain
#### Build system
- clean setup for test (#803) - (0e7e689) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.95.2 [skip ci] - (55f72ef) - Superposition Bot

- - -

## superposition_types-v0.37.1 - 2025-12-11
#### Bug Fixes
- Modified validation and autocomplete functions (#732) - (3808aff) - Ankit Kumar Mahato
#### Miscellaneous Chores
- **(version)** v0.95.0 [skip ci] - (b2a9dd2) - Superposition Bot

- - -

## superposition_types-v0.37.0 - 2025-11-27
#### Features
- added variables (#741) - (fb51c6a) - sauraww
#### Miscellaneous Chores
- **(version)** v0.93.2 [skip ci] - (49705df) - Superposition Bot

- - -

## superposition_types-v0.36.2 - 2025-11-07
#### Bug Fixes
- **(cohort)** Update cohort related restrictions (#740) - (f4f96dc) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.93.1 [skip ci] - (c7b9df1) - Superposition Bot

- - -

## superposition_types-v0.36.1 - 2025-11-05
#### Bug Fixes
- Smithy fixes (#742) - (c942cb6) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.93.0 [skip ci] - (e13da8c) - Superposition Bot

- - -

## superposition_types-v0.36.0 - 2025-11-04
#### Bug Fixes
- experiment groups provider changes (#726) - (c7c4388) - Ankit Kumar Mahato
#### Features
- **(frontend)** better UI for cohort schema (#724) - (fbc7bc0) - Ayush Jain
- Support multi value query params as repeated keys (#737) - (f267ff5) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.92.0 [skip ci] - (30c3eea) - Superposition Bot

- - -

## superposition_types-v0.35.0 - 2025-10-23
#### Features
- **(audit-log)** add UI for Audit Log API (#594) - (1288eac) - Natarajan Kannan
#### Miscellaneous Chores
- **(version)** v0.91.2 [skip ci] - (083e1df) - Superposition Bot

- - -

## superposition_types-v0.34.2 - 2025-10-07
#### Bug Fixes
- cohort resolution in get applicable variants (#719) - (abe4bd4) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.91.1 [skip ci] - (1018c17) - Superposition Bot

- - -

## superposition_types-v0.34.1 - 2025-09-30
#### Bug Fixes
- **(cohorts)** eval logic and update providers (#715) - (e99aa25) - Ayush Jain
- use dimension prefix for context in get and resolve config (#713) - (f9df4d7) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.91.0 [skip ci] - (87c956e) - Superposition Bot

- - -

## superposition_types-v0.34.0 - 2025-09-25
#### Features
- Cohort resolution (#712) - (21bbf39) - Ankit Kumar Mahato
- introduce cohort dimensions (#709) - (dea0d81) - Datron
#### Miscellaneous Chores
- **(version)** v0.90.0 [skip ci] - (c98c27f) - Superposition Bot

- - -

## superposition_types-v0.33.0 - 2025-09-16
#### Features
- Exact match option for context and experiment filter (#700) - (0944a86) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.89.0 [skip ci] - (d68f44e) - Superposition Bot

- - -

## superposition_types-v0.32.0 - 2025-09-09
#### Bug Fixes
- Snapshot page and apis - (36fd9b6) - ayush.jain@juspay.in
#### Features
- Add option to fetch global experiments only (#691) - (c65dd9a) - Ayush Jain
- Add QueryString proc_macro_derive (#656) - (30b4584) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.88.1 [skip ci] - (09863b1) - Superposition Bot
#### Refactoring
- Context Form page - (7672b04) - ayush.jain@juspay.in

- - -

## superposition_types-v0.31.1 - 2025-08-22
#### Bug Fixes
- add delay in backfill endpoint (#674) - (d505ce2) - Ankit Kumar Mahato
- Make auto populate control backwards compatible - (7c62dbb) - ayush.jain@juspay.in
#### Miscellaneous Chores
- **(version)** v0.88.0 [skip ci] - (e23bb63) - Superposition Bot

- - -

## superposition_types-v0.31.0 - 2025-08-19
#### Features
- Move jsonlogic behind compile time flag - (328671c) - ayush.jain@juspay.in
#### Miscellaneous Chores
- **(version)** v0.87.0 [skip ci] - (87e0763) - Superposition Bot

- - -

## superposition_types-v0.30.1 - 2025-08-13
#### Bug Fixes
- show proper license in crates.io (#657) - (9406a0d) - Datron
#### Miscellaneous Chores
- **(version)** v0.86.0 [skip ci] - (f11fc97) - Superposition Bot

- - -

## superposition_types-v0.30.0 - 2025-08-12
#### Features
- control population - (aa9d23d) - Ankit.Mahato
#### Miscellaneous Chores
- **(version)** v0.85.1 [skip ci] - (ab6070f) - Superposition Bot

- - -

## superposition_types-v0.29.1 - 2025-08-08
#### Bug Fixes
- Use workspace superposition_types in frontend crate (#650) - (613abce) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.83.0 [skip ci] - (2e2d48c) - Superposition Bot

- - -

## superposition_types-v0.29.0 - 2025-08-04
#### Features
- publish rust libraries through crates.io - (8b62d45) - datron

- - -

## superposition_types-v0.26.1 - 2025-07-31
#### Bug Fixes
- Add created_by and created_at column for functions table (#626) - (984c436) - Ayush Jain

- - -

## superposition_types-v0.26.0 - 2025-07-30
#### Bug Fixes
- bucketing queries (#628) - (a475cdf) - Ankit Kumar Mahato
#### Features
- experiment bucketing - (274afdf) - Ankit.Mahato

- - -

## superposition_types-v0.25.0 - 2025-07-28
#### Features
- Standalone page for dimensions, default-configs, type-templates, webhooks (#614) - (f2f7d1a) - Ayush Jain

- - -

## superposition_types-v0.24.1 - 2025-07-24
#### Bug Fixes
- Dimension api types unification (#609) - (65e64a6) - Ayush Jain

- - -

## superposition_types-v0.24.0 - 2025-07-10
#### Bug Fixes
- Revive Function Page UI - (6e77ed5) - ayush.jain@juspay.in
- Experiment list group id filter - (588e469) - ayush.jain@juspay.in
- Improve compare page UI - (dd2a560) - ayush.jain@juspay.in
#### Features
- Add change log popup for override, default-config, dimension, type-template, webhook and experiment changes (#532) - (aeb1bf3) - Ayush Jain
#### Miscellaneous Chores
- Add missing audit log for experiment group table - (556df54) - ayush.jain@juspay.in

- - -

## superposition_types-v0.23.0 - 2025-07-03
#### Bug Fixes
- Show experiment filters - (a6a0e7e) - ayush.jain@juspay.in
- Make forms look consistent - (024478d) - ayush.jain@juspay.in
- Default Config page UX issues - (939505e) - ayush.jain@juspay.in
- experiment client fetch fix (#555) - (cb08467) - PRATIK MISHRA
- added validation for and wrapper over context json logic - (a48cc71) - Shubhranshu Sanjeev
#### Features
- added experiment openfeature support with uniffi (#561) - (dfad18c) - PRATIK MISHRA
- added a CRUD for experiment groups (#540) - (6eedef2) - Datron
- Rust Version Bump + Uniffi + Java OpenFeature SDK (#553) - (1aba4b4) - ShreyBana
- experiment group integration (#526) - (73d0950) - Ankit Kumar Mahato
- Workspace setting for allowing experiment self approval (#552) - (472f03e) - Ayush Jain

- - -

## superposition_types-v0.22.0 - 2025-06-23
#### Bug Fixes
- corrected decode for post in resolve config (#545) - (892092e) - George James
- Show context filters (#531) - (a0ad626) - Ayush Jain
- stack overflow in applicable variants and updated versions for the smithy client (#538) - (477e402) - George James
#### Features
- add experiment groups API - (c09cef1) - Kartik
- set config version (#512) - (bc662bd) - PRATIK MISHRA

- - -

## superposition_types-v0.21.0 - 2025-05-22
#### Bug Fixes
- Fixing usage of default (#518) - (bc936a7) - vraghunandhan
- Removing completed and discarded experiments from experiment homescreen (#517) - (f80f250) - vraghunandhan
#### Features
- Frontend changes for delete experiment (#511) - (792c4cd) - Ayush Jain
- introduce experiment groups data model - (10815da) - Kartik

- - -

## superposition_types-v0.20.0 - 2025-05-16
#### Features
- delete overrides by experiment (#500) - (51a20e3) - PRATIK MISHRA
- add pause experiment (#509) - (36defc9) - Ankit Kumar Mahato

- - -

## superposition_types-v0.19.0 - 2025-05-12
#### Features
- Metrics initial setup - (530586d) - ayush.jain@juspay.in

- - -

## superposition_types-v0.18.0 - 2025-05-09
#### Bug Fixes
- webhook implementation (#503) - (1ffd6eb) - Ankit Kumar Mahato
- table key overflow issue (#502) - (049fd00) - Ayush Jain
- Make last_modified non-mandatory in experiments/list and fix UI behaviour - (507d716) - ayush.jain@juspay.in
#### Features
- DefaultConfig type unification and conclude/exp contract fix (#497) - (395e6eb) - Ayush Jain
- webhooks ui - (e0257dc) - Ankit.Mahato
- Update override using context id - (6c2543d) - Ayush Jain
- added info modal and change form for description and change reason (#437) - (4352eb3) - sauraww
- add strict mode support for workspaces (#470) - (63e17f8) - Datron
- webhook cruds (#313) - (292689e) - Ankit Kumar Mahato
- add support to link autocomplete functions to dimensions - (2d5540c) - Kartik

- - -

## superposition_types-v0.17.1 - 2025-04-29
#### Bug Fixes
- Page reset issue in frontend (#491) - (b9a0659) - Ayush Jain
- Empty check for keys of struct - (8d3b709) - ayush.jain@juspay.in

- - -

## superposition_types-v0.17.0 - 2025-04-24
#### Bug Fixes
- Update experiment restrictions and default value of sort_by (#485) - (f7542f4) - Ayush Jain
- corrected sql constraint (#482) - (8052357) - PRATIK MISHRA
#### Features
- Paginate Context overrides page (#457) - (72a74b1) - Ayush Jain
#### Tests
- Experiment - (b5a8120) - ayush.jain@juspay.in

- - -

## superposition_types-v0.16.0 - 2025-04-17
#### Features
- Add dimension form support for dependent dimensions - (3929049) - Ankit.Mahato
- smithy models - (2958cce) - PRATIK MISHRA
- Add types for experiment apis in superposition_types - (219a2eb) - Ayush Jain
- dependent dimensions - (5a89f5b) - Ankit Kumar Mahato

- - -

## superposition_types-v0.15.0 - 2025-04-03
#### Bug Fixes
- config version alter query - (a4ddf7c) - Kartik
#### Features
- add autocomplete functions - (1f39003) - Kartik

- - -

## superposition_types-v0.14.0 - 2025-03-26
#### Features
- experiment filters in UI - (d4604e4) - Kartik

- - -

## superposition_types-v0.13.0 - 2025-03-10
#### Features
- add key filter for default config - (d29bc18) - Datron

- - -

## superposition_types-v0.12.2 - 2025-02-28
#### Bug Fixes
- optimize db query for update (#390) - (258933f) - PRATIK MISHRA
- Fixed clippy warnings - (88bbfe9) - ShreyBana

- - -

## superposition_types-v0.12.1 - 2025-02-19
#### Bug Fixes
- tenant config - (416f066) - Ankit Kumar Mahato

- - -

## superposition_types-v0.12.0 - 2025-02-14
#### Features
- Discard experiment - (42ac967) - ayush.jain@juspay.in

- - -

## superposition_types-v0.11.0 - 2025-01-23
#### Bug Fixes
- mandatory dimensions with workspaces (#370) - (e5b8097) - Datron
- resolved comments - (09ea160) - Shubhranshu Sanjeev
- experiment handlers to send org_id - (571f201) - Kartik
- add org tests - (deab731) - Pratik Mishra
- read from workspaces table when showing the dropdown - (1594218) - Kartik
#### Features
- workspace-ui - (4ccd9c6) - Ankit.Mahato
- added workspaces table and workspace management APIs - (5910f3e) - Kartik
- added description and comment (#284) - (4e0006c) - sauraww
- JsonLogic algebraic representation - (1ac1a5b) - Shubhranshu Sanjeev
- added schema and crl apis for organisation (#322) - (c333f3a) - sauraww
- Add auth via OAUTH2 (#321) - (f5092f8) - Ayush Jain
- Use Common db model types in frontend (#291) - (e68782d) - Ayush Jain
#### Miscellaneous Chores
- merge cac and experimentation schemas - (8863875) - Kartik
- formatting - (c3a1ca1) - Shubhranshu Sanjeev
#### Refactoring
- OrgId, WorkspaceId, SchemaName cleanup and refactor (#379) - (470ab48) - Ayush Jain
- workspace ui & form (#373) - (9dca3aa) - Shubhranshu Sanjeev
- added schema_name dsl to cac queries - (73d6ba2) - Shubhranshu Sanjeev
- merge cac and experimentation schemas - (51367a6) - Kartik

- - -

## superposition_types-v0.10.0 - 2025-01-06
#### Features
- Replace priority with position (#299) - (61e052a) - PRATIK MISHRA
- Use dimension[] for dimension params in context/list (#303) - (0eb9086) - Ayush Jain
- search and sort experiments - (95b87c5) - Datron

- - -

## superposition_types-v0.9.0 - 2024-12-04
#### Bug Fixes
- webhook optional field (#296) - (fe0171f) - Ankit Kumar Mahato
#### Features
- priority recompute restructure (#279) - (849063d) - PRATIK MISHRA

- - -

## superposition_types-v0.8.0 - 2024-12-02
#### Bug Fixes
- Filter config by prefix (#293) - (c2e5726) - Ayush Jain
- Add exp feature flag - (5ff2807) - ayush.jain@juspay.in
#### Features
- Revert seperate crate creation - (a6e905d) - ayush.jain@juspay.in
- Renaming - (e987e40) - ayush.jain@juspay.in
- Common changes - (9c68567) - ayush.jain@juspay.in
- Exp model types migration - (f0dfe8c) - ayush.jain@juspay.in
- Cac model types migration - (b15f1b7) - ayush.jain@juspay.in

- - -

## superposition_types-v0.7.1 - 2024-11-22
#### Bug Fixes
- fixed and improved webhooks (#283) - (4864849) - Ankit Kumar Mahato

- - -

## superposition_types-v0.7.0 - 2024-11-20
#### Bug Fixes
- Add pagination to list APIs (#209) - (c155bb0) - Ankit Kumar Mahato
#### Features
- use new input type for json schema inputs as well - (e7075be) - Kartik
- Webhook trigger for experiments (#265) - (585ee1e) - Ankit Kumar Mahato

- - -

## superposition_types-v0.6.0 - 2024-10-23
#### Features
- Search contexts by dimension values (#264) - (12743af) - Ayush Jain

- - -

## superposition_types-v0.5.0 - 2024-10-08
#### Features
- custom query-param extractor for platform queries (#242) - (3031e48) - Shubhranshu Sanjeev
- get config-versions api (#248) - (260392c) - Ankit Kumar Mahato

- - -

## superposition_types-v0.4.0 - 2024-09-30
#### Bug Fixes
- Dependency pruning (#250) - (8b68900) - Ayush Jain
#### Features
- Tenant specific config support via .cac.toml (#246) - (ffc247e) - Ayush Jain
#### Miscellaneous Chores
- Delete SuperpositionUser trait (#251) - (e77ae0b) - Ayush Jain

- - -

## superposition_types-v0.3.2 - 2024-08-14
#### Bug Fixes
- newtypes for entity fields (#199) - (49562b7) - PRATIK MISHRA

- - -

## superposition_types-v0.3.1 - 2024-08-08
#### Bug Fixes
- api validation with new types (#146) - (66ad741) - PRATIK MISHRA

- - -

## superposition_types-v0.3.0 - 2024-07-11
#### Features
- move apperror to superposition_types - (f1c8395) - Pratik Mishra
#### Miscellaneous Chores
- simplify module structure and follow Rust 2018 edition module naming convention (#86) - (403ea59) - Sanchith Hegde

- - -

## superposition_types-v0.2.1 - 2024-05-10
#### Bug Fixes
- remove juspay email address for anon user - (f174428) - Kartik

- - -

## superposition_types-v0.2.0 - 2024-05-06
#### Features
- add auth_type so this can be used when making API calls - (4427384) - Kartik
- created new types crate for superposition movement - (c9c56d1) - Kartik
#### Miscellaneous Chores
- **(version)** v0.42.0 [skip ci] - (e4bc080) - Superposition Bot

- - -

## superposition_types-v0.2.0 - 2024-05-06
#### Features
- add auth_type so this can be used when making API calls - (4427384) - Kartik
- created new types crate for superposition movement - (c9c56d1) - Kartik

- - -

Changelog generated by [cocogitto](https://github.com/cocogitto/cocogitto).