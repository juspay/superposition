# Changelog
All notable changes to this project will be documented in this file. See [conventional commits](https://www.conventionalcommits.org/) for commit guidelines.

- - -
## context_aware_config-v0.80.1 - 2026-12-23
#### Bug Fixes
- **(superposition_types)** disable default actix-web features (#1215) - (6ecf5e7) - Rob Ede

- - -

## context_aware_config-v0.80.0 - 2026-11-19
#### Bug Fixes
- prevent sqli injection through workspace parameters (#1187) - (05a5356) - Datron
#### Features
- support search, filtering and grouping for list default configs (#879) - (2e85645) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.118.1 [skip ci] - (65ef921) - Superposition Bot
- update smithy version (#1077) - (04207ff) - Ayush Jain

- - -

## context_aware_config-v0.79.1 - 2026-09-16
#### Bug Fixes
- resolve-detailed (#1150) - (770603a) - Ankit Kumar Mahato
#### Miscellaneous Chores
- **(version)** v0.116.0 [skip ci] - (4bad497) - Superposition Bot
#### Refactoring
- remove unnecessary clone from eval logic (#857) - (41c7a5d) - Ayush Jain

- - -

## context_aware_config-v0.79.0 - 2026-08-03
#### Features
- extend workspace lock to CAC write entities (#1069) - (dc5c98f) - sauraww
- harden function code by validating return values (#1070) - (2f629bb) - Datron
- add ignore-prefix filter for resolve api (#1115) - (889de8d) - sauraww
#### Miscellaneous Chores
- **(version)** v0.114.0 [skip ci] - (5727fec) - Superposition Bot

- - -

## context_aware_config-v0.78.1 - 2026-06-29
#### Bug Fixes
- add description field to SuperTOML/JSON dimension and default-config export (#1037) - (f255be9) - Natarajan Kannan
#### Miscellaneous Chores
- **(version)** v0.113.0 [skip ci] - (c11202e) - Superposition Bot

- - -

## context_aware_config-v0.78.0 - 2026-06-12
#### Features
- add detailed config resolution endpoint and removing unnecessary metadata field from config/resolve (#1040) - (e3a9880) - sauraww
#### Miscellaneous Chores
- **(version)** v0.112.0 [skip ci] - (83d4693) - Superposition Bot

- - -

## context_aware_config-v0.77.0 - 2026-06-11
#### Features
- add filter to get global overrides with non conflicting overrides (#1044) - (fb4146d) - sauraww
#### Miscellaneous Chores
- **(version)** v0.110.0 [skip ci] - (2d7f9a5) - Superposition Bot

- - -

## context_aware_config-v0.76.0 - 2026-05-24
#### Features
- support json query filters for audit tables (#1013) - (dddd1c6) - sauraww
#### Miscellaneous Chores
- **(version)** v0.108.0 [skip ci] - (e9b1dba) - Superposition Bot

- - -

## context_aware_config-v0.75.0 - 2026-05-20
#### Features
- add AnyMatch filter to get contexts based on query permutations (#1008) - (3bdee15) - sauraww
#### Miscellaneous Chores
- **(version)** v0.107.0 [skip ci] - (f5121d8) - Superposition Bot

- - -

## context_aware_config-v0.74.0 - 2026-05-12
#### Features
- Add workspace locking using lease metadata inside workspace to serialize write operations (#817) - (83dac07) - Natarajan Kannan
#### Miscellaneous Chores
- **(version)** v0.106.0 [skip ci] - (a9561f1) - Superposition Bot

- - -

## context_aware_config-v0.73.1 - 2026-04-28
#### Bug Fixes
- remove axios as a dependency and other small build fixes (#971) - (8440987) - Datron
#### Miscellaneous Chores
- **(version)** v0.105.0 [skip ci] - (972948b) - Superposition Bot

- - -

## context_aware_config-v0.73.0 - 2026-04-27
#### Bug Fixes
- minor changes to how webhooks send requests (#983) - (b9460c5) - Datron
#### Features
- move from nodeJS to rustyscript (#840) - (a3ede33) - Datron
#### Miscellaneous Chores
- **(deps)** bump axios in /crates/context_aware_config (#965) - (b4c4f60) - dependabot[bot]
- **(deps)** bump brace-expansion in /crates/context_aware_config (#940) - (1ee352f) - dependabot[bot]
- **(version)** v0.103.0 [skip ci] - (43c17f5) - Superposition Bot

- - -

## context_aware_config-v0.72.0 - 2026-03-27
#### Bug Fixes
- added mandatory check in the delete handler (#900) - (5194bb5) - sauraww
#### Features
- added WebhookOperation mixin to all config mutation operations and experimentation (#899) - (e50d84b) - sauraww
#### Miscellaneous Chores
- **(version)** v0.102.0 [skip ci] - (9f610ad) - Superposition Bot

- - -

## context_aware_config-v0.71.0 - 2026-03-25
#### Bug Fixes
- Spec for list exp and get config endpoints (#916) - (330279e) - Ayush Jain
#### Features
- add local/remote provider implementations following new structure (#930) - (ba5d518) - Ayush Jain
#### Miscellaneous Chores
- **(deps)** bump flatted in /crates/context_aware_config (#925) - (c1850c8) - dependabot[bot]
- **(version)** v0.100.2 [skip ci] - (c56fea0) - Superposition Bot

- - -

## context_aware_config-v0.70.2 - 2026-03-20
#### Bug Fixes
- Filtering for list context and experiments (#924) - (63eb506) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.100.1 [skip ci] - (331e333) - Superposition Bot

- - -

## context_aware_config-v0.70.1 - 2026-03-18
#### Bug Fixes
- filter logic (#920) - (e54cd89) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.100.0 [skip ci] - (d7cc300) - Superposition Bot

- - -

## context_aware_config-v0.70.0 - 2026-03-17
#### Features
- **(authz)** ABAC for default_config, context and experiment (#910) - (453266d) - Ayush Jain
- Support trigger reason for context validation (#913) - (eb00e04) - Ayush Jain
- Add casbin as AuthZ provider option (#908) - (29dcef7) - Ayush Jain
- introduce redis for caching configurations (#797) - (e1ca4f6) - Datron
- added ConfigChanged webhook event for config mutation notifications (#877) - (07cea38) - sauraww
#### Miscellaneous Chores
- **(deps)** bump flatted in /crates/context_aware_config (#915) - (fa50848) - dependabot[bot]
- **(deps)** bump minimatch in /crates/context_aware_config (#893) - (8813bf2) - dependabot[bot]
- **(deps)** bump ajv in /crates/context_aware_config (#889) - (b302a3d) - dependabot[bot]
- **(version)** v0.99.0 [skip ci] - (ce74bf1) - Superposition Bot
- email consistency across the repo (#891) - (01372a3) - Ayush Jain
#### Refactoring
- config format framework with json support (#907) - (439ba41) - Natarajan Kannan

- - -

## context_aware_config-v0.69.0 - 2026-02-18
#### Features
- add toml parsing to superposition_core (#796) - (512da7b) - Natarajan Kannan
#### Miscellaneous Chores
- **(deps)** bump axios in /crates/context_aware_config (#874) - (76abf5d) - dependabot[bot]
- **(version)** v0.98.0 [skip ci] - (c1e4625) - Superposition Bot

- - -

## context_aware_config-v0.68.0 - 2026-02-09
#### Bug Fixes
- smithy and minor refactor (#862) - (fd427fe) - Ayush Jain
#### Features
- better logging for API services (#842) - (453b3fa) - Datron
- secrets support for functions/webhooks (#773) - (2d99a0a) - sauraww
#### Miscellaneous Chores
- **(deps)** bump @eslint/plugin-kit and eslint (#858) - (676edf0) - dependabot[bot]
- **(deps)** bump eslint in /crates/context_aware_config (#849) - (070025a) - dependabot[bot]
- **(version)** v0.97.4 [skip ci] - (5e642fb) - Superposition Bot

- - -

## context_aware_config-v0.67.4 - 2026-01-30
#### Bug Fixes
- redundant cargo upgrades (#848) - (0444af4) - Natarajan Kannan
#### Miscellaneous Chores
- **(version)** v0.97.3 [skip ci] - (bc54118) - Superposition Bot

- - -

## context_aware_config-v0.67.3 - 2026-01-29
#### Bug Fixes
- **(build)** Update rust version in all the places (#846) - (8725d59) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.97.2 [skip ci] - (b6f916b) - Superposition Bot

- - -

## context_aware_config-v0.67.2 - 2026-01-29
#### Bug Fixes
- exp and config partial apply (#831) - (0fceab3) - Ayush Jain
- resolve endpoint (#838) - (996577b) - Ankit Kumar Mahato
#### Build system
- setup msrv and edition consistently in all Cargo.toml (#706) - (8c6e51a) - Natarajan Kannan
#### Miscellaneous Chores
- **(version)** v0.97.1 [skip ci] - (578b46e) - Superposition Bot

- - -

## context_aware_config-v0.67.1 - 2026-01-21
#### Bug Fixes
- function attachment logic for dimension and default config (#832) - (c950770) - Ayush Jain
- compilation error in high-performance-mode and update build check (#834) - (8355849) - Ayush Jain
- workspace settings usage for change reason validation (#814) - (73fe5af) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.97.0 [skip ci] - (23c354d) - Superposition Bot
- deprecate jsonlogic context (#827) - (1236863) - Ayush Jain

- - -

## context_aware_config-v0.67.0 - 2026-01-07
#### Features
- AuthZ setup (#543) - (08b03e0) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.96.1 [skip ci] - (7a4bd7e) - Superposition Bot

- - -

## context_aware_config-v0.66.1 - 2025-12-28
#### Bug Fixes
- remove redundant logs and npm release (#809) - (9836880) - Ayush Jain
- compilation error in high-performance-mode (#810) - (a092f98) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.96.0 [skip ci] - (e0ea254) - Superposition Bot

- - -

## context_aware_config-v0.66.0 - 2025-12-27
#### Bug Fixes
- Function payload structure (#804) - (b22c28f) - Ankit Kumar Mahato
- Dimension position update validation (#791) - (8f53910) - Ayush Jain
#### Build system
- add check for smithy and uniffi changes (#799) - (97408bb) - Ayush Jain
#### Features
- full fledged evaluation endpoint (#760) - (332fc78) - Ankit Kumar Mahato
#### Miscellaneous Chores
- **(version)** v0.95.2 [skip ci] - (55f72ef) - Superposition Bot

- - -

## context_aware_config-v0.65.1 - 2025-12-11
#### Bug Fixes
- Modified validation and autocomplete functions (#732) - (3808aff) - Ankit Kumar Mahato
#### Miscellaneous Chores
- **(version)** v0.95.0 [skip ci] - (b2a9dd2) - Superposition Bot
- Flake update (#775) - (4a2eaa2) - Datron

- - -

## context_aware_config-v0.65.0 - 2025-11-27
#### Features
- added variables (#741) - (fb51c6a) - sauraww
#### Miscellaneous Chores
- **(deps)** bump js-yaml in /crates/context_aware_config (#751) - (846070e) - dependabot[bot]
- **(version)** v0.93.2 [skip ci] - (49705df) - Superposition Bot

- - -

## context_aware_config-v0.64.2 - 2025-11-07
#### Bug Fixes
- **(cohort)** Update cohort related restrictions (#740) - (f4f96dc) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.93.1 [skip ci] - (c7b9df1) - Superposition Bot

- - -

## context_aware_config-v0.64.1 - 2025-11-05
#### Bug Fixes
- Smithy fixes (#742) - (c942cb6) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.93.0 [skip ci] - (e13da8c) - Superposition Bot

- - -

## context_aware_config-v0.64.0 - 2025-11-04
#### Features
- **(frontend)** better UI for cohort schema (#724) - (fbc7bc0) - Ayush Jain
- Support multi value query params as repeated keys (#737) - (f267ff5) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.92.0 [skip ci] - (30c3eea) - Superposition Bot

- - -

## context_aware_config-v0.63.0 - 2025-10-23
#### Bug Fixes
- added change reason fallback (#721) - (3c5443d) - sauraww
#### Features
- **(audit-log)** add UI for Audit Log API (#594) - (1288eac) - Natarajan Kannan
#### Miscellaneous Chores
- **(smithy)** Add improvements (#717) - (15c3556) - Ayush Jain
- **(version)** v0.91.1 [skip ci] - (1018c17) - Superposition Bot

- - -

## context_aware_config-v0.62.1 - 2025-09-30
#### Bug Fixes
- **(cohorts)** eval logic and update providers (#715) - (e99aa25) - Ayush Jain
- use dimension prefix for context in get and resolve config (#713) - (f9df4d7) - Ayush Jain
#### Miscellaneous Chores
- **(version)** v0.91.0 [skip ci] - (87c956e) - Superposition Bot

- - -

## context_aware_config-v0.62.0 - 2025-09-25
#### Features
- Cohort resolution (#712) - (21bbf39) - Ankit Kumar Mahato
- introduce cohort dimensions (#709) - (dea0d81) - Datron
#### Miscellaneous Chores
- **(version)** v0.90.0 [skip ci] - (c98c27f) - Superposition Bot

- - -

## context_aware_config-v0.61.0 - 2025-09-16
#### Features
- Exact match option for context and experiment filter (#700) - (0944a86) - Ayush Jain
#### Miscellaneous Chores
- **(deps)** bump axios in /crates/context_aware_config (#703) - (eb821f7) - dependabot[bot]
- **(version)** v0.89.0 [skip ci] - (d68f44e) - Superposition Bot

- - -

## context_aware_config-v0.60.1 - 2025-09-09
#### Bug Fixes
- Snapshot page and apis - (36fd9b6) - ayush.jain@juspay.in
#### Miscellaneous Chores
- **(version)** v0.88.0 [skip ci] - (e23bb63) - Superposition Bot
#### Refactoring
- use log::error for all error flows - (d186525) - Natarajan Kannan
- Context Form page - (7672b04) - ayush.jain@juspay.in

- - -

## context_aware_config-v0.60.0 - 2025-08-19
#### Features
- Move jsonlogic behind compile time flag - (328671c) - ayush.jain@juspay.in
#### Miscellaneous Chores
- **(version)** v0.85.1 [skip ci] - (ab6070f) - Superposition Bot

- - -

## context_aware_config-v0.59.1 - 2025-08-08
#### Bug Fixes
- Use workspace superposition_types in frontend crate (#650) - (613abce) - Ayush Jain
- Error in reduce api - (408a5ae) - ayush.jain@juspay.in
#### Miscellaneous Chores
- **(version)** v0.83.0 [skip ci] - (2e2d48c) - Superposition Bot

- - -

## context_aware_config-v0.59.0 - 2025-08-04
#### Features
- publish rust libraries through crates.io - (8b62d45) - datron

- - -

## context_aware_config-v0.56.1 - 2025-07-31
#### Bug Fixes
- Add created_by and created_at column for functions table (#626) - (984c436) - Ayush Jain

- - -

## context_aware_config-v0.56.0 - 2025-07-28
#### Features
- Standalone page for dimensions, default-configs, type-templates, webhooks (#614) - (f2f7d1a) - Ayush Jain
- rust open-feature implementation (#597) - (e34dc64) - PRATIK MISHRA

- - -

## context_aware_config-v0.55.1 - 2025-07-24
#### Bug Fixes
- Dimension api types unification (#609) - (65e64a6) - Ayush Jain
#### Miscellaneous Chores
- **(deps)** bump form-data in /crates/context_aware_config - (727ee3f) - dependabot[bot]

- - -

## context_aware_config-v0.55.0 - 2025-07-10
#### Bug Fixes
- Revive Function Page UI - (6e77ed5) - ayush.jain@juspay.in
#### Features
- Add change log popup for override, default-config, dimension, type-template, webhook and experiment changes (#532) - (aeb1bf3) - Ayush Jain

- - -

## context_aware_config-v0.54.0 - 2025-07-03
#### Bug Fixes
- added validation for and wrapper over context json logic - (a48cc71) - Shubhranshu Sanjeev
#### Features
- Rust Version Bump + Uniffi + Java OpenFeature SDK (#553) - (1aba4b4) - ShreyBana

- - -

## context_aware_config-v0.53.0 - 2025-06-23
#### Bug Fixes
- latest support in config params (#530) - (e280515) - PRATIK MISHRA
- corrected decode for post in resolve config (#545) - (892092e) - George James
#### Features
- add experiment groups API - (c09cef1) - Kartik
- set config version (#512) - (bc662bd) - PRATIK MISHRA
- Get dimension by name (#524) - (bb7cbd4) - Ayush Jain
- add support for predicting inputs in forms - (fc4e63c) - Kartik
#### Miscellaneous Chores
- **(deps)** bump brace-expansion in /crates/context_aware_config - (c2d0ad1) - dependabot[bot]
- Remove dead code (#536) - (621b516) - Ayush Jain

- - -

## context_aware_config-v0.52.1 - 2025-05-22
#### Bug Fixes
- removed explicit err handling for FKValidation & removed redundant crate - (0d1d481) - Solomon

- - -

## context_aware_config-v0.52.0 - 2025-05-16
#### Features
- delete overrides by experiment (#500) - (51a20e3) - PRATIK MISHRA

- - -

## context_aware_config-v0.51.0 - 2025-05-09
#### Features
- DefaultConfig type unification and conclude/exp contract fix (#497) - (395e6eb) - Ayush Jain
- added conclude changeform , change_reason propogation to overrides , fixed context move (#499) - (dea0626) - sauraww
- Update override using context id - (6c2543d) - Ayush Jain
- add strict mode support for workspaces (#470) - (63e17f8) - Datron
- add support to link autocomplete functions to dimensions - (2d5540c) - Kartik

- - -

## context_aware_config-v0.50.0 - 2025-04-24
#### Bug Fixes
- Update experiment restrictions and default value of sort_by (#485) - (f7542f4) - Ayush Jain
- corrected sql constraint (#482) - (8052357) - PRATIK MISHRA
- Return 409 status code for duplicate key violation in default config creation - (4ec50f2) - Saurav Suman
#### Features
- Paginate Context overrides page (#457) - (72a74b1) - Ayush Jain

- - -

## context_aware_config-v0.49.0 - 2025-04-17
#### Bug Fixes
- added tests for contexts (along with bug-fixes) - (1f53762) - Shubhranshu Sanjeev
#### Features
- smithy models - (2958cce) - PRATIK MISHRA
- dependent dimensions - (5a89f5b) - Ankit Kumar Mahato

- - -

## context_aware_config-v0.48.0 - 2025-04-03
#### Features
- add autocomplete functions - (1f39003) - Kartik
#### Miscellaneous Chores
- **(deps)** bump axios in /crates/context_aware_config - (530a917) - dependabot[bot]

- - -

## context_aware_config-v0.47.0 - 2025-03-10
#### Bug Fixes
- function bug fix (#433) - (6041461) - PRATIK MISHRA
#### Features
- add key filter for default config - (d29bc18) - Datron

- - -

## context_aware_config-v0.46.2 - 2025-02-28
#### Bug Fixes
- optimize db query for update (#390) - (258933f) - PRATIK MISHRA
- scope ownership in get config HP mode - (e9470c2) - Kartik
- Fixed clippy warnings - (88bbfe9) - ShreyBana

- - -

## context_aware_config-v0.46.1 - 2025-02-14
#### Bug Fixes
- Update experiments page - (d0c8d4e) - ayush.jain@juspay.in
- using schema_name in redis key - (18dfc5d) - Kartik

- - -

## context_aware_config-v0.46.0 - 2025-01-23
#### Bug Fixes
- mandatory dimensions with workspaces (#370) - (e5b8097) - Datron
- Resolving general pending issues (#375) - (d3e2e34) - Ayush Jain
- get types test failure - (d72ae46) - Shubhranshu Sanjeev
- experiment handlers to send org_id - (571f201) - Kartik
- add org tests - (deab731) - Pratik Mishra
- read from workspaces table when showing the dropdown - (1594218) - Kartik
- added missing returning DSLs - (c6735b3) - Shubhranshu Sanjeev
#### Features
- workspace-ui - (4ccd9c6) - Ankit.Mahato
- added description and comment (#284) - (4e0006c) - sauraww
- Add auth via OAUTH2 (#321) - (f5092f8) - Ayush Jain
- Use Common db model types in frontend (#291) - (e68782d) - Ayush Jain
- added update api for default config (#310) - (e6ca4de) - sauraww
#### Miscellaneous Chores
- formatting - (c3a1ca1) - Shubhranshu Sanjeev
#### Refactoring
- OrgId, WorkspaceId, SchemaName cleanup and refactor (#379) - (470ab48) - Ayush Jain
- workspace ui & form (#373) - (9dca3aa) - Shubhranshu Sanjeev
- added schema_name dsl to cac queries - (73d6ba2) - Shubhranshu Sanjeev
- merge cac and experimentation schemas - (51367a6) - Kartik

- - -

## context_aware_config-v0.45.0 - 2025-01-06
#### Bug Fixes
- add unique position contraint as deferred (#330) - (2f507df) - PRATIK MISHRA
#### Features
- Replace priority with position (#299) - (61e052a) - PRATIK MISHRA
- Use dimension[] for dimension params in context/list (#303) - (0eb9086) - Ayush Jain
- search and sort experiments - (95b87c5) - Datron
#### Miscellaneous Chores
- **(deps)** bump cross-spawn in /crates/context_aware_config - (ec36576) - dependabot[bot]

- - -

## context_aware_config-v0.44.0 - 2024-12-04
#### Features
- priority recompute restructure (#279) - (849063d) - PRATIK MISHRA

- - -

## context_aware_config-v0.43.0 - 2024-12-02
#### Bug Fixes
- Filter config by prefix (#293) - (c2e5726) - Ayush Jain
#### Features
- Revert seperate crate creation - (a6e905d) - ayush.jain@juspay.in
- Renaming - (e987e40) - ayush.jain@juspay.in
- Cac model types migration - (b15f1b7) - ayush.jain@juspay.in

- - -

## context_aware_config-v0.42.0 - 2024-11-20
#### Bug Fixes
- Add pagination to list APIs (#209) - (c155bb0) - Ankit Kumar Mahato
#### Features
- sort_by and created_by filter params for context/list (#275) - (ed5442f) - Ayush Jain
- add cache in cac client (#268) - (0cd82dd) - PRATIK MISHRA

- - -

## context_aware_config-v0.41.0 - 2024-10-23
#### Bug Fixes
- locust files - (2a1e4fe) - Kartik
#### Features
- Search contexts by dimension values (#264) - (12743af) - Ayush Jain
- add high performance mode with redis - (adc2712) - Kartik

- - -

## context_aware_config-v0.40.0 - 2024-10-08
#### Bug Fixes
- add prefix filter in resolve endpoint (#259) - (4e47d08) - Ankit Kumar Mahato
#### Features
- get config-versions api (#248) - (260392c) - Ankit Kumar Mahato

- - -

## context_aware_config-v0.39.0 - 2024-09-30
#### Bug Fixes
- Dependency pruning (#250) - (8b68900) - Ayush Jain
#### Features
- Tenant specific config support via .cac.toml (#246) - (ffc247e) - Ayush Jain
#### Miscellaneous Chores
- Delete SuperpositionUser trait (#251) - (e77ae0b) - Ayush Jain

- - -

## context_aware_config-v0.38.0 - 2024-09-06
#### Bug Fixes
- update function time from 2s to 10s for network requests (#211) - (188683b) - Datron
- return default config object when created (#208) - (8118e5c) - Datron
#### Features
- delete dimension api and ui (#213) - (01cdc18) - PRATIK MISHRA
#### Miscellaneous Chores
- **(deps)** bump axios in /crates/context_aware_config - (6c46c94) - dependabot[bot]

- - -

## context_aware_config-v0.37.0 - 2024-08-14
#### Bug Fixes
- changing aws kms library to aws-sdk-kms to rusto (#203) - (a455f93) - namit goel
- newtypes for entity fields (#199) - (49562b7) - PRATIK MISHRA
#### Features
- Mandatory dimensions feature (#173) - (8d95a30) - Ankit Kumar Mahato

- - -

## context_aware_config-v0.36.1 - 2024-08-08
#### Bug Fixes
- jsonschema for dimension and remove default_config's jsonsschema check (#197) - (89a23af) - PRATIK MISHRA
- add last modified to all tables (#192) - (d41195c) - PRATIK MISHRA
- api validation with new types (#146) - (66ad741) - PRATIK MISHRA
- Snapshot version parsing (#193) - (f3f4535) - Ayush Jain
- resolve page issue (#180) - (73b5dbc) - Ankit Kumar Mahato
- remove process, filter env variables (#174) - (710c69d) - PRATIK MISHRA

- - -

## context_aware_config-v0.36.0 - 2024-07-17
#### Bug Fixes
- update axios version in cac crate (#162) - (ff1cde6) - PRATIK MISHRA
- rename experiment test folders in postman to work on linux machines - (6526fa2) - Kartik
#### Features
- Add fetch context from context condition (#168) - (6dd17f8) - Ayush Jain

- - -

## context_aware_config-v0.35.0 - 2024-07-11
#### Bug Fixes
- undo stringify of last_modified timestamp (#154) - (8334925) - PRATIK MISHRA
- x-config-version in get config and experiments response (#152) - (1a429a9) - Ayush Jain
#### Features
- move apperror to superposition_types - (f1c8395) - Pratik Mishra

- - -

## context_aware_config-v0.34.3 - 2024-07-01
#### Bug Fixes
- default config regex validation (#141) - (29d3f1a) - Ankit Kumar Mahato

- - -

## context_aware_config-v0.34.2 - 2024-06-27
#### Bug Fixes
- allow positive i32 number for dimension priority in dimension create (#135) - (5e79ad8) - Ayush Jain

- - -

## context_aware_config-v0.34.1 - 2024-06-20
#### Bug Fixes
- Use jsonlogc's partial_apply for config and experiment filtering (#127) - (97bf39b) - Ayush Jain

- - -

## context_aware_config-v0.34.0 - 2024-06-20
#### Features
- add config version header in api response (#87) - (213a21e) - PRATIK MISHRA

- - -

## context_aware_config-v0.33.0 - 2024-06-11
#### Bug Fixes
- unify actions column for default_config and custom_types - (bdcc902) - Kartik
- add patch_file in diesel.toml - (5ec9835) - Pratik Mishra
#### Features
- integrate type templates in forms - (3954d21) - Kartik
- add type templates UI - (c8f2e3a) - Kartik
- add custom types API endpoints - (c63192d) - Kartik
- snapshot changes - apis - (69588f6) - Pratik Mishra
#### Miscellaneous Chores
- rename upper case enum variants to use `PascalCase` names (#94) - (6d3f4ca) - Sanchith Hegde
- address some clippy lints (#85) - (001b8d4) - Sanchith Hegde
- simplify module structure and follow Rust 2018 edition module naming convention (#86) - (403ea59) - Sanchith Hegde

- - -

## context_aware_config-v0.32.0 - 2024-05-31
#### Bug Fixes
- stricter validation for key names in default config (#79) - (78a80c0) - Natarajan Kannan
#### Features
- Add local storage support (#78) - (9eee7f0) - Ankit Kumar Mahato

- - -

## context_aware_config-v0.31.0 - 2024-05-29
#### Bug Fixes
- disallow trailing . in key name (#77) - (57807d6) - Natarajan Kannan
- reject experiment contexts with `variantIds` (#29) - (092e568) - Shubhranshu Sanjeev
#### Features
- reducing context tool (#44) - (104f06d) - Sauravcv98
- added support for update , create and clone of override - (ebf38bd) - Saurav Suman
- add api for recompute priority (#17) - (b26d0f6) - PRATIK MISHRA
#### Miscellaneous Chores
- Add CI check to lint the .sql files based on rules defined in .editorconfig - (16bf460) - Hao

- - -

## context_aware_config-v0.30.0 - 2024-05-10
#### Bug Fixes
- for the first page redirect to default config page - (361054b) - ankit.mahato
#### Features
- delete default config api (#34) - (d5c001c) - PRATIK MISHRA

- - -

## context_aware_config-v0.29.0 - 2024-05-06
#### Bug Fixes
- fixed function template (#16) - (bb2df67) - Ankit Kumar Mahato
#### Features
- improved error communication on frontend, with toast component - (51838eb) - Shubhranshu Sanjeev
- ready for open source! - (f48db35) - Kartik
#### Miscellaneous Chores
- **(version)** v0.42.0 [skip ci] - (e4bc080) - Superposition Bot
- **(version)** v0.41.0 [skip ci] - (ceefd83) - Superposition Bot
- **(version)** v0.40.0 [skip ci] - (836b769) - Jenkins
- open source superposition - (b85a0a8) - Kartik

- - -

## context_aware_config-v0.29.0 - 2024-05-06
#### Bug Fixes
- fixed function template (#16) - (bb2df67) - Ankit Kumar Mahato
#### Features
- improved error communication on frontend, with toast component - (51838eb) - Shubhranshu Sanjeev
- ready for open source! - (f48db35) - Kartik
#### Miscellaneous Chores
- **(version)** v0.41.0 [skip ci] - (ceefd83) - Superposition Bot
- **(version)** v0.40.0 [skip ci] - (836b769) - Jenkins
- open source superposition - (b85a0a8) - Kartik

- - -

## context_aware_config-v0.28.0 - 2024-04-24
#### Features
- ready for open source! - (5f7af15) - Kartik
#### Miscellaneous Chores
- **(version)** v0.40.0 [skip ci] - (cdfe3f4) - Jenkins
- open source superposition - (cbd5b6f) - Kartik

- - -

## context_aware_config-v0.27.0 - 2024-04-18
#### Features
- ready for open source! - (b7d36be) - Kartik

- - -

## context-aware-config-v0.26.1 - 2024-04-17
#### Bug Fixes
- [PICAF-26653] removed audit log middleware and reduced max db connection pool size to 2 - (82022eb) - Saurav Suman

- - -

## context-aware-config-v0.26.0 - 2024-04-16
#### Features
- PICAF-26366 Add filter support to client - (f4c12c7) - ankit.mahato

- - -

## context-aware-config-v0.25.2 - 2024-04-10
#### Bug Fixes
- PICAF-26366 added service-prefix to functions endpoints - (5492072) - ankit.mahato
#### Refactoring
- [PICAF-26558] refactored service to use new error type and better error handling - (741f391) - Shubhranshu Sanjeev

- - -

## context-aware-config-v0.25.1 - 2024-04-08
#### Bug Fixes
- [PICAF-26346] add path to node_modules - (c4bc7b6) - Pratik Mishra

- - -

## context-aware-config-v0.25.0 - 2024-04-05
#### Features
- PICAF-26168-js-secure-sandbox - (566f8be) - Pratik Mishra

- - -

## context-aware-config-v0.24.2 - 2024-03-27
#### Bug Fixes
- PICAF-26454 JS validator functions to take config value and key - (656fe39) - ankit.mahato

- - -

## context-aware-config-v0.24.1 - 2024-03-21
#### Bug Fixes
- PICAF-26307 filter config fix - (aa114fb) - ankit.mahato

- - -

## context-aware-config-v0.24.0 - 2024-03-21
#### Features
- PICAF-26307 Filter Config by prefix - (c0a0bfe) - ankit.mahato

- - -

## context-aware-config-v0.23.2 - 2024-03-20
#### Bug Fixes
- PICAF-25884 Functions bug fixes - (8e7452b) - ankit.mahato

- - -

## context-aware-config-v0.23.1 - 2024-03-19
#### Bug Fixes
- [PICAF-26348] added routes without service prefix for b/w compatibility - (079c02d) - Shubhranshu Sanjeev
#### Documentation
- PICAF-25981: add intro doc and features - (d09ba53) - Natarajan Kannan

- - -

## context-aware-config-v0.23.0 - 2024-03-08
#### Features
- PICAF-25884 Added function validation for context and default_config - (990b729) - ankit.mahato

- - -

## context-aware-config-v0.22.0 - 2024-03-06
#### Features
- support more operations - (4db2c31) - Kartik Gajendra

- - -

## context-aware-config-v0.21.0 - 2024-03-04
#### Features
- PICAF-26185 Replace merge-strategy option for resolve/eval - (453cfb9) - ayush.jain@juspay.in

- - -

## context-aware-config-v0.20.0 - 2024-03-04
#### Features
- [PICAF-25877 add node to app directory - (9671875) - Pratik Mishra

- - -

## context-aware-config-v0.19.0 - 2024-02-29
#### Features
- [PICAF-25879] added test,publish api for functions - (050ab24) - Pratik Mishra

- - -

## context-aware-config-v0.18.2 - 2024-02-28
#### Bug Fixes
- [PICAF-26199] transpose columns in single experiment page for variants - (a1a8ac8) - Kartik

- - -

## context-aware-config-v0.18.1 - 2024-02-26
#### Bug Fixes
- [PICAF-26195] fix copy of experiment ID - (37e4c24) - Kartik

- - -

## context-aware-config-v0.18.0 - 2024-02-22
#### Bug Fixes
- PICAF-26157 Do not remove keys with null value on merge - (bd3c196) - ayush.jain@juspay.in
#### Features
- PICAF-25876 CRUD APIs for function validator - (7c0c963) - ankit.mahato

- - -

## context-aware-config-v0.17.0 - 2024-02-22
#### Features
- [PICAF-25877] js eval with node exec - (adc9b19) - Pratik Mishra

- - -

## context-aware-config-v0.16.0 - 2024-02-20
#### Features
- support for service prefix - (a2915b4) - Shubhranshu Sanjeev

- - -

## context-aware-config-v0.15.2 - 2024-02-19
#### Bug Fixes
- [PICAF-26004] better logging - (b3d1bc8) - Kartik

- - -

## context-aware-config-v0.15.1 - 2024-02-15
#### Bug Fixes
- fixing error message for experiment create and bulk context api - (bc0d7be) - Jenkins

- - -

## context-aware-config-v0.15.0 - 2024-01-31
#### Features
- [PICAF-25817] added authentication header for frontend apis - (3f90592) - Saurav Suman

- - -

## context-aware-config-v0.14.3 - 2024-01-29
#### Bug Fixes
- added partitions for audit_log table in cac schema - (d771050) - Shubhranshu Sanjeev

- - -

## context-aware-config-v0.14.2 - 2024-01-18
#### Bug Fixes
- error resolving pages with internal call to server - (084d08b) - Shubhranshu Sanjeev

- - -

## context-aware-config-v0.14.1 - 2024-01-12
#### Bug Fixes
- frontend build process - (cbdad01) - Shubhranshu Sanjeev

- - -

## context-aware-config-v0.14.0 - 2024-01-04
#### Bug Fixes
- fixed ci-test to support multi-tenant setup - (916b75d) - Shubhranshu Sanjeev
#### Features
- working resolve page - (803dfbd) - Kartik Gajendra
- fixed theme + ui changes + form validation + context validation error handling - (6cf5929) - Saurav Suman
- working experiments page - (9a1d74c) - Kartik Gajendra
- added experiment-list page - (ee462fd) - Shubhranshu Sanjeev
- experiment UI - (24e1b56) - Kartik Gajendra
- ui for cac and exp - (41f884f) - Shubhranshu Sanjeev
#### Miscellaneous Chores
- formatted code + cleanup - (6d4874b) - Shubhranshu Sanjeev
#### Refactoring
- fixed warnings, added redirection for home page and script for setting up the project - (6b21fb9) - Saurav Suman

- - -

## context-aware-config-v0.13.2 - 2023-12-27
#### Bug Fixes
- [PICAF-25568] array validation for in condition - (a45ac4a) - Pratik Mishra
- PICAF-24961 fix json schema validation - (ed6f814) - ankit.mahato

- - -

## context-aware-config-v0.13.1 - 2023-11-22
#### Bug Fixes
- PICAF-25066 sort json while context creation - (3bd7a97) - Pratik Mishra

- - -

## context-aware-config-v0.13.0 - 2023-11-16
#### Features
- update default keys - (d6b9992) - ankit.mahato

- - -

## context-aware-config-v0.12.0 - 2023-11-11
#### Features
- added format check in the JenkinsFile(PICAF-24813) - (4fdf864) - Saurav Suman
- added frontend crate,combined frontend and backend binaries (PICAF-24540) - (ee084ba) - Saurav Suman
#### Miscellaneous Chores
- [PICAF-24778] move dependencies to workspaces - (38a524f) - Kartik Gajendra

- - -

## context-aware-config-v0.11.0 - 2023-11-08
#### Bug Fixes
- make sure envs with defaults prevent failure - (aac0303) - Kartik Gajendra
#### Features
- [PICAF-24779] integrate authorize middleware - (4a582f3) - Kartik Gajendra

- - -

## context-aware-config-v0.10.2 - 2023-10-31
#### Bug Fixes
- PICAF-25020 x-tenant header mandate removed for OPTIONS calls - (9ee39b5) - Ritick Madaan

- - -

## context-aware-config-v0.10.1 - 2023-10-27
#### Bug Fixes
- fixed failing health check (x-tenant header not set) - (23af679) - Shubhranshu Sanjeev

- - -

## context-aware-config-v0.10.0 - 2023-10-25
#### Features
- added multi-tenant support - (5d34e78) - Shubhranshu Sanjeev
- added middleware and FromRequest for tenant and app scope info - (07a64ad) - Shubhranshu Sanjeev
#### Refactoring
- moved tables and types out of cac_v1 schema - (f70a0c5) - Shubhranshu Sanjeev

- - -

## context-aware-config-v0.9.0 - 2023-10-20
#### Features
- PICAF-23643 - Dimension value schema validation on context-addition - (b2fad9e) - Prasanna P

- - -

## context-aware-config-v0.8.0 - 2023-10-10
#### Features
- support to update experiment override_keys and variants - (9432bf7) - Shubhranshu Sanjeev
#### Refactoring
- resolved comments - (aefb03e) - Shubhranshu Sanjeev

- - -

## context-aware-config-v0.7.1 - 2023-10-10
#### Bug Fixes
- PICAF-24742 add migration for changing default_configs_keys - (55f8895) - Pratik Mishra

- - -

## context-aware-config-v0.7.0 - 2023-10-09
#### Features
- server's keep-alive time and db connection pool max size made configurable - (110ee00) - Ritick Madaan
#### Miscellaneous Chores
- database migration for dimensions table - (3a36c56) - Ritick Madaan

- - -

## context-aware-config-v0.6.1 - 2023-10-05
#### Bug Fixes
- [PICAF-24563] add user struct in delete context API - (9a0360d) - Kartik Gajendra

- - -

## context-aware-config-v0.6.0 - 2023-10-05
#### Features
- [PICAF-24563] added dashboard auth middleware - (955d9e9) - Kartik Gajendra
- PICAF-24664 cors middleware attached - (8cb4805) - Ritick Madaan

- - -

## context-aware-config-v0.5.1 - 2023-09-20
#### Bug Fixes
- PICAF-24507 patching overrides on default-config instead of merge - (2c09e32) - Ritick Madaan

- - -

## context-aware-config-v0.5.0 - 2023-09-12
#### Bug Fixes
- PICAF-24223 eval param fix - (9d4d678) - Pratik Mishra
#### Features
- PICAF-24223 Adding generic eval - (b94ce46) - Pratik Mishra
- Schema addition for Dimension values - (7960a67) - Prasanna P

- - -

## context-aware-config-v0.4.0 - 2023-09-06
#### Features
- [PICAF-24065] added pod information in response headers and logs - (5ee8a9c) - Kartik Gajendra

- - -

## context-aware-config-v0.3.0 - 2023-09-05
#### Features
- [PICAF-24073] add audit log search endpoint - (19f75c7) - Kartik Gajendra

- - -

## context-aware-config-v0.2.0 - 2023-09-05
#### Features
- PICAF-23598 implemented tracing-actix-web for logging - (63dee8c) - Ritick Madaan

- - -

## context-aware-config-v0.1.0 - 2023-09-01
#### Bug Fixes
- added middleware to insert version in response headers - (449eea4) - Shubhranshu Sanjeev
- PICAF-24023 sorting same priority contexts with created_at - (24852f5) - Ritick Madaan
- using audit log tstamp for checking last-modified - (2ccaa7e) - Shubhranshu Sanjeev
- calling cac apis for creating context - (a7d92f5) - Shubhranshu Sanjeev
- PICAF-23545 updated response-type of /context/bulk-operations api - (1640986) - Ritick Madaan
#### Continuous Integration
- PICAF-23646 enabling tests in pr builds - (d09f566) - Ritick Madaan
#### Features
- added log table for all cac_v1 tables - (88a3328) - Shubhranshu Sanjeev
- [PICAF-23632] added experimentation client with few fixes - (9a31815) - Kartik Gajendra
#### Refactoring
- improvements to APIs - (60bf5c0) - Shubhranshu Sanjeev
- moved cac to cargo workspaces - (1855ef8) - Shubhranshu Sanjeev

- - -

Changelog generated by [cocogitto](https://github.com/cocogitto/cocogitto).