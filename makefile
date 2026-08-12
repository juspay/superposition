SMITHY_BUILD_SRC := smithy/output/source
SMITHY_CLIENT_DIR := clients/generated/smithy
IMAGE_NAME ?= context-aware-config
DOCKER_DNS ?= localhost
SHELL := /usr/bin/env bash
FEATURES ?= ssr
FE_FEATURES ?= hydrate
CARGO_FLAGS := --color always --no-default-features

HEADLESS := $(filter true 1 yes,$(HEADLESS_SUPERPOSITION))
ifdef HEADLESS
FRONTEND_TARGET :=
else
FRONTEND_TARGET := frontend
override FEATURES += frontend
endif
EXCLUDE_PACKAGES := experimentation_client_integration_example superposition_sdk
FMT_EXCLUDE_PACKAGES_REGEX := $(shell echo "$(EXCLUDE_PACKAGES)" | sed "s/ /|/g")
LINT_FLAGS := --workspace --all-targets --all-features $(addprefix --exclude ,$(EXCLUDE_PACKAGES)) --no-deps
COMPONENT_NAME_FLAGS :=
CARGO_TARGET_DIR := $(shell cargo metadata --no-deps --format-version 1 | jq -r .target_directory)

# Get all workspace members and filter out excluded ones
#
define get_workspace_members
	cargo metadata --format-version 1 --no-deps | \
	jq -r '.workspace_members[]' | \
	awk -F '#' '{print $$1;}' | awk -F '/' '{print $$NF;}' | \
	grep -v -E '$(FMT_EXCLUDE_PACKAGES_REGEX)'
endef

WORKSPACE_MEMBERS := $(shell $(get_workspace_members))

# Create the package flags for cargo fmt
FMT_PACKAGE_FLAGS := $(addprefix -p ,$(WORKSPACE_MEMBERS))
LEPTOS_PACKAGES := $(addprefix crates/,$(WORKSPACE_MEMBERS))
WASM_PACK_MODE ?= --dev
HAS_DOCKER := $(shell command -v docker > /dev/null; echo $$?)
HAS_PODMAN := $(shell command -v podman > /dev/null; echo $$?)
ifeq ($(HAS_DOCKER),0)
  DOCKER := docker
else ifeq ($(HAS_PODMAN),0)
  DOCKER := podman
  export PODMAN_COMPOSE_WARNING_LOGS = false
else
  $(error "Neither docker nor podman found, please install one of them.")
endif
COMPOSE := $(DOCKER) compose

define read-container-name
	yq -r '.services.$(1).container_name' docker-compose.yaml
endef
define check-container
	$(DOCKER) ps | grep $(1) 2>&1 > /dev/null; echo $$?
endef
DB_CONTAINER_NAME = $(shell $(call read-container-name,postgres))
DB_UP = $(shell $(call check-container,$(DB_CONTAINER_NAME)))
LSTACK_CONTAINER_NAME = $(shell $(call read-container-name,localstack))
LSTACK_UP = $(shell $(call check-container,$(LSTACK_CONTAINER_NAME)))
SMITHY_LOCAL_REPO ?= $(CURDIR)/smithy/.local-m2
export SMITHY_MAVEN_REPOS = file://$(SMITHY_LOCAL_REPO)|https://sandbox.assets.juspay.in/smithy/m2|https://repo1.maven.org/maven2

.PHONY: amend \
	amend-no-edit \
	backend \
	bindings-test \
	build \
	check \
	cleanup \
	clients \
	commit \
	db \
	db-init \
	default \
	env-file \
	fmt \
	frontend \
	get-password \
	grafana-local \
	kill \
	legacy_db_setup \
	leptosfmt \
	lint \
	lint-fix \
	local-docs-view \
	localstack \
	migration \
	node-dependencies \
	provider-template \
	run \
	run_legacy \
	schema-file \
	setup \
	setup-clients \
	skills-update \
	smithy-api-docs \
	smithy-build \
	smithy-clean \
	smithy-clean-build \
	smithy-local-build \
	smithy-clients \
	smithy-updates \
	superposition \
	superposition-example \
	superposition_dev \
	superposition_legacy \
	symlink-target \
	tailwind \
	test \
	test-hs-provider \
	test-js-provider \
	test-kotlin-provider \
	test-py-provider \
	test-rust-provider \
	uniffi-bindings \
	validate-aws-connection \
	validate-psql-connection

env-file:
	@if ! [ -e .env ]; then \
		echo ".env missing, copying .env.example as .env" && \
		cp .env.example .env; \
	fi

db:
ifndef CI
ifeq ($(DB_UP),1)
	$(COMPOSE) up -d postgres
endif
else
	@echo "Skipping postgres container-setup in CI."
endif
	@echo "Verifying postgres readiness..."
	@while ! pg_isready -h $(DOCKER_DNS) -p 5432; do sleep 0.5; done

localstack:
ifndef CI
ifeq ($(LSTACK_UP),1)
	$(COMPOSE) up -d localstack
endif
else
	@echo "Skipping localstack container-setup in CI."
endif
	@echo "Verifying localstack readiness..."
	@while ! aws --no-cli-pager --endpoint-url=http://$(DOCKER_DNS):4566 --region=ap-south-1 sts get-caller-identity; do \
		sleep 0.5; \
	done

db-init:
	set -a; . .env; set +a; psql "$$DATABASE_URL" -f superposition.sql

cleanup:
	-$(DOCKER) rm -f $$($(DOCKER) container ls --filter name=^superposition -a -q)
	-$(DOCKER) rmi -f $$($(DOCKER) images | grep $(DB_CONTAINER_NAME) | cut -f 10 -d " ")

migration: cleanup db
	diesel migration run --locked-schema --config-file=crates/superposition_types/src/database/diesel.toml
	$(COMPOSE) down

legacy_db_setup:
	grep 'DATABASE_URL=' .env | sed -e 's/DATABASE_URL=//' | xargs ./scripts/legacy-db-setup.sh

validate-aws-connection:
	aws --no-cli-pager --endpoint-url=http://$(DOCKER_DNS):4566 --region=ap-south-1 sts get-caller-identity

validate-psql-connection:
	pg_isready -h $(DOCKER_DNS) -p 5432

node-dependencies:
	npm ci
	cd crates/frontend && npm ci --ignore-scripts

SETUP_DEPS = env-file db
ifdef CI
	SETUP_DEPS += db-init
endif
setup: $(SETUP_DEPS) node-dependencies setup-clients

setup-clients:
	cd  clients/javascript/sdk && npm ci &&\
		npm run build:cjs &&\
		npm run build:types &&\
		npm run build:es
	cd tests && bun install --frozen-lockfile

clients: smithy-clients setup-clients

kill:
	-@pkill -f $(CARGO_TARGET_DIR)/debug/superposition

get-password:
	export DB_PASSWORD=`./docker-compose/localstack/get_db_password.sh` && echo $$DB_PASSWORD

symlink-target:
	@if [ ! -e target ] && [ ! -L target ] && [ "$(CARGO_TARGET_DIR)" != "$$(pwd)/target" ]; then \
		ln -s $(CARGO_TARGET_DIR) target; \
	fi

superposition: CARGO_FLAGS += --features='$(FEATURES)'
superposition:
	cargo build $(CARGO_FLAGS) --bin superposition
	@cd $(CARGO_TARGET_DIR) && ln -s $(CURDIR)/node_modules node_modules || true

superposition-example:
	cargo run --bin cac-demo-app

superposition_legacy: CARGO_FLAGS += --features='$(FEATURES)
superposition_legacy: CARGO_FLAGS += superposition_types/disable_db_data_validation
superposition_legacy: CARGO_FLAGS += context_aware_config/disable_db_data_validation
superposition_legacy: CARGO_FLAGS += experimentation_platform/disable_db_data_validation'
superposition_legacy:
	cargo build $(CARGO_FLAGS) --bin superposition

superposition_dev: CARGO_FLAGS += --features='$(FEATURES)'
superposition_dev:
	# export DB_PASSWORD=`./docker-compose/localstack/get_db_password.sh`
	cargo watch -x 'run $(CARGO_FLAGS) --bin superposition'


frontend:
	cd crates/frontend && \
		wasm-pack build --target web $(WASM_PACK_MODE) --no-default-features --features '$(FE_FEATURES)'
	cd crates/frontend && \
		npx --no-install tailwindcss -i ./styles/tailwind.css -o ./pkg/style.css
	-rm -rf $(CARGO_TARGET_DIR)/site
	mkdir -p $(CARGO_TARGET_DIR)/site/pkg
	mv crates/frontend/pkg $(CARGO_TARGET_DIR)/site/
	cp -a crates/frontend/assets/. $(CARGO_TARGET_DIR)/site/

backend: CARGO_FLAGS += --features='$(FEATURES)' --color always
backend:
	-rm -rf $(CARGO_TARGET_DIR)/node_modules
	cargo build $(CARGO_FLAGS)

build: $(FRONTEND_TARGET) backend

run: kill db $(FRONTEND_TARGET) superposition symlink-target
	@$(CARGO_TARGET_DIR)/debug/superposition

%_run: kill db $(FRONTEND_TARGET) superposition
	@RUST_LOG=$* $(CARGO_TARGET_DIR)/debug/superposition

run_legacy: kill build db superposition_legacy
	@$(CARGO_TARGET_DIR)/debug/superposition

test: WASM_PACK_MODE=--profiling
test: setup $(FRONTEND_TARGET) superposition
	cargo test
	@echo "Running superposition"
	MASTER_ENCRYPTION_KEY=$${MASTER_ENCRYPTION_KEY:-"dGVzdC1tYXN0ZXIta2V5LTMyLWNoYXJhY3RlcnMtb2s="} \
		$(MAKE) run &
	@echo "Awaiting superposition boot..."
## FIXME Curl doesn't retry.
	@curl	--silent --retry 10 \
				--connect-timeout 2 \
				--retry-all-errors \
				'http://localhost:8080/health' 2>&1 > /dev/null
	cd tests && bun test:clean
	$(MAKE) bindings-test
	$(MAKE) kill

## npm run test
## FIXME Broken as requires hardcoded 'org_id'. Current test setup doesn't create
## deterministic 'org_id'.
# cd $(SMITHY_CLIENT_DIR)/ts && npm ci && npm test

tailwind:
	cd crates/frontend && npx --no-install tailwindcss -i ./styles/tailwind.css -o ./pkg/style.css --watch

smithy-clean:
	rm -rf smithy/output

smithy-local-build:
	@set -e; \
	if [ -z "$(SMITHY_RUST_CODEGEN_VERSION)" ] || [ -z "$(SMITHY_RUST_KOTLIN_VERSION)" ]; then \
		echo "usage: make smithy-local-build SMITHY_RUST_CODEGEN_VERSION=<ver> SMITHY_RUST_KOTLIN_VERSION=<ver> [SMITHY_LOCAL_REPO=<dir>]" >&2; \
		exit 1; \
	fi; \
	v=$(SMITHY_RUST_CODEGEN_VERSION); \
	for a in codegen-client codegen-core; do \
		dir="$(SMITHY_LOCAL_REPO)/software/amazon/smithy/rust/$$a/$$v"; \
		if [ ! -f "$$dir/$$a-$$v.pom" ]; then \
			mkdir -p "$$dir"; \
			base="https://repo1.maven.org/maven2/software/amazon/smithy/rust/$$a/$$v/$$a-$$v"; \
			curl -fsSL -o "$$dir/$$a-$$v.jar" "$$base.jar"; \
			curl -fsSL -o "$$dir/$$a-$$v.pom" "$$base.pom"; \
			sed -i.bak 's#<version>unspecified</version>#<version>$(SMITHY_RUST_KOTLIN_VERSION)</version>#g' "$$dir/$$a-$$v.pom" && rm -f "$$dir/$$a-$$v.pom.bak"; \
			for f in "$$dir/$$a-$$v.jar" "$$dir/$$a-$$v.pom"; do \
				shasum -a 1 "$$f" | cut -d' ' -f1 > "$$f.sha1"; \
				shasum -a 256 "$$f" | cut -d' ' -f1 > "$$f.sha256"; \
				shasum -a 512 "$$f" | cut -d' ' -f1 > "$$f.sha512"; \
				openssl md5 -r "$$f" | cut -d' ' -f1 > "$$f.md5"; \
			done; \
			echo "prepared $$a-$$v (kotlin-stdlib-jdk8 pinned to $(SMITHY_RUST_KOTLIN_VERSION))"; \
		fi; \
	done

smithy-build:
	cd smithy && smithy build

smithy-clean-build: smithy-clean smithy-build

smithy-clients: smithy-build
## Moving the Java client like this as smithy publishes it as a java project.
## Probably want to use that to publish it ourselves in the future.
	rm -rf clients/java/sdk/src/main/java
	mkdir -p clients/java/sdk/src/main/java
	cp -r $(SMITHY_BUILD_SRC)/java-client-codegen/*\
				clients/java/sdk/src/main/java
	git restore clients/java/sdk/src/main/java/io/juspay/superposition/client/auth/BasicAuthIdentityResolver.java
	git restore clients/java/sdk/src/main/java/io/juspay/superposition/client/auth/BearerTokenIdentityResolver.java

	rm -rf clients/python/sdk
	mkdir -p clients/python/sdk
	cp -r $(SMITHY_BUILD_SRC)/python-client-codegen/*\
				clients/python/sdk
	git restore clients/python/sdk/superposition_sdk/auth_helpers.py
	git restore clients/python/sdk/AUTH_README.md

	rm -rf clients/haskell/sdk
	mkdir -p clients/haskell/sdk
	cp -r $(SMITHY_BUILD_SRC)/haskell-client-codegen/*\
				clients/haskell/sdk

	rm -rf clients/javascript/sdk
	mkdir -p clients/javascript/sdk
	git restore clients/javascript/sdk/README.md
	cp -r $(SMITHY_BUILD_SRC)/typescript-client-codegen/*\
				clients/javascript/sdk
	git restore clients/javascript/sdk/LICENSE

	rm -rf crates/superposition_sdk
	mkdir -p crates/superposition_sdk
	git restore crates/superposition_sdk/README.md
	git restore crates/superposition_sdk/CHANGELOG.md
	cp -r $(SMITHY_BUILD_SRC)/rust-client-codegen/*\
				crates/superposition_sdk

	@for d in $(SMITHY_BUILD_SRC)/*-client-codegen; do \
		[ -d "$$d" ] || continue; \
		[[ "$$d" =~ "java" || "$$d" =~ "haskell" || "$$d" =~ "python" || "$$d" =~ "typescript" || "$$d" =~ "rust" ]] && continue; \
		name=$$(basename "$$d" -client-codegen); \
		mkdir -p "$(SMITHY_CLIENT_DIR)/$$name"; \
		cp -r "$$d"/* "$(SMITHY_CLIENT_DIR)/$$name"; \
	done
	git restore clients/python/sdk/README.md
	git restore LICENSE
	git apply --ignore-whitespace smithy/patches/*.patch
	python3 smithy/patches/fix_models.py clients/python/sdk/superposition_sdk/models.py

# API Documentation targets
smithy-api-docs: smithy-build
	rm -rf docs/docs/api
	mkdir -p docs/docs/api
	cp $(SMITHY_BUILD_SRC)/openapi/Superposition.openapi.json docs/docs/api/
	cd docs && npm ci && npm run openapi-docs

smithy-updates: smithy-clients smithy-api-docs

leptosfmt:
	leptosfmt $(LEPTOS_FMT_FLAGS) $(LEPTOS_PACKAGES)

# Note: Run make from the repository root for correct path exclusions!


lint-fix: LINT_FLAGS += --fix --allow-dirty --allow-staged
lint-fix: COMPONENT_NAME_FLAGS = --fix
lint-fix: lint

check: FMT_FLAGS += --check
check: LEPTOS_FMT_FLAGS += --check
check: LINT_FLAGS += -- -Dwarnings
check: fmt leptosfmt lint

# Target to run cargo fmt on filtered packages
fmt:
	@echo "Running cargo fmt on packages: $(WORKSPACE_MEMBERS)"
	cargo fmt $(FMT_PACKAGE_FLAGS)

lint:
	cargo clippy $(LINT_FLAGS)
	@./scripts/check_component_names.sh $(COMPONENT_NAME_FLAGS)

commit: check
	git commit $(COMMIT_FLAGS)

amend: COMMIT_FLAGS += --amend
amend: commit

amend-no-edit: COMMIT_FLAGS += --no-edit
amend-no-edit: amend

grafana-local:
	cd grafana && $(COMPOSE) up

local-docs-view: smithy-api-docs
	cd docs && npm start

default: dev-build frontend

schema-file:
	diesel migration run --config-file=crates/superposition_types/src/database/diesel.toml
	diesel print-schema > crates/superposition_types/src/database/schema.rs
	git apply crates/superposition_types/src/database/schema.patch
	diesel print-schema --schema superposition > crates/superposition_types/src/database/superposition_schema.rs
	git apply crates/superposition_types/src/database/superposition_schema.patch
	git apply crates/superposition_types/src/database/schema-timestamp-migration.patch

OS := $(shell uname -s)
ifeq ($(OS),Darwin)
  LIB_EXTENSION := dylib
else ifeq ($(OS),Linux)
  LIB_EXTENSION := so
else ifneq (,$(findstring MINGW,$(OS)))
  LIB_EXTENSION := dll
else ifneq (,$(findstring CYGWIN,$(OS)))
  LIB_EXTENSION := dll
else
  $(error Unsupported OS type: $(OS))
endif
uniffi-bindings:
	cargo build --package superposition_core --lib --release
	cargo run --bin uniffi-bindgen generate --library $(CARGO_TARGET_DIR)/release/libsuperposition_core.$(LIB_EXTENSION) --language kotlin --out-dir clients/java/bindings/src/main/kotlin --no-format
	cargo run --bin uniffi-bindgen generate --library $(CARGO_TARGET_DIR)/release/libsuperposition_core.$(LIB_EXTENSION) --language python --out-dir clients/python/bindings/superposition_bindings --no-format
	git apply uniffi/patches/*.patch

provider-template: setup superposition
	@$(CARGO_TARGET_DIR)/debug/superposition &
	@echo "Awaiting superposition boot..."
	@curl	--silent --retry 10 \
				--connect-timeout 2 \
				--retry-all-errors \
				'http://localhost:8080/health' 2>&1 > /dev/null

test-js-provider: provider-template
	cd clients/javascript/provider-sdk-tests && npm ci
	bash ./scripts/setup_provider_binaries.sh js
	# Unit tests, auto-discovered. Live in provider-sdk-tests/unit so the built `superposition-provider`
	# package (and its native binding) resolve; each self-runs and exits non-zero on failure. No live
	# server needed for these.
	for t in $(CURDIR)/clients/javascript/provider-sdk-tests/unit/test-*.mjs; do \
		echo "== $$t ==" && node "$$t" || exit 1; \
	done
	# Integration harness against the live server (now exercises the new LocalResolutionProvider).
	node clients/javascript/provider-sdk-tests/index.js
	$(MAKE) kill

test-py-provider: provider-template
	bash ./scripts/setup_provider_binaries.sh py
	cd clients/python/provider-sdk-tests && VERSION=1.0.0 uv sync
	# Unit tests, auto-discovered — no live server needed; run in the sdk-tests env so the native
	# binding is present. Each test_*.py self-runs via its __main__ block and exits non-zero on failure.
	for t in $(CURDIR)/clients/python/provider/test_*.py; do \
		echo "== $$t ==" && VERSION=1.0.0 uv run --directory clients/python/provider-sdk-tests python "$$t" || exit 1; \
	done
	# Integration harness against the live server
	VERSION=1.0.0 uv run --directory clients/python/provider-sdk-tests python main.py
	$(MAKE) kill

test-kotlin-provider: provider-template
	bash ./scripts/setup_provider_binaries.sh kotlin
	# Unit tests, auto-discovered. The @Tag("integration") ProviderTest is excluded by default in
	# build.gradle.kts (it needs a live server); everything else runs.
	cd clients/java && ./gradlew :openfeature-provider:test
	# Integration harness against the live server
	cd clients/java && ./gradlew :provider-sdk-tests:run
	$(MAKE) kill

test-rust-provider: provider-template
	cargo test --package superposition_provider --test integration_test -- --nocapture --ignored
	$(MAKE) kill
	-@pkill -f $(CARGO_TARGET_DIR)/debug/superposition

test-hs-provider: provider-template
	cd clients/haskell && \
		export LIBRARY_PATH=$(CARGO_TARGET_DIR)/debug:$$LIBRARY_PATH && \
		export LD_LIBRARY_PATH=$(CARGO_TARGET_DIR)/debug:$$LD_LIBRARY_PATH && \
		export DYLD_LIBRARY_PATH=$(CARGO_TARGET_DIR)/debug:$$DYLD_LIBRARY_PATH && \
		cabal run --project-file=cabal.project.ci provider-sdk-tests
	$(MAKE) kill

# Target to run all TOML bindings tests
bindings-test: uniffi-bindings
	@echo ""
	@echo ""
	@echo "========================================"
	@echo "Running Python TOML binding tests"
	@echo "========================================"
	@# Copy library to bindings directory for Python tests with platform-specific name
	@if [ "$$(uname)" = "Darwin" ]; then \
		if [ "$$(uname -m)" = "arm64" ]; then \
			cp $(CARGO_TARGET_DIR)/release/libsuperposition_core.dylib clients/python/bindings/superposition_bindings/libsuperposition_core-aarch64-apple-darwin.dylib; \
		else \
			cp $(CARGO_TARGET_DIR)/release/libsuperposition_core.dylib clients/python/bindings/superposition_bindings/libsuperposition_core-x86_64-apple-darwin.dylib; \
		fi \
	elif [ "$$(uname)" = "Linux" ]; then \
		cp $(CARGO_TARGET_DIR)/release/libsuperposition_core.so clients/python/bindings/superposition_bindings/libsuperposition_core-x86_64-unknown-linux-gnu.so; \
	else \
		cp $(CARGO_TARGET_DIR)/release/superposition_core.dll clients/python/bindings/superposition_bindings/libsuperposition_core-x86_64-pc-windows-msvc.dll; \
	fi
	cd clients/python/bindings && python3 test_toml_functions.py && python3 test_json_functions.py
	@echo ""
	@echo "========================================"
	@echo "Running JavaScript/TypeScript TOML binding tests"
	@echo "========================================"
	bash ./scripts/setup_provider_binaries.sh js bindings release
	cd clients/javascript/bindings && npm install && npm run build && node dist/test-toml.js && node dist/test-json.js
	@echo ""
	@echo "========================================"
	@echo "Running Java/Kotlin TOML binding tests"
	@echo "========================================"
	cd clients/java && SUPERPOSITION_LIB_PATH=$(CARGO_TARGET_DIR)/release ./gradlew bindings:test
	@echo ""
	@echo "========================================"
	@echo "Running Haskell TOML binding tests"
	@echo "========================================"
	cd clients/haskell/superposition-bindings && \
		export LIBRARY_PATH=$(CARGO_TARGET_DIR)/release:$$LIBRARY_PATH && \
		export LD_LIBRARY_PATH=$(CARGO_TARGET_DIR)/release:$$LD_LIBRARY_PATH && \
		export DYLD_LIBRARY_PATH=$(CARGO_TARGET_DIR)/release:$$DYLD_LIBRARY_PATH && \
		echo "packages: ." > cabal.project.local && \
		cabal test --project-file=cabal.project.local && \
		rm -f cabal.project.local
	@echo ""
	@echo "========================================"
	@echo "All TOML binding tests passed!"
	@echo "========================================"

# ── Skills Generation ──────────────────────────────────────────────────
# Generates AI-ready skills from the full documentation.
# Output:
#   .agents/skills/superposition/     — committed skill files (agents discover these)
#   scripts/skill_templates/packaged/ — zip/tar.gz uploads (local convenience, gitignored)
SKILLS_SRC := docs/docs
SKILLS_BUILD := /tmp/superposition-skill-build
SKILLS_PACKAGES := scripts/skill_templates/packaged
SKILLS_DEST := .agents/skills/superposition
SKILLS_TARGETS := claude openai gemini markdown

skills-update:
	@command -v skill-seekers >/dev/null 2>&1 || \
		{ echo "Installing skill-seekers via uv..."; uv tool install skill-seekers==3.10.0; }
	@echo "Creating skill from docs..."
	@rm -rf $(SKILLS_BUILD) $(SKILLS_DEST) $(SKILLS_PACKAGES)
	@skill-seekers create $(SKILLS_SRC) --name superposition --output $(SKILLS_BUILD) --quiet
	@echo "Installing to $(SKILLS_DEST)/..."
	@mkdir -p $(SKILLS_DEST) $(SKILLS_PACKAGES)
	@install -m644 $(SKILLS_BUILD)/SKILL.md $(SKILLS_DEST)/SKILL.md
	@cp -r $(SKILLS_BUILD)/references $(SKILLS_DEST)/reference
	@echo "Packaging for upload..."
	@for target in $(SKILLS_TARGETS); do \
		echo "  → $$target"; \
		skill-seekers package $(SKILLS_BUILD) --target $$target --no-open --skip-quality-check; \
	done
	@for f in $(SKILLS_BUILD)*.zip $(SKILLS_BUILD)*.tar.gz; do \
		[ -f "$$f" ] || continue; \
		base=$${f##*/}; \
		mv "$$f" "$(SKILLS_PACKAGES)/$${base/superposition-skill-build/superposition}"; \
	done
	@rm -rf $(SKILLS_BUILD)
	@echo ""
	@echo "Done."
	@echo "  Skill:    $(SKILLS_DEST)/SKILL.md"
	@echo "  Packages: $(SKILLS_PACKAGES)/"
