CREATE SCHEMA IF NOT EXISTS superposition;

CREATE TYPE superposition.org_status AS ENUM ('ACTIVE', 'INACTIVE', 'PENDING_KYB');

CREATE TABLE IF NOT EXISTS superposition.organisations (
    id VARCHAR(30) PRIMARY KEY NOT NULL,
    name TEXT NOT NULL,
    country_code VARCHAR(10),
    contact_email VARCHAR(255),
    contact_phone VARCHAR(15),
    created_by TEXT NOT NULL,
    admin_email TEXT NOT NULL,
    status superposition.org_status NOT NULL DEFAULT 'ACTIVE',
    sector VARCHAR(100),
    created_at TIMESTAMP WITHOUT TIME ZONE DEFAULT NOW () NOT NULL,
    updated_at TIMESTAMP WITHOUT TIME ZONE DEFAULT NOW () NOT NULL,
    updated_by TEXT NOT NULL
);

-- Indexes for optimizing queries
CREATE INDEX IF NOT EXISTS idx_organisation_contact_email ON superposition.organisations (contact_email);

CREATE INDEX IF NOT EXISTS idx_organisation_status ON superposition.organisations (status);

CREATE INDEX IF NOT EXISTS idx_organisation_created_at ON superposition.organisations (created_at);

CREATE INDEX IF NOT EXISTS idx_organisation_admin_email ON superposition.organisations (admin_email);

-- Create localorg organisation
INSERT INTO
    superposition.organisations (id, name, created_by, admin_email, updated_by)
VALUES
    (
        'localorg',
        'localorg',
        'admin@localorg.io',
        'admin@localorg.io',
        'admin@localorg.io'
    );

CREATE TYPE superposition.workspace_status AS ENUM ('ENABLED', 'DISABLED');
CREATE TABLE IF NOT EXISTS superposition.workspaces (
    organisation_id VARCHAR(30) NOT NULL,
    organisation_name TEXT NOT NULL,
    workspace_name VARCHAR(25) NOT NULL,
    workspace_schema_name TEXT NOT NULL,
    workspace_status superposition.WORKSPACE_STATUS NOT NULL,
    workspace_admin_email TEXT NOT NULL,
    created_by TEXT NOT NULL,
    last_modified_by TEXT NOT NULL,
    last_modified_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
    created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
    mandatory_dimensions TEXT [],
    CONSTRAINT organisation_workspace_pkey PRIMARY KEY (organisation_id, workspace_name),
    CONSTRAINT unique_workspace_schema_name UNIQUE (workspace_schema_name),
    CONSTRAINT fk_organisation FOREIGN KEY (organisation_id) REFERENCES superposition.organisations (id) ON DELETE RESTRICT ON UPDATE CASCADE
);
CREATE INDEX IF NOT EXISTS idx_workspace_name ON superposition.workspaces (workspace_name);
CREATE INDEX IF NOT EXISTS idx_last_modified_created_by ON superposition.workspaces (last_modified_by, created_by);

BEGIN;
-- Setup workspace schema
-- Your SQL goes here
CREATE EXTENSION IF NOT EXISTS "uuid-ossp";
--
-- Name: localorg_test; Type: SCHEMA; Schema: -; Owner: -
--
CREATE SCHEMA IF NOT EXISTS localorg_test;

--
-- Name: event_logger(); Type: FUNCTION; Schema: localorg_test; Owner: -
--
CREATE OR REPLACE FUNCTION localorg_test.event_logger() RETURNS trigger
    LANGUAGE plpgsql
    AS $$
DECLARE
    old_data json;
    new_data json;
BEGIN
    IF (TG_OP = 'UPDATE') THEN
        old_data := row_to_json(OLD);
        new_data := row_to_json(NEW);
        INSERT INTO localorg_test.event_log
            (table_name, user_name, action, original_data, new_data, query)
            VALUES (
                TG_TABLE_NAME::TEXT,
                session_user::TEXT,
                TG_OP,
                old_data,
                new_data,
                current_query()
            );
    ELSIF (TG_OP = 'DELETE') THEN
        old_data := row_to_json(OLD);
        INSERT INTO localorg_test.event_log
            (table_name, user_name, action, original_data, query)
            VALUES (
                TG_TABLE_NAME::TEXT,
                session_user::TEXT,
                TG_OP,
                old_data,
                current_query()
            );
    ELSIF (TG_OP = 'INSERT') THEN
        new_data = row_to_json(NEW);
        INSERT INTO localorg_test.event_log
            (table_name, user_name, action, new_data, query)
            VALUES (
                TG_TABLE_NAME::TEXT,
                session_user::TEXT,
                TG_OP,
                new_data,
                current_query()
            );
    END IF;
    RETURN NULL;
END;
$$;
SET default_tablespace = '';
SET default_table_access_method = heap;
--
-- Name: contexts; Type: TABLE; Schema: localorg_test; Owner: -
--
CREATE TABLE localorg_test.contexts (
    id character varying PRIMARY KEY,
    value json NOT NULL,
    override_id character varying NOT NULL,
    created_at timestamp with time zone DEFAULT CURRENT_TIMESTAMP NOT NULL,
    created_by character varying NOT NULL,
    priority integer DEFAULT 1 NOT NULL,
    override json DEFAULT '{}'::json NOT NULL
);
--
-- Name: default_configs; Type: TABLE; Schema: localorg_test; Owner: -
--
CREATE TABLE localorg_test.default_configs (
    key character varying PRIMARY KEY,
    value json NOT NULL,
    created_at timestamp with time zone DEFAULT CURRENT_TIMESTAMP NOT NULL,
    created_by character varying NOT NULL,
    schema json DEFAULT '{}'::json NOT NULL
);
--
-- Name: dimensions; Type: TABLE; Schema: localorg_test; Owner: -
--
CREATE TABLE localorg_test.dimensions (
    dimension character varying PRIMARY KEY,
    priority integer NOT NULL,
    created_at timestamp with time zone DEFAULT CURRENT_TIMESTAMP NOT NULL,
    created_by character varying NOT NULL,
    schema json DEFAULT '{}'::json NOT NULL
);
--
-- Name: event_log; Type: TABLE; Schema: localorg_test; Owner: -
--
CREATE TABLE IF NOT EXISTS localorg_test.event_log (
    id uuid DEFAULT uuid_generate_v4() NOT NULL,
    table_name text NOT NULL,
    user_name text NOT NULL,
    "timestamp" timestamp without time zone DEFAULT CURRENT_TIMESTAMP NOT NULL,
    action text NOT NULL,
    original_data json,
    new_data json,
    query text NOT NULL,
    PRIMARY KEY(id, timestamp)
) PARTITION BY RANGE ("timestamp");

--
-- Name: event_log_action_index; Type: INDEX; Schema: localorg_test; Owner: -
--
CREATE INDEX IF NOT EXISTS event_log_action_index ON ONLY localorg_test.event_log USING btree (action) INCLUDE ("timestamp", table_name);
--
-- Name: event_log_table_name_index; Type: INDEX; Schema: localorg_test; Owner: -
--
CREATE INDEX IF NOT EXISTS event_log_table_name_index ON ONLY localorg_test.event_log USING btree (table_name) INCLUDE (action, "timestamp");
--
-- Name: event_log_timestamp_index; Type: INDEX; Schema: localorg_test; Owner: -
--
CREATE INDEX IF NOT EXISTS event_log_timestamp_index ON ONLY localorg_test.event_log USING btree ("timestamp") INCLUDE (action, table_name);

--
-- Name: contexts contexts_audit; Type: TRIGGER; Schema: localorg_test; Owner: -
--
CREATE TRIGGER contexts_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_test.contexts FOR EACH ROW EXECUTE FUNCTION localorg_test.event_logger();
--
-- Name: default_configs default_configs_audit; Type: TRIGGER; Schema: localorg_test; Owner: -
--
CREATE TRIGGER default_configs_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_test.default_configs FOR EACH ROW EXECUTE FUNCTION localorg_test.event_logger();
--
-- Name: dimensions dimensions_audit; Type: TRIGGER; Schema: localorg_test; Owner: -
--
CREATE TRIGGER dimensions_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_test.dimensions FOR EACH ROW EXECUTE FUNCTION localorg_test.event_logger();
-- Your SQL goes here
CREATE EXTENSION IF NOT EXISTS "uuid-ossp";
--
-- Name: localorg_test; Type: SCHEMA; Schema: -; Owner: -
--
-- Name: experiment_status_type; Type: TYPE; Schema: localorg_test; Owner: -
--

--
-- Name: not_null_text; Type: DOMAIN; Schema: localorg_test; Owner: -
--
CREATE DOMAIN localorg_test.not_null_text AS text NOT NULL;
--
-- Name: event_logger(); Type: FUNCTION; Schema: localorg_test; Owner: -
--

DO $$ BEGIN
    CREATE TYPE public.experiment_status_type AS ENUM (
        'CREATED',
        'CONCLUDED',
        'INPROGRESS',
        'DISCARDED'
    );
EXCEPTION
    WHEN duplicate_object THEN null;
END $$;
--
-- Name: experiments; Type: TABLE; Schema: localorg_test; Owner: -
--
CREATE TABLE localorg_test.experiments (
    id bigint PRIMARY KEY,
    created_at timestamp with time zone DEFAULT CURRENT_TIMESTAMP NOT NULL,
    created_by text NOT NULL,
    last_modified timestamp with time zone DEFAULT now() NOT NULL,
    name text NOT NULL,
    override_keys localorg_test.not_null_text [] NOT NULL,
    status public.experiment_status_type NOT NULL,
    traffic_percentage integer NOT NULL,
    context json NOT NULL,
    variants json NOT NULL,
    last_modified_by text DEFAULT 'Null'::text NOT NULL,
    chosen_variant text,
    CONSTRAINT experiments_traffic_percentage_check CHECK ((traffic_percentage >= 0))
);
--
-- Name: experiment_created_date_index; Type: INDEX; Schema: localorg_test; Owner: -
--
CREATE INDEX experiment_created_date_index ON localorg_test.experiments USING btree (created_at) INCLUDE (id);
--
-- Name: experiment_last_modified_index; Type: INDEX; Schema: localorg_test; Owner: -
--
CREATE INDEX experiment_last_modified_index ON localorg_test.experiments USING btree (last_modified) INCLUDE (id, created_at);
--
-- Name: experiment_status_index; Type: INDEX; Schema: localorg_test; Owner: -
--
CREATE INDEX experiment_status_index ON localorg_test.experiments USING btree (status) INCLUDE (created_at, last_modified);
--
-- Name: experiments experiments_audit; Type: TRIGGER; Schema: localorg_test; Owner: -
--
CREATE TRIGGER experiments_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_test.experiments FOR EACH ROW EXECUTE FUNCTION localorg_test.event_logger();

------------ Parititions for 2025 -----------
CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2025m01 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2025-01-01') TO ('2025-02-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2025m02 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2025-02-01') TO ('2025-03-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2025m03 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2025-03-01') TO ('2025-04-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2025m04 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2025-04-01') TO ('2025-05-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2025m05 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2025-05-01') TO ('2025-06-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2025m06 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2025-06-01') TO ('2025-07-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2025m07 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2025-07-01') TO ('2025-08-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2025m08 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2025-08-01') TO ('2025-09-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2025m09 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2025-09-01') TO ('2025-10-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2025m10 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2025-10-01') TO ('2025-11-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2025m11 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2025-11-01') TO ('2025-12-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2025m12 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2025-12-01') TO ('2026-01-01');

------------ Parititions for 2026 -----------
CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2026m01 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2026-01-01') TO ('2026-02-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2026m02 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2026-02-01') TO ('2026-03-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2026m03 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2026-03-01') TO ('2026-04-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2026m04 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2026-04-01') TO ('2026-05-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2026m05 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2026-05-01') TO ('2026-06-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2026m06 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2026-06-01') TO ('2026-07-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2026m07 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2026-07-01') TO ('2026-08-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2026m08 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2026-08-01') TO ('2026-09-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2026m09 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2026-09-01') TO ('2026-10-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2026m10 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2026-10-01') TO ('2026-11-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2026m11 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2026-11-01') TO ('2026-12-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2026m12 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2026-12-01') TO ('2027-01-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2027m01 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2027-01-01') TO ('2027-02-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2027m02 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2027-02-01') TO ('2027-03-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2027m03 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2027-03-01') TO ('2027-04-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2027m04 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2027-04-01') TO ('2027-05-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2027m05 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2027-05-01') TO ('2027-06-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2027m06 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2027-06-01') TO ('2027-07-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2027m07 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2027-07-01') TO ('2027-08-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2027m08 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2027-08-01') TO ('2027-09-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2027m09 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2027-09-01') TO ('2027-10-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2027m10 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2027-10-01') TO ('2027-11-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2027m11 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2027-11-01') TO ('2027-12-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2027m12 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2027-12-01') TO ('2028-01-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2028m01 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2028-01-01') TO ('2028-02-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2028m02 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2028-02-01') TO ('2028-03-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2028m03 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2028-03-01') TO ('2028-04-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2028m04 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2028-04-01') TO ('2028-05-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2028m05 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2028-05-01') TO ('2028-06-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2028m06 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2028-06-01') TO ('2028-07-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2028m07 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2028-07-01') TO ('2028-08-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2028m08 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2028-08-01') TO ('2028-09-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2028m09 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2028-09-01') TO ('2028-10-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2028m10 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2028-10-01') TO ('2028-11-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2028m11 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2028-11-01') TO ('2028-12-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2028m12 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2028-12-01') TO ('2029-01-01');

-- Your SQL goes here
-- Name: functions; Type: TABLE; Schema: localorg_test; Owner: -
--
CREATE TABLE localorg_test.functions (
    function_name text PRIMARY KEY,
    published_code text,
    draft_code text NOT NULL,
    function_description text NOT NULL,
    published_runtime_version VARCHAR(16),
    draft_runtime_version VARCHAR(16) NOT NULL,
    published_at timestamp without time zone,
    draft_edited_at timestamp without time zone DEFAULT CURRENT_TIMESTAMP NOT NULL,
    published_by text,
    draft_edited_by text NOT NULL
);
--
-- Name: functions functions_audit; Type: TRIGGER; Schema: localorg_test; Owner: -
--
CREATE TRIGGER functions_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_test.functions FOR EACH ROW EXECUTE FUNCTION localorg_test.event_logger();
-- Your SQL goes here
ALTER TABLE localorg_test.dimensions ADD COLUMN function_name text NULL;

ALTER TABLE localorg_test.dimensions ADD FOREIGN KEY(function_name) REFERENCES localorg_test.functions(function_name);

ALTER TABLE localorg_test.default_configs ADD COLUMN function_name text NULL;

ALTER TABLE localorg_test.default_configs ADD FOREIGN KEY(function_name) REFERENCES localorg_test.functions(function_name);
-- Your SQL goes here
-- Name: functions; Type: TABLE; Schema: localorg_test; Owner: -
--
CREATE TABLE localorg_test.config_versions (
id bigint PRIMARY KEY,
config json NOT NULL,
config_hash TEXT NOT NULL,
tags varchar(100) [] check (array_position(tags, null) is null),
created_at timestamp without time zone DEFAULT CURRENT_TIMESTAMP NOT NULL
);
CREATE INDEX IF NOT EXISTS config_verions_tags_index ON localorg_test.config_versions USING gin(tags);
CREATE INDEX IF NOT EXISTS config_versions_id_index ON localorg_test.config_versions(id);
-- Your SQL goes here
CREATE TABLE IF NOT EXISTS localorg_test.type_templates (
    type_name TEXT PRIMARY KEY,
    type_schema JSON NOT NULL,
    created_by TEXT NOT NULL,
    created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
    last_modified TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL
);
CREATE INDEX IF NOT EXISTS type_templates_index ON localorg_test.type_templates(type_name);
CREATE INDEX IF NOT EXISTS type_templates_created_at_index ON localorg_test.type_templates(created_at);
CREATE INDEX IF NOT EXISTS type_templates_last_modifed_index ON localorg_test.type_templates(last_modified);
-- Your SQL goes here

ALTER TABLE localorg_test.functions
add column last_modified_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
add column last_modified_by varchar(200) not null default('null');

ALTER TABLE localorg_test.dimensions
add column last_modified_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
add column last_modified_by varchar(200) not null default('null');

ALTER TABLE localorg_test.contexts
add column last_modified_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
add column last_modified_by varchar(200) not null default('null');

ALTER TABLE localorg_test.default_configs
add column last_modified_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
add column last_modified_by varchar(200) not null default('null');

ALTER TABLE localorg_test.type_templates
rename column last_modified to last_modified_at;

ALTER TABLE localorg_test.type_templates
add column last_modified_by varchar(200) not null default('null');
-- Your SQL goes here
ALTER TABLE localorg_test.dimensions
add column position integer DEFAULT 0 NOT NULL;
ALTER TABLE localorg_test.contexts
add column weight numeric(1000, 0) DEFAULT 1 NOT NULL;
CREATE INDEX IF NOT EXISTS idx_contexts_weight ON localorg_test.contexts(weight);
-- Your SQL goes here
ALTER TABLE localorg_test.dimensions
ALTER COLUMN priority SET DEFAULT 1;

ALTER TABLE localorg_test.dimensions
ADD CONSTRAINT dimension_unique_position UNIQUE (position) DEFERRABLE INITIALLY DEFERRED;

ALTER TABLE localorg_test.contexts ADD COLUMN IF NOT EXISTS description TEXT NOT NULL;
ALTER TABLE localorg_test.contexts ADD COLUMN IF NOT EXISTS change_reason TEXT NOT NULL;

ALTER TABLE localorg_test.dimensions ADD COLUMN IF NOT EXISTS description TEXT NOT NULL;
ALTER TABLE localorg_test.dimensions ADD COLUMN IF NOT EXISTS change_reason TEXT NOT NULL;

ALTER TABLE localorg_test.default_configs ADD COLUMN IF NOT EXISTS description TEXT NOT NULL;
ALTER TABLE localorg_test.default_configs ADD COLUMN IF NOT EXISTS change_reason TEXT NOT NULL;

ALTER TABLE localorg_test.type_templates ADD COLUMN IF NOT EXISTS description TEXT NOT NULL;
ALTER TABLE localorg_test.type_templates ADD COLUMN IF NOT EXISTS change_reason TEXT NOT NULL;

ALTER TABLE localorg_test.functions RENAME COLUMN function_description TO description;
ALTER TABLE localorg_test.functions ADD COLUMN IF NOT EXISTS change_reason TEXT NOT NULL;

ALTER TABLE localorg_test.config_versions ADD COLUMN IF NOT EXISTS description TEXT NOT NULL;

ALTER TABLE localorg_test.experiments ADD COLUMN IF NOT EXISTS description TEXT NOT NULL;
ALTER TABLE localorg_test.experiments ADD COLUMN IF NOT EXISTS change_reason TEXT NOT NULL;
INSERT INTO localorg_test.dimensions (
        dimension,
        priority,
        created_at,
        created_by,
        schema,
        function_name,
        description,
        change_reason
    )
VALUES (
        'variantIds',
        0,
        CURRENT_TIMESTAMP,
        'default@superposition.io',
        '{"type": "string","pattern": ".*"}'::json,
        null,
        'variantIds are used by experimentation module to manage and select variations',
        'initial setup'
);

INSERT INTO localorg_test.type_templates(type_name, type_schema, created_by, created_at, last_modified_by, last_modified_at, description, change_reason)
VALUES (
        'Number',
        '{"type": "integer"}',
        'user@superposition.io',
        NOW(),
        'user@superposition.io',
        NOW(),
        'Number type is used to represent numeric values',
        'initial setup'
    ),
    (
        'Decimal',
        '{"type": "number"}',
        'user@superposition.io',
        NOW(),
        'user@superposition.io',
        NOW(),
        'Decimal type is used to represent decimal values',
        'initial setup'
    ),
    (
        'Boolean',
        '{"type": "boolean"}',
        'user@superposition.io',
        NOW(),
        'user@superposition.io',
        NOW(),
        'Boolean type is used to represent true/false values',
        'initial setup'
    ),
    (
        'Enum',
        '{"type": "string", "enum": ["android", "ios"]}',
        'user@superposition.io',
        NOW(),
        'user@superposition.io',
        NOW(),
        'Enum type is used to represent a fixed set of values',
        'initial setup'
    ),
    (
        'Pattern',
        '{"type": "string", "pattern": ".*"}',
        'user@superposition.io',
        NOW(),
        'user@superposition.io',
        NOW(),
        'Pattern type is used to represent a string that matches a specific pattern',
        'initial setup'
    );

-- Create older partitions
-- 2023-2024
CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2023m01 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2023-01-01') TO ('2023-02-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2023m02 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2023-02-01') TO ('2023-03-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2023m03 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2023-03-01') TO ('2023-04-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2023m04 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2023-04-01') TO ('2023-05-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2023m05 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2023-05-01') TO ('2023-06-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2023m06 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2023-06-01') TO ('2023-07-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2023m07 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2023-07-01') TO ('2023-08-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2023m08 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2023-08-01') TO ('2023-09-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2023m09 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2023-09-01') TO ('2023-10-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2023m10 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2023-10-01') TO ('2023-11-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2023m11 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2023-11-01') TO ('2023-12-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2023m12 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2023-12-01') TO ('2024-01-01');

-- 2024-2025
CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2024m01 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2024-01-01') TO ('2024-02-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2024m02 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2024-02-01') TO ('2024-03-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2024m03 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2024-03-01') TO ('2024-04-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2024m04 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2024-04-01') TO ('2024-05-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2024m05 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2024-05-01') TO ('2024-06-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2024m06 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2024-06-01') TO ('2024-07-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2024m07 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2024-07-01') TO ('2024-08-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2024m08 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2024-08-01') TO ('2024-09-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2024m09 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2024-09-01') TO ('2024-10-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2024m10 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2024-10-01') TO ('2024-11-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2024m11 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2024-11-01') TO ('2024-12-01');

CREATE TABLE IF NOT EXISTS localorg_test.event_log_y2024m12 PARTITION OF localorg_test.event_log FOR
VALUES
FROM ('2024-12-01') TO ('2025-01-01');

-- Insert entry into workspaces table
INSERT INTO superposition.workspaces (
    organisation_id,
    organisation_name,
    workspace_name,
    workspace_schema_name,
    workspace_status,
    workspace_admin_email,
    created_by,
    last_modified_by,
    mandatory_dimensions
) VALUES (
    'localorg',
    'localorg',
    'test',
    'localorg_test',
    'ENABLED',
    'admin@localorg.io',
    'admin@localorg.io',
    'admin@localorg.io',
    null
);

-- Setup workspace schema
-- Your SQL goes here
CREATE EXTENSION IF NOT EXISTS "uuid-ossp";
--
-- Name: localorg_dev; Type: SCHEMA; Schema: -; Owner: -
--
CREATE SCHEMA IF NOT EXISTS localorg_dev;

--
-- Name: event_logger(); Type: FUNCTION; Schema: localorg_dev; Owner: -
--
CREATE OR REPLACE FUNCTION localorg_dev.event_logger() RETURNS trigger
    LANGUAGE plpgsql
    AS $$
DECLARE
    old_data json;
    new_data json;
BEGIN
    IF (TG_OP = 'UPDATE') THEN
        old_data := row_to_json(OLD);
        new_data := row_to_json(NEW);
        INSERT INTO localorg_dev.event_log
            (table_name, user_name, action, original_data, new_data, query)
            VALUES (
                TG_TABLE_NAME::TEXT,
                session_user::TEXT,
                TG_OP,
                old_data,
                new_data,
                current_query()
            );
    ELSIF (TG_OP = 'DELETE') THEN
        old_data := row_to_json(OLD);
        INSERT INTO localorg_dev.event_log
            (table_name, user_name, action, original_data, query)
            VALUES (
                TG_TABLE_NAME::TEXT,
                session_user::TEXT,
                TG_OP,
                old_data,
                current_query()
            );
    ELSIF (TG_OP = 'INSERT') THEN
        new_data = row_to_json(NEW);
        INSERT INTO localorg_dev.event_log
            (table_name, user_name, action, new_data, query)
            VALUES (
                TG_TABLE_NAME::TEXT,
                session_user::TEXT,
                TG_OP,
                new_data,
                current_query()
            );
    END IF;
    RETURN NULL;
END;
$$;
SET default_tablespace = '';
SET default_table_access_method = heap;
--
-- Name: contexts; Type: TABLE; Schema: localorg_dev; Owner: -
--
CREATE TABLE localorg_dev.contexts (
    id character varying PRIMARY KEY,
    value json NOT NULL,
    override_id character varying NOT NULL,
    created_at timestamp with time zone DEFAULT CURRENT_TIMESTAMP NOT NULL,
    created_by character varying NOT NULL,
    priority integer DEFAULT 1 NOT NULL,
    override json DEFAULT '{}'::json NOT NULL
);
--
-- Name: default_configs; Type: TABLE; Schema: localorg_dev; Owner: -
--
CREATE TABLE localorg_dev.default_configs (
    key character varying PRIMARY KEY,
    value json NOT NULL,
    created_at timestamp with time zone DEFAULT CURRENT_TIMESTAMP NOT NULL,
    created_by character varying NOT NULL,
    schema json DEFAULT '{}'::json NOT NULL
);
--
-- Name: dimensions; Type: TABLE; Schema: localorg_dev; Owner: -
--
CREATE TABLE localorg_dev.dimensions (
    dimension character varying PRIMARY KEY,
    priority integer NOT NULL,
    created_at timestamp with time zone DEFAULT CURRENT_TIMESTAMP NOT NULL,
    created_by character varying NOT NULL,
    schema json DEFAULT '{}'::json NOT NULL
);
--
-- Name: event_log; Type: TABLE; Schema: localorg_dev; Owner: -
--
CREATE TABLE IF NOT EXISTS localorg_dev.event_log (
    id uuid DEFAULT uuid_generate_v4() NOT NULL,
    table_name text NOT NULL,
    user_name text NOT NULL,
    "timestamp" timestamp without time zone DEFAULT CURRENT_TIMESTAMP NOT NULL,
    action text NOT NULL,
    original_data json,
    new_data json,
    query text NOT NULL,
    PRIMARY KEY(id, timestamp)
) PARTITION BY RANGE ("timestamp");

--
-- Name: event_log_action_index; Type: INDEX; Schema: localorg_dev; Owner: -
--
CREATE INDEX IF NOT EXISTS event_log_action_index ON ONLY localorg_dev.event_log USING btree (action) INCLUDE ("timestamp", table_name);
--
-- Name: event_log_table_name_index; Type: INDEX; Schema: localorg_dev; Owner: -
--
CREATE INDEX IF NOT EXISTS event_log_table_name_index ON ONLY localorg_dev.event_log USING btree (table_name) INCLUDE (action, "timestamp");
--
-- Name: event_log_timestamp_index; Type: INDEX; Schema: localorg_dev; Owner: -
--
CREATE INDEX IF NOT EXISTS event_log_timestamp_index ON ONLY localorg_dev.event_log USING btree ("timestamp") INCLUDE (action, table_name);

--
-- Name: contexts contexts_audit; Type: TRIGGER; Schema: localorg_dev; Owner: -
--
CREATE TRIGGER contexts_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_dev.contexts FOR EACH ROW EXECUTE FUNCTION localorg_dev.event_logger();
--
-- Name: default_configs default_configs_audit; Type: TRIGGER; Schema: localorg_dev; Owner: -
--
CREATE TRIGGER default_configs_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_dev.default_configs FOR EACH ROW EXECUTE FUNCTION localorg_dev.event_logger();
--
-- Name: dimensions dimensions_audit; Type: TRIGGER; Schema: localorg_dev; Owner: -
--
CREATE TRIGGER dimensions_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_dev.dimensions FOR EACH ROW EXECUTE FUNCTION localorg_dev.event_logger();
-- Your SQL goes here
CREATE EXTENSION IF NOT EXISTS "uuid-ossp";
--
-- Name: localorg_dev; Type: SCHEMA; Schema: -; Owner: -
--
-- Name: experiment_status_type; Type: TYPE; Schema: localorg_dev; Owner: -
--

--
-- Name: not_null_text; Type: DOMAIN; Schema: localorg_dev; Owner: -
--
CREATE DOMAIN localorg_dev.not_null_text AS text NOT NULL;
--
-- Name: event_logger(); Type: FUNCTION; Schema: localorg_dev; Owner: -
--

DO $$ BEGIN
    CREATE TYPE public.experiment_status_type AS ENUM (
        'CREATED',
        'CONCLUDED',
        'INPROGRESS'
    );
EXCEPTION
    WHEN duplicate_object THEN null;
END $$;
--
-- Name: experiments; Type: TABLE; Schema: localorg_dev; Owner: -
--
CREATE TABLE localorg_dev.experiments (
    id bigint PRIMARY KEY,
    created_at timestamp with time zone DEFAULT CURRENT_TIMESTAMP NOT NULL,
    created_by text NOT NULL,
    last_modified timestamp with time zone DEFAULT now() NOT NULL,
    name text NOT NULL,
    override_keys localorg_dev.not_null_text [] NOT NULL,
    status public.experiment_status_type NOT NULL,
    traffic_percentage integer NOT NULL,
    context json NOT NULL,
    variants json NOT NULL,
    last_modified_by text DEFAULT 'Null'::text NOT NULL,
    chosen_variant text,
    CONSTRAINT experiments_traffic_percentage_check CHECK ((traffic_percentage >= 0))
);
--
-- Name: experiment_created_date_index; Type: INDEX; Schema: localorg_dev; Owner: -
--
CREATE INDEX experiment_created_date_index ON localorg_dev.experiments USING btree (created_at) INCLUDE (id);
--
-- Name: experiment_last_modified_index; Type: INDEX; Schema: localorg_dev; Owner: -
--
CREATE INDEX experiment_last_modified_index ON localorg_dev.experiments USING btree (last_modified) INCLUDE (id, created_at);
--
-- Name: experiment_status_index; Type: INDEX; Schema: localorg_dev; Owner: -
--
CREATE INDEX experiment_status_index ON localorg_dev.experiments USING btree (status) INCLUDE (created_at, last_modified);
--
-- Name: experiments experiments_audit; Type: TRIGGER; Schema: localorg_dev; Owner: -
--
CREATE TRIGGER experiments_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_dev.experiments FOR EACH ROW EXECUTE FUNCTION localorg_dev.event_logger();

------------ Parititions for 2025 -----------
CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2025m01 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2025-01-01') TO ('2025-02-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2025m02 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2025-02-01') TO ('2025-03-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2025m03 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2025-03-01') TO ('2025-04-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2025m04 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2025-04-01') TO ('2025-05-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2025m05 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2025-05-01') TO ('2025-06-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2025m06 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2025-06-01') TO ('2025-07-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2025m07 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2025-07-01') TO ('2025-08-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2025m08 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2025-08-01') TO ('2025-09-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2025m09 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2025-09-01') TO ('2025-10-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2025m10 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2025-10-01') TO ('2025-11-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2025m11 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2025-11-01') TO ('2025-12-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2025m12 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2025-12-01') TO ('2026-01-01');

------------ Parititions for 2026 -----------
CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2026m01 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2026-01-01') TO ('2026-02-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2026m02 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2026-02-01') TO ('2026-03-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2026m03 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2026-03-01') TO ('2026-04-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2026m04 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2026-04-01') TO ('2026-05-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2026m05 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2026-05-01') TO ('2026-06-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2026m06 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2026-06-01') TO ('2026-07-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2026m07 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2026-07-01') TO ('2026-08-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2026m08 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2026-08-01') TO ('2026-09-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2026m09 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2026-09-01') TO ('2026-10-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2026m10 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2026-10-01') TO ('2026-11-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2026m11 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2026-11-01') TO ('2026-12-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2026m12 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2026-12-01') TO ('2027-01-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2027m01 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2027-01-01') TO ('2027-02-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2027m02 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2027-02-01') TO ('2027-03-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2027m03 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2027-03-01') TO ('2027-04-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2027m04 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2027-04-01') TO ('2027-05-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2027m05 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2027-05-01') TO ('2027-06-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2027m06 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2027-06-01') TO ('2027-07-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2027m07 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2027-07-01') TO ('2027-08-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2027m08 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2027-08-01') TO ('2027-09-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2027m09 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2027-09-01') TO ('2027-10-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2027m10 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2027-10-01') TO ('2027-11-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2027m11 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2027-11-01') TO ('2027-12-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2027m12 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2027-12-01') TO ('2028-01-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2028m01 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2028-01-01') TO ('2028-02-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2028m02 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2028-02-01') TO ('2028-03-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2028m03 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2028-03-01') TO ('2028-04-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2028m04 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2028-04-01') TO ('2028-05-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2028m05 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2028-05-01') TO ('2028-06-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2028m06 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2028-06-01') TO ('2028-07-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2028m07 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2028-07-01') TO ('2028-08-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2028m08 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2028-08-01') TO ('2028-09-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2028m09 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2028-09-01') TO ('2028-10-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2028m10 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2028-10-01') TO ('2028-11-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2028m11 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2028-11-01') TO ('2028-12-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2028m12 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2028-12-01') TO ('2029-01-01');

-- Your SQL goes here
-- Name: functions; Type: TABLE; Schema: localorg_dev; Owner: -
--
CREATE TABLE localorg_dev.functions (
    function_name text PRIMARY KEY,
    published_code text,
    draft_code text NOT NULL,
    function_description text NOT NULL,
    published_runtime_version VARCHAR(16),
    draft_runtime_version VARCHAR(16) NOT NULL,
    published_at timestamp without time zone,
    draft_edited_at timestamp without time zone DEFAULT CURRENT_TIMESTAMP NOT NULL,
    published_by text,
    draft_edited_by text NOT NULL
);
--
-- Name: functions functions_audit; Type: TRIGGER; Schema: localorg_dev; Owner: -
--
CREATE TRIGGER functions_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_dev.functions FOR EACH ROW EXECUTE FUNCTION localorg_dev.event_logger();
-- Your SQL goes here
ALTER TABLE localorg_dev.dimensions ADD COLUMN function_name text NULL;

ALTER TABLE localorg_dev.dimensions ADD FOREIGN KEY(function_name) REFERENCES localorg_dev.functions(function_name);

ALTER TABLE localorg_dev.default_configs ADD COLUMN function_name text NULL;

ALTER TABLE localorg_dev.default_configs ADD FOREIGN KEY(function_name) REFERENCES localorg_dev.functions(function_name);
-- Your SQL goes here
-- Name: functions; Type: TABLE; Schema: localorg_dev; Owner: -
--
CREATE TABLE localorg_dev.config_versions (
id bigint PRIMARY KEY,
config json NOT NULL,
config_hash TEXT NOT NULL,
tags varchar(100) [] check (array_position(tags, null) is null),
created_at timestamp without time zone DEFAULT CURRENT_TIMESTAMP NOT NULL
);
CREATE INDEX IF NOT EXISTS config_verions_tags_index ON localorg_dev.config_versions USING gin(tags);
CREATE INDEX IF NOT EXISTS config_versions_id_index ON localorg_dev.config_versions(id);
-- Your SQL goes here
CREATE TABLE IF NOT EXISTS localorg_dev.type_templates (
    type_name TEXT PRIMARY KEY,
    type_schema JSON NOT NULL,
    created_by TEXT NOT NULL,
    created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
    last_modified TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL
);
CREATE INDEX IF NOT EXISTS type_templates_index ON localorg_dev.type_templates(type_name);
CREATE INDEX IF NOT EXISTS type_templates_created_at_index ON localorg_dev.type_templates(created_at);
CREATE INDEX IF NOT EXISTS type_templates_last_modifed_index ON localorg_dev.type_templates(last_modified);
-- Your SQL goes here

ALTER TABLE localorg_dev.functions
add column last_modified_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
add column last_modified_by varchar(200) not null default('null');

ALTER TABLE localorg_dev.dimensions
add column last_modified_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
add column last_modified_by varchar(200) not null default('null');

ALTER TABLE localorg_dev.contexts
add column last_modified_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
add column last_modified_by varchar(200) not null default('null');

ALTER TABLE localorg_dev.default_configs
add column last_modified_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
add column last_modified_by varchar(200) not null default('null');

ALTER TABLE localorg_dev.type_templates
rename column last_modified to last_modified_at;

ALTER TABLE localorg_dev.type_templates
add column last_modified_by varchar(200) not null default('null');
-- Your SQL goes here
ALTER TABLE localorg_dev.dimensions
add column position integer DEFAULT 0 NOT NULL;
ALTER TABLE localorg_dev.contexts
add column weight numeric(1000, 0) DEFAULT 1 NOT NULL;
CREATE INDEX IF NOT EXISTS idx_contexts_weight ON localorg_dev.contexts(weight);
-- Your SQL goes here
ALTER TABLE localorg_dev.dimensions
ALTER COLUMN priority SET DEFAULT 1;

ALTER TABLE localorg_dev.dimensions
ADD CONSTRAINT dimension_unique_position UNIQUE (position) DEFERRABLE INITIALLY DEFERRED;

ALTER TABLE localorg_dev.contexts ADD COLUMN IF NOT EXISTS description TEXT NOT NULL;
ALTER TABLE localorg_dev.contexts ADD COLUMN IF NOT EXISTS change_reason TEXT NOT NULL;

ALTER TABLE localorg_dev.dimensions ADD COLUMN IF NOT EXISTS description TEXT NOT NULL;
ALTER TABLE localorg_dev.dimensions ADD COLUMN IF NOT EXISTS change_reason TEXT NOT NULL;

ALTER TABLE localorg_dev.default_configs ADD COLUMN IF NOT EXISTS description TEXT NOT NULL;
ALTER TABLE localorg_dev.default_configs ADD COLUMN IF NOT EXISTS change_reason TEXT NOT NULL;

ALTER TABLE localorg_dev.type_templates ADD COLUMN IF NOT EXISTS description TEXT NOT NULL;
ALTER TABLE localorg_dev.type_templates ADD COLUMN IF NOT EXISTS change_reason TEXT NOT NULL;

ALTER TABLE localorg_dev.functions RENAME COLUMN function_description TO description;
ALTER TABLE localorg_dev.functions ADD COLUMN IF NOT EXISTS change_reason TEXT NOT NULL;

ALTER TABLE localorg_dev.config_versions ADD COLUMN IF NOT EXISTS description TEXT NOT NULL;

ALTER TABLE localorg_dev.experiments ADD COLUMN IF NOT EXISTS description TEXT NOT NULL;
ALTER TABLE localorg_dev.experiments ADD COLUMN IF NOT EXISTS change_reason TEXT NOT NULL;

INSERT INTO localorg_dev.dimensions (
        dimension,
        priority,
        created_at,
        created_by,
        schema,
        function_name,
        description,
        change_reason
    )
VALUES (
        'variantIds',
        0,
        CURRENT_TIMESTAMP,
        'default@superposition.io',
        '{"type": "string","pattern": ".*"}'::json,
        null,
        'variantIds are used by experimentation module to manage and select variations',
        'initial setup'
);

INSERT INTO localorg_dev.type_templates(type_name, type_schema, created_by, created_at, last_modified_by, last_modified_at, description, change_reason)
VALUES (
        'Number',
        '{"type": "integer"}',
        'user@superposition.io',
        NOW(),
        'user@superposition.io',
        NOW(),
        'Number type is used to represent numeric values',
        'initial setup'
    ),
    (
        'Decimal',
        '{"type": "number"}',
        'user@superposition.io',
        NOW(),
        'user@superposition.io',
        NOW(),
        'Decimal type is used to represent decimal values',
        'initial setup'
    ),
    (
        'Boolean',
        '{"type": "boolean"}',
        'user@superposition.io',
        NOW(),
        'user@superposition.io',
        NOW(),
        'Boolean type is used to represent true/false values',
        'initial setup'
    ),
    (
        'Enum',
        '{"type": "string", "enum": ["android", "ios"]}',
        'user@superposition.io',
        NOW(),
        'user@superposition.io',
        NOW(),
        'Enum type is used to represent a fixed set of values',
        'initial setup'
    ),
    (
        'Pattern',
        '{"type": "string", "pattern": ".*"}',
        'user@superposition.io',
        NOW(),
        'user@superposition.io',
        NOW(),
        'Pattern type is used to represent a string that matches a specific pattern',
        'initial setup'
    );

-- Create older partitions
-- 2023-2024
CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2023m01 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2023-01-01') TO ('2023-02-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2023m02 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2023-02-01') TO ('2023-03-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2023m03 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2023-03-01') TO ('2023-04-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2023m04 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2023-04-01') TO ('2023-05-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2023m05 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2023-05-01') TO ('2023-06-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2023m06 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2023-06-01') TO ('2023-07-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2023m07 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2023-07-01') TO ('2023-08-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2023m08 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2023-08-01') TO ('2023-09-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2023m09 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2023-09-01') TO ('2023-10-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2023m10 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2023-10-01') TO ('2023-11-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2023m11 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2023-11-01') TO ('2023-12-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2023m12 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2023-12-01') TO ('2024-01-01');

-- 2024-2025
CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2024m01 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2024-01-01') TO ('2024-02-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2024m02 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2024-02-01') TO ('2024-03-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2024m03 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2024-03-01') TO ('2024-04-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2024m04 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2024-04-01') TO ('2024-05-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2024m05 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2024-05-01') TO ('2024-06-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2024m06 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2024-06-01') TO ('2024-07-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2024m07 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2024-07-01') TO ('2024-08-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2024m08 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2024-08-01') TO ('2024-09-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2024m09 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2024-09-01') TO ('2024-10-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2024m10 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2024-10-01') TO ('2024-11-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2024m11 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2024-11-01') TO ('2024-12-01');

CREATE TABLE IF NOT EXISTS localorg_dev.event_log_y2024m12 PARTITION OF localorg_dev.event_log FOR
VALUES
FROM ('2024-12-01') TO ('2025-01-01');

-- Insert entry into workspaces table
INSERT INTO superposition.workspaces (
    organisation_id,
    organisation_name,
    workspace_name,
    workspace_schema_name,
    workspace_status,
    workspace_admin_email,
    created_by,
    last_modified_by,
    mandatory_dimensions
) VALUES (
    'localorg',
    'localorg',
    'dev',
    'localorg_dev',
    'ENABLED',
    'admin@localorg.io',
    'admin@localorg.io',
    'admin@localorg.io',
    null
);

CREATE TYPE public.function_types AS ENUM (
'VALIDATION',
'AUTOCOMPLETE'
);

ALTER TABLE localorg_dev.functions ADD COLUMN function_type public.FUNCTION_TYPES NOT NULL DEFAULT 'VALIDATION';
ALTER TABLE localorg_test.functions ADD COLUMN function_type public.FUNCTION_TYPES NOT NULL DEFAULT 'VALIDATION';

ALTER TABLE localorg_test.dimensions
ADD COLUMN dependency_graph JSON default '{}'::json NOT NULL,
ADD COLUMN dependents TEXT[] default '{}' NOT NULL,
ADD COLUMN dependencies TEXT[] default '{}' NOT NULL;

ALTER TABLE localorg_dev.dimensions
ADD COLUMN dependency_graph JSON default '{}'::json NOT NULL,
ADD COLUMN dependents TEXT[] default '{}' NOT NULL,
ADD COLUMN dependencies TEXT[] default '{}' NOT NULL;

ALTER TABLE localorg_dev.dimensions ADD COLUMN autocomplete_function_name text NULL;

ALTER TABLE localorg_dev.dimensions ADD FOREIGN KEY(autocomplete_function_name) REFERENCES localorg_dev.functions(function_name);

ALTER TABLE localorg_dev.default_configs ADD COLUMN autocomplete_function_name text NULL;

ALTER TABLE localorg_dev.default_configs ADD FOREIGN KEY(autocomplete_function_name) REFERENCES localorg_dev.functions(function_name);

ALTER TABLE localorg_test.dimensions ADD COLUMN autocomplete_function_name text NULL;

ALTER TABLE localorg_test.dimensions ADD FOREIGN KEY(autocomplete_function_name) REFERENCES localorg_test.functions(function_name);

ALTER TABLE localorg_test.default_configs ADD COLUMN autocomplete_function_name text NULL;

ALTER TABLE localorg_test.default_configs ADD FOREIGN KEY(autocomplete_function_name) REFERENCES localorg_test.functions(function_name);

CREATE TYPE public.http_method AS ENUM (
    'GET',
    'PUT',
    'POST',
    'DELETE',
    'PATCH',
    'HEAD'
);

CREATE TABLE localorg_test.webhooks (
    name text PRIMARY KEY,
    description text NOT NULL,
    enabled boolean NOT NULL,
    url text NOT NULL,
    method public.http_method NOT NULL DEFAULT 'POST',
    payload_version text NOT NULL,
    custom_headers json NOT NULL DEFAULT '{}'::json,
    events text[] NOT NULL,
    max_retries integer NOT NULL DEFAULT 0,
    last_triggered_at timestamp,
    change_reason TEXT NOT NULL,
    created_by text NOT NULL,
    created_at timestamp without time zone NOT NULL DEFAULT CURRENT_TIMESTAMP,
    last_modified_by text NOT NULL,
    last_modified_at timestamp without time zone NOT NULL DEFAULT CURRENT_TIMESTAMP
);

CREATE TRIGGER webhooks_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_test.webhooks FOR EACH ROW EXECUTE FUNCTION localorg_test.event_logger();

CREATE TABLE localorg_dev.webhooks (
    name text PRIMARY KEY,
    description text NOT NULL,
    enabled boolean NOT NULL,
    url text NOT NULL,
    method public.http_method NOT NULL DEFAULT 'POST',
    payload_version text NOT NULL,
    custom_headers json NOT NULL DEFAULT '{}'::json,
    events text[] NOT NULL,
    max_retries integer NOT NULL DEFAULT 0,
    last_triggered_at timestamp,
    change_reason TEXT NOT NULL,
    created_by text NOT NULL,
    created_at timestamp without time zone NOT NULL DEFAULT CURRENT_TIMESTAMP,
    last_modified_by text NOT NULL,
    last_modified_at timestamp without time zone NOT NULL DEFAULT CURRENT_TIMESTAMP
);

CREATE TRIGGER webhooks_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_dev.webhooks FOR EACH ROW EXECUTE FUNCTION localorg_dev.event_logger();

ALTER TABLE superposition.workspaces
ADD COLUMN IF NOT EXISTS strict_mode BOOLEAN DEFAULT TRUE;

ALTER TABLE superposition.workspaces ADD COLUMN IF NOT EXISTS metrics JSON DEFAULT '{"enabled": false}'::json NOT NULL;

ALTER TABLE localorg_test.experiments
ADD COLUMN IF NOT EXISTS metrics JSON DEFAULT '{"enabled": false}'::json NOT NULL,
ADD COLUMN IF NOT EXISTS started_at TIMESTAMP,
ADD COLUMN IF NOT EXISTS started_by TEXT;

ALTER TABLE localorg_dev.experiments
ADD COLUMN IF NOT EXISTS metrics JSON DEFAULT '{"enabled": false}'::json NOT NULL,
ADD COLUMN IF NOT EXISTS started_at TIMESTAMP,
ADD COLUMN IF NOT EXISTS started_by TEXT;

ALTER TYPE public.experiment_status_type ADD VALUE IF NOT EXISTS 'PAUSED';
CREATE TYPE public.experiment_type AS ENUM (
    'DEFAULT',
    'DELETE_OVERRIDES'
);
ALTER TABLE localorg_test.experiments ADD COLUMN experiment_type public.experiment_type NOT NULL DEFAULT 'DEFAULT';
ALTER TABLE localorg_dev.experiments ADD COLUMN experiment_type public.experiment_type NOT NULL DEFAULT 'DEFAULT';

CREATE TABLE IF NOT EXISTS localorg_dev.experiment_groups(
    id bigint PRIMARY KEY,
    context_hash TEXT NOT NULL,
    name TEXT NOT NULL,
    description TEXT NOT NULL,
    change_reason TEXT NOT NULL,
    context JSON NOT NULL,
    traffic_percentage integer NOT NULL CONSTRAINT traffic_percentage_range CHECK (traffic_percentage >= 0 AND traffic_percentage <= 100),
    member_experiment_ids bigint[] NOT NULL,
    created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
    created_by TEXT NOT NULL,
    last_modified_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
    last_modified_by TEXT NOT NULL
);

CREATE TABLE IF NOT EXISTS localorg_test.experiment_groups(
    id bigint PRIMARY KEY,
    context_hash TEXT NOT NULL,
    name TEXT NOT NULL,
    description TEXT NOT NULL,
    change_reason TEXT NOT NULL,
    context JSON NOT NULL,
    traffic_percentage integer NOT NULL CONSTRAINT traffic_percentage_range CHECK (traffic_percentage >= 0 AND traffic_percentage <= 100),
    member_experiment_ids bigint[] NOT NULL,
    created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
    created_by TEXT NOT NULL,
    last_modified_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP NOT NULL,
    last_modified_by TEXT NOT NULL
);

ALTER TABLE superposition.workspaces add column if not exists config_version bigint;

-- keeping self approval enabled by default for test and dev workspaces
ALTER TABLE superposition.workspaces ADD COLUMN IF NOT EXISTS allow_experiment_self_approval boolean NOT NULL DEFAULT false;
UPDATE superposition.workspaces SET allow_experiment_self_approval = true;

ALTER TABLE localorg_dev.experiments ADD COLUMN IF NOT EXISTS experiment_group_id bigint;
ALTER TABLE localorg_test.experiments ADD COLUMN IF NOT EXISTS experiment_group_id bigint;

CREATE TRIGGER experiment_groups_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_dev.experiment_groups FOR EACH ROW EXECUTE FUNCTION localorg_dev.event_logger();

CREATE TRIGGER experiment_groups_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_test.experiment_groups FOR EACH ROW EXECUTE FUNCTION localorg_test.event_logger();

CREATE TYPE public.group_type AS ENUM (
    'USER_CREATED',
    'SYSTEM_GENERATED'
);

ALTER TABLE localorg_dev.experiment_groups ADD COLUMN IF NOT EXISTS buckets JSON[] DEFAULT array_fill(NULL::JSON, ARRAY[100]) NOT NULL CHECK (cardinality(buckets) = 100);

ALTER TABLE localorg_dev.experiment_groups ADD COLUMN IF NOT EXISTS group_type public.group_type DEFAULT 'USER_CREATED';

ALTER TABLE localorg_test.experiment_groups ADD COLUMN IF NOT EXISTS buckets JSON[] DEFAULT array_fill(NULL::JSON, ARRAY[100]) NOT NULL CHECK (cardinality(buckets) = 100);

ALTER TABLE localorg_test.experiment_groups ADD COLUMN IF NOT EXISTS group_type public.group_type DEFAULT 'USER_CREATED';

ALTER TABLE localorg_dev.functions
ADD COLUMN IF NOT EXISTS created_at TIMESTAMP,
ADD COLUMN IF NOT EXISTS created_by TEXT NOT NULL DEFAULT('NOT AVAILABLE');

ALTER TABLE localorg_dev.functions ALTER COLUMN created_by DROP DEFAULT;

UPDATE localorg_dev.functions SET created_at = last_modified_at WHERE created_at IS NULL;

ALTER TABLE localorg_dev.functions
ALTER COLUMN created_at SET DEFAULT CURRENT_TIMESTAMP,
ALTER COLUMN created_at SET NOT NULL;

ALTER TABLE localorg_test.functions
ADD COLUMN IF NOT EXISTS created_at TIMESTAMP,
ADD COLUMN IF NOT EXISTS created_by TEXT NOT NULL DEFAULT('NOT AVAILABLE');

ALTER TABLE localorg_test.functions ALTER COLUMN created_by DROP DEFAULT;

UPDATE localorg_test.functions SET created_at = last_modified_at WHERE created_at IS NULL;

ALTER TABLE localorg_test.functions
ALTER COLUMN created_at SET DEFAULT CURRENT_TIMESTAMP,
ALTER COLUMN created_at SET NOT NULL;

ALTER TABLE superposition.workspaces
ADD COLUMN IF NOT EXISTS auto_populate_control BOOLEAN DEFAULT TRUE;

UPDATE superposition.workspaces SET auto_populate_control = FALSE;

ALTER TABLE localorg_dev.dimensions
ADD COLUMN IF NOT EXISTS dimension_type TEXT NOT NULL DEFAULT 'REGULAR';

ALTER TABLE localorg_dev.dimensions
    DROP COLUMN IF EXISTS dependencies,
    DROP COLUMN IF EXISTS dependents;

ALTER TABLE localorg_test.dimensions
ADD COLUMN IF NOT EXISTS dimension_type TEXT NOT NULL DEFAULT 'REGULAR';

ALTER TABLE localorg_test.dimensions
    DROP COLUMN IF EXISTS dependencies,
    DROP COLUMN IF EXISTS dependents;

CREATE TABLE IF NOT EXISTS localorg_dev.variables (
    name VARCHAR PRIMARY KEY,
    value TEXT NOT NULL,
    description TEXT NOT NULL,
    change_reason TEXT NOT NULL,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP NOT NULL,
    last_modified_at TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP NOT NULL,
    created_by VARCHAR NOT NULL,
    last_modified_by VARCHAR NOT NULL
);

CREATE INDEX IF NOT EXISTS idx_variables_created_at ON localorg_dev.variables(created_at);
CREATE INDEX IF NOT EXISTS idx_variables_last_modified_at ON localorg_dev.variables(last_modified_at);

CREATE TRIGGER variables_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_dev.variables FOR EACH ROW EXECUTE FUNCTION localorg_dev.event_logger();

CREATE TABLE IF NOT EXISTS localorg_test.variables (
    name VARCHAR PRIMARY KEY,
    value TEXT NOT NULL,
    description TEXT NOT NULL,
    change_reason TEXT NOT NULL,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP NOT NULL,
    last_modified_at TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP NOT NULL,
    created_by VARCHAR NOT NULL,
    last_modified_by VARCHAR NOT NULL
);

CREATE INDEX IF NOT EXISTS idx_variables_created_at ON localorg_test.variables(created_at);
CREATE INDEX IF NOT EXISTS idx_variables_last_modified_at ON localorg_test.variables(last_modified_at);

CREATE TRIGGER variables_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_test.variables FOR EACH ROW EXECUTE FUNCTION localorg_test.event_logger();

DO $$ BEGIN
    CREATE TYPE public.function_types_new AS ENUM (
        'VALUE_VALIDATION',
        'VALUE_COMPUTE',
        'CONTEXT_VALIDATION',
        'CHANGE_REASON_VALIDATION'
    );
EXCEPTION
    WHEN duplicate_object THEN null;
END $$;

ALTER TABLE localorg_dev.functions
  ALTER COLUMN function_type DROP DEFAULT,
  ALTER COLUMN function_type TYPE public.function_types_new
  USING CASE function_type
          WHEN 'VALIDATION' THEN 'VALUE_VALIDATION'::public.function_types_new
          WHEN 'AUTOCOMPLETE' THEN 'VALUE_COMPUTE'::public.function_types_new
        END,
  ALTER COLUMN function_type SET DEFAULT 'VALUE_VALIDATION';

ALTER TABLE localorg_test.functions
  ALTER COLUMN function_type DROP DEFAULT,
  ALTER COLUMN function_type TYPE public.function_types_new
  USING CASE function_type::text
          WHEN 'VALIDATION' THEN 'VALUE_VALIDATION'::public.function_types_new
          WHEN 'AUTOCOMPLETE' THEN 'VALUE_COMPUTE'::public.function_types_new
        END,
  ALTER COLUMN function_type SET DEFAULT 'VALUE_VALIDATION';

INSERT INTO localorg_dev.functions (
    function_name,
    published_code,
    draft_code,
    description,
    published_runtime_version,
    draft_runtime_version,
    published_at,
    draft_edited_at,
    published_by,
    draft_edited_by,
    last_modified_at,
    last_modified_by,
    change_reason,
    function_type,
    created_by,
    created_at
) VALUES (
    'context_validation',
    'YXN5bmMgZnVuY3Rpb24gZXhlY3V0ZShwYXlsb2FkKSB7CiAgICBjb25zdCB7IGNvbnRleHRfdmFsaWRhdGUgfSA9IHBheWxvYWQ7CiAgICBjb25zdCB7IGVudmlyb25tZW50IH0gPSBjb250ZXh0X3ZhbGlkYXRlOwoKICAgIC8vIHZhbGlkYXRpb24gbG9naWMgZ29lcyBoZXJlCgogICAgcmV0dXJuIHRydWU7Cn0K',
    'YXN5bmMgZnVuY3Rpb24gZXhlY3V0ZShwYXlsb2FkKSB7CiAgICBjb25zdCB7IGNvbnRleHRfdmFsaWRhdGUgfSA9IHBheWxvYWQ7CiAgICBjb25zdCB7IGVudmlyb25tZW50IH0gPSBjb250ZXh0X3ZhbGlkYXRlOwoKICAgIC8vIHZhbGlkYXRpb24gbG9naWMgZ29lcyBoZXJlCgogICAgcmV0dXJuIHRydWU7Cn0K',
    'Validates the entire context object for the whole workspace before processing. Returns true if context is valid, false otherwise.',
    '1.0',
    '1.0',
    NOW(),
    NOW(),
    'user@superposition.io',
    'user@superposition.io',
    NOW(),
    'user@superposition.io',
    'Initial creation of context validation function',
    'CONTEXT_VALIDATION',
    'user@superposition.io',
    NOW()
);

INSERT INTO localorg_test.functions (
    function_name,
    published_code,
    draft_code,
    description,
    published_runtime_version,
    draft_runtime_version,
    published_at,
    draft_edited_at,
    published_by,
    draft_edited_by,
    last_modified_at,
    last_modified_by,
    change_reason,
    function_type,
    created_by,
    created_at
) VALUES (
    'context_validation',
    'YXN5bmMgZnVuY3Rpb24gZXhlY3V0ZShwYXlsb2FkKSB7CiAgICBjb25zdCB7IGNvbnRleHRfdmFsaWRhdGUgfSA9IHBheWxvYWQ7CiAgICBjb25zdCB7IGVudmlyb25tZW50IH0gPSBjb250ZXh0X3ZhbGlkYXRlOwoKICAgIC8vIHZhbGlkYXRpb24gbG9naWMgZ29lcyBoZXJlCgogICAgcmV0dXJuIHRydWU7Cn0K',
    'YXN5bmMgZnVuY3Rpb24gZXhlY3V0ZShwYXlsb2FkKSB7CiAgICBjb25zdCB7IGNvbnRleHRfdmFsaWRhdGUgfSA9IHBheWxvYWQ7CiAgICBjb25zdCB7IGVudmlyb25tZW50IH0gPSBjb250ZXh0X3ZhbGlkYXRlOwoKICAgIC8vIHZhbGlkYXRpb24gbG9naWMgZ29lcyBoZXJlCgogICAgcmV0dXJuIHRydWU7Cn0K',
    'Validates the entire context object for the whole workspace before processing. Returns true if context is valid, false otherwise.',
    '1.0',
    '1.0',
    NOW(),
    NOW(),
    'user@superposition.io',
    'user@superposition.io',
    NOW(),
    'user@superposition.io',
    'Initial creation of context validation function',
    'CONTEXT_VALIDATION',
    'user@superposition.io',
    NOW()
);

INSERT INTO localorg_dev.functions (
    function_name,
    published_code,
    draft_code,
    description,
    published_runtime_version,
    draft_runtime_version,
    published_at,
    draft_edited_at,
    published_by,
    draft_edited_by,
    last_modified_at,
    last_modified_by,
    change_reason,
    function_type,
    created_by,
    created_at
) VALUES (
    'change_reason_validation',
    'YXN5bmMgZnVuY3Rpb24gZXhlY3V0ZShwYXlsb2FkKSB7CiAgICBjb25zdCB7IGNoYW5nZV9yZWFzb25fdmFsaWRhdGUgfSA9IHBheWxvYWQ7CiAgICBjb25zdCB7IGNoYW5nZV9yZWFzb24gfSA9IGNoYW5nZV9yZWFzb25fdmFsaWRhdGU7CgogICAgLy8gdmFsaWRhdGlvbiBsb2dpYyBnb2VzIGhlcmUKICAgIAogICAgcmV0dXJuIHRydWU7Cn0K',
    'YXN5bmMgZnVuY3Rpb24gZXhlY3V0ZShwYXlsb2FkKSB7CiAgICBjb25zdCB7IGNoYW5nZV9yZWFzb25fdmFsaWRhdGUgfSA9IHBheWxvYWQ7CiAgICBjb25zdCB7IGNoYW5nZV9yZWFzb24gfSA9IGNoYW5nZV9yZWFzb25fdmFsaWRhdGU7CgogICAgLy8gdmFsaWRhdGlvbiBsb2dpYyBnb2VzIGhlcmUKICAgIAogICAgcmV0dXJuIHRydWU7Cn0K',
    'Validates the change reason for any creation/updation. Returns true if context is valid, false otherwise.',
    '1.0',
    '1.0',
    NOW(),
    NOW(),
    'user@superposition.io',
    'user@superposition.io',
    NOW(),
    'user@superposition.io',
    'Initial creation of change reason validation function',
    'CHANGE_REASON_VALIDATION',
    'user@superposition.io',
    NOW()
);

INSERT INTO localorg_test.functions (
    function_name,
    published_code,
    draft_code,
    description,
    published_runtime_version,
    draft_runtime_version,
    published_at,
    draft_edited_at,
    published_by,
    draft_edited_by,
    last_modified_at,
    last_modified_by,
    change_reason,
    function_type,
    created_by,
    created_at
) VALUES (
    'change_reason_validation',
    'YXN5bmMgZnVuY3Rpb24gZXhlY3V0ZShwYXlsb2FkKSB7CiAgICBjb25zdCB7IGNoYW5nZV9yZWFzb25fdmFsaWRhdGUgfSA9IHBheWxvYWQ7CiAgICBjb25zdCB7IGNoYW5nZV9yZWFzb24gfSA9IGNoYW5nZV9yZWFzb25fdmFsaWRhdGU7CgogICAgLy8gdmFsaWRhdGlvbiBsb2dpYyBnb2VzIGhlcmUKICAgIAogICAgcmV0dXJuIHRydWU7Cn0K',
    'YXN5bmMgZnVuY3Rpb24gZXhlY3V0ZShwYXlsb2FkKSB7CiAgICBjb25zdCB7IGNoYW5nZV9yZWFzb25fdmFsaWRhdGUgfSA9IHBheWxvYWQ7CiAgICBjb25zdCB7IGNoYW5nZV9yZWFzb24gfSA9IGNoYW5nZV9yZWFzb25fdmFsaWRhdGU7CgogICAgLy8gdmFsaWRhdGlvbiBsb2dpYyBnb2VzIGhlcmUKICAgIAogICAgcmV0dXJuIHRydWU7Cn0K',
    'Validates the change reason for any creation/updation. Returns true if context is valid, false otherwise.',
    '1.0',
    '1.0',
    NOW(),
    NOW(),
    'user@superposition.io',
    'user@superposition.io',
    NOW(),
    'user@superposition.io',
    'Initial creation of change reason validation function',
    'CHANGE_REASON_VALIDATION',
    'user@superposition.io',
    NOW()
);

ALTER TABLE superposition.workspaces
ADD COLUMN IF NOT EXISTS enable_context_validation BOOLEAN DEFAULT FALSE,
ADD COLUMN IF NOT EXISTS enable_change_reason_validation BOOLEAN DEFAULT FALSE;

ALTER TABLE localorg_dev.dimensions
DROP CONSTRAINT IF EXISTS dimensions_autocomplete_function_name_fkey;

ALTER TABLE localorg_dev.dimensions
RENAME COLUMN autocomplete_function_name TO value_compute_function_name;

ALTER TABLE localorg_dev.dimensions
ADD FOREIGN KEY (value_compute_function_name)
REFERENCES localorg_dev.functions(function_name);

ALTER TABLE localorg_dev.default_configs
DROP CONSTRAINT IF EXISTS default_configs_autocomplete_function_name_fkey;

ALTER TABLE localorg_dev.default_configs
RENAME COLUMN autocomplete_function_name TO value_compute_function_name;

ALTER TABLE localorg_dev.default_configs
ADD FOREIGN KEY (value_compute_function_name)
REFERENCES localorg_dev.functions(function_name);

ALTER TABLE localorg_test.dimensions
DROP CONSTRAINT IF EXISTS dimensions_autocomplete_function_name_fkey;

ALTER TABLE localorg_test.dimensions
RENAME COLUMN autocomplete_function_name TO value_compute_function_name;

ALTER TABLE localorg_test.dimensions
ADD FOREIGN KEY (value_compute_function_name)
REFERENCES localorg_test.functions(function_name);

ALTER TABLE localorg_test.default_configs
DROP CONSTRAINT IF EXISTS default_configs_autocomplete_function_name_fkey;

ALTER TABLE localorg_test.default_configs
RENAME COLUMN autocomplete_function_name TO value_compute_function_name;

ALTER TABLE localorg_test.default_configs
ADD FOREIGN KEY (value_compute_function_name)
REFERENCES localorg_test.functions(function_name);

ALTER TABLE localorg_dev.dimensions
DROP CONSTRAINT IF EXISTS dimensions_function_name_fkey;

ALTER TABLE localorg_dev.dimensions
rename column function_name to value_validation_function_name;

ALTER TABLE localorg_dev.dimensions
ADD FOREIGN KEY (value_validation_function_name)
REFERENCES localorg_dev.functions(function_name);

ALTER TABLE localorg_dev.default_configs
DROP CONSTRAINT IF EXISTS default_configs_function_name_fkey;

ALTER TABLE localorg_dev.default_configs
rename column function_name to value_validation_function_name;

ALTER TABLE localorg_dev.default_configs
ADD FOREIGN KEY (value_validation_function_name)
REFERENCES localorg_dev.functions(function_name);

ALTER TABLE localorg_test.dimensions
DROP CONSTRAINT IF EXISTS dimensions_function_name_fkey;

ALTER TABLE localorg_test.dimensions
rename column function_name to value_validation_function_name;

ALTER TABLE localorg_test.dimensions
ADD FOREIGN KEY (value_validation_function_name)
REFERENCES localorg_test.functions(function_name);

ALTER TABLE localorg_test.default_configs
DROP CONSTRAINT IF EXISTS default_configs_function_name_fkey;

ALTER TABLE localorg_test.default_configs
rename column function_name to value_validation_function_name;

ALTER TABLE localorg_test.default_configs
ADD FOREIGN KEY (value_validation_function_name)
REFERENCES localorg_test.functions(function_name);

ALTER TABLE superposition.workspaces DROP COLUMN IF EXISTS strict_mode;

CREATE TABLE IF NOT EXISTS localorg_dev.secrets (
    name VARCHAR PRIMARY KEY,
    encrypted_value TEXT NOT NULL,
    description TEXT NOT NULL,
    change_reason TEXT NOT NULL,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP NOT NULL,
    last_modified_at TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP NOT NULL,
    created_by VARCHAR NOT NULL,
    last_modified_by VARCHAR NOT NULL
);

CREATE INDEX IF NOT EXISTS idx_secrets_created_at ON localorg_dev.secrets(created_at);
CREATE INDEX IF NOT EXISTS idx_secrets_last_modified_at ON localorg_dev.secrets(last_modified_at);

CREATE TRIGGER secrets_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_dev.secrets FOR EACH ROW EXECUTE FUNCTION localorg_dev.event_logger();

CREATE TABLE IF NOT EXISTS localorg_test.secrets (
    name VARCHAR PRIMARY KEY,
    encrypted_value TEXT NOT NULL,
    description TEXT NOT NULL,
    change_reason TEXT NOT NULL,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP NOT NULL,
    last_modified_at TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP NOT NULL,
    created_by VARCHAR NOT NULL,
    last_modified_by VARCHAR NOT NULL
);

CREATE INDEX IF NOT EXISTS idx_secrets_created_at ON localorg_test.secrets(created_at);
CREATE INDEX IF NOT EXISTS idx_secrets_last_modified_at ON localorg_test.secrets(last_modified_at);

CREATE TRIGGER secrets_audit AFTER INSERT OR DELETE OR UPDATE ON localorg_test.secrets FOR EACH ROW EXECUTE FUNCTION localorg_test.event_logger();

ALTER TABLE superposition.workspaces
ADD COLUMN IF NOT EXISTS encryption_key TEXT NOT NULL DEFAULT '',
ADD COLUMN IF NOT EXISTS key_rotated_at TIMESTAMPTZ;

ALTER TABLE superposition.workspaces
ADD COLUMN IF NOT EXISTS workspace_lock_id UUID,
ADD COLUMN IF NOT EXISTS workspace_lock_operation TEXT,
ADD COLUMN IF NOT EXISTS workspace_locked_by TEXT,
ADD COLUMN IF NOT EXISTS workspace_lock_acquired_at TIMESTAMPTZ,
ADD COLUMN IF NOT EXISTS workspace_lock_expires_at TIMESTAMPTZ;

ALTER TABLE localorg_dev.experiments ADD COLUMN IF NOT EXISTS idempotency_key TEXT;
ALTER TABLE localorg_test.experiments ADD COLUMN IF NOT EXISTS idempotency_key TEXT;
CREATE UNIQUE INDEX IF NOT EXISTS experiments_idempotency_key_idx ON localorg_dev.experiments(idempotency_key) WHERE idempotency_key IS NOT NULL;
CREATE UNIQUE INDEX IF NOT EXISTS experiments_idempotency_key_idx ON localorg_test.experiments(idempotency_key) WHERE idempotency_key IS NOT NULL;

COMMIT;
