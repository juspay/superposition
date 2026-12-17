CREATE TABLE IF NOT EXISTS casbin_rule (
    id SERIAL PRIMARY KEY,
    ptype VARCHAR NOT NULL,
    v0 VARCHAR NOT NULL,
    v1 VARCHAR NOT NULL,
    v2 VARCHAR NOT NULL,
    v3 VARCHAR NOT NULL,
    v4 VARCHAR NOT NULL,
    v5 VARCHAR NOT NULL,
    CONSTRAINT unique_key_diesel_adapter UNIQUE(ptype, v0, v1, v2, v3, v4, v5)
);

-- Seed rules (idempotent). Note: this schema stores up to 6 values (v0..v5);
-- rules with fewer fields use empty-string placeholders. Policy rows (p)
-- use all 6: v5 is the dimension, '*' when it doesn't apply.

-- Policy rows saved before the dimension field existed.
UPDATE casbin_rule SET v5 = '*' WHERE ptype = 'p' AND v5 = '';

INSERT INTO casbin_rule (ptype, v0, v1, v2, v3, v4, v5)
VALUES
    -- Global/admin and generic read policies
    ('p', 'admin', '*', '*', '*', '*', '*'), -- admin can do anything
    ('p2', 'admin', '*', 'role', '', '', ''),
    ('p', '*', '*', 'workspace', 'read', '*', '*'), -- anyone can read workspaces (for listing)
    ('p', 'reader', '*', '*', 'read', '*', '*'), -- generic read access for readers
    ('p2', 'reader', '*', 'role', '', '', ''),

    -- context
    ('g3', 'context:get', 'read', '', '', '', ''),
    ('g3', 'context:get_from_context', 'read', '', '', '', ''), 
    ('g3', 'context:list', 'read', '', '', '', ''),
    ('g3', 'context:validate', 'read', '', '', '', ''),
    ('p', 'context_reader', '*', 'context', 'read', '*', '*'),
    ('p2', 'context_reader', '*', 'role', '', '', ''),

    -- dimension
    ('g3', 'dimension:get', 'read', '', '', '', ''),
    ('g3', 'dimension:list', 'read', '', '', '', ''),
    ('p', 'dimension_reader', '*', 'dimension', 'read', '*', '*'),
    ('p2', 'dimension_reader', '*', 'role', '', '', ''),

    -- default_config
    ('g3', 'default_config:get', 'read', '', '', '', ''),
    ('g3', 'default_config:list', 'read', '', '', '', ''),
    ('p', 'default_config_reader', '*', 'default_config', 'read', '*', '*'),
    ('p2', 'default_config_reader', '*', 'role', '', '', ''),

    -- config
    ('g3', 'config:get', 'read', '', '', '', ''),
    ('g3', 'config:get_toml', 'read', '', '', '', ''),
    ('g3', 'config:get_json', 'read', '', '', '', ''),
    ('g3', 'config:detailed_resolve', 'read', '', '', '', ''),
    ('g3', 'config:explain_resolve', 'read', '', '', '', ''),
    ('g3', 'config:resolve', 'read', '', '', '', ''),
    ('g3', 'config:resolve_with_exp', 'read', '', '', '', ''),
    ('g3', 'config:list_version', 'read', '', '', '', ''),
    ('g3', 'config:get_version', 'read', '', '', '', ''),
    ('p', 'config_reader', '*', 'config', 'read', '*', '*'),
    ('p2', 'config_reader', '*', 'role', '', '', ''),

    -- audit_log
    ('g3', 'audit_log:list', 'read', '', '', '', ''),
    ('p', 'audit_log_reader', '*', 'audit_log', 'read', '*', '*'),
    ('p2', 'audit_log_reader', '*', 'role', '', '', ''),

    -- function
    ('g3', 'function:get', 'read', '', '', '', ''),
    ('g3', 'function:list', 'read', '', '', '', ''),
    ('p', 'function_reader', '*', 'function', 'read', '*', '*'),
    ('p2', 'function_reader', '*', 'role', '', '', ''),

    -- type_template
    ('g3', 'type_template:get', 'read', '', '', '', ''),
    ('g3', 'type_template:list', 'read', '', '', '', ''),
    ('p', 'type_template_reader', '*', 'type_template', 'read', '*', '*'),
    ('p2', 'type_template_reader', '*', 'role', '', '', ''),

    -- experiment
    ('g3', 'experiment:get', 'read', '', '', '', ''),
    ('g3', 'experiment:list', 'read', '', '', '', ''),
    ('g3', 'experiment:get_applicable_variants', 'read', '', '', '', ''),
    ('p', 'experiment_reader', '*', 'experiment', 'read', '*', '*'),
    ('p2', 'experiment_reader', '*', 'role', '', '', ''),

    -- experiment_group
    ('g3', 'experiment_group:get', 'read', '', '', '', ''),
    ('g3', 'experiment_group:list', 'read', '', '', '', ''),
    ('p', 'experiment_group_reader', '*', 'experiment_group', 'read', '*', '*'),
    ('p2', 'experiment_group_reader', '*', 'role', '', '', ''),

    -- variable
    ('g3', 'variable:get', 'read', '', '', '', ''),
    ('g3', 'variable:list', 'read', '', '', '', ''),
    ('p', 'variable_reader', '*', 'variable', 'read', '*', '*'),
    ('p2', 'variable_reader', '*', 'role', '', '', ''),

    -- secret
    ('g3', 'secret:get', 'read', '', '', '', ''),
    ('g3', 'secret:list', 'read', '', '', '', ''),
    ('p', 'secret_reader', '*', 'secret', 'read', '*', '*'),
    ('p2', 'secret_reader', '*', 'role', '', '', ''),

    -- webhook
    ('g3', 'webhook:get', 'read', '', '', '', ''),
    ('g3', 'webhook:list', 'read', '', '', '', ''),
    ('g3', 'webhook:get_by_event', 'read', '', '', '', ''),
    ('p', 'webhook_reader', '*', 'webhook', 'read', '*', '*'),
    ('p2', 'webhook_reader', '*', 'role', '', '', ''),

    -- workspace
    ('g3', 'workspace:get', 'read', '', '', '', ''),
    ('g3', 'workspace:list', 'read', '', '', '', ''),
    ('p', 'workspace_reader', '*', 'workspace', 'read', '*', '*'),
    ('p2', 'workspace_reader', '*', 'role', '', '', ''),

    -- experiment_config
    ('g3', 'experiment_config:get', 'read', '', '', '', ''),
    ('p', 'experiment_config_reader', '*', 'experiment_config', 'read', '*', '*'),
    ('p2', 'experiment_config_reader', '*', 'role', '', '', '')

    -- TODO: Figure out what to do about Auth and Organisation resources, which don't fit neatly into the "workspace" schema. For now, we can use a wildcard schema ("*") for these resources in the policy rules, but this is something we may want to revisit for more fine-grained control in the future.
ON CONFLICT (ptype, v0, v1, v2, v3, v4, v5) DO NOTHING;

UPDATE casbin_rule SET v0 = 'context:get_from_condition' WHERE v0 = 'context:get_from_context';
