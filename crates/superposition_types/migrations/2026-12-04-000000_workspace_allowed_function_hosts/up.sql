-- Hosts a workspace's functions may fetch. Empty means functions have no network access.
ALTER TABLE superposition.workspaces
ADD COLUMN IF NOT EXISTS allowed_function_hosts TEXT[] NOT NULL DEFAULT '{}';
