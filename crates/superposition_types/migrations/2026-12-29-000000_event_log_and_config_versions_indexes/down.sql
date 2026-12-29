-- This file should undo anything in `up.sql`
DROP INDEX IF EXISTS public.config_versions_created_at_index;
CREATE INDEX IF NOT EXISTS event_log_table_name_index ON public.event_log USING btree (table_name) INCLUDE (action, "timestamp");
DROP INDEX IF EXISTS public.event_log_table_name_timestamp_index;
