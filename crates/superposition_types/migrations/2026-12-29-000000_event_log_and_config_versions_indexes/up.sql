-- Your SQL goes here
CREATE INDEX IF NOT EXISTS event_log_table_name_timestamp_index ON public.event_log USING btree (table_name, "timestamp");
DROP INDEX IF EXISTS public.event_log_table_name_index;
CREATE INDEX IF NOT EXISTS config_versions_created_at_index ON public.config_versions(created_at);
