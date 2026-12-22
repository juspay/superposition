-- This file should undo anything in `up.sql`
DO $event_log_partitions$
DECLARE
    partition_month DATE;
BEGIN
    FOR partition_month IN
        SELECT month_start::DATE
        FROM generate_series(
            DATE '2027-01-01',
            DATE '2028-12-01',
            INTERVAL '1 month'
        ) AS months(month_start)
    LOOP
        EXECUTE format(
            'DROP TABLE IF EXISTS public.%I',
            'event_log_' || to_char(partition_month, '"y"YYYY"m"MM')
        );
    END LOOP;
END;
$event_log_partitions$;
