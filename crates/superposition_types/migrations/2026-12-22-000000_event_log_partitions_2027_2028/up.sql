-- Your SQL goes here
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
            'CREATE TABLE IF NOT EXISTS public.%I PARTITION OF public.event_log FOR VALUES FROM (%L) TO (%L)',
            'event_log_' || to_char(partition_month, '"y"YYYY"m"MM'),
            partition_month,
            (partition_month + INTERVAL '1 month')::DATE
        );
    END LOOP;
END;
$event_log_partitions$;
