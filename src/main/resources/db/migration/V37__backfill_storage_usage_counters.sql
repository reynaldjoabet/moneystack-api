-- Run in a separate Flyway transaction after V36 releases its trigger installation locks.
-- Both sides of each comparison use the same statement snapshot. Adding the difference
-- to the live row preserves concurrent increments, including those committed during the scan.
SET LOCAL lock_timeout = '5s';

CREATE VIEW budget.heavy_storage_drift AS
SELECT owner_id,
       sum(tx_count)::bigint AS tx_count,
       sum(tx_note_bytes)::bigint AS tx_note_bytes,
       sum(tx_array_items)::bigint AS tx_array_items,
       sum(split_count)::bigint AS split_count,
       sum(split_note_bytes)::bigint AS split_note_bytes,
       sum(split_tag_items)::bigint AS split_tag_items
FROM (
    SELECT
        t.owner_id,
        count(*) AS tx_count,
        coalesce(sum(octet_length(t.note)), 0) AS tx_note_bytes,
        coalesce(sum(cardinality(t.tags) + cardinality(t.excluded_budgets)), 0) AS tx_array_items,
        0::bigint AS split_count,
        0::bigint AS split_note_bytes,
        0::bigint AS split_tag_items
    FROM budget.transactions t
    GROUP BY t.owner_id
    UNION ALL
    SELECT
        t.owner_id,
        0::bigint,
        0::bigint,
        0::bigint,
        count(*),
        coalesce(sum(octet_length(s.note)), 0),
        coalesce(sum(cardinality(s.tags)), 0)
    FROM budget.transaction_splits s
    JOIN budget.transactions t ON t.id = s.transaction_id
    GROUP BY t.owner_id
    UNION ALL
    SELECT owner_id, -tx_count, -tx_note_bytes, -tx_array_items, -split_count, -split_note_bytes, -split_tag_items
    FROM budget.user_heavy_storage
) combined
GROUP BY owner_id
HAVING sum(tx_count) <> 0
    OR sum(tx_note_bytes) <> 0
    OR sum(tx_array_items) <> 0
    OR sum(split_count) <> 0
    OR sum(split_note_bytes) <> 0
    OR sum(split_tag_items) <> 0;

CREATE FUNCTION budget.reconcile_heavy_storage() RETURNS void
LANGUAGE plpgsql AS $$
BEGIN
    -- Serialize repairs. Normal writes continue through the triggers.
    PERFORM pg_advisory_xact_lock(hashtextextended('budget.reconcile_heavy_storage', 0));
    PERFORM budget.add_heavy_storage(owner_id, tx_count, tx_note_bytes, tx_array_items, split_count, split_note_bytes, split_tag_items)
    FROM budget.heavy_storage_drift
    ORDER BY owner_id;
END;
$$;

REVOKE EXECUTE ON FUNCTION budget.reconcile_heavy_storage FROM PUBLIC;
SELECT budget.reconcile_heavy_storage();

CREATE VIEW portfolio.heavy_storage_drift AS
SELECT owner_id,
       sum(activity_count)::bigint AS activity_count,
       sum(activity_note_bytes)::bigint AS activity_note_bytes,
       sum(quote_count)::bigint AS quote_count
FROM (
    SELECT
        a.owner_id,
        count(*) AS activity_count,
        coalesce(sum(octet_length(act.note)), 0) AS activity_note_bytes,
        0::bigint AS quote_count
    FROM portfolio.activities act
    JOIN portfolio.accounts a ON a.id = act.account_id
    GROUP BY a.owner_id
    UNION ALL
    SELECT
        oa.owner_id,
        0::bigint,
        0::bigint,
        count(*)
    FROM portfolio.quotes q
    JOIN portfolio.own_assets oa ON oa.asset_id = q.asset_id
    GROUP BY oa.owner_id
    UNION ALL
    SELECT owner_id, -activity_count, -activity_note_bytes, -quote_count
    FROM portfolio.user_heavy_storage
) combined
GROUP BY owner_id
HAVING sum(activity_count) <> 0
    OR sum(activity_note_bytes) <> 0
    OR sum(quote_count) <> 0;

CREATE FUNCTION portfolio.reconcile_heavy_storage() RETURNS void
LANGUAGE plpgsql AS $$
BEGIN
    -- Serialize repairs. Normal writes continue through the triggers.
    PERFORM pg_advisory_xact_lock(hashtextextended('portfolio.reconcile_heavy_storage', 0));
    PERFORM portfolio.add_heavy_storage(owner_id, activity_count, activity_note_bytes, quote_count)
    FROM portfolio.heavy_storage_drift
    ORDER BY owner_id;
END;
$$;

REVOKE EXECUTE ON FUNCTION portfolio.reconcile_heavy_storage FROM PUBLIC;
SELECT portfolio.reconcile_heavy_storage();
