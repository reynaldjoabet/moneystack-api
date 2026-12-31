-- The triggers of V36 changed the counters once for each row. All rows of one statement change the same row of the
-- counters, and each change has to pass the versions that the ones before it left behind, so the time grew with the
-- square of the number of rows. These triggers add up the rows of a statement first, and change the counters once.
--
-- A trigger with a transition table is for one event only, and can't name columns (`UPDATE OF`). So there is one for
-- each event, and those for updates also run when only other columns change. They then find nothing to add.
--
-- Two triggers of V36 still run for each row, because they need rows that a cascade is about to remove:
-- `quotes_heavy_storage_del`, and `transactions_heavy_storage_del`, which now only counts the splits.
--
-- The tables are locked until the commit, so no write is counted twice or left out.
SET LOCAL lock_timeout = '5s';

-- ---------- Transactions ----------

DROP TRIGGER transactions_heavy_storage_ins_upd ON budget.transactions;
DROP TRIGGER transactions_heavy_storage_del ON budget.transactions;
DROP FUNCTION budget.trg_transactions_heavy_storage();

CREATE FUNCTION budget.trg_transactions_inserted_heavy_storage() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, budget
AS $$
BEGIN
    PERFORM budget.add_heavy_storage(owner_id, row_count, note_bytes, array_items, 0, 0, 0)
    FROM (
        SELECT owner_id,
               count(*) AS row_count,
               coalesce(sum(octet_length(note)), 0)::bigint AS note_bytes,
               sum(cardinality(tags) + cardinality(excluded_budgets))::bigint AS array_items
        FROM new_rows
        GROUP BY owner_id
        ORDER BY owner_id
    ) added;
    RETURN NULL;
END;
$$;

CREATE FUNCTION budget.trg_transactions_updated_heavy_storage() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, budget
AS $$
BEGIN
    PERFORM budget.add_heavy_storage(owner_id, row_count, note_bytes, array_items, 0, 0, 0)
    FROM (
        SELECT owner_id,
               sum(sign)::bigint AS row_count,
               coalesce(sum(sign * octet_length(note)), 0)::bigint AS note_bytes,
               sum(sign * (cardinality(tags) + cardinality(excluded_budgets)))::bigint AS array_items
        FROM (
            SELECT 1 AS sign, owner_id, note, tags, excluded_budgets FROM new_rows
            UNION ALL
            SELECT -1, owner_id, note, tags, excluded_budgets FROM old_rows
        ) versions
        GROUP BY owner_id
        ORDER BY owner_id
    ) changed
    WHERE row_count <> 0 OR note_bytes <> 0 OR array_items <> 0;

    -- The splits go with a transaction to its new owner. `old_rows` and `new_rows` are not joined: the plan is made for
    -- the first statement of a connection and kept, and one made for a single row is very slow for many
    IF (SELECT min(owner_id) <> max(owner_id)
        FROM (SELECT owner_id FROM new_rows UNION ALL SELECT owner_id FROM old_rows) owners) THEN
        PERFORM budget.add_heavy_storage(owner_id, 0, 0, 0, split_count, note_bytes, tag_items)
        FROM (
            SELECT side.owner_id,
                   sum(side.sign)::bigint AS split_count,
                   coalesce(sum(side.sign * octet_length(s.note)), 0)::bigint AS note_bytes,
                   sum(side.sign * cardinality(s.tags))::bigint AS tag_items
            FROM (
                SELECT id,
                       min(owner_id) FILTER (WHERE sign = -1) AS old_owner_id,
                       min(owner_id) FILTER (WHERE sign = 1) AS new_owner_id
                FROM (
                    SELECT 1 AS sign, id, owner_id FROM new_rows
                    UNION ALL
                    SELECT -1, id, owner_id FROM old_rows
                ) versions
                GROUP BY id
                HAVING min(owner_id) <> max(owner_id)
            ) moved
            CROSS JOIN LATERAL (VALUES (-1, old_owner_id), (1, new_owner_id)) AS side(sign, owner_id)
            JOIN budget.transaction_splits s ON s.transaction_id = moved.id
            GROUP BY side.owner_id
            ORDER BY side.owner_id
        ) changed;
    END IF;
    RETURN NULL;
END;
$$;

CREATE FUNCTION budget.trg_transactions_deleted_heavy_storage() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, budget
AS $$
BEGIN
    PERFORM budget.add_heavy_storage(owner_id, -row_count, -note_bytes, -array_items, 0, 0, 0)
    FROM (
        SELECT owner_id,
               count(*) AS row_count,
               coalesce(sum(octet_length(note)), 0)::bigint AS note_bytes,
               sum(cardinality(tags) + cardinality(excluded_budgets))::bigint AS array_items
        FROM old_rows
        GROUP BY owner_id
        ORDER BY owner_id
    ) removed;
    RETURN NULL;
END;
$$;

-- Before the delete, because afterwards the cascade has removed the splits, and they no longer say whose they were
CREATE FUNCTION budget.trg_splits_of_deleted_transaction_heavy_storage() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, budget
AS $$
BEGIN
    PERFORM budget.add_heavy_storage(OLD.owner_id, 0, 0, 0, -split_count, -note_bytes, -tag_items)
    FROM (
        SELECT count(*) AS split_count,
               coalesce(sum(octet_length(note)), 0)::bigint AS note_bytes,
               coalesce(sum(cardinality(tags)), 0)::bigint AS tag_items
        FROM budget.transaction_splits
        WHERE transaction_id = OLD.id
    ) removed
    WHERE split_count > 0;
    RETURN OLD;
END;
$$;

CREATE TRIGGER transactions_heavy_storage_ins
    AFTER INSERT ON budget.transactions
    REFERENCING NEW TABLE AS new_rows
    FOR EACH STATEMENT EXECUTE FUNCTION budget.trg_transactions_inserted_heavy_storage();

CREATE TRIGGER transactions_heavy_storage_upd
    AFTER UPDATE ON budget.transactions
    REFERENCING OLD TABLE AS old_rows NEW TABLE AS new_rows
    FOR EACH STATEMENT EXECUTE FUNCTION budget.trg_transactions_updated_heavy_storage();

CREATE TRIGGER transactions_heavy_storage_del
    BEFORE DELETE ON budget.transactions
    FOR EACH ROW EXECUTE FUNCTION budget.trg_splits_of_deleted_transaction_heavy_storage();

CREATE TRIGGER transactions_heavy_storage_del_rows
    AFTER DELETE ON budget.transactions
    REFERENCING OLD TABLE AS old_rows
    FOR EACH STATEMENT EXECUTE FUNCTION budget.trg_transactions_deleted_heavy_storage();

-- ---------- Splits of transactions ----------

DROP TRIGGER transaction_splits_heavy_storage ON budget.transaction_splits;
DROP FUNCTION budget.trg_transaction_splits_heavy_storage();

CREATE FUNCTION budget.trg_splits_inserted_heavy_storage() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, budget
AS $$
BEGIN
    PERFORM budget.add_heavy_storage(owner_id, 0, 0, 0, split_count, note_bytes, tag_items)
    FROM (
        SELECT t.owner_id,
               count(*) AS split_count,
               coalesce(sum(octet_length(s.note)), 0)::bigint AS note_bytes,
               sum(cardinality(s.tags))::bigint AS tag_items
        FROM new_rows s
        JOIN budget.transactions t ON t.id = s.transaction_id
        GROUP BY t.owner_id
        ORDER BY t.owner_id
    ) added;
    RETURN NULL;
END;
$$;

CREATE FUNCTION budget.trg_splits_updated_heavy_storage() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, budget
AS $$
BEGIN
    PERFORM budget.add_heavy_storage(owner_id, 0, 0, 0, split_count, note_bytes, tag_items)
    FROM (
        SELECT t.owner_id,
               sum(s.sign)::bigint AS split_count,
               coalesce(sum(s.sign * octet_length(s.note)), 0)::bigint AS note_bytes,
               sum(s.sign * cardinality(s.tags))::bigint AS tag_items
        FROM (
            SELECT 1 AS sign, transaction_id, note, tags FROM new_rows
            UNION ALL
            SELECT -1, transaction_id, note, tags FROM old_rows
        ) s
        JOIN budget.transactions t ON t.id = s.transaction_id
        GROUP BY t.owner_id
        ORDER BY t.owner_id
    ) changed
    WHERE split_count <> 0 OR note_bytes <> 0 OR tag_items <> 0;
    RETURN NULL;
END;
$$;

-- When the transaction was deleted too, the join finds nothing: its own trigger has counted the splits already
CREATE FUNCTION budget.trg_splits_deleted_heavy_storage() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, budget
AS $$
BEGIN
    PERFORM budget.add_heavy_storage(owner_id, 0, 0, 0, -split_count, -note_bytes, -tag_items)
    FROM (
        SELECT t.owner_id,
               count(*) AS split_count,
               coalesce(sum(octet_length(s.note)), 0)::bigint AS note_bytes,
               sum(cardinality(s.tags))::bigint AS tag_items
        FROM old_rows s
        JOIN budget.transactions t ON t.id = s.transaction_id
        GROUP BY t.owner_id
        ORDER BY t.owner_id
    ) removed;
    RETURN NULL;
END;
$$;

CREATE TRIGGER transaction_splits_heavy_storage_ins
    AFTER INSERT ON budget.transaction_splits
    REFERENCING NEW TABLE AS new_rows
    FOR EACH STATEMENT EXECUTE FUNCTION budget.trg_splits_inserted_heavy_storage();

CREATE TRIGGER transaction_splits_heavy_storage_upd
    AFTER UPDATE ON budget.transaction_splits
    REFERENCING OLD TABLE AS old_rows NEW TABLE AS new_rows
    FOR EACH STATEMENT EXECUTE FUNCTION budget.trg_splits_updated_heavy_storage();

CREATE TRIGGER transaction_splits_heavy_storage_del
    AFTER DELETE ON budget.transaction_splits
    REFERENCING OLD TABLE AS old_rows
    FOR EACH STATEMENT EXECUTE FUNCTION budget.trg_splits_deleted_heavy_storage();

-- ---------- Activities ----------

DROP TRIGGER activities_heavy_storage ON portfolio.activities;
DROP FUNCTION portfolio.trg_activities_heavy_storage();

CREATE FUNCTION portfolio.trg_activities_inserted_heavy_storage() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, portfolio
AS $$
BEGIN
    PERFORM portfolio.add_heavy_storage(owner_id, row_count, note_bytes, 0)
    FROM (
        SELECT a.owner_id,
               count(*) AS row_count,
               coalesce(sum(octet_length(activity.note)), 0)::bigint AS note_bytes
        FROM new_rows activity
        JOIN portfolio.accounts a ON a.id = activity.account_id
        GROUP BY a.owner_id
        ORDER BY a.owner_id
    ) added;
    RETURN NULL;
END;
$$;

CREATE FUNCTION portfolio.trg_activities_updated_heavy_storage() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, portfolio
AS $$
BEGIN
    PERFORM portfolio.add_heavy_storage(owner_id, row_count, note_bytes, 0)
    FROM (
        SELECT a.owner_id,
               sum(activity.sign)::bigint AS row_count,
               coalesce(sum(activity.sign * octet_length(activity.note)), 0)::bigint AS note_bytes
        FROM (
            SELECT 1 AS sign, account_id, note FROM new_rows
            UNION ALL
            SELECT -1, account_id, note FROM old_rows
        ) activity
        JOIN portfolio.accounts a ON a.id = activity.account_id
        GROUP BY a.owner_id
        ORDER BY a.owner_id
    ) changed
    WHERE row_count <> 0 OR note_bytes <> 0;
    RETURN NULL;
END;
$$;

-- When the account was deleted too, the join finds nothing: `accounts_heavy_storage_del` has counted them already
CREATE FUNCTION portfolio.trg_activities_deleted_heavy_storage() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, portfolio
AS $$
BEGIN
    PERFORM portfolio.add_heavy_storage(owner_id, -row_count, -note_bytes, 0)
    FROM (
        SELECT a.owner_id,
               count(*) AS row_count,
               coalesce(sum(octet_length(activity.note)), 0)::bigint AS note_bytes
        FROM old_rows activity
        JOIN portfolio.accounts a ON a.id = activity.account_id
        GROUP BY a.owner_id
        ORDER BY a.owner_id
    ) removed;
    RETURN NULL;
END;
$$;

CREATE TRIGGER activities_heavy_storage_ins
    AFTER INSERT ON portfolio.activities
    REFERENCING NEW TABLE AS new_rows
    FOR EACH STATEMENT EXECUTE FUNCTION portfolio.trg_activities_inserted_heavy_storage();

CREATE TRIGGER activities_heavy_storage_upd
    AFTER UPDATE ON portfolio.activities
    REFERENCING OLD TABLE AS old_rows NEW TABLE AS new_rows
    FOR EACH STATEMENT EXECUTE FUNCTION portfolio.trg_activities_updated_heavy_storage();

CREATE TRIGGER activities_heavy_storage_del
    AFTER DELETE ON portfolio.activities
    REFERENCING OLD TABLE AS old_rows
    FOR EACH STATEMENT EXECUTE FUNCTION portfolio.trg_activities_deleted_heavy_storage();

-- ---------- Quotes ----------

-- Deletes keep the function and the trigger of V36
DROP TRIGGER quotes_heavy_storage_ins ON portfolio.quotes;

CREATE FUNCTION portfolio.trg_quotes_inserted_heavy_storage() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, portfolio
AS $$
BEGIN
    PERFORM portfolio.add_heavy_storage(owner_id, 0, 0, quote_count)
    FROM (
        SELECT o.owner_id, count(*) AS quote_count
        FROM new_rows q
        JOIN portfolio.own_assets o ON o.asset_id = q.asset_id
        GROUP BY o.owner_id
        ORDER BY o.owner_id
    ) added;
    RETURN NULL;
END;
$$;

CREATE TRIGGER quotes_heavy_storage_ins
    AFTER INSERT ON portfolio.quotes
    REFERENCING NEW TABLE AS new_rows
    FOR EACH STATEMENT EXECUTE FUNCTION portfolio.trg_quotes_inserted_heavy_storage();
