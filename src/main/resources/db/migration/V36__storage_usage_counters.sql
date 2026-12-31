-- Trigger-maintained per-user counters for the four high-volume tables (budget.transactions,
-- budget.transaction_splits, portfolio.activities, portfolio.quotes), so UsageRepository.storedBy
-- does not rescan tens of thousands of rows on every write request.

SET lock_timeout = '5s';

-- ---------- Budget heavy storage ----------

CREATE TABLE budget.user_heavy_storage (
    owner_id         TEXT   PRIMARY KEY CHECK (length(owner_id) BETWEEN 1 AND 255),
    tx_count         BIGINT NOT NULL DEFAULT 0,
    tx_note_bytes    BIGINT NOT NULL DEFAULT 0,
    tx_array_items   BIGINT NOT NULL DEFAULT 0,
    split_count      BIGINT NOT NULL DEFAULT 0,
    split_note_bytes BIGINT NOT NULL DEFAULT 0,
    split_tag_items  BIGINT NOT NULL DEFAULT 0
);

CREATE FUNCTION budget.add_heavy_storage(
    p_owner            TEXT,
    p_tx_count         BIGINT,
    p_tx_note_bytes    BIGINT,
    p_tx_array_items   BIGINT,
    p_split_count      BIGINT,
    p_split_note_bytes BIGINT,
    p_split_tag_items  BIGINT
) RETURNS VOID
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, budget
AS $$
BEGIN
    IF p_owner IS NULL THEN
        RETURN;
    END IF;
    INSERT INTO budget.user_heavy_storage (
        owner_id, tx_count, tx_note_bytes, tx_array_items,
        split_count, split_note_bytes, split_tag_items
    )
    VALUES (
        p_owner, p_tx_count, p_tx_note_bytes, p_tx_array_items,
        p_split_count, p_split_note_bytes, p_split_tag_items
    )
    ON CONFLICT (owner_id) DO UPDATE SET
        tx_count         = budget.user_heavy_storage.tx_count         + EXCLUDED.tx_count,
        tx_note_bytes    = budget.user_heavy_storage.tx_note_bytes    + EXCLUDED.tx_note_bytes,
        tx_array_items   = budget.user_heavy_storage.tx_array_items   + EXCLUDED.tx_array_items,
        split_count      = budget.user_heavy_storage.split_count      + EXCLUDED.split_count,
        split_note_bytes = budget.user_heavy_storage.split_note_bytes + EXCLUDED.split_note_bytes,
        split_tag_items  = budget.user_heavy_storage.split_tag_items  + EXCLUDED.split_tag_items;
END;
$$;

CREATE FUNCTION budget.trg_transactions_heavy_storage() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, budget
AS $$
DECLARE
    v_split_count BIGINT;
    v_split_notes BIGINT;
    v_split_tags  BIGINT;
BEGIN
    IF TG_OP = 'INSERT' THEN
        PERFORM budget.add_heavy_storage(
            NEW.owner_id,
            1,
            coalesce(octet_length(NEW.note), 0),
            cardinality(NEW.tags) + cardinality(NEW.excluded_budgets),
            0, 0, 0
        );
        RETURN NEW;
    ELSIF TG_OP = 'UPDATE' THEN
        IF NEW.owner_id = OLD.owner_id THEN
            PERFORM budget.add_heavy_storage(
                NEW.owner_id,
                0,
                coalesce(octet_length(NEW.note), 0) - coalesce(octet_length(OLD.note), 0),
                (cardinality(NEW.tags) + cardinality(NEW.excluded_budgets)) -
                (cardinality(OLD.tags) + cardinality(OLD.excluded_budgets)),
                0, 0, 0
            );
        ELSE
            SELECT count(*), coalesce(sum(octet_length(note)), 0), coalesce(sum(cardinality(tags)), 0)
            INTO v_split_count, v_split_notes, v_split_tags
            FROM budget.transaction_splits WHERE transaction_id = OLD.id;
            PERFORM budget.add_heavy_storage(
                OLD.owner_id,
                -1,
                -coalesce(octet_length(OLD.note), 0),
                -(cardinality(OLD.tags) + cardinality(OLD.excluded_budgets)),
                -v_split_count, -v_split_notes, -v_split_tags
            );
            PERFORM budget.add_heavy_storage(
                NEW.owner_id,
                1,
                coalesce(octet_length(NEW.note), 0),
                cardinality(NEW.tags) + cardinality(NEW.excluded_budgets),
                v_split_count, v_split_notes, v_split_tags
            );
        END IF;
        RETURN NEW;
    ELSIF TG_OP = 'DELETE' THEN
        -- Subtract splits here before ON DELETE CASCADE removes them (when parent lookup will be NULL)
        SELECT count(*), coalesce(sum(octet_length(note)), 0), coalesce(sum(cardinality(tags)), 0)
        INTO v_split_count, v_split_notes, v_split_tags
        FROM budget.transaction_splits WHERE transaction_id = OLD.id;
        PERFORM budget.add_heavy_storage(
            OLD.owner_id,
            -1,
            -coalesce(octet_length(OLD.note), 0),
            -(cardinality(OLD.tags) + cardinality(OLD.excluded_budgets)),
            -v_split_count, -v_split_notes, -v_split_tags
        );
        RETURN OLD;
    END IF;
    RETURN NULL;
END;
$$;

CREATE TRIGGER transactions_heavy_storage_ins_upd
    AFTER INSERT OR UPDATE OF owner_id, note, tags, excluded_budgets ON budget.transactions
    FOR EACH ROW EXECUTE FUNCTION budget.trg_transactions_heavy_storage();

CREATE TRIGGER transactions_heavy_storage_del
    BEFORE DELETE ON budget.transactions
    FOR EACH ROW EXECUTE FUNCTION budget.trg_transactions_heavy_storage();

CREATE FUNCTION budget.trg_transaction_splits_heavy_storage() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, budget
AS $$
DECLARE
    v_owner TEXT;
BEGIN
    IF TG_OP = 'INSERT' THEN
        SELECT owner_id INTO v_owner FROM budget.transactions WHERE id = NEW.transaction_id;
        PERFORM budget.add_heavy_storage(
            v_owner, 0, 0, 0,
            1, coalesce(octet_length(NEW.note), 0), cardinality(NEW.tags)
        );
        RETURN NEW;
    ELSIF TG_OP = 'UPDATE' THEN
        IF NEW.transaction_id = OLD.transaction_id THEN
            SELECT owner_id INTO v_owner FROM budget.transactions WHERE id = NEW.transaction_id;
            PERFORM budget.add_heavy_storage(
                v_owner, 0, 0, 0,
                0,
                coalesce(octet_length(NEW.note), 0) - coalesce(octet_length(OLD.note), 0),
                cardinality(NEW.tags) - cardinality(OLD.tags)
            );
        ELSE
            SELECT owner_id INTO v_owner FROM budget.transactions WHERE id = OLD.transaction_id;
            PERFORM budget.add_heavy_storage(
                v_owner, 0, 0, 0,
                -1, -coalesce(octet_length(OLD.note), 0), -cardinality(OLD.tags)
            );
            SELECT owner_id INTO v_owner FROM budget.transactions WHERE id = NEW.transaction_id;
            PERFORM budget.add_heavy_storage(
                v_owner, 0, 0, 0,
                1, coalesce(octet_length(NEW.note), 0), cardinality(NEW.tags)
            );
        END IF;
        RETURN NEW;
    ELSIF TG_OP = 'DELETE' THEN
        -- NULL when cascaded from deleting the parent transaction (already subtracted in BEFORE DELETE)
        SELECT owner_id INTO v_owner FROM budget.transactions WHERE id = OLD.transaction_id;
        PERFORM budget.add_heavy_storage(
            v_owner, 0, 0, 0,
            -1, -coalesce(octet_length(OLD.note), 0), -cardinality(OLD.tags)
        );
        RETURN OLD;
    END IF;
    RETURN NULL;
END;
$$;

CREATE TRIGGER transaction_splits_heavy_storage
    AFTER INSERT OR UPDATE OF transaction_id, note, tags OR DELETE ON budget.transaction_splits
    FOR EACH ROW EXECUTE FUNCTION budget.trg_transaction_splits_heavy_storage();

-- ---------- Portfolio heavy storage ----------

CREATE TABLE portfolio.user_heavy_storage (
    owner_id            TEXT   PRIMARY KEY CHECK (length(owner_id) BETWEEN 1 AND 255),
    activity_count      BIGINT NOT NULL DEFAULT 0,
    activity_note_bytes BIGINT NOT NULL DEFAULT 0,
    quote_count         BIGINT NOT NULL DEFAULT 0
);

CREATE FUNCTION portfolio.add_heavy_storage(
    p_owner               TEXT,
    p_activity_count      BIGINT,
    p_activity_note_bytes BIGINT,
    p_quote_count         BIGINT
) RETURNS VOID
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, portfolio
AS $$
BEGIN
    IF p_owner IS NULL THEN
        RETURN;
    END IF;
    INSERT INTO portfolio.user_heavy_storage (
        owner_id, activity_count, activity_note_bytes, quote_count
    )
    VALUES (
        p_owner, p_activity_count, p_activity_note_bytes, p_quote_count
    )
    ON CONFLICT (owner_id) DO UPDATE SET
        activity_count      = portfolio.user_heavy_storage.activity_count      + EXCLUDED.activity_count,
        activity_note_bytes = portfolio.user_heavy_storage.activity_note_bytes + EXCLUDED.activity_note_bytes,
        quote_count         = portfolio.user_heavy_storage.quote_count         + EXCLUDED.quote_count;
END;
$$;

CREATE FUNCTION portfolio.trg_activities_heavy_storage() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, portfolio
AS $$
DECLARE
    v_owner TEXT;
BEGIN
    IF TG_OP = 'INSERT' THEN
        SELECT owner_id INTO v_owner FROM portfolio.accounts WHERE id = NEW.account_id;
        PERFORM portfolio.add_heavy_storage(v_owner, 1, coalesce(octet_length(NEW.note), 0), 0);
        RETURN NEW;
    ELSIF TG_OP = 'UPDATE' THEN
        IF NEW.account_id = OLD.account_id THEN
            SELECT owner_id INTO v_owner FROM portfolio.accounts WHERE id = NEW.account_id;
            PERFORM portfolio.add_heavy_storage(
                v_owner, 0,
                coalesce(octet_length(NEW.note), 0) - coalesce(octet_length(OLD.note), 0),
                0
            );
        ELSE
            SELECT owner_id INTO v_owner FROM portfolio.accounts WHERE id = OLD.account_id;
            PERFORM portfolio.add_heavy_storage(v_owner, -1, -coalesce(octet_length(OLD.note), 0), 0);
            SELECT owner_id INTO v_owner FROM portfolio.accounts WHERE id = NEW.account_id;
            PERFORM portfolio.add_heavy_storage(v_owner, 1, coalesce(octet_length(NEW.note), 0), 0);
        END IF;
        RETURN NEW;
    ELSIF TG_OP = 'DELETE' THEN
        -- NULL when cascaded from deleting the parent account (already subtracted in BEFORE DELETE)
        SELECT owner_id INTO v_owner FROM portfolio.accounts WHERE id = OLD.account_id;
        PERFORM portfolio.add_heavy_storage(v_owner, -1, -coalesce(octet_length(OLD.note), 0), 0);
        RETURN OLD;
    END IF;
    RETURN NULL;
END;
$$;

CREATE TRIGGER activities_heavy_storage
    AFTER INSERT OR UPDATE OF account_id, note OR DELETE ON portfolio.activities
    FOR EACH ROW EXECUTE FUNCTION portfolio.trg_activities_heavy_storage();

CREATE FUNCTION portfolio.trg_accounts_heavy_storage_del() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, portfolio
AS $$
DECLARE
    v_count BIGINT;
    v_notes BIGINT;
BEGIN
    SELECT count(*), coalesce(sum(octet_length(note)), 0)
    INTO v_count, v_notes
    FROM portfolio.activities WHERE account_id = OLD.id;
    IF v_count > 0 THEN
        PERFORM portfolio.add_heavy_storage(OLD.owner_id, -v_count, -v_notes, 0);
    END IF;
    RETURN OLD;
END;
$$;

CREATE TRIGGER accounts_heavy_storage_del
    BEFORE DELETE ON portfolio.accounts
    FOR EACH ROW EXECUTE FUNCTION portfolio.trg_accounts_heavy_storage_del();

CREATE FUNCTION portfolio.trg_quotes_heavy_storage() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, portfolio
AS $$
DECLARE
    v_owner TEXT;
BEGIN
    IF TG_OP = 'INSERT' THEN
        SELECT owner_id INTO v_owner FROM portfolio.own_assets WHERE asset_id = NEW.asset_id;
        PERFORM portfolio.add_heavy_storage(v_owner, 0, 0, 1);
        RETURN NEW;
    ELSIF TG_OP = 'DELETE' THEN
        SELECT owner_id INTO v_owner FROM portfolio.own_assets WHERE asset_id = OLD.asset_id;
        PERFORM portfolio.add_heavy_storage(v_owner, 0, 0, -1);
        RETURN OLD;
    END IF;
    RETURN NULL;
END;
$$;

CREATE TRIGGER quotes_heavy_storage
    AFTER INSERT OR DELETE ON portfolio.quotes
    FOR EACH ROW EXECUTE FUNCTION portfolio.trg_quotes_heavy_storage();

CREATE FUNCTION portfolio.trg_own_assets_heavy_storage() RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = pg_catalog, portfolio
AS $$
DECLARE
    v_quotes BIGINT;
BEGIN
    IF TG_OP = 'INSERT' THEN
        SELECT count(*) INTO v_quotes FROM portfolio.quotes WHERE asset_id = NEW.asset_id;
        IF v_quotes > 0 THEN
            PERFORM portfolio.add_heavy_storage(NEW.owner_id, 0, 0, v_quotes);
        END IF;
        RETURN NEW;
    ELSIF TG_OP = 'DELETE' THEN
        SELECT count(*) INTO v_quotes FROM portfolio.quotes WHERE asset_id = OLD.asset_id;
        IF v_quotes > 0 THEN
            PERFORM portfolio.add_heavy_storage(OLD.owner_id, 0, 0, -v_quotes);
        END IF;
        RETURN OLD;
    END IF;
    RETURN NULL;
END;
$$;

CREATE TRIGGER own_assets_heavy_storage_ins
    AFTER INSERT ON portfolio.own_assets
    FOR EACH ROW EXECUTE FUNCTION portfolio.trg_own_assets_heavy_storage();

CREATE TRIGGER own_assets_heavy_storage_del
    BEFORE DELETE ON portfolio.own_assets
    FOR EACH ROW EXECUTE FUNCTION portfolio.trg_own_assets_heavy_storage();

-- ---------- Backfill existing rows ----------

INSERT INTO budget.user_heavy_storage (
    owner_id, tx_count, tx_note_bytes, tx_array_items,
    split_count, split_note_bytes, split_tag_items
)
SELECT
    owner_id,
    coalesce(sum(tx_count), 0),
    coalesce(sum(tx_note_bytes), 0),
    coalesce(sum(tx_array_items), 0),
    coalesce(sum(split_count), 0),
    coalesce(sum(split_note_bytes), 0),
    coalesce(sum(split_tag_items), 0)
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
) combined
GROUP BY owner_id;

INSERT INTO portfolio.user_heavy_storage (
    owner_id, activity_count, activity_note_bytes, quote_count
)
SELECT
    owner_id,
    coalesce(sum(activity_count), 0),
    coalesce(sum(activity_note_bytes), 0),
    coalesce(sum(quote_count), 0)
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
) combined
GROUP BY owner_id;
