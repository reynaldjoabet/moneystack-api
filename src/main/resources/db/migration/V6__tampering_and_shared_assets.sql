-- The books against somebody who has the login of the API: it may insert journal lines, so without this it could also add
-- them to an entry that was posted, and even in a period that is locked.
--
-- And who added an asset to the catalogue that all users share, so that nobody can fill it. The assets that are there
-- already have no author. The previous release does not know the table, and works as before.

SET lock_timeout = '5s';

-- Lines come in the transaction that posts their entry, and never later. An entry cannot be updated (append_only), so its
-- xmin is always that transaction
CREATE FUNCTION accounting.journal_line_of_new_entry() RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
    IF NOT EXISTS (SELECT 1 FROM accounting.journal_entries
                   WHERE id = NEW.entry_id AND xmin = pg_current_xact_id()::xid) THEN
        RAISE EXCEPTION 'journal entry % was posted before: no line can be added', NEW.entry_id;
    END IF;
    RETURN NEW;
END $$;

CREATE TRIGGER journal_lines_of_new_entry
    BEFORE INSERT ON accounting.journal_lines
    FOR EACH ROW EXECUTE FUNCTION accounting.journal_line_of_new_entry();

-- As journal_entry_balanced, for each line: that one only runs once for an entry, and SET CONSTRAINTS can make it run
-- before the last line
CREATE FUNCTION accounting.journal_line_balanced() RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE
    debit  BIGINT;
    credit BIGINT;
BEGIN
    SELECT COALESCE(SUM(base_amount_minor) FILTER (WHERE side = 'debit'), 0),
           COALESCE(SUM(base_amount_minor) FILTER (WHERE side = 'credit'), 0)
      INTO debit, credit
      FROM accounting.journal_lines WHERE entry_id = NEW.entry_id;
    IF debit <> credit THEN
        RAISE EXCEPTION 'journal entry % is unbalanced: debit %, credit %', NEW.entry_id, debit, credit;
    END IF;
    RETURN NULL;
END $$;

CREATE CONSTRAINT TRIGGER journal_lines_balanced
    AFTER INSERT ON accounting.journal_lines
    DEFERRABLE INITIALLY DEFERRED
    FOR EACH ROW EXECUTE FUNCTION accounting.journal_line_balanced();

CREATE TABLE portfolio.asset_authors (
    asset_id  UUID        PRIMARY KEY REFERENCES portfolio.assets(id) ON DELETE CASCADE,
    owner_id  TEXT        NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    added_at  TIMESTAMPTZ NOT NULL
);

-- For counting what one user added
CREATE INDEX asset_authors_owner_idx ON portfolio.asset_authors(owner_id);
