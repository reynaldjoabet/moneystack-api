-- What was called a schedule is a recurring transaction: it can also be income, and a loan has a schedule too.
--
-- The previous release doesn't work with these names. Nothing was deployed yet when this was written, so no server
-- of that release can be running.

SET lock_timeout = '5s';

ALTER TABLE budget.schedules RENAME TO recurring_transactions;
ALTER TABLE budget.transactions RENAME COLUMN schedule_id TO recurring_transaction_id;

-- Constraints, and the indexes that belong to them, keep their old names when a table is renamed
DO $$
DECLARE
  old_constraint RECORD;
  old_index      RECORD;
BEGIN
  FOR old_constraint IN
    SELECT conrelid::regclass AS table_name, conname AS name FROM pg_constraint
    WHERE conrelid IN ('budget.recurring_transactions'::regclass, 'budget.transactions'::regclass)
      AND conname LIKE '%schedule%'
    ORDER BY conname
  LOOP
    EXECUTE format('ALTER TABLE %s RENAME CONSTRAINT %I TO %I', old_constraint.table_name, old_constraint.name,
                   replace(old_constraint.name, 'schedule', 'recurring_transaction'));
  END LOOP;

  FOR old_index IN
    SELECT indexname AS name FROM pg_indexes WHERE schemaname = 'budget' AND indexname LIKE '%schedule%'
    ORDER BY indexname
  LOOP
    EXECUTE format('ALTER INDEX budget.%I RENAME TO %I', old_index.name,
                   replace(old_index.name, 'schedule', 'recurring_transaction'));
  END LOOP;
END
$$;

-- The category of a transaction that came from one
ALTER TABLE budget.transactions
  DROP CONSTRAINT transactions_category_source_check,
  ALTER COLUMN category_source TYPE VARCHAR(16);

UPDATE budget.transactions SET category_source = 'recurring' WHERE category_source = 'schedule';

ALTER TABLE budget.transactions
  ADD CONSTRAINT transactions_category_source_check
  CHECK (category_source IN ('manual', 'payee', 'rule', 'recurring', 'unset'));

-- Deleted transactions are kept as JSON, with the names of the fields in it
UPDATE budget.transaction_trash
SET data = (data - 'scheduleId') || jsonb_build_object('recurringTransactionId', data -> 'scheduleId')
WHERE data ? 'scheduleId';

UPDATE budget.transaction_trash
SET data = jsonb_set(data, '{categorySource}', '"recurring"')
WHERE data ->> 'categorySource' = 'schedule';
