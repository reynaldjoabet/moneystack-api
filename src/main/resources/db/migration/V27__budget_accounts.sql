-- What was called a wallet is an account, the word that banks and other budget applications use.
--
-- The previous release doesn't work with these names. Nothing was deployed yet when this was written, so no server
-- of that release can be running.

SET lock_timeout = '5s';

ALTER TABLE budget.wallets RENAME TO accounts;
ALTER TABLE budget.wallet_shares RENAME TO account_shares;
ALTER TABLE budget.wallet_invitations RENAME TO account_invitations;

ALTER TABLE budget.account_shares RENAME COLUMN wallet_id TO account_id;
ALTER TABLE budget.account_invitations RENAME COLUMN wallet_id TO account_id;
ALTER TABLE budget.recurring_transactions RENAME COLUMN wallet_id TO account_id;
ALTER TABLE budget.rejected_recurring_transactions RENAME COLUMN wallet_id TO account_id;
ALTER TABLE budget.transactions RENAME COLUMN wallet_id TO account_id;
ALTER TABLE budget.transactions RENAME COLUMN to_wallet_id TO to_account_id;
ALTER TABLE budget.imports RENAME COLUMN wallet_id TO account_id;
ALTER TABLE budget.transaction_trash RENAME COLUMN wallet_id TO account_id;
ALTER TABLE budget.budgets RENAME COLUMN wallet_ids TO account_ids;

-- Constraints, and the indexes that belong to them, keep their old names when a table or a column is renamed
DO $$
DECLARE
  old_constraint RECORD;
  old_index      RECORD;
BEGIN
  FOR old_constraint IN
    SELECT conrelid::regclass AS table_name, conname AS name FROM pg_constraint
    WHERE connamespace = 'budget'::regnamespace AND conrelid <> 0 AND conname LIKE '%wallet%'
    ORDER BY conrelid::regclass::text, conname
  LOOP
    EXECUTE format('ALTER TABLE %s RENAME CONSTRAINT %I TO %I', old_constraint.table_name, old_constraint.name,
                   replace(old_constraint.name, 'wallet', 'account'));
  END LOOP;

  FOR old_index IN
    SELECT indexname AS name FROM pg_indexes WHERE schemaname = 'budget' AND indexname LIKE '%wallet%'
    ORDER BY indexname
  LOOP
    EXECUTE format('ALTER INDEX budget.%I RENAME TO %I', old_index.name,
                   replace(old_index.name, 'wallet', 'account'));
  END LOOP;
END
$$;

-- Deleted transactions are kept as JSON, with the names of the fields in it
UPDATE budget.transaction_trash
SET data = (data - 'walletId') || jsonb_build_object('budgetAccountId', data -> 'walletId')
WHERE data ? 'walletId';

UPDATE budget.transaction_trash
SET data = (data - 'toWalletId') || jsonb_build_object('toBudgetAccountId', data -> 'toWalletId')
WHERE data ? 'toWalletId';

-- The conditions of rules are JSON without spaces, in a text column. A text that somebody typed has \" for each ", so
-- this can only match the field itself.
UPDATE budget.rules
SET conditions = replace(conditions, '"field":"wallet"', '"field":"account"')
WHERE conditions LIKE '%"field":"wallet"%';
