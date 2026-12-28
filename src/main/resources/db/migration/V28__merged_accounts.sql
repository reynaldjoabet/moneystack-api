-- Accounts that became part of another one. The import keys of their transactions hold the old id, so an import needs
-- it to recognise what is already there. It works with the previous release too, which doesn't know the table.

SET lock_timeout = '5s';

CREATE TABLE budget.merged_accounts (
    -- No foreign key: this account is gone
    merged_id   UUID        PRIMARY KEY,
    account_id  UUID        NOT NULL REFERENCES budget.accounts(id) ON DELETE CASCADE,
    merged_at   TIMESTAMPTZ NOT NULL
);

CREATE INDEX merged_accounts_account_id_fk_idx ON budget.merged_accounts(account_id);
