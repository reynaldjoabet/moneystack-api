-- For the foreign key. Without it, deleting a parent reads the whole table
CREATE INDEX CONCURRENTLY contribution_limit_accounts_account_id_fk_idx ON portfolio.contribution_limit_accounts(account_id);
