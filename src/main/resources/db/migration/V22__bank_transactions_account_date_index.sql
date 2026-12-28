-- For the newest bank transactions of one account
CREATE INDEX CONCURRENTLY bank_transactions_account_date_idx ON accounting.bank_transactions(account_id, tx_date, created_at);
