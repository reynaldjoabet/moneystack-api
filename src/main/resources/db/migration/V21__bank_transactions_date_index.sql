-- For the newest bank transactions of all accounts
CREATE INDEX CONCURRENTLY bank_transactions_date_idx ON accounting.bank_transactions(tx_date, created_at);
