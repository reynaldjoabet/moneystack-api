-- For the newest bank transactions in one state, such as the few that nobody has categorized yet
CREATE INDEX CONCURRENTLY bank_transactions_status_date_idx ON accounting.bank_transactions(status, tx_date, created_at);
