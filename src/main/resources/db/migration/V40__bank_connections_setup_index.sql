CREATE INDEX CONCURRENTLY bank_connections_setup_idx ON budget.bank_connections(setup_at) WHERE setup_at IS NOT NULL;
