SET lock_timeout = '5s';

-- The worker connects a bank and asks for its accounts, so that no request waits for a provider
ALTER TABLE budget.bank_connections
    -- What the user entered, encrypted, until the provider has taken it. Until the first ones are taken,
    -- encrypted_tokens holds the same
    ADD COLUMN waiting_tokens  BYTEA,
    -- When the worker connects it or asks for its accounts. NULL when there is nothing to do
    ADD COLUMN setup_at        TIMESTAMPTZ,
    ADD COLUMN setup_attempts  INT NOT NULL DEFAULT 0,
    ADD CONSTRAINT bank_connections_waiting_check CHECK (waiting_tokens IS NULL OR setup_at IS NOT NULL);
