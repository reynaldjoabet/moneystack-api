SET lock_timeout = '5s';

-- What a user has at a provider that hands out the transactions of their banks
CREATE TABLE budget.bank_connections (
    id                UUID          PRIMARY KEY,
    owner_id          TEXT          NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    provider          VARCHAR(32)   NOT NULL CHECK (provider IN ('simplefin','lunch_flow','monobank','akahu')),
    name              VARCHAR(200)  NOT NULL,
    -- Encrypted by the server, with a key that is not in the database
    encrypted_tokens  BYTEA         NOT NULL,
    created_at        TIMESTAMPTZ   NOT NULL,
    next_sync_at      TIMESTAMPTZ   NOT NULL,
    -- The server that has reserved it works on it until then
    reserved_until    TIMESTAMPTZ,
    -- Which reservation this is: what an older one finds no longer counts
    reservations      INT           NOT NULL DEFAULT 0,
    last_started_at   TIMESTAMPTZ,
    synced_at         TIMESTAMPTZ,
    -- How often in a row the provider refused the tokens
    refusals          INT           NOT NULL DEFAULT 0,
    problem           VARCHAR(32)   CHECK (problem IN ('tokens_refused','bank_login_needed','storage_full','unavailable')),
    -- What the provider says about it
    problem_detail    VARCHAR(500)
);

CREATE INDEX bank_connections_owner_idx ON budget.bank_connections(owner_id);
CREATE INDEX bank_connections_next_sync_idx ON budget.bank_connections(next_sync_at)
    WHERE problem IS DISTINCT FROM 'tokens_refused';

-- The accounts that a connection leads to
CREATE TABLE budget.connected_bank_accounts (
    id                   UUID          PRIMARY KEY,
    bank_connection_id   UUID          NOT NULL REFERENCES budget.bank_connections(id) ON DELETE CASCADE,
    provider_account_id  VARCHAR(255)  NOT NULL,
    name                 VARCHAR(200)  NOT NULL,
    institution          VARCHAR(200),
    currency             CHAR(3)       NOT NULL,
    balance_minor        BIGINT,
    balance_at           TIMESTAMPTZ,
    -- Where its transactions go. NULL loads none
    account_id           UUID          REFERENCES budget.accounts(id) ON DELETE SET NULL,
    -- Older transactions are left out
    since                DATE,
    -- Where the next request begins
    load_from            TIMESTAMPTZ,
    -- Whether this round still has to load it
    pending              BOOLEAN       NOT NULL DEFAULT false,
    UNIQUE (bank_connection_id, provider_account_id)
);

CREATE INDEX connected_bank_accounts_account_idx ON budget.connected_bank_accounts(account_id);

-- What was loaded already. A transaction that the user deleted or moved must not come back
CREATE TABLE budget.loaded_bank_transactions (
    connected_bank_account_id  UUID          NOT NULL REFERENCES budget.connected_bank_accounts(id) ON DELETE CASCADE,
    provider_transaction_id    VARCHAR(255)  NOT NULL,
    PRIMARY KEY (connected_bank_account_id, provider_transaction_id)
);
