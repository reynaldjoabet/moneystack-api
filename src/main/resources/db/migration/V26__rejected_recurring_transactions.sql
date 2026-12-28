-- Suggestions the owner said are no recurring transaction, so that they aren't made again. It works with the previous
-- release too, which doesn't know the table.

SET lock_timeout = '5s';

CREATE TABLE budget.rejected_recurring_transactions (
    id            UUID PRIMARY KEY,
    owner_id      TEXT         NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    wallet_id     UUID         NOT NULL REFERENCES budget.wallets(id) ON DELETE CASCADE,
    tx_kind       VARCHAR(8)   NOT NULL CHECK (tx_kind IN ('income','expense')),
    payee_id      UUID REFERENCES budget.payees(id) ON DELETE CASCADE,
    title         VARCHAR(200) NOT NULL,
    amount_minor  BIGINT       NOT NULL CHECK (amount_minor > 0),
    created_at    TIMESTAMPTZ  NOT NULL,
    -- Rejecting the same one twice changes nothing, also without a payee
    UNIQUE NULLS NOT DISTINCT (wallet_id, tx_kind, payee_id, title, amount_minor)
);

CREATE INDEX rejected_recurring_transactions_owner_idx
  ON budget.rejected_recurring_transactions(owner_id, created_at DESC);
CREATE INDEX rejected_recurring_transactions_payee_id_fk_idx
  ON budget.rejected_recurring_transactions(payee_id) WHERE payee_id IS NOT NULL;
