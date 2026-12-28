-- Transactions that are recorded often, to start a new one from. It works with the previous release too, which doesn't
-- know the table.

SET lock_timeout = '5s';

CREATE TABLE budget.transaction_templates (
    id             UUID PRIMARY KEY,
    owner_id       TEXT         NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    name           VARCHAR(200) NOT NULL,
    account_id     UUID         NOT NULL REFERENCES budget.accounts(id) ON DELETE CASCADE,
    kind           VARCHAR(8)   NOT NULL CHECK (kind IN ('income','expense','transfer')),
    -- Without one it is asked for each time
    amount_minor   BIGINT CHECK (amount_minor > 0),
    title          VARCHAR(200) NOT NULL,
    note           TEXT,
    category_id    UUID REFERENCES budget.categories(id) ON DELETE SET NULL,
    payee_id       UUID REFERENCES budget.payees(id) ON DELETE SET NULL,
    tags           UUID[]       NOT NULL DEFAULT '{}',
    to_account_id  UUID REFERENCES budget.accounts(id) ON DELETE CASCADE,
    created_at     TIMESTAMPTZ  NOT NULL,
    CHECK ((kind = 'transfer') = (to_account_id IS NOT NULL)),
    CHECK (to_account_id IS NULL OR to_account_id <> account_id),
    UNIQUE (owner_id, name)
);

CREATE INDEX transaction_templates_account_id_fk_idx ON budget.transaction_templates(account_id);
CREATE INDEX transaction_templates_to_account_id_fk_idx
  ON budget.transaction_templates(to_account_id) WHERE to_account_id IS NOT NULL;
CREATE INDEX transaction_templates_category_id_fk_idx
  ON budget.transaction_templates(category_id) WHERE category_id IS NOT NULL;
CREATE INDEX transaction_templates_payee_id_fk_idx
  ON budget.transaction_templates(payee_id) WHERE payee_id IS NOT NULL;
