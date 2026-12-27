-- Wallets, their transactions, and what is planned with them. Amounts are in minor units of the wallet's currency.
--
-- `owner_id`, `user_id` and `created_by` are the `sub` of a user's access token.

SET lock_timeout = '5s';

CREATE SCHEMA budget;

-- ---------- Wallets ----------

CREATE TABLE budget.wallets (
    id                     UUID PRIMARY KEY,
    owner_id               TEXT         NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    name                   VARCHAR(200) NOT NULL,
    kind                   VARCHAR(16)  NOT NULL CHECK (kind IN ('cash','checking','savings','credit_card','loan','investment','other')),
    currency               CHAR(3)      NOT NULL,
    opening_balance_minor  BIGINT       NOT NULL DEFAULT 0,
    archived               BOOLEAN      NOT NULL DEFAULT false,
    created_at             TIMESTAMPTZ  NOT NULL DEFAULT now()
);

CREATE INDEX wallets_owner_idx ON budget.wallets(owner_id);

-- Read-only access for another member of the household.
CREATE TABLE budget.wallet_shares (
    wallet_id   UUID        NOT NULL REFERENCES budget.wallets(id) ON DELETE CASCADE,
    user_id     TEXT        NOT NULL CHECK (length(user_id) BETWEEN 1 AND 255),
    created_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
    PRIMARY KEY (wallet_id, user_id)
);

CREATE INDEX wallet_shares_user_idx ON budget.wallet_shares(user_id);

-- ---------- Categories, payees, tags ----------

CREATE TABLE budget.categories (
    id          UUID PRIMARY KEY,
    owner_id    TEXT         NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    name        VARCHAR(200) NOT NULL,
    kind        VARCHAR(8)   NOT NULL CHECK (kind IN ('income','expense')),
    parent_id   UUID REFERENCES budget.categories(id) ON DELETE RESTRICT,
    colour      VARCHAR(16),
    archived    BOOLEAN      NOT NULL DEFAULT false,
    -- Tags that new transactions in the category start with
    default_tags UUID[]      NOT NULL DEFAULT '{}',
    UNIQUE (owner_id, kind, name)
);

CREATE TABLE budget.payees (
    id                   UUID PRIMARY KEY,
    owner_id             TEXT         NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    name                 VARCHAR(200) NOT NULL,
    aliases              TEXT[]       NOT NULL DEFAULT '{}',
    default_category_id  UUID REFERENCES budget.categories(id) ON DELETE SET NULL,
    UNIQUE (owner_id, name)
);

CREATE TABLE budget.tags (
    id        UUID PRIMARY KEY,
    owner_id  TEXT         NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    name      VARCHAR(200) NOT NULL,
    -- The most of income the tag's spending should take
    target_pct NUMERIC(5, 2) CHECK (target_pct > 0 AND target_pct <= 100),
    UNIQUE (owner_id, name)
);

-- ---------- Planning ----------

CREATE TABLE budget.objectives (
    id            UUID PRIMARY KEY,
    owner_id      TEXT         NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    kind          VARCHAR(8)   NOT NULL CHECK (kind IN ('goal','lent','borrowed')),
    name          VARCHAR(200) NOT NULL,
    target_minor  BIGINT       NOT NULL CHECK (target_minor > 0),
    currency      CHAR(3)      NOT NULL,
    due_date      DATE,
    counterparty  VARCHAR(200),
    archived      BOOLEAN      NOT NULL DEFAULT false,
    created_at    TIMESTAMPTZ  NOT NULL DEFAULT now()
);

CREATE TABLE budget.schedules (
    id                  UUID PRIMARY KEY,
    owner_id            TEXT         NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    kind                VARCHAR(16)  NOT NULL CHECK (kind IN ('subscription','bill','installment','repetitive')),
    title               VARCHAR(200) NOT NULL,
    wallet_id           UUID         NOT NULL REFERENCES budget.wallets(id) ON DELETE CASCADE,
    tx_kind             VARCHAR(8)   NOT NULL CHECK (tx_kind IN ('income','expense')),
    amount_minor        BIGINT       NOT NULL CHECK (amount_minor > 0),
    category_id         UUID REFERENCES budget.categories(id) ON DELETE SET NULL,
    payee_id            UUID REFERENCES budget.payees(id) ON DELETE SET NULL,
    note                TEXT,
    frequency           VARCHAR(8)   NOT NULL CHECK (frequency IN ('daily','weekly','monthly','yearly')),
    every               INT          NOT NULL DEFAULT 1 CHECK (every BETWEEN 1 AND 366),
    start_date          DATE         NOT NULL,
    end_date            DATE,
    max_occurrences     INT CHECK (max_occurrences > 0),
    auto_pay            BOOLEAN      NOT NULL DEFAULT false,
    remind_days_before  INT          NOT NULL DEFAULT 3 CHECK (remind_days_before BETWEEN 0 AND 60),
    next_index          INT          NOT NULL DEFAULT 0 CHECK (next_index >= 0),
    active              BOOLEAN      NOT NULL DEFAULT true,
    created_at          TIMESTAMPTZ  NOT NULL DEFAULT now(),
    -- Due on the month's last day, whatever its length
    last_day_of_month   BOOLEAN      NOT NULL DEFAULT false CHECK (NOT last_day_of_month OR frequency IN ('monthly', 'yearly')),
    -- The next unpaid occurrence happens on this day instead; the ones after it stay where they are
    moved_to            DATE,
    CHECK (end_date IS NULL OR end_date >= start_date)
);

-- ---------- Transactions ----------

CREATE TABLE budget.transactions (
    id                UUID PRIMARY KEY,
    owner_id          TEXT         NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    wallet_id         UUID         NOT NULL REFERENCES budget.wallets(id) ON DELETE CASCADE,
    kind              VARCHAR(8)   NOT NULL CHECK (kind IN ('income','expense','transfer')),
    amount_minor      BIGINT       NOT NULL CHECK (amount_minor > 0),
    tx_date           DATE         NOT NULL,
    title             VARCHAR(200) NOT NULL,
    note              TEXT,
    category_id       UUID REFERENCES budget.categories(id) ON DELETE SET NULL,
    category_source   VARCHAR(8)   NOT NULL DEFAULT 'unset' CHECK (category_source IN ('manual','payee','rule','schedule','unset')),
    payee_id          UUID REFERENCES budget.payees(id) ON DELETE SET NULL,
    tags              UUID[]       NOT NULL DEFAULT '{}',
    to_wallet_id      UUID REFERENCES budget.wallets(id) ON DELETE CASCADE,
    to_amount_minor   BIGINT CHECK (to_amount_minor > 0),
    refund_of         UUID REFERENCES budget.transactions(id) ON DELETE SET NULL,
    objective_id      UUID REFERENCES budget.objectives(id) ON DELETE SET NULL,
    schedule_id       UUID REFERENCES budget.schedules(id) ON DELETE SET NULL,
    due_date          DATE,
    excluded_budgets  UUID[]       NOT NULL DEFAULT '{}',
    import_key        VARCHAR(64),
    created_by        TEXT         NOT NULL CHECK (length(created_by) BETWEEN 1 AND 255),
    created_at        TIMESTAMPTZ  NOT NULL DEFAULT now(),
    -- Left out of reports and budgets (a one-off such as selling a car), but still part of the balance
    exclude_from_stats BOOLEAN     NOT NULL DEFAULT false,
    -- Nobody has looked at it yet: imported, or recorded by an automatic payment
    needs_review      BOOLEAN      NOT NULL DEFAULT false,
    -- The import key of the receiving side of a transfer made from two imported transactions, so that importing that
    -- wallet's statement again still recognises it
    to_import_key     VARCHAR(64),
    CHECK ((kind = 'transfer') = (to_wallet_id IS NOT NULL)),
    CHECK (to_wallet_id IS NULL OR to_wallet_id <> wallet_id),
    CHECK ((schedule_id IS NULL) = (due_date IS NULL)),
    UNIQUE (schedule_id, due_date),
    UNIQUE (wallet_id, import_key)
);

CREATE INDEX transactions_wallet_idx ON budget.transactions(wallet_id, tx_date);
CREATE INDEX transactions_to_wallet_idx ON budget.transactions(to_wallet_id) WHERE to_wallet_id IS NOT NULL;

CREATE TABLE budget.transaction_splits (
    transaction_id  UUID   NOT NULL REFERENCES budget.transactions(id) ON DELETE CASCADE,
    position        INT    NOT NULL,
    category_id     UUID   NOT NULL REFERENCES budget.categories(id) ON DELETE RESTRICT,
    amount_minor    BIGINT NOT NULL CHECK (amount_minor > 0),
    note            TEXT,
    tags            UUID[] NOT NULL DEFAULT '{}',
    -- A split of income can give back one purchase (one refund, several purchases)
    refund_of       UUID REFERENCES budget.transactions(id) ON DELETE SET NULL,
    PRIMARY KEY (transaction_id, position)
);

-- ---------- Budgets ----------

CREATE TABLE budget.budgets (
    id                     UUID PRIMARY KEY,
    owner_id               TEXT         NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    name                   VARCHAR(200) NOT NULL,
    amount_minor           BIGINT       NOT NULL CHECK (amount_minor > 0),
    currency               CHAR(3)      NOT NULL,
    recurrence             VARCHAR(8)   NOT NULL CHECK (recurrence IN ('daily','weekly','monthly','yearly','custom')),
    period_length          INT          NOT NULL DEFAULT 1 CHECK (period_length BETWEEN 1 AND 366),
    start_date             DATE         NOT NULL,
    end_date               DATE,
    wallet_ids             UUID[]       NOT NULL DEFAULT '{}',
    category_ids           UUID[]       NOT NULL DEFAULT '{}',
    excluded_category_ids  UUID[]       NOT NULL DEFAULT '{}',
    income                 BOOLEAN      NOT NULL DEFAULT false,
    rollover               BOOLEAN      NOT NULL DEFAULT false,
    pinned                 BOOLEAN      NOT NULL DEFAULT false,
    archived               BOOLEAN      NOT NULL DEFAULT false,
    created_at             TIMESTAMPTZ  NOT NULL DEFAULT now(),
    CHECK ((recurrence = 'custom') <= (end_date IS NOT NULL)),
    CHECK (end_date IS NULL OR end_date >= start_date)
);

CREATE TABLE budget.category_limits (
    budget_id     UUID   NOT NULL REFERENCES budget.budgets(id) ON DELETE CASCADE,
    category_id   UUID   NOT NULL REFERENCES budget.categories(id) ON DELETE CASCADE,
    amount_minor  BIGINT NOT NULL CHECK (amount_minor > 0),
    PRIMARY KEY (budget_id, category_id)
);

-- ---------- Automation rules ----------

CREATE TABLE budget.rules (
    id           UUID PRIMARY KEY,
    owner_id     TEXT         NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    name         VARCHAR(200) NOT NULL,
    position     INT          NOT NULL,
    enabled      BOOLEAN      NOT NULL DEFAULT true,
    match_all    BOOLEAN      NOT NULL DEFAULT true,
    conditions   TEXT         NOT NULL,   -- JSON, see RuleJson
    actions      TEXT         NOT NULL,   -- JSON, see RuleJson
    match_count  BIGINT       NOT NULL DEFAULT 0,
    created_at   TIMESTAMPTZ  NOT NULL DEFAULT now()
);

CREATE INDEX rules_owner_idx ON budget.rules(owner_id, position);

-- ---------- Exchange rates ----------

CREATE TABLE budget.fx_rates (
    from_ccy   CHAR(3)         NOT NULL,
    to_ccy     CHAR(3)         NOT NULL,
    rate_date  DATE            NOT NULL,
    rate       NUMERIC(24, 10) NOT NULL CHECK (rate > 0),
    PRIMARY KEY (from_ccy, to_ccy, rate_date),
    CHECK (from_ccy <> to_ccy)
);

-- What a user set on one period of a budget: a note, and whether that period starts without the previous one's rollover.
CREATE TABLE budget.budget_periods (
    budget_id       UUID          NOT NULL REFERENCES budget.budgets(id) ON DELETE CASCADE,
    period_start    DATE          NOT NULL,
    note            VARCHAR(2000),
    rollover_reset  BOOLEAN       NOT NULL DEFAULT false,
    PRIMARY KEY (budget_id, period_start)
);

-- Import history: each CSV import that added something, and the transactions it added, so it can be undone.
-- A transaction that leaves (deleted, or undone with its import) leaves its link too.
CREATE TABLE budget.imports (
    id          UUID PRIMARY KEY,
    owner_id    TEXT        NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    wallet_id   UUID        NOT NULL REFERENCES budget.wallets(id) ON DELETE CASCADE,
    rows        INT         NOT NULL CHECK (rows >= 0),
    imported    INT         NOT NULL CHECK (imported >= 0),
    duplicates  INT         NOT NULL CHECK (duplicates >= 0),
    created_at  TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX imports_owner_idx ON budget.imports(owner_id, created_at DESC);
CREATE INDEX imports_wallet_id_fk_idx ON budget.imports(wallet_id);

CREATE TABLE budget.import_transactions (
    import_id       UUID NOT NULL REFERENCES budget.imports(id) ON DELETE CASCADE,
    transaction_id  UUID NOT NULL REFERENCES budget.transactions(id) ON DELETE CASCADE,
    PRIMARY KEY (import_id, transaction_id)
);

CREATE INDEX import_transactions_transaction_id_fk_idx ON budget.import_transactions(transaction_id);

-- Deleted transactions, kept whole (splits included) as JSON for 30 days so they can be restored.
CREATE TABLE budget.transaction_trash (
    id          UUID PRIMARY KEY,
    owner_id    TEXT        NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    wallet_id   UUID        NOT NULL REFERENCES budget.wallets(id) ON DELETE CASCADE,
    deleted_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
    data        JSONB       NOT NULL
);

CREATE INDEX transaction_trash_owner_idx ON budget.transaction_trash(owner_id, deleted_at DESC);
CREATE INDEX transaction_trash_wallet_id_fk_idx ON budget.transaction_trash(wallet_id);

-- Pairs the owner said are not one transfer, so they aren't suggested again.
CREATE TABLE budget.transfer_rejections (
    expense_id  UUID        NOT NULL REFERENCES budget.transactions(id) ON DELETE CASCADE,
    income_id   UUID        NOT NULL REFERENCES budget.transactions(id) ON DELETE CASCADE,
    owner_id    TEXT        NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    created_at  TIMESTAMPTZ NOT NULL,
    PRIMARY KEY (expense_id, income_id)
);

CREATE INDEX transfer_rejections_income_id_fk_idx ON budget.transfer_rejections(income_id);
CREATE INDEX transfer_rejections_owner_idx ON budget.transfer_rejections(owner_id, created_at DESC);

-- ---------- Indexes ----------

-- For the queries of one owner
CREATE INDEX objectives_owner_idx ON budget.objectives(owner_id);
CREATE INDEX schedules_owner_idx ON budget.schedules(owner_id);
CREATE INDEX budgets_owner_idx ON budget.budgets(owner_id);

-- What waits for review: few rows of a large table
CREATE INDEX transactions_review_idx ON budget.transactions(wallet_id, tx_date DESC) WHERE needs_review;

-- For the foreign keys. Without one, deleting a parent reads the whole table
CREATE INDEX transactions_category_id_fk_idx ON budget.transactions(category_id) WHERE category_id IS NOT NULL;
CREATE INDEX transactions_payee_id_fk_idx ON budget.transactions(payee_id) WHERE payee_id IS NOT NULL;
CREATE INDEX transactions_objective_id_fk_idx ON budget.transactions(objective_id) WHERE objective_id IS NOT NULL;
CREATE INDEX transactions_refund_of_fk_idx ON budget.transactions(refund_of) WHERE refund_of IS NOT NULL;
CREATE INDEX transaction_splits_category_id_fk_idx ON budget.transaction_splits(category_id);
CREATE INDEX transaction_splits_refund_of_fk_idx ON budget.transaction_splits(refund_of) WHERE refund_of IS NOT NULL;
