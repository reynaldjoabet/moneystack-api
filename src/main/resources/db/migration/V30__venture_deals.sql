-- Private investments without a market price, such as a share in a fund or in one startup. It works with the previous
-- release too, which doesn't know the tables.

SET lock_timeout = '5s';

-- Whom one invests through. Its fees are only copied into new deals
CREATE TABLE portfolio.venture_platforms (
    id                  UUID PRIMARY KEY,
    owner_id            TEXT         NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    name                VARCHAR(200) NOT NULL,
    entry_fee_bps       INT          NOT NULL CHECK (entry_fee_bps BETWEEN 0 AND 10000),
    management_fee_bps  INT          NOT NULL CHECK (management_fee_bps BETWEEN 0 AND 10000),
    carry_bps           INT          NOT NULL CHECK (carry_bps BETWEEN 0 AND 10000),
    hurdle_bps          INT          NOT NULL CHECK (hurdle_bps BETWEEN 0 AND 10000),
    notes               TEXT,
    created_at          TIMESTAMPTZ  NOT NULL
);

CREATE INDEX venture_platforms_owner_idx ON portfolio.venture_platforms(owner_id);

CREATE TABLE portfolio.venture_deals (
    id                  UUID PRIMARY KEY,
    owner_id            TEXT           NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    platform_id         UUID REFERENCES portfolio.venture_platforms(id) ON DELETE SET NULL,
    name                VARCHAR(200)   NOT NULL,
    structure           VARCHAR(16)    NOT NULL CHECK (structure IN ('single_company','multi_company')),
    target_company      VARCHAR(200),
    currency            CHAR(3)        NOT NULL,
    principal           NUMERIC(20, 6) NOT NULL CHECK (principal > 0),
    entry_fee           NUMERIC(20, 6) NOT NULL CHECK (entry_fee >= 0),
    investment_date     DATE           NOT NULL,
    expected_exit       DATE,
    management_fee_bps  INT            NOT NULL CHECK (management_fee_bps BETWEEN 0 AND 10000),
    carry_bps           INT            NOT NULL CHECK (carry_bps BETWEEN 0 AND 10000),
    hurdle_bps          INT            NOT NULL CHECK (hurdle_bps BETWEEN 0 AND 10000),
    notes               TEXT,
    created_at          TIMESTAMPTZ    NOT NULL
);

CREATE INDEX venture_deals_owner_idx ON portfolio.venture_deals(owner_id);
CREATE INDEX venture_deals_platform_id_fk_idx
  ON portfolio.venture_deals(platform_id) WHERE platform_id IS NOT NULL;

-- What happened after the first payment, which is in the deal itself
CREATE TABLE portfolio.venture_events (
    id            UUID PRIMARY KEY,
    deal_id       UUID           NOT NULL REFERENCES portfolio.venture_deals(id) ON DELETE CASCADE,
    kind          VARCHAR(16)    NOT NULL CHECK (kind IN ('capital_call','capital_refund','fee','distribution','exit',
                                                          'valuation','writedown')),
    event_date    DATE           NOT NULL,
    amount        NUMERIC(20, 6) CHECK (amount > 0),
    value_after   NUMERIC(20, 6) CHECK (value_after >= 0),
    -- Only when it was typed in. Otherwise it is worked out from the events before
    manual_carry  NUMERIC(20, 6) CHECK (manual_carry >= 0),
    notes         TEXT,
    created_at    TIMESTAMPTZ    NOT NULL,
    CHECK ((kind IN ('valuation','writedown')) = (amount IS NULL)),
    CHECK ((kind IN ('exit','valuation','writedown')) = (value_after IS NOT NULL)),
    CHECK (manual_carry IS NULL OR (kind IN ('distribution','exit') AND manual_carry <= amount))
);

CREATE INDEX venture_events_deal_idx ON portfolio.venture_events(deal_id, event_date);
