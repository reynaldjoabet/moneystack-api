SET lock_timeout = '5s';

-- Where the prices of an asset come from, for the job that loads them (deploy/prices). An asset without a row has only
-- the prices that somebody sent.
CREATE TABLE portfolio.price_sources (
    asset_id         UUID         PRIMARY KEY REFERENCES portfolio.assets(id) ON DELETE CASCADE,
    provider         VARCHAR(16)  NOT NULL CHECK (provider IN ('yahoo','coingecko')),
    -- What the provider calls the asset: VOD.L, or bitcoin
    provider_symbol  VARCHAR(100) NOT NULL,
    -- The first day to load
    since            DATE         NOT NULL,
    -- Written by the job: the last try, the newest day that it loaded, and why the last try failed
    checked_at       TIMESTAMPTZ,
    loaded_until     DATE,
    problem          VARCHAR(16) CHECK (problem IN ('unknown_symbol','other_currency','no_answer'))
);
