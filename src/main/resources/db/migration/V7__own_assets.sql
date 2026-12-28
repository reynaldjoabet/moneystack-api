-- Assets that a user adds are only for that user. Before, everybody shared them, and the first user to add a symbol decided
-- its name and currency for all.
--
-- An asset with a row here belongs to that user, and one without is shared. The assets that are there already stay shared,
-- because others may hold them.
--
-- The previous release works as before while both run: it needs the unique key on assets.symbol to add an asset. So an
-- asset of one user has its symbol here, and in assets.symbol only its id without the dashes, which takes the symbol
-- from nobody. A later release can move the symbols to assets, and drop that key and portfolio.asset_authors, which only
-- the previous release uses.

SET lock_timeout = '5s';

CREATE TABLE portfolio.own_assets (
    asset_id  UUID         PRIMARY KEY REFERENCES portfolio.assets(id) ON DELETE CASCADE,
    owner_id  TEXT         NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    symbol    VARCHAR(32)  NOT NULL,
    -- Also for finding what one user has
    UNIQUE (owner_id, symbol)
);
