-- Wallets that an owner offers to somebody. They count as shared, in budget.wallet_shares, only once that person accepts:
-- the amounts of a shared wallet are part of all reports of the people who can see it, so nobody may add one to them.
--
-- The shares that are there already stay. The previous release does not know this table and still shares at once.

SET lock_timeout = '5s';

CREATE TABLE budget.wallet_invitations (
    wallet_id   UUID        NOT NULL REFERENCES budget.wallets(id) ON DELETE CASCADE,
    user_id     TEXT        NOT NULL CHECK (length(user_id) BETWEEN 1 AND 255),
    created_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
    PRIMARY KEY (wallet_id, user_id)
);

CREATE INDEX wallet_invitations_user_idx ON budget.wallet_invitations(user_id);
