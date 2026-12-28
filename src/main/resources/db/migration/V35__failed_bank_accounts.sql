SET lock_timeout = '5s';

-- Whether the last try to load it failed. The others go on without it until the next round
ALTER TABLE budget.connected_bank_accounts ADD COLUMN failed BOOLEAN NOT NULL DEFAULT false;
