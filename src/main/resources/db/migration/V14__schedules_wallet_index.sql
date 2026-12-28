-- For the foreign key. Without it, deleting a parent reads the whole table
CREATE INDEX CONCURRENTLY schedules_wallet_id_fk_idx ON budget.schedules(wallet_id);
