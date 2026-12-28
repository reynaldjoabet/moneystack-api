-- For the foreign key. Without it, deleting a parent reads the whole table
CREATE INDEX CONCURRENTLY goal_funding_account_id_fk_idx ON portfolio.goal_funding(account_id);
