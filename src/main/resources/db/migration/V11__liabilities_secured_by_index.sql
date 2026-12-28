-- For the foreign key. Without it, deleting a parent reads the whole table
CREATE INDEX CONCURRENTLY liabilities_secured_by_fk_idx ON portfolio.liabilities(secured_by) WHERE secured_by IS NOT NULL;
