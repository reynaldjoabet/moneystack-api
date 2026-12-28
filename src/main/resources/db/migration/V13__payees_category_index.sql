-- For the foreign key. Without it, deleting a parent reads the whole table
CREATE INDEX CONCURRENTLY payees_default_category_id_fk_idx ON budget.payees(default_category_id) WHERE default_category_id IS NOT NULL;
