-- For the foreign key. Without it, deleting a parent reads the whole table
CREATE INDEX CONCURRENTLY categories_parent_id_fk_idx ON budget.categories(parent_id) WHERE parent_id IS NOT NULL;
