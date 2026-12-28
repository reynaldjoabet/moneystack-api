-- For the foreign key. Without it, deleting a parent reads the whole table
CREATE INDEX CONCURRENTLY schedules_category_id_fk_idx ON budget.schedules(category_id) WHERE category_id IS NOT NULL;
