-- For the foreign key. Without it, deleting a parent reads the whole table
CREATE INDEX CONCURRENTLY category_limits_category_id_fk_idx ON budget.category_limits(category_id);
