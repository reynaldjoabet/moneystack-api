-- For the foreign key. Without it, deleting a parent reads the whole table
CREATE INDEX CONCURRENTLY schedules_payee_id_fk_idx ON budget.schedules(payee_id) WHERE payee_id IS NOT NULL;
