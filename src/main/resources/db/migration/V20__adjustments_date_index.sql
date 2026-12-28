-- For the newest stock adjustments
CREATE INDEX CONCURRENTLY inventory_adjustments_date_idx ON accounting.inventory_adjustments(adjust_date, created_at);
