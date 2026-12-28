-- For the newest receipts or bill payments of a period
CREATE INDEX CONCURRENTLY settlements_date_idx ON accounting.settlements(kind, settle_date, number);
