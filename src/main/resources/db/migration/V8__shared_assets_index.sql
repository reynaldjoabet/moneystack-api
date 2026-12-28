-- For the list of shared assets. Nearly all assets belong to one user once there are many users, and have their id as
-- symbol here (V7). The condition is written exactly as in MarketRepository, or the index is not used.
CREATE INDEX CONCURRENTLY assets_shared_symbol_idx ON portfolio.assets(symbol) WHERE symbol::text <> replace(id::text, '-', '');
