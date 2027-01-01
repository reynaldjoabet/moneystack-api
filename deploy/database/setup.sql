-- Makes the database and its six users. Once, by an administrator, who is asked for the six new passwords:
--
--   psql -h db.internal.moneystack.com -U postgres -f deploy/database/setup.sql
\set ON_ERROR_STOP on

-- Owns the tables and runs the migrations
CREATE ROLE moneystack_api_owner LOGIN;
\password moneystack_api_owner

-- The API. Owns nothing, and gets its rights on the tables from afterMigrate.sql, next to the migrations. The limit
-- leaves room for 6 Pods with DATABASE_POOL_SIZE=8, so raise it with them
CREATE ROLE moneystack_api LOGIN CONNECTION LIMIT 48;
\password moneystack_api

-- The job that loads exchange rates. It can change nothing else, so whoever breaks into it finds no customer data.
-- afterMigrate.sql gives it its rights, and expects this name: that of the user of the API and `_rates`
CREATE ROLE moneystack_api_rates LOGIN CONNECTION LIMIT 2;
\password moneystack_api_rates

-- The job that loads prices, in the same way. `_prices` is what afterMigrate.sql expects
CREATE ROLE moneystack_api_prices LOGIN CONNECTION LIMIT 2;
\password moneystack_api_prices

-- The worker that sends notifications. `_notifications` is what afterMigrate.sql expects
CREATE ROLE moneystack_api_notifications LOGIN CONNECTION LIMIT 6;
\password moneystack_api_notifications

-- The worker that synchronizes bank connections. `_bank_sync` is what afterMigrate.sql expects
CREATE ROLE moneystack_api_bank_sync LOGIN CONNECTION LIMIT 18;
\password moneystack_api_bank_sync

CREATE DATABASE moneystack_api OWNER moneystack_api_owner;
REVOKE ALL ON DATABASE moneystack_api FROM PUBLIC;
GRANT CONNECT ON DATABASE moneystack_api TO moneystack_api, moneystack_api_rates, moneystack_api_prices,
  moneystack_api_notifications, moneystack_api_bank_sync;

\connect moneystack_api
ALTER SCHEMA public OWNER TO moneystack_api_owner;
REVOKE ALL ON SCHEMA public FROM PUBLIC;
GRANT USAGE ON SCHEMA public TO moneystack_api;
