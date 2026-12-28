-- Makes the database and its two users. Once, by an administrator, who is asked for the two new passwords:
--
--   psql -h db.internal.example.com -U postgres -f deploy/database/setup.sql
\set ON_ERROR_STOP on

-- Owns the tables and runs the migrations
CREATE ROLE moneystack_api_owner LOGIN;
\password moneystack_api_owner

-- The API. Owns nothing, and gets its rights on the tables from afterMigrate.sql, next to the migrations. The limit
-- leaves room for 6 Pods with DATABASE_POOL_SIZE=8, so raise it with them
CREATE ROLE moneystack_api LOGIN CONNECTION LIMIT 48;
\password moneystack_api

CREATE DATABASE moneystack_api OWNER moneystack_api_owner;
REVOKE ALL ON DATABASE moneystack_api FROM PUBLIC;
GRANT CONNECT ON DATABASE moneystack_api TO moneystack_api;

\connect moneystack_api
ALTER SCHEMA public OWNER TO moneystack_api_owner;
REVOKE ALL ON SCHEMA public FROM PUBLIC;
GRANT USAGE ON SCHEMA public TO moneystack_api;
