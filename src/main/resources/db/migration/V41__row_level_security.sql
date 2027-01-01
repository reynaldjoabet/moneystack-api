-- PostgreSQL adds these conditions to every query, so a query that forgets `owner_id = ...` still can't show or change
-- the rows of somebody else. It is a second safeguard: the queries of the API have the conditions too.
--
-- The API says at the start of each transaction for which user it works (`UserDatabase`). The policies apply to every user
-- of the database except the owner of the tables, whom only the migrations and the triggers that count the storage use.
-- So there is no FORCE: these triggers change the counters, which the user of the API can't.
--
-- The users of the jobs work for everybody. `afterMigrate.sql` gives them a policy that shows all rows of the tables
-- they have rights on.
--
-- An instance that runs an older version doesn't say for whom it works, and gets errors from this migration on.
SET lock_timeout = '5s';

-- ---------- Whose request it is ----------

CREATE FUNCTION public.current_user_id() RETURNS TEXT
LANGUAGE plpgsql STABLE PARALLEL SAFE
SET search_path = pg_catalog
AS $$
DECLARE
    user_id TEXT := current_setting('app.user_id', true);
BEGIN
    -- An error and not "no rows", because a user who is missing is a mistake in our code
    IF user_id IS NULL OR user_id = '' THEN
        RAISE EXCEPTION 'No user is set for this transaction' USING ERRCODE = 'TN001';
    END IF;
    RETURN user_id;
END;
$$;

-- Whether this transaction cleans up after all users. Only few tables have a policy for it
CREATE FUNCTION public.is_cleanup() RETURNS BOOLEAN
LANGUAGE sql STABLE PARALLEL SAFE
SET search_path = pg_catalog
AS $$ SELECT coalesce(current_setting('app.cleanup', true), '') = 'on' $$;

-- For the tables that the clean-up reads too: nobody then, instead of an error. All other tables refuse the clean-up
CREATE FUNCTION public.current_user_id_unless_cleanup() RETURNS TEXT
LANGUAGE sql STABLE PARALLEL SAFE
SET search_path = pg_catalog
AS $$ SELECT CASE WHEN public.is_cleanup() THEN '' ELSE public.current_user_id() END $$;

-- ---------- What others share with this user ----------
--
-- These functions run as the owner of the tables. A policy on the accounts that read the shares, whose policy reads the
-- accounts, would go round in circles. They take no arguments, so they tell a user only about that user.

CREATE FUNCTION budget.shared_account_ids() RETURNS UUID[]
LANGUAGE sql STABLE PARALLEL SAFE SECURITY DEFINER
SET search_path = pg_catalog
AS $$
    SELECT coalesce(array_agg(account_id), '{}') FROM budget.account_shares
    WHERE user_id = public.current_user_id_unless_cleanup()
$$;

CREATE FUNCTION budget.offered_account_ids() RETURNS UUID[]
LANGUAGE sql STABLE PARALLEL SAFE SECURITY DEFINER
SET search_path = pg_catalog
AS $$
    SELECT coalesce(array_agg(account_id), '{}') FROM budget.account_invitations
    WHERE user_id = public.current_user_id()
$$;

-- Who shares an account with this user. Their names of categories, payees and tags are in the transactions
CREATE FUNCTION budget.sharing_owner_ids() RETURNS TEXT[]
LANGUAGE sql STABLE PARALLEL SAFE SECURITY DEFINER
SET search_path = pg_catalog
AS $$
    SELECT coalesce(array_agg(DISTINCT a.owner_id), '{}')
    FROM budget.account_shares s JOIN budget.accounts a ON a.id = s.account_id
    WHERE s.user_id = public.current_user_id()
$$;

-- A browser belongs to who logged in there last. Only the browser knows its endpoint, so whoever sends it has the browser
CREATE FUNCTION notification.release_push_endpoint(released_endpoint TEXT) RETURNS VOID
LANGUAGE sql VOLATILE SECURITY DEFINER
SET search_path = pg_catalog
AS $$
    DELETE FROM notification.push_subscriptions
    WHERE endpoint = released_endpoint AND user_id <> public.current_user_id()
$$;
REVOKE EXECUTE ON FUNCTION notification.release_push_endpoint(TEXT) FROM PUBLIC;

-- ---------- Tables with the user in them ----------
--
-- `(SELECT ...)` around the functions makes PostgreSQL call them once for each query and not once for each row.

DO $$
DECLARE
    own RECORD;
BEGIN
    FOR own IN
        SELECT a.attrelid::regclass AS table_name, a.attname AS user_column
        FROM pg_attribute a
        JOIN pg_class c ON c.oid = a.attrelid AND c.relkind = 'r'
        WHERE a.attname IN ('owner_id', 'user_id')
          AND c.relnamespace IN ('budget'::regnamespace, 'portfolio'::regnamespace, 'notification'::regnamespace)
          -- These follow below
          AND c.oid NOT IN ('budget.transactions'::regclass, 'budget.transaction_trash'::regclass,
                            'budget.attachments'::regclass, 'budget.account_shares'::regclass,
                            'budget.account_invitations'::regclass, 'portfolio.own_assets'::regclass)
    LOOP
        EXECUTE format('ALTER TABLE %s ENABLE ROW LEVEL SECURITY', own.table_name);
        EXECUTE format('CREATE POLICY own_rows ON %s USING (%I = (SELECT public.current_user_id()))',
                       own.table_name, own.user_column);
    END LOOP;
END;
$$;

-- ---------- Tables whose rows belong to a row of another table ----------
--
-- The policy of the other table decides: the query inside sees only the rows that this user may see.

DO $$
DECLARE
    child RECORD;
BEGIN
    FOR child IN
        SELECT * FROM (VALUES
            ('budget.budget_periods',                 'budget_id',                 'budget.budgets'),
            ('budget.category_limits',                'budget_id',                 'budget.budgets'),
            ('budget.import_transactions',            'import_id',                 'budget.imports'),
            ('budget.connected_bank_accounts',        'bank_connection_id',        'budget.bank_connections'),
            ('budget.loaded_bank_transactions',       'connected_bank_account_id', 'budget.connected_bank_accounts'),
            ('portfolio.activities',                  'account_id',                'portfolio.accounts'),
            ('portfolio.balance_snapshots',           'account_id',                'portfolio.accounts'),
            ('portfolio.alt_valuations',              'asset_id',                  'portfolio.alt_assets'),
            ('portfolio.liability_statements',        'liability_id',              'portfolio.liabilities'),
            ('portfolio.loan_payments',               'liability_id',              'portfolio.liabilities'),
            ('portfolio.contribution_limit_accounts', 'limit_id',                  'portfolio.contribution_limits'),
            ('portfolio.goal_funding',                'goal_id',                   'portfolio.goals'),
            ('portfolio.venture_events',              'deal_id',                   'portfolio.venture_deals'),
            ('notification.deliveries',               'notification_id',           'notification.notifications')
        ) AS children(table_name, parent_column, parent_table)
    LOOP
        EXECUTE format('ALTER TABLE %s ENABLE ROW LEVEL SECURITY', child.table_name);
        EXECUTE format('CREATE POLICY rows_of_own ON %1$s USING (EXISTS (SELECT 1 FROM %3$s parent WHERE parent.id = %1$s.%2$I))',
                       child.table_name, child.parent_column, child.parent_table);
    END LOOP;
END;
$$;

-- ---------- Accounts that are shared ----------
--
-- A share is for reading: these policies are FOR SELECT, and only `own_rows` lets a user change anything.

CREATE POLICY shared_or_offered ON budget.accounts FOR SELECT
    USING (id = ANY ((SELECT budget.shared_account_ids())::uuid[])
           OR id = ANY ((SELECT budget.offered_account_ids())::uuid[]));

CREATE POLICY names_of_sharing_owners ON budget.categories FOR SELECT
    USING (owner_id = ANY ((SELECT budget.sharing_owner_ids())::text[]));
CREATE POLICY names_of_sharing_owners ON budget.payees FOR SELECT
    USING (owner_id = ANY ((SELECT budget.sharing_owner_ids())::text[]));
CREATE POLICY names_of_sharing_owners ON budget.tags FOR SELECT
    USING (owner_id = ANY ((SELECT budget.sharing_owner_ids())::text[]));

-- The owner of the account and the other person both see a share and an invitation, and both can end it
ALTER TABLE budget.account_invitations ENABLE ROW LEVEL SECURITY;
CREATE POLICY for_this_user ON budget.account_invitations
    USING (user_id = (SELECT public.current_user_id()))
    WITH CHECK (false);
CREATE POLICY of_own_account ON budget.account_invitations
    USING (EXISTS (SELECT 1 FROM budget.accounts a
                   WHERE a.id = account_id AND a.owner_id = (SELECT public.current_user_id())));

-- The only way to the data of somebody else: nobody can give themselves a share without an invitation
ALTER TABLE budget.account_shares ENABLE ROW LEVEL SECURITY;
CREATE POLICY for_this_user ON budget.account_shares
    USING (user_id = (SELECT public.current_user_id()))
    WITH CHECK (user_id = (SELECT public.current_user_id())
                AND account_id = ANY ((SELECT budget.offered_account_ids())::uuid[]));
CREATE POLICY of_own_account ON budget.account_shares
    USING (EXISTS (SELECT 1 FROM budget.accounts a
                   WHERE a.id = account_id AND a.owner_id = (SELECT public.current_user_id())));

-- Which accounts became part of this one. Only its owner needs to know
ALTER TABLE budget.merged_accounts ENABLE ROW LEVEL SECURITY;
CREATE POLICY of_own_account ON budget.merged_accounts
    USING (EXISTS (SELECT 1 FROM budget.accounts a
                   WHERE a.id = account_id AND a.owner_id = (SELECT public.current_user_id())));

-- ---------- Transactions ----------

ALTER TABLE budget.transactions ENABLE ROW LEVEL SECURITY;
-- A foreign key doesn't ask whose row it refers to, so without the second condition a user could add a transaction to
-- the account of somebody else
CREATE POLICY own_rows ON budget.transactions
    USING (owner_id = (SELECT public.current_user_id_unless_cleanup()))
    WITH CHECK (owner_id = (SELECT public.current_user_id())
                AND account_id IN (SELECT a.id FROM budget.accounts a WHERE a.owner_id = (SELECT public.current_user_id()))
                AND (to_account_id IS NULL
                     OR to_account_id IN (SELECT a.id FROM budget.accounts a WHERE a.owner_id = (SELECT public.current_user_id()))));
-- A transfer is in both of its accounts
CREATE POLICY in_shared_account ON budget.transactions FOR SELECT
    USING (account_id = ANY ((SELECT budget.shared_account_ids())::uuid[])
           OR to_account_id = ANY ((SELECT budget.shared_account_ids())::uuid[]));
-- To find the files whose transaction is gone. Without it they all would seem to be gone
CREATE POLICY cleanup ON budget.transactions FOR SELECT USING ((SELECT public.is_cleanup()));

ALTER TABLE budget.transaction_splits ENABLE ROW LEVEL SECURITY;
CREATE POLICY read_with_transaction ON budget.transaction_splits FOR SELECT
    USING (EXISTS (SELECT 1 FROM budget.transactions t WHERE t.id = transaction_id));
CREATE POLICY add_to_own ON budget.transaction_splits FOR INSERT
    WITH CHECK (EXISTS (SELECT 1 FROM budget.transactions t
                        WHERE t.id = transaction_id AND t.owner_id = (SELECT public.current_user_id())));
CREATE POLICY change_own ON budget.transaction_splits FOR UPDATE
    USING (EXISTS (SELECT 1 FROM budget.transactions t
                   WHERE t.id = transaction_id AND t.owner_id = (SELECT public.current_user_id())));
CREATE POLICY delete_own ON budget.transaction_splits FOR DELETE
    USING (EXISTS (SELECT 1 FROM budget.transactions t
                   WHERE t.id = transaction_id AND t.owner_id = (SELECT public.current_user_id())));

ALTER TABLE budget.transaction_trash ENABLE ROW LEVEL SECURITY;
CREATE POLICY own_rows ON budget.transaction_trash
    USING (owner_id = (SELECT public.current_user_id_unless_cleanup()))
    WITH CHECK (owner_id = (SELECT public.current_user_id()));
CREATE POLICY cleanup ON budget.transaction_trash FOR SELECT USING ((SELECT public.is_cleanup()));

-- ---------- Files of transactions ----------

ALTER TABLE budget.attachments ENABLE ROW LEVEL SECURITY;
CREATE POLICY own_rows ON budget.attachments
    USING (owner_id = (SELECT public.current_user_id_unless_cleanup()));
CREATE POLICY read_with_transaction ON budget.attachments FOR SELECT
    USING (EXISTS (SELECT 1 FROM budget.transactions t WHERE t.id = transaction_id));
CREATE POLICY cleanup_read ON budget.attachments FOR SELECT USING ((SELECT public.is_cleanup()));
-- The clean-up can only mark a file as deleted, and remove what is marked
CREATE POLICY cleanup_mark ON budget.attachments FOR UPDATE
    USING ((SELECT public.is_cleanup())) WITH CHECK ((SELECT public.is_cleanup()) AND deleted_at IS NOT NULL);
CREATE POLICY cleanup_remove ON budget.attachments FOR DELETE
    USING ((SELECT public.is_cleanup()) AND deleted_at IS NOT NULL);

-- ---------- Assets of one user ----------
--
-- Everybody can read whose asset it is: an asset without a row here is one that all users share, so a hidden row would
-- turn the asset of one user into an asset of all. Names and prices are in tables without an owner, and the queries of
-- `MarketRepository` keep those of other users apart.
ALTER TABLE portfolio.own_assets ENABLE ROW LEVEL SECURITY;
CREATE POLICY read_all ON portfolio.own_assets FOR SELECT USING (true);
CREATE POLICY add_own ON portfolio.own_assets FOR INSERT WITH CHECK (owner_id = (SELECT public.current_user_id()));
CREATE POLICY change_own ON portfolio.own_assets FOR UPDATE USING (owner_id = (SELECT public.current_user_id()));
CREATE POLICY delete_own ON portfolio.own_assets FOR DELETE USING (owner_id = (SELECT public.current_user_id()));

-- A view reads with the rights of its owner, and so past the policies, unless it says otherwise
ALTER VIEW budget.heavy_storage_drift SET (security_invoker = true);
ALTER VIEW portfolio.heavy_storage_drift SET (security_invoker = true);
