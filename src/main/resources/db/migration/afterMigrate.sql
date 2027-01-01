-- Flyway runs this after the migrations, as the owner of the tables. The user of the API gets only what it needs, and
-- nothing on Flyway's own table.
GRANT SELECT, INSERT, UPDATE, DELETE ON used_proof, request_keys, user_deletions TO "${api_user}";
GRANT EXECUTE ON FUNCTION public.begin_personal_write(TEXT, BOOLEAN) TO "${api_user}";
GRANT EXECUTE ON FUNCTION forget_storage_counters() TO "${api_user}";

-- Portfolio and budget: users add, change and delete their own rows
GRANT USAGE ON SCHEMA portfolio, budget TO "${api_user}";
GRANT SELECT, INSERT, UPDATE, DELETE ON ALL TABLES IN SCHEMA portfolio, budget TO "${api_user}";

-- Only the triggers and migration owner maintain the counters.
REVOKE INSERT, UPDATE, DELETE ON budget.user_heavy_storage, portfolio.user_heavy_storage FROM "${api_user}";

-- What users are told, with the outbox that the worker (deploy/notifications) sends
GRANT USAGE ON SCHEMA notification TO "${api_user}";
GRANT SELECT, INSERT, UPDATE, DELETE ON ALL TABLES IN SCHEMA notification TO "${api_user}";
GRANT EXECUTE ON FUNCTION notification.release_push_endpoint(TEXT) TO "${api_user}";

-- The books: the API can read everything, but it can't change or delete what was posted, nor decide who is an accountant
GRANT USAGE ON SCHEMA accounting TO "${api_user}";
GRANT SELECT ON ALL TABLES IN SCHEMA accounting TO "${api_user}";
GRANT USAGE ON ALL SEQUENCES IN SCHEMA accounting TO "${api_user}";
GRANT INSERT ON
  accounting.journal_entries,
  accounting.journal_lines,
  accounting.inventory_moves,
  accounting.inventory_adjustments,
  accounting.document_lines,
  accounting.document_events,
  accounting.settlement_allocations,
  accounting.recurring_runs,
  accounting.bank_rule_conditions,
  accounting.documents,
  accounting.settlements
TO "${api_user}";
GRANT INSERT, UPDATE ON
  accounting.ledger_accounts,
  accounting.exchange_rates,
  accounting.contacts,
  accounting.tax_rates,
  accounting.items,
  accounting.item_stock,
  accounting.bank_rules,
  accounting.bank_transactions,
  accounting.recurring_documents,
  accounting.reconciliations
TO "${api_user}";
-- An invoice or a payment can be voided, but its amounts never change. Earlier versions of this file gave the whole right
REVOKE UPDATE ON accounting.documents, accounting.settlements FROM "${api_user}";
GRANT UPDATE (voided_on) ON accounting.documents, accounting.settlements TO "${api_user}";
-- One row each, or one row for each series, made by the migration
GRANT UPDATE ON accounting.ledger_lock, accounting.document_sequences TO "${api_user}";
GRANT INSERT, UPDATE, DELETE ON accounting.document_drafts TO "${api_user}";
GRANT INSERT, DELETE ON accounting.reconciled_lines TO "${api_user}";

-- The job that loads exchange rates (deploy/reference-rates), if its user was made: only the rates, and it can't move a
-- rate to another day or currency, nor delete one
DO $$
BEGIN
  IF EXISTS (SELECT FROM pg_roles WHERE rolname = '${api_user}_rates') THEN
    GRANT USAGE ON SCHEMA portfolio, budget TO "${api_user}_rates";
    GRANT SELECT, INSERT, UPDATE (rate) ON portfolio.fx_rates, budget.fx_rates TO "${api_user}_rates";
  END IF;
  -- The job that loads prices (deploy/prices): not the name of an asset, nor who has it
  IF EXISTS (SELECT FROM pg_roles WHERE rolname = '${api_user}_prices') THEN
    GRANT USAGE ON SCHEMA portfolio TO "${api_user}_prices";
    GRANT SELECT (id, currency) ON portfolio.assets TO "${api_user}_prices";
    GRANT SELECT, INSERT, UPDATE (close) ON portfolio.quotes TO "${api_user}_prices";
    GRANT SELECT, UPDATE (checked_at, loaded_until, problem) ON portfolio.price_sources TO "${api_user}_prices";
  END IF;
  -- The worker that sends notifications (deploy/notifications): it sees what is due soon and where to send, but no
  -- transaction, and can't change where a user's messages go
  IF EXISTS (SELECT FROM pg_roles WHERE rolname = '${api_user}_notifications') THEN
    -- Reminders must not recreate personal notifications while a user is being deleted.
    GRANT USAGE ON SCHEMA public TO "${api_user}_notifications";
    GRANT EXECUTE ON FUNCTION public.begin_personal_write(TEXT, BOOLEAN) TO "${api_user}_notifications";
    GRANT SELECT (user_id) ON public.user_deletions TO "${api_user}_notifications";
    GRANT USAGE ON SCHEMA notification, portfolio, budget TO "${api_user}_notifications";
    GRANT SELECT, INSERT, DELETE ON notification.notifications TO "${api_user}_notifications";
    GRANT SELECT ON notification.preferences TO "${api_user}_notifications";
    GRANT SELECT, UPDATE (send_attempts, next_attempt_at, code_sent_at) ON notification.email_addresses
      TO "${api_user}_notifications";
    GRANT SELECT, UPDATE (rejections), DELETE ON notification.push_subscriptions TO "${api_user}_notifications";
    GRANT SELECT, INSERT, UPDATE (attempts, next_attempt_at, delivered_at, failed_at, last_error)
      ON notification.deliveries TO "${api_user}_notifications";
    GRANT SELECT ON budget.recurring_transactions TO "${api_user}_notifications";
    GRANT SELECT (id, currency) ON budget.accounts TO "${api_user}_notifications";
    GRANT SELECT, UPDATE (triggered_at) ON portfolio.price_alerts TO "${api_user}_notifications";
    GRANT SELECT ON portfolio.quotes TO "${api_user}_notifications";
    GRANT SELECT (id, symbol, currency) ON portfolio.assets TO "${api_user}_notifications";
    GRANT SELECT (asset_id, symbol) ON portfolio.own_assets TO "${api_user}_notifications";
  END IF;
  -- The worker that synchronizes bank connections (deploy/bank-sync): no access to accounting or used_proof
  IF EXISTS (SELECT FROM pg_roles WHERE rolname = '${api_user}_bank_sync') THEN
    -- The import takes the same lock as other personal writes. The worker can only
    -- look up the current user's deletion marker, with the same row policy as the API.
    GRANT USAGE ON SCHEMA public TO "${api_user}_bank_sync";
    GRANT EXECUTE ON FUNCTION public.begin_personal_write(TEXT, BOOLEAN) TO "${api_user}_bank_sync";
    GRANT SELECT (user_id) ON public.user_deletions TO "${api_user}_bank_sync";
    GRANT USAGE ON SCHEMA budget, portfolio, notification TO "${api_user}_bank_sync";
    GRANT SELECT ON ALL TABLES IN SCHEMA budget, portfolio TO "${api_user}_bank_sync";
    GRANT INSERT, UPDATE, DELETE ON
      budget.bank_connections,
      budget.connected_bank_accounts,
      budget.loaded_bank_transactions,
      budget.transactions,
      budget.transaction_splits,
      budget.imports,
      budget.import_transactions
    TO "${api_user}_bank_sync";
    GRANT UPDATE (match_count) ON budget.rules TO "${api_user}_bank_sync";
    GRANT SELECT ON
      notification.preferences,
      notification.email_addresses,
      notification.push_subscriptions
    TO "${api_user}_bank_sync";
    GRANT SELECT, INSERT ON notification.notifications, notification.deliveries TO "${api_user}_bank_sync";
  END IF;
END
$$;

-- The jobs work for all users, so the policies of V41 don't hold for them: what they may read and change is in the
-- rights above. A policy is added for each table on which a job has any right
DO $$
DECLARE
  needed RECORD;
BEGIN
  FOR needed IN
    SELECT c.oid::regclass AS table_name, r.rolname AS job_user
    FROM pg_class c
    CROSS JOIN pg_roles r
    WHERE c.relkind = 'r' AND c.relrowsecurity
      AND c.relnamespace::regnamespace::text IN ('budget', 'portfolio', 'notification')
      AND r.rolname IN ('${api_user}_notifications', '${api_user}_bank_sync', '${api_user}_prices')
      AND has_schema_privilege(r.oid, c.relnamespace, 'USAGE')
      AND has_any_column_privilege(r.oid, c.oid, 'SELECT')
      AND NOT EXISTS (SELECT FROM pg_policy p WHERE p.polrelid = c.oid AND p.polname = r.rolname)
  LOOP
    EXECUTE format('CREATE POLICY %I ON %s TO %I USING (true)', needed.job_user, needed.table_name, needed.job_user);
  END LOOP;
END
$$;
