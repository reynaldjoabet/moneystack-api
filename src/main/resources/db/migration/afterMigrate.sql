-- Flyway runs this after the migrations, as the owner of the tables. The user of the API gets only what it needs, and
-- nothing on Flyway's own table.
GRANT SELECT, INSERT, UPDATE, DELETE ON used_proof TO "${api_user}";

-- Portfolio and budget: users add, change and delete their own rows
GRANT USAGE ON SCHEMA portfolio, budget TO "${api_user}";
GRANT SELECT, INSERT, UPDATE, DELETE ON ALL TABLES IN SCHEMA portfolio, budget TO "${api_user}";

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
