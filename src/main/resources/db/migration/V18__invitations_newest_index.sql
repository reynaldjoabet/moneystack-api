-- For the newest invitations of a user, however many others invite them. It replaces wallet_invitations_user_idx.
CREATE INDEX CONCURRENTLY wallet_invitations_user_newest_idx ON budget.wallet_invitations(user_id, created_at DESC);
