SET lock_timeout = '5s';

-- The users who asked us to delete their data, until it is done. Meanwhile they can't change anything.
CREATE TABLE public.user_deletions (
    user_id       TEXT         PRIMARY KEY CHECK (length(user_id) BETWEEN 1 AND 255),
    requested_at  TIMESTAMPTZ  NOT NULL,
    -- When a server may work on it: not before the last request that began earlier has ended, and not while another
    -- server does
    next_step_at  TIMESTAMPTZ  NOT NULL
);
CREATE INDEX user_deletions_next_step_idx ON public.user_deletions(next_step_at);

ALTER TABLE public.user_deletions ENABLE ROW LEVEL SECURITY;
CREATE POLICY own_rows ON public.user_deletions
    USING (user_id = (SELECT public.current_user_id_unless_cleanup()));
-- The clean-up finds whose turn it is, and then works as that user
CREATE POLICY cleanup_read ON public.user_deletions FOR SELECT USING ((SELECT public.is_cleanup()));
CREATE POLICY cleanup_reserve ON public.user_deletions FOR UPDATE USING ((SELECT public.is_cleanup()));

-- The API can't change the counters, so it can't remove them either. Only those that count nothing any more
CREATE FUNCTION public.forget_storage_counters() RETURNS VOID
LANGUAGE sql VOLATILE SECURITY DEFINER
SET search_path = pg_catalog
AS $$
    DELETE FROM budget.user_heavy_storage c
    WHERE c.owner_id = public.current_user_id()
      AND NOT EXISTS (SELECT 1 FROM budget.transactions t WHERE t.owner_id = c.owner_id);
    DELETE FROM portfolio.user_heavy_storage c
    WHERE c.owner_id = public.current_user_id()
      AND NOT EXISTS (SELECT 1 FROM portfolio.accounts a WHERE a.owner_id = c.owner_id)
      AND NOT EXISTS (SELECT 1 FROM portfolio.own_assets o WHERE o.owner_id = c.owner_id);
$$;
REVOKE EXECUTE ON FUNCTION public.forget_storage_counters() FROM PUBLIC;
