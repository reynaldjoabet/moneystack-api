SET lock_timeout = '5s';

-- Old keys have no record of the feature that issued them. Let those expire normally, since
-- forgetting an accounting key could let a retry post the same entry twice.
ALTER TABLE public.request_keys ADD COLUMN accounting BOOLEAN;

-- A new reservation invalidates every outstanding batch from a previous worker.
ALTER TABLE public.user_deletions ADD COLUMN reservation UUID;
