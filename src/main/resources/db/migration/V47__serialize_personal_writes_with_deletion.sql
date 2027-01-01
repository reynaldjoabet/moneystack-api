SET lock_timeout = '5s';

-- Share a transaction lock among writers. Only the request to start deletion needs
-- exclusive access. Keep the lookup in a separate statement after the lock so that
-- READ COMMITTED sees a deletion committed while we were waiting. VOLATILE matters
-- here because the caller invokes this function in a single SELECT.
CREATE FUNCTION public.begin_personal_write(subject TEXT, deleting BOOLEAN)
RETURNS BOOLEAN LANGUAGE plpgsql VOLATILE SECURITY INVOKER AS $$
DECLARE
    lock_id BIGINT := pg_catalog.hashtextextended('personal deletion:' || subject, 0);
BEGIN
    PERFORM pg_catalog.set_config('app.user_id', subject, true);
    IF deleting THEN
        PERFORM pg_catalog.pg_advisory_xact_lock(lock_id);
        RETURN true;
    END IF;
    PERFORM pg_catalog.pg_advisory_xact_lock_shared(lock_id);
    RETURN NOT EXISTS (SELECT FROM public.user_deletions WHERE user_id = subject);
END;
$$;
REVOKE EXECUTE ON FUNCTION public.begin_personal_write(TEXT, BOOLEAN) FROM PUBLIC;
