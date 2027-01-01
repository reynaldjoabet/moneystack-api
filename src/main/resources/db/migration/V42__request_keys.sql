SET lock_timeout = '5s';

-- What clients sent with an `Idempotency-Key`, for 24 hours. The key is stored in the transaction that does what the
-- request asks for, so a request that is sent twice can't do it twice.
CREATE TABLE public.request_keys (
    user_id       TEXT          NOT NULL CHECK (length(user_id) BETWEEN 1 AND 255),
    request_key   VARCHAR(255)  NOT NULL,
    -- SHA-256 of the method, the address and the body, to notice a key that is used for two different requests
    request_hash  BYTEA         NOT NULL CHECK (octet_length(request_hash) = 32),
    created_at    TIMESTAMPTZ   NOT NULL,
    -- NULL until the request is answered, and for ever when the server stopped in between
    status        SMALLINT      CHECK (status BETWEEN 200 AND 399),
    -- NULL when it is too large to keep
    answer        BYTEA,
    PRIMARY KEY (user_id, request_key),
    CHECK (answer IS NULL OR status IS NOT NULL)
);
CREATE INDEX request_keys_created_idx ON public.request_keys(created_at);

ALTER TABLE public.request_keys ENABLE ROW LEVEL SECURITY;
CREATE POLICY own_rows ON public.request_keys
    USING (user_id = (SELECT public.current_user_id_unless_cleanup()));
CREATE POLICY cleanup_read ON public.request_keys FOR SELECT USING ((SELECT public.is_cleanup()));
CREATE POLICY cleanup_remove ON public.request_keys FOR DELETE
    USING ((SELECT public.is_cleanup()) AND created_at < now() - interval '23 hours');
