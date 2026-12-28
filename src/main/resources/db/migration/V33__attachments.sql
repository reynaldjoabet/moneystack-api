SET lock_timeout = '5s';

-- Files of transactions, such as receipts. The files themselves are in a bucket or a folder, under the id.
--
-- A row is there before its file is stored and until its file is deleted, so there is never a file that nobody knows of.
CREATE TABLE budget.attachments (
    id              UUID          PRIMARY KEY,
    owner_id        TEXT          NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    -- No foreign key: a transaction in the trash keeps its files. The server deletes those whose transaction is gone
    transaction_id  UUID          NOT NULL,
    file_name       VARCHAR(255)  NOT NULL,
    media_type      VARCHAR(32)   NOT NULL CHECK (media_type IN ('image/jpeg','image/png','image/webp','application/pdf')),
    size_bytes      INT           NOT NULL CHECK (size_bytes > 0),
    created_at      TIMESTAMPTZ   NOT NULL,
    -- NULL while it is uploaded
    stored_at       TIMESTAMPTZ,
    -- When it was deleted for the user, until the file is gone too
    deleted_at      TIMESTAMPTZ
);

CREATE INDEX attachments_transaction_idx ON budget.attachments(transaction_id);
CREATE INDEX attachments_owner_idx ON budget.attachments(owner_id);
CREATE INDEX attachments_created_idx ON budget.attachments(created_at);
