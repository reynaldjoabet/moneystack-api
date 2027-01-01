-- A new kind of notification: accounts that were shared with a user were deleted.
-- Not checked against the rows that are there, which would keep everybody waiting. V45 does that.
SET lock_timeout = '5s';

ALTER TABLE notification.notifications
    DROP CONSTRAINT notifications_kind_check,
    ADD CONSTRAINT notifications_kind_check CHECK (kind IN ('payment_reminder','invitation','price_alert','bank_connection','shared_accounts_deleted')) NOT VALID;

ALTER TABLE notification.preferences
    DROP CONSTRAINT preferences_kind_check,
    ADD CONSTRAINT preferences_kind_check CHECK (kind IN ('payment_reminder','invitation','price_alert','bank_connection','shared_accounts_deleted')) NOT VALID;
