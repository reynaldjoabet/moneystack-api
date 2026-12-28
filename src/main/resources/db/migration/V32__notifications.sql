SET lock_timeout = '5s';

CREATE SCHEMA notification;

-- What a user should know. Rows are added with NotificationRepository.add, in the transaction of the change that they
-- are about, and deleted by the worker after some time.
CREATE TABLE notification.notifications (
    id                 UUID         PRIMARY KEY,
    user_id            TEXT         NOT NULL CHECK (length(user_id) BETWEEN 1 AND 255),
    kind               VARCHAR(32)  NOT NULL CHECK (kind IN ('payment_reminder','invitation','price_alert','bank_connection')),
    title              VARCHAR(300) NOT NULL,
    body               VARCHAR(500),
    -- The recurring transaction, account or price alert. No foreign key: it can be gone already
    subject_id         UUID,
    -- The same thing is only told once
    deduplication_key  VARCHAR(600) NOT NULL,
    -- False when the user only wants it by email
    in_app             BOOLEAN      NOT NULL,
    created_at         TIMESTAMPTZ  NOT NULL,
    read_at            TIMESTAMPTZ,
    UNIQUE (user_id, deduplication_key)
);

CREATE INDEX notifications_user_idx ON notification.notifications(user_id, created_at DESC) WHERE in_app;
CREATE INDEX notifications_created_idx ON notification.notifications(created_at);

-- Without a row, everything is on
CREATE TABLE notification.preferences (
    user_id   TEXT        NOT NULL CHECK (length(user_id) BETWEEN 1 AND 255),
    kind      VARCHAR(32) NOT NULL CHECK (kind IN ('payment_reminder','invitation','price_alert','bank_connection')),
    in_app    BOOLEAN     NOT NULL,
    email     BOOLEAN     NOT NULL,
    web_push  BOOLEAN     NOT NULL,
    PRIMARY KEY (user_id, kind),
    -- A push message leads to its notification in the app
    CHECK (in_app OR NOT web_push)
);

-- Where a user gets emails, once they have typed in the code that was sent there. The code is not hashed: it has 8 digits,
-- so a hash would hide nothing, and it is worthless after 5 tries or 30 minutes.
CREATE TABLE notification.email_addresses (
    user_id          TEXT PRIMARY KEY CHECK (length(user_id) BETWEEN 1 AND 255),
    -- NULL when the user removed it. The row stays, so that removing it doesn't start the counting of codes again
    email            VARCHAR(254),
    verified_at      TIMESTAMPTZ,
    code             CHAR(8),
    code_expires_at  TIMESTAMPTZ,
    code_sent_at     TIMESTAMPTZ,
    send_attempts    INT         NOT NULL DEFAULT 0,
    next_attempt_at  TIMESTAMPTZ NOT NULL,
    tries            INT         NOT NULL DEFAULT 0,
    requested_at     TIMESTAMPTZ NOT NULL,
    codes_on_day     INT         NOT NULL DEFAULT 1,
    CHECK ((code IS NULL) = (code_expires_at IS NULL)),
    CHECK (email IS NOT NULL OR (verified_at IS NULL AND code IS NULL))
);

CREATE INDEX email_addresses_code_idx ON notification.email_addresses(next_attempt_at)
  WHERE code IS NOT NULL AND code_sent_at IS NULL;

-- A browser that a user turned notifications on in. Whoever knows the endpoint can send to it, so it is never answered.
CREATE TABLE notification.push_subscriptions (
    id                UUID          PRIMARY KEY,
    user_id           TEXT          NOT NULL CHECK (length(user_id) BETWEEN 1 AND 255),
    endpoint          VARCHAR(1200) NOT NULL UNIQUE,
    public_key        CHAR(87)      NOT NULL,
    auth_secret       CHAR(22)      NOT NULL,
    label             VARCHAR(200)  NOT NULL,
    -- Our key when the browser subscribed. It takes nothing that is signed with another one
    vapid_public_key  CHAR(87)      NOT NULL,
    rejections        INT           NOT NULL DEFAULT 0,
    created_at        TIMESTAMPTZ   NOT NULL
);

CREATE INDEX push_subscriptions_user_idx ON notification.push_subscriptions(user_id);

-- The outbox: what the worker still has to send
CREATE TABLE notification.deliveries (
    id                    UUID        PRIMARY KEY DEFAULT uuidv7(),
    notification_id       UUID        NOT NULL REFERENCES notification.notifications(id) ON DELETE CASCADE,
    channel               VARCHAR(16) NOT NULL CHECK (channel IN ('email','web_push')),
    push_subscription_id  UUID REFERENCES notification.push_subscriptions(id) ON DELETE CASCADE,
    attempts              INT         NOT NULL DEFAULT 0,
    next_attempt_at       TIMESTAMPTZ NOT NULL,
    delivered_at          TIMESTAMPTZ,
    failed_at             TIMESTAMPTZ,
    last_error            VARCHAR(200),
    CHECK ((channel = 'web_push') = (push_subscription_id IS NOT NULL))
);

CREATE INDEX deliveries_due_idx ON notification.deliveries(next_attempt_at) WHERE delivered_at IS NULL AND failed_at IS NULL;
CREATE INDEX deliveries_notification_id_fk_idx ON notification.deliveries(notification_id);
CREATE INDEX deliveries_push_subscription_id_fk_idx ON notification.deliveries(push_subscription_id)
  WHERE push_subscription_id IS NOT NULL;

-- Tells the owner once when a price is reached
CREATE TABLE portfolio.price_alerts (
    id            UUID            PRIMARY KEY,
    owner_id      TEXT            NOT NULL CHECK (length(owner_id) BETWEEN 1 AND 255),
    asset_id      UUID            NOT NULL REFERENCES portfolio.assets(id) ON DELETE CASCADE,
    direction     VARCHAR(8)      NOT NULL CHECK (direction IN ('above','below')),
    price         NUMERIC(24, 10) NOT NULL CHECK (price > 0),
    created_at    TIMESTAMPTZ     NOT NULL,
    triggered_at  TIMESTAMPTZ
);

CREATE INDEX price_alerts_owner_idx ON portfolio.price_alerts(owner_id);
CREATE INDEX price_alerts_asset_id_fk_idx ON portfolio.price_alerts(asset_id);
