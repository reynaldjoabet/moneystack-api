-- Reads all rows, while others can still read and write them
SET lock_timeout = '5s';

ALTER TABLE notification.notifications VALIDATE CONSTRAINT notifications_kind_check;
ALTER TABLE notification.preferences VALIDATE CONSTRAINT preferences_kind_check;
