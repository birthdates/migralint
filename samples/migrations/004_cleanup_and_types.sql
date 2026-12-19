-- Type change and destructive cleanup
ALTER TABLE users ALTER COLUMN email TYPE VARCHAR(320);

DELETE FROM audit_events;

DROP TABLE legacy_sessions;
