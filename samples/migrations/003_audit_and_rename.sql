-- Audit trail table (missing PK intentionally for demo)
CREATE TABLE audit_events (
  org_id BIGINT NOT NULL,
  actor_id BIGINT,
  action TEXT NOT NULL,
  payload JSONB,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

ALTER TABLE users RENAME COLUMN display_name TO full_name;
