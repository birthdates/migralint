-- Add billing fields and lookup index
ALTER TABLE organizations ADD COLUMN plan_tier TEXT NOT NULL;

CREATE INDEX idx_users_email ON users (email);

ALTER TABLE users
  ADD CONSTRAINT fk_users_org
  FOREIGN KEY (org_id) REFERENCES organizations(id);
