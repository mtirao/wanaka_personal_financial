#!/usr/bin/env bash
# One-off import of the data held by the old microservices into this service's
# database:
#
#   wanaka_authentication.tenants  -> users     (plaintext passwords are bcrypt-hashed)
#   wanaka_profiles.profiles       -> profiles  (rows without user_id or user are skipped)
#   wanaka_financial.*             -> assets, valuations, expenses, preferences
#
# User ids are kept, so every row keeps its owner. The target must already have
# db/schema.sql applied and no users. Rows owned by ids that aren't users are
# skipped (and counted). Everything is written in one transaction.
#
# Usage: scripts/migrate_from_microservices.sh [target_db]
# Env:   AUTH_DB (wanaka_authentication), PROFILES_DB (wanaka_profiles),
#        FINANCIAL_DB (wanaka_financial); PGHOST/PGUSER/... as for psql.
set -euo pipefail

TARGET_DB=${1:-wanaka_personal_financial}
AUTH_DB=${AUTH_DB:-wanaka_authentication}
PROFILES_DB=${PROFILES_DB:-wanaka_profiles}
FINANCIAL_DB=${FINANCIAL_DB:-wanaka_financial}

target() { psql -X -q -v ON_ERROR_STOP=1 -d "$TARGET_DB" "$@"; }

if [[ $(target -Atc "select count(*) from users") != 0 ]]; then
  echo "error: $TARGET_DB already has users; import only into a fresh database" >&2
  exit 1
fi

# Staging tables (unlogged, dropped at the end) receive the raw rows.
target <<'SQL'
CREATE UNLOGGED TABLE _imp_tenants (user_id text, user_name text, user_password text, status text);
CREATE UNLOGGED TABLE _imp_profiles (user_id text, first_name text, last_name text, email text,
  cell_phone text, phone text, gender text, address text, city text);
CREATE UNLOGGED TABLE _imp_assets (LIKE assets);
CREATE UNLOGGED TABLE _imp_valuations (LIKE valuations);
CREATE UNLOGGED TABLE _imp_expenses (LIKE expenses);
CREATE UNLOGGED TABLE _imp_preferences (LIKE preferences);
SQL
trap 'target -c "DROP TABLE IF EXISTS _imp_tenants, _imp_profiles, _imp_assets, _imp_valuations, _imp_expenses, _imp_preferences" >/dev/null 2>&1 || true' EXIT

copy() { # copy <source_db> <select> <staging_table>
  psql -X -q -v ON_ERROR_STOP=1 -d "$1" -c "\\copy ($2) to stdout" | target -c "\\copy $3 from stdin"
}

copy "$AUTH_DB" "select user_id, user_name, user_password, status from tenants" _imp_tenants
copy "$PROFILES_DB" "select user_id, first_name, last_name, email, cell_phone, phone, gender, address, city
                     from profiles where coalesce(user_id, '') <> ''" _imp_profiles
copy "$FINANCIAL_DB" "select * from assets" _imp_assets
copy "$FINANCIAL_DB" "select * from valuations" _imp_valuations
copy "$FINANCIAL_DB" "select * from expenses" _imp_expenses
copy "$FINANCIAL_DB" "select * from preferences" _imp_preferences

target -At <<'SQL'
BEGIN;
CREATE EXTENSION IF NOT EXISTS pgcrypto;  -- only for crypt()/gen_salt(); dropped below

INSERT INTO users (id, username, password_hash, status, created_at)
SELECT user_id, user_name, crypt(user_password, gen_salt('bf', 12)),
       CASE WHEN status = 'disabled' THEN 'disabled' ELSE 'enabled' END, now()
FROM _imp_tenants;

-- wanaka_profiles allowed several rows per user: keep one (the first found).
INSERT INTO profiles (user_id, first_name, last_name, email, cell_phone, phone, gender, address, city)
SELECT DISTINCT ON (p.user_id) p.user_id, coalesce(p.first_name, ''), coalesce(p.last_name, ''),
       coalesce(p.email, ''), coalesce(p.cell_phone, ''), coalesce(p.phone, ''),
       coalesce(p.gender, ''), coalesce(p.address, ''), coalesce(p.city, '')
FROM _imp_profiles p JOIN users u ON u.id = p.user_id
ORDER BY p.user_id;

INSERT INTO assets SELECT a.* FROM _imp_assets a JOIN users u ON u.id = a.user_id;
INSERT INTO valuations SELECT v.* FROM _imp_valuations v JOIN assets a ON a.id = v.asset_id;
INSERT INTO expenses SELECT e.* FROM _imp_expenses e JOIN users u ON u.id = e.user_id;
INSERT INTO preferences SELECT p.* FROM _imp_preferences p JOIN users u ON u.id = p.user_id;

DROP EXTENSION pgcrypto;
COMMIT;

SELECT format('%-12s imported %s, skipped %s', t, imported, staged - imported)
FROM (VALUES
  ('users',       (SELECT count(*) FROM users),       (SELECT count(*) FROM _imp_tenants)),
  ('profiles',    (SELECT count(*) FROM profiles),    (SELECT count(DISTINCT user_id) FROM _imp_profiles)),
  ('assets',      (SELECT count(*) FROM assets),      (SELECT count(*) FROM _imp_assets)),
  ('valuations',  (SELECT count(*) FROM valuations),  (SELECT count(*) FROM _imp_valuations)),
  ('expenses',    (SELECT count(*) FROM expenses),    (SELECT count(*) FROM _imp_expenses)),
  ('preferences', (SELECT count(*) FROM preferences), (SELECT count(*) FROM _imp_preferences))
) AS c(t, imported, staged);
SQL
