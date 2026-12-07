#!/usr/bin/env bash
# Migrate the local wanaka_personal_financial PostgreSQL database to Supabase.
#
# What this script does:
#   1. Validates Supabase credentials and tests connections to both databases.
#   2. Applies db/schema.sql to Supabase (public schema, idempotent CREATE IF NOT EXISTS).
#   3. Exports all application tables from the local DB to a private temp directory.
#   4. Loads all tables into Supabase inside a SINGLE transaction in foreign-key order
#      (no superuser privileges required; fully rolled back on any error).
#   5. Verifies that row counts match between local and Supabase for every table.
#
# Usage:
#   1. Fill in the SUPABASE_* variables in the configuration block below.
#   2. Preview without modifying Supabase:
#        scripts/migrate_to_supabase.sh --dry-run
#   3. Run the migration:
#        scripts/migrate_to_supabase.sh
#
# Options:
#   --dry-run      Check connectivity and print row counts without writing to Supabase
#   --truncate     Truncate existing app tables on Supabase before importing
#   --no-sessions  Skip migrating the sessions table (users will sign in again)
#   -h, --help     Show this help
#
# WARNING: Do NOT commit this file after filling in real Supabase credentials!

set -euo pipefail

# =============================================================================
# Target: Supabase PostgreSQL (ENTER YOUR CONNECTION INFO MANUALLY BELOW)
# Use the Session Pooler (port 5432) or Direct connection (port 5432).
# Do NOT use the Transaction Pooler (port 6543).
# Tip: keep single quotes around SUPABASE_PASSWORD if it contains $ or ! chars.
# =============================================================================
SUPABASE_HOST='aws-0-eu-west-1.pooler.supabase.com'            # e.g. aws-0-eu-west-1.pooler.supabase.com
SUPABASE_PORT='5432'        # 5432 (Session pooler or Direct connection)
SUPABASE_DB='postgres'
SUPABASE_USER='postgres.ftcxmgdqfwqyyhtmvtuk'            # e.g. postgres.<project-ref> (pooler) or postgres (direct)
SUPABASE_PASSWORD='3212AppL@MacMini'
SUPABASE_SSLMODE='require'

# =============================================================================
# Source: Local PostgreSQL
# =============================================================================
LOCAL_HOST="${LOCAL_HOST:-localhost}"
LOCAL_PORT="${LOCAL_PORT:-5432}"
LOCAL_DB="${LOCAL_DB:-wanaka_personal_financial}"
LOCAL_USER="${LOCAL_USER:-$(id -un)}"
LOCAL_PASSWORD="${LOCAL_PASSWORD:-}"

# =============================================================================
# Migration Options
# =============================================================================
INCLUDE_SESSIONS="true"     # set to "false" to skip the sessions table
TRUNCATE_TARGET="false"     # set to "true" to wipe existing app tables on Supabase first

# -----------------------------------------------------------------------------
# Internal setup
# -----------------------------------------------------------------------------
PROJECT_ROOT="$(cd "$(dirname "$0")/.." && pwd)"
SCHEMA_FILE="$PROJECT_ROOT/db/schema.sql"
DRY_RUN="false"

# Tables in strict foreign-key dependency order (matches db/schema.sql)
TABLES=(
  users
  sessions
  profiles
  preferences
  investor_profiles
  assets
  valuations
  expenses
  stores
  products
  shopping_lists
  shopping_list_items
)

# Colors (disabled when stdout is not a tty)
if [ -t 1 ]; then
  BOLD=$'\033[1m'; GREEN=$'\033[32m'; RED=$'\033[31m'; YELLOW=$'\033[33m'; CYAN=$'\033[36m'; RESET=$'\033[0m'
else
  BOLD=''; GREEN=''; RED=''; YELLOW=''; CYAN=''; RESET=''
fi

usage() {
  sed -n '2,25p' "$0" | sed 's/^# \{0,1\}//'
}

while [ $# -gt 0 ]; do
  case "$1" in
    --dry-run)     DRY_RUN="true" ;;
    --truncate)    TRUNCATE_TARGET="true" ;;
    --no-sessions) INCLUDE_SESSIONS="false" ;;
    -h|--help)     usage; exit 0 ;;
    *)
      echo "${RED}error:${RESET} unknown argument: $1" >&2
      echo "Run '$0 --help' for usage." >&2
      exit 1
      ;;
  esac
  shift
done

info()  { printf '%s==>%s %s\n' "$CYAN" "$RESET" "$*"; }
ok()    { printf '%s[OK]%s %s\n' "$GREEN" "$RESET" "$*"; }
warn()  { printf '%s[WARN]%s %s\n' "$YELLOW" "$RESET" "$*" >&2; }
die()   { printf '%s[ERROR]%s %s\n' "$RED" "$RESET" "$*" >&2; exit 1; }

local_psql() {
  local env_vars=()
  [ -n "$LOCAL_HOST" ]     && env_vars+=("PGHOST=$LOCAL_HOST")
  [ -n "$LOCAL_PORT" ]     && env_vars+=("PGPORT=$LOCAL_PORT")
  [ -n "$LOCAL_DB" ]       && env_vars+=("PGDATABASE=$LOCAL_DB")
  [ -n "$LOCAL_USER" ]     && env_vars+=("PGUSER=$LOCAL_USER")
  [ -n "$LOCAL_PASSWORD" ] && env_vars+=("PGPASSWORD=$LOCAL_PASSWORD")
  if [ ${#env_vars[@]} -gt 0 ]; then
    env "${env_vars[@]}" psql -X -v ON_ERROR_STOP=1 "$@"
  else
    psql -X -v ON_ERROR_STOP=1 "$@"
  fi
}

supabase_psql() {
  PGHOST="$SUPABASE_HOST" \
  PGPORT="$SUPABASE_PORT" \
  PGDATABASE="$SUPABASE_DB" \
  PGUSER="$SUPABASE_USER" \
  PGPASSWORD="$SUPABASE_PASSWORD" \
  PGSSLMODE="$SUPABASE_SSLMODE" \
  psql -X -v ON_ERROR_STOP=1 "$@"
}

# -----------------------------------------------------------------------------
# 1. Prerequisites and configuration validation
# -----------------------------------------------------------------------------
command -v psql >/dev/null 2>&1 || die "'psql' is required but was not found on PATH."
[ -f "$SCHEMA_FILE" ] || die "Schema file not found at $SCHEMA_FILE"

missing=()
[ -z "$SUPABASE_HOST" ]     && missing+=("SUPABASE_HOST")
[ -z "$SUPABASE_PORT" ]     && missing+=("SUPABASE_PORT")
[ -z "$SUPABASE_DB" ]       && missing+=("SUPABASE_DB")
[ -z "$SUPABASE_USER" ]     && missing+=("SUPABASE_USER")
[ -z "$SUPABASE_PASSWORD" ] && missing+=("SUPABASE_PASSWORD")

if [ ${#missing[@]} -gt 0 ]; then
  die "Missing Supabase connection settings: ${missing[*]}.
Edit $0 and fill in the SUPABASE_* variables at the top of the script."
fi

if [ "$SUPABASE_PORT" = "6543" ]; then
  warn "SUPABASE_PORT is 6543 (Transaction Pooler). Use port 5432 (Session Pooler or Direct connection) for reliable transactional migration."
fi

# Private temporary directory (mode 700) for exported data; always cleaned up.
umask 077
TMP_DIR="$(mktemp -d "${TMPDIR:-/tmp}/wanaka-supabase-migration.XXXXXX")"
trap 'rm -rf "$TMP_DIR"' EXIT INT TERM

# -----------------------------------------------------------------------------
# 2. Test connections
# -----------------------------------------------------------------------------
info "Testing connection to local database ($LOCAL_DB @ ${LOCAL_HOST:-socket}:$LOCAL_PORT as $LOCAL_USER)..."
LOCAL_INFO="$(local_psql -Atc "SELECT current_database() || ' (' || current_user || ')'")" \
  || die "Failed to connect to local database '$LOCAL_DB'."
ok "Connected to local: $LOCAL_INFO"

info "Testing connection to Supabase ($SUPABASE_DB @ $SUPABASE_HOST:$SUPABASE_PORT as $SUPABASE_USER)..."
SUPABASE_INFO="$(supabase_psql -Atc "SELECT current_database() || ' (' || current_user || ')'")" \
  || die "Failed to connect to Supabase database."
ok "Connected to Supabase: $SUPABASE_INFO"

# -----------------------------------------------------------------------------
# 3. Apply schema to Supabase (skipped in --dry-run)
# -----------------------------------------------------------------------------
if [ "$DRY_RUN" = "true" ]; then
  info "[dry-run] Skipping schema application ($SCHEMA_FILE)."
else
  info "Applying schema ($SCHEMA_FILE) to Supabase public schema..."
  {
    printf 'SET search_path TO public;\n'
    cat "$SCHEMA_FILE"
  } > "$TMP_DIR/schema.sql"
  supabase_psql -q -f "$TMP_DIR/schema.sql"
  ok "Schema applied."
fi

# -----------------------------------------------------------------------------
# 4. Inspect source and target tables
# -----------------------------------------------------------------------------
info "Inspecting tables..."
printf '\n  %-22s %12s %12s   %s\n' "Table" "Local" "Supabase" "Action"
printf '  %-22s %12s %12s   %s\n' "----------------------" "------------" "------------" "-------------------------"

NON_EMPTY_TARGETS=()
TABLES_TO_MIGRATE=()
LOCAL_COUNTS=()
TABLE_NOTES=()

for tbl in "${TABLES[@]}"; do
  if [ "$tbl" = "sessions" ] && [ "$INCLUDE_SESSIONS" != "true" ]; then
    printf '  %-22s %12s %12s   %s\n' "$tbl" "-" "-" "skip (--no-sessions)"
    LOCAL_COUNTS+=("-1")
    TABLE_NOTES+=("skipped (--no-sessions)")
    continue
  fi

  local_exists="$(local_psql -Atc "SELECT to_regclass('public.$tbl') IS NOT NULL")"
  if [ "$local_exists" != "t" ]; then
    printf '  %-22s %12s %12s   %s\n' "$tbl" "missing" "-" "skip (not in local DB)"
    LOCAL_COUNTS+=("-1")
    TABLE_NOTES+=("skipped (not in local DB)")
    continue
  fi

  local_cnt="$(local_psql -Atc "SELECT count(*) FROM public.\"$tbl\"")"

  target_exists="$(supabase_psql -Atc "SELECT to_regclass('public.$tbl') IS NOT NULL")"
  if [ "$target_exists" = "t" ]; then
    target_cnt="$(supabase_psql -Atc "SELECT count(*) FROM public.\"$tbl\"")"
  else
    target_cnt="(new)"
  fi

  if [ "$target_cnt" != "(new)" ] && [ "$target_cnt" != "0" ]; then
    NON_EMPTY_TARGETS+=("$tbl ($target_cnt rows)")
  fi

  if [ "$local_cnt" = "0" ]; then
    action="0 rows (nothing to copy)"
  else
    action="migrate $local_cnt row(s)"
    TABLES_TO_MIGRATE+=("$tbl")
  fi

  printf '  %-22s %12s %12s   %s\n' "$tbl" "$local_cnt" "$target_cnt" "$action"
  LOCAL_COUNTS+=("$local_cnt")
  TABLE_NOTES+=("")
done
printf '\n'

if [ "$DRY_RUN" = "true" ]; then
  if [ ${#NON_EMPTY_TARGETS[@]} -gt 0 ] && [ "$TRUNCATE_TARGET" != "true" ]; then
    warn "Target tables already have data: ${NON_EMPTY_TARGETS[*]}"
    warn "Run with --truncate (or set TRUNCATE_TARGET=\"true\") if you want to replace target data."
  fi
  ok "Dry run complete. No changes were made to Supabase."
  exit 0
fi

if [ ${#NON_EMPTY_TARGETS[@]} -gt 0 ] && [ "$TRUNCATE_TARGET" != "true" ]; then
  die "Supabase already contains rows in: ${NON_EMPTY_TARGETS[*]}.
Aborting to prevent duplicate/conflicting data.
If you intentionally want to wipe those app tables on Supabase and re-import,
re-run with '--truncate' or set TRUNCATE_TARGET=\"true\" in this script."
fi

# -----------------------------------------------------------------------------
# 5. Export data from local database
# -----------------------------------------------------------------------------
IMPORT_SQL="$TMP_DIR/import.sql"
{
  printf 'BEGIN;\n'
  printf 'SET search_path TO public;\n'
} > "$IMPORT_SQL"

if [ "$TRUNCATE_TARGET" = "true" ]; then
  warn "TRUNCATE_TARGET is enabled: existing rows in the 12 app tables on Supabase will be cleared inside the migration transaction."
  printf 'TRUNCATE TABLE public.shopping_list_items, public.shopping_lists, public.products, public.stores, public.expenses, public.valuations, public.assets, public.investor_profiles, public.preferences, public.profiles, public.sessions, public.users;\n' >> "$IMPORT_SQL"
fi

if [ ${#TABLES_TO_MIGRATE[@]} -gt 0 ]; then
  info "Exporting ${#TABLES_TO_MIGRATE[@]} non-empty table(s) from local database..."
  for tbl in "${TABLES_TO_MIGRATE[@]}"; do
    # Use the exact local column list and verify every column exists on Supabase
    cols="$(local_psql -Atc "
      SELECT string_agg(quote_ident(column_name), ', ' ORDER BY ordinal_position)
      FROM information_schema.columns
      WHERE table_schema = 'public' AND table_name = '$tbl';
    ")"
    [ -n "$cols" ] || die "Could not determine columns for local table '$tbl'."

    missing_cols="$(supabase_psql -Atc "
      WITH local_cols(c) AS (
        SELECT unnest(ARRAY[$(local_psql -Atc "
          SELECT string_agg(quote_literal(column_name), ', ' ORDER BY ordinal_position)
          FROM information_schema.columns
          WHERE table_schema = 'public' AND table_name = '$tbl';
        ")])
      )
      SELECT coalesce(string_agg(c, ', '), '')
      FROM local_cols
      WHERE c NOT IN (
        SELECT column_name
        FROM information_schema.columns
        WHERE table_schema = 'public' AND table_name = '$tbl'
      );
    ")"
    if [ -n "$missing_cols" ]; then
      die "Schema mismatch on table '$tbl': local columns missing in Supabase: $missing_cols"
    fi

    dump_file="$TMP_DIR/$tbl.copy"
    local_psql -q -c "\\copy (SELECT $cols FROM public.\"$tbl\") TO '$dump_file'"
    printf '\\copy public."%s" (%s) FROM '\''%s'\''\n' "$tbl" "$cols" "$dump_file" >> "$IMPORT_SQL"
  done
  ok "Local export complete."
else
  info "All local tables are empty; nothing to export."
fi

printf 'COMMIT;\n' >> "$IMPORT_SQL"

# -----------------------------------------------------------------------------
# 6. Import into Supabase in a single atomic transaction
# -----------------------------------------------------------------------------
info "Importing data into Supabase (single transaction)..."
supabase_psql -q -f "$IMPORT_SQL"
ok "Import transaction committed."

# -----------------------------------------------------------------------------
# 7. Verify row counts
# -----------------------------------------------------------------------------
info "Verifying row counts..."
printf '\n  %-22s %12s %12s   %s\n' "Table" "Local" "Supabase" "Status"
printf '  %-22s %12s %12s   %s\n' "----------------------" "------------" "------------" "-------------------------"

MISMATCHES=0
for i in "${!TABLES[@]}"; do
  tbl="${TABLES[$i]}"
  expected="${LOCAL_COUNTS[$i]}"
  note="${TABLE_NOTES[$i]}"

  if [ "$expected" = "-1" ]; then
    printf '  %-22s %12s %12s   %s\n' "$tbl" "-" "-" "$note"
    continue
  fi

  actual="$(supabase_psql -Atc "SELECT count(*) FROM public.\"$tbl\"")"
  if [ "$actual" = "$expected" ]; then
    printf '  %-22s %12s %12s   %sOK%s\n' "$tbl" "$expected" "$actual" "$GREEN" "$RESET"
  else
    printf '  %-22s %12s %12s   %sMISMATCH%s\n' "$tbl" "$expected" "$actual" "$RED" "$RESET"
    MISMATCHES=$((MISMATCHES + 1))
  fi
done
printf '\n'

if [ "$MISMATCHES" -gt 0 ]; then
  die "Migration finished with $MISMATCHES row-count mismatch(es)."
fi

ok "Migration from '$LOCAL_DB' to Supabase completed successfully!"
