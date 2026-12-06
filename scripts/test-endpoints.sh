#!/usr/bin/env bash
# End-to-end curl test script exercising every backend endpoint of
# wanaka-personal-financial-backend (all 34 routes across auth, profile,
# preferences, investor-profile + 403 gate, assets/debts, valuations,
# expenses, FX, net-worth, health, and OpenAPI).
#
# Modes:
#   1. Self-contained (default): creates a throwaway PostgreSQL database,
#      applies db/schema.sql, adds test users (alice, bob, disabled), launches
#      the backend on PORT (default 4013), runs all curl checks (including
#      cross-user isolation, disabled account 403, and expired-profile 403),
#      then stops the server and drops the throwaway database.
#
#      ./scripts/test-endpoints.sh
#
#   2. Against an existing server (skips direct-DB tests):
#      BASE_URL=http://localhost:4000 TEST_USER=alice TEST_PASS=secret1234 \
#        ./scripts/test-endpoints.sh
#
# Optional env vars:
#   PORT        port for the self-contained server (default: 4013)
#   PGHOST      Postgres host (default: localhost)
#   PGPORT      Postgres port (default: 5432)
#   PGUSER      Postgres user (default: current user)
#   PGPASSWORD  Postgres password (default: "")
#   NO_BUILD    set to 1 to skip `stack build` when binary already exists
#   VERBOSE     set to 1 to print each curl response body

set -euo pipefail

PROJECT_ROOT="$(cd "$(dirname "$0")/.." && pwd)"
PORT="${PORT:-4013}"
PGHOST="${PGHOST:-localhost}"
PGPORT="${PGPORT:-5432}"
PGUSER="${PGUSER:-$(id -un)}"
PGPASSWORD="${PGPASSWORD:-}"
VERBOSE="${VERBOSE:-0}"

SELF_CONTAINED=1
if [ -n "${BASE_URL:-}" ]; then
  SELF_CONTAINED=0
fi

# Colors (disabled when not a tty)
if [ -t 1 ]; then
  BOLD=$'\033[1m'; DIM=$'\033[2m'; GREEN=$'\033[32m'; RED=$'\033[31m'; YELLOW=$'\033[33m'; RESET=$'\033[0m'
else
  BOLD=''; DIM=''; GREEN=''; RED=''; YELLOW=''; RESET=''
fi

PASS=0
FAIL=0
TMP_DIR="$(mktemp -d "${TMPDIR:-/tmp}/wpf-curl-test.XXXXXX")"
COOKIE_JAR="$TMP_DIR/alice.cookies"
COOKIE_JAR_BOB="$TMP_DIR/bob.cookies"
HDR_FILE="$TMP_DIR/headers.txt"
BODY_FILE="$TMP_DIR/body.txt"
SERVER_PID=""
TEST_DB=""

cleanup() {
  local rc=$?
  if [ -n "$SERVER_PID" ] && kill -0 "$SERVER_PID" 2>/dev/null; then
    kill "$SERVER_PID" 2>/dev/null || true
    wait "$SERVER_PID" 2>/dev/null || true
  fi
  if [ -n "$TEST_DB" ]; then
    dropdb -h "$PGHOST" -p "$PGPORT" -U "$PGUSER" --if-exists --force "$TEST_DB" >/dev/null 2>&1 \
      || dropdb -h "$PGHOST" -p "$PGPORT" -U "$PGUSER" --if-exists "$TEST_DB" >/dev/null 2>&1 \
      || true
  fi
  rm -rf "$TMP_DIR"
  exit "$rc"
}
trap cleanup EXIT INT TERM

# ------------------------------------------------------------------ prereqs

for bin in curl jq; do
  if ! command -v "$bin" >/dev/null 2>&1; then
    echo "${RED}error:${RESET} required command not found: $bin" >&2
    exit 1
  fi
done

section() { printf '\n%s== %s ==%s\n' "$BOLD" "$*" "$RESET"; }
pass()    { PASS=$((PASS + 1)); printf '  %sPASS%s %s\n' "$GREEN" "$RESET" "$*"; }
fail()    { FAIL=$((FAIL + 1)); printf '  %sFAIL%s %s\n' "$RED" "$RESET" "$*" >&2; }

# ------------------------------------------------------------------ curl helpers

LAST_STATUS=""
LAST_BODY=""

# req <method> <path> [extra curl args...]
req() {
  local method="$1" path="$2"
  shift 2
  : >"$HDR_FILE"
  : >"$BODY_FILE"
  LAST_STATUS="$(curl --noproxy '*' -sS -X "$method" \
    -D "$HDR_FILE" \
    -o "$BODY_FILE" \
    -w '%{http_code}' \
    "$@" \
    "${BASE_URL}${path}")"
  LAST_BODY="$(cat "$BODY_FILE")"
  if [ "$VERBOSE" = "1" ]; then
    printf '    %s%s %s -> %s%s\n' "$DIM" "$method" "$path" "$LAST_STATUS" "$RESET"
    [ -n "$LAST_BODY" ] && printf '    %s%s%s\n' "$DIM" "$LAST_BODY" "$RESET"
  fi
}

# req_auth <cookie_jar> <method> <path> [json_body]
req_auth() {
  local jar="$1" method="$2" path="$3" body="${4:-}"
  if [ -n "$body" ]; then
    req "$method" "$path" -b "$jar" -H "Content-Type: application/json" --data-raw "$body"
  else
    req "$method" "$path" -b "$jar"
  fi
}

assert_status() {
  local expected="$1" label="$2"
  if [ "$LAST_STATUS" = "$expected" ]; then
    pass "$label (HTTP $LAST_STATUS)"
  else
    fail "$label: expected HTTP $expected, got HTTP $LAST_STATUS — body: $LAST_BODY"
  fi
}

# assert_jq [jq flags...] <expr> <label>
assert_jq() {
  local argc=$#
  local label="${!argc}"
  local jq_args=()
  local i=1
  while [ "$i" -lt "$argc" ]; do
    jq_args+=("${!i}")
    i=$((i + 1))
  done
  if jq -e "${jq_args[@]}" "$BODY_FILE" >/dev/null 2>&1; then
    pass "$label"
  else
    fail "$label: jq '${jq_args[*]}' failed — body: $LAST_BODY"
  fi
}

assert_error_code() {
  local expected_status="$1" expected_code="$2" label="$3"
  if [ "$LAST_STATUS" = "$expected_status" ] && jq -e --arg c "$expected_code" '.errorCode == $c and has("errorMessage") and has("errorDetails")' "$BODY_FILE" >/dev/null 2>&1; then
    pass "$label (HTTP $LAST_STATUS $expected_code)"
  else
    fail "$label: expected HTTP $expected_status $expected_code, got HTTP $LAST_STATUS — body: $LAST_BODY"
  fi
}

# ------------------------------------------------------------------ bootstrap

if [ "$SELF_CONTAINED" = "1" ]; then
  section "Bootstrap throwaway DB & backend server"
  for bin in psql createdb dropdb pg_isready stack; do
    if ! command -v "$bin" >/dev/null 2>&1; then
      echo "${RED}error:${RESET} required command not found for self-contained mode: $bin" >&2
      exit 1
    fi
  done
  if ! pg_isready -q -h "$PGHOST" -p "$PGPORT"; then
    echo "${RED}error:${RESET} PostgreSQL is not accepting connections on ${PGHOST}:${PGPORT}" >&2
    exit 1
  fi

  TEST_DB="wpf_curl_test_$$"
  BASE_URL="http://127.0.0.1:${PORT}"
  TEST_USER="alice@example.com"
  TEST_PASS="supersecret123"
  BOB_USER="bob@example.com"
  BOB_PASS="bobpassword123"
  DISABLED_USER="disabled@example.com"
  DISABLED_PASS="disabledpass123"

  if [ "${NO_BUILD:-0}" != "1" ]; then
    printf '  building backend (stack build)...\n'
    (cd "$PROJECT_ROOT" && stack build --silent)
  fi
  BACKEND_BIN="$(cd "$PROJECT_ROOT" && stack exec -- which wanaka-personal-financial-backend)"

  createdb -h "$PGHOST" -p "$PGPORT" -U "$PGUSER" "$TEST_DB"
  psql -X -q -v ON_ERROR_STOP=1 -h "$PGHOST" -p "$PGPORT" -U "$PGUSER" -d "$TEST_DB" -f "$PROJECT_ROOT/db/schema.sql"

  cat >"$TMP_DIR/application.conf" <<EOF
database {
  name = "$TEST_DB"
  user = "$PGUSER"
  password = "$PGPASSWORD"
  host = "$PGHOST"
  port = $PGPORT
}
server {
  port = $PORT
}
session {
  ttl_minutes = 60
  remember_days = 30
  secure_cookie = false
}
EOF

  (cd "$TMP_DIR" && printf '%s\n' "$TEST_PASS"     | "$BACKEND_BIN" user add "$TEST_USER"     >/dev/null)
  (cd "$TMP_DIR" && printf '%s\n' "$BOB_PASS"      | "$BACKEND_BIN" user add "$BOB_USER"      >/dev/null)
  (cd "$TMP_DIR" && printf '%s\n' "$DISABLED_PASS" | "$BACKEND_BIN" user add "$DISABLED_USER" >/dev/null)
  psql -X -q -v ON_ERROR_STOP=1 -h "$PGHOST" -p "$PGPORT" -U "$PGUSER" -d "$TEST_DB" \
    -c "UPDATE users SET status = 'disabled' WHERE username = '$DISABLED_USER';"

  (cd "$TMP_DIR" && PORT="$PORT" exec "$BACKEND_BIN" >"$TMP_DIR/server.log" 2>&1) &
  SERVER_PID=$!

  waited=0
  until curl --noproxy '*' -sf "${BASE_URL}/api/health" >/dev/null 2>&1; do
    if ! kill -0 "$SERVER_PID" 2>/dev/null; then
      echo "${RED}error:${RESET} backend exited during startup:" >&2
      cat "$TMP_DIR/server.log" >&2
      exit 1
    fi
    waited=$((waited + 1))
    if [ "$waited" -ge 30 ]; then
      echo "${RED}error:${RESET} backend did not become healthy within 30s" >&2
      cat "$TMP_DIR/server.log" >&2
      exit 1
    fi
    sleep 0.5
  done
  pass "throwaway DB ($TEST_DB) & backend up on $BASE_URL"
else
  TEST_USER="${TEST_USER:?Set TEST_USER when using BASE_URL}"
  TEST_PASS="${TEST_PASS:?Set TEST_PASS when using BASE_URL}"
  section "Targeting existing backend at $BASE_URL (user: $TEST_USER)"
fi

# ------------------------------------------------------------------ 1. Public & Error Envelopes

section "1. Health, OpenAPI & Error Envelopes"

req GET "/api/health"
assert_status 200 "GET /api/health"
assert_jq '.status == "ok"' "GET /api/health returns status=ok"

req GET "/api/openapi.json"
assert_status 200 "GET /api/openapi.json"
assert_jq '.openapi and .info.title == "Wanaka Personal Financial API" and (.paths | length) >= 15' "GET /api/openapi.json returns OpenAPI 3 spec"

req GET "/api/does-not-exist"
assert_error_code 404 "ROUTE_NOT_FOUND" "GET /api/does-not-exist"

req DELETE "/api/health"
assert_error_code 405 "METHOD_NOT_ALLOWED" "DELETE /api/health"

# ------------------------------------------------------------------ 2. Auth

section "2. Auth (/api/auth/login, /me, /logout)"

req GET "/api/auth/me"
assert_error_code 401 "UNAUTHORIZED" "GET /api/auth/me without cookie"

req POST "/api/auth/login" -H "Content-Type: application/json" --data-raw '{bad json'
assert_error_code 400 "INVALID_REQUEST_BODY" "POST /api/auth/login malformed JSON"

req POST "/api/auth/login" -H "Content-Type: application/json" \
  --data-raw "{\"username\":\"$TEST_USER\",\"password\":\"wrong-password\"}"
assert_error_code 401 "INVALID_CREDENTIALS" "POST /api/auth/login wrong password"

req POST "/api/auth/login" -H "Content-Type: application/json" \
  --data-raw '{"username":"nobody@example.com","password":"wrong-password"}'
assert_error_code 401 "INVALID_CREDENTIALS" "POST /api/auth/login unknown user"

if [ "$SELF_CONTAINED" = "1" ]; then
  req POST "/api/auth/login" -H "Content-Type: application/json" \
    --data-raw "{\"username\":\"$DISABLED_USER\",\"password\":\"$DISABLED_PASS\"}"
  assert_error_code 403 "ACCOUNT_DISABLED" "POST /api/auth/login disabled user"
fi

# Session cookie (rememberMe: false -> no Max-Age)
req POST "/api/auth/login" -c "$COOKIE_JAR" -H "Content-Type: application/json" \
  --data-raw "{\"username\":\"$TEST_USER\",\"password\":\"$TEST_PASS\",\"rememberMe\":false}"
assert_status 200 "POST /api/auth/login (rememberMe=false)"
assert_jq --arg u "$TEST_USER" '.user.id and .user.username == $u' "login returns user object"
if grep -iq '^set-cookie:.*wanaka_session=' "$HDR_FILE" \
  && grep -iq '^set-cookie:.*HttpOnly' "$HDR_FILE" \
  && grep -iq '^set-cookie:.*SameSite=Lax' "$HDR_FILE" \
  && ! grep -iq '^set-cookie:.*Max-Age=' "$HDR_FILE"; then
  pass "rememberMe=false sets HttpOnly SameSite=Lax browser-session cookie (no Max-Age)"
else
  fail "unexpected Set-Cookie for rememberMe=false: $(grep -i '^set-cookie:' "$HDR_FILE" || true)"
fi

req_auth "$COOKIE_JAR" GET "/api/auth/me"
assert_status 200 "GET /api/auth/me with session cookie"
assert_jq --arg u "$TEST_USER" '.user.username == $u' "GET /api/auth/me returns signed-in user"

req POST "/api/auth/logout" -b "$COOKIE_JAR" -c "$COOKIE_JAR"
assert_status 200 "POST /api/auth/logout"
assert_jq '.ok == true' "POST /api/auth/logout returns {ok:true}"
if grep -iq '^set-cookie:.*Max-Age=0' "$HDR_FILE"; then
  pass "POST /api/auth/logout clears cookie with Max-Age=0"
else
  fail "logout did not set Max-Age=0: $(grep -i '^set-cookie:' "$HDR_FILE" || true)"
fi

req_auth "$COOKIE_JAR" GET "/api/auth/me"
assert_error_code 401 "UNAUTHORIZED" "GET /api/auth/me after logout"

# Persistent cookie (rememberMe: true + email alias + case-insensitive)
UPPER_USER="$(printf '%s' "$TEST_USER" | tr '[:lower:]' '[:upper:]')"
req POST "/api/auth/login" -c "$COOKIE_JAR" -H "Content-Type: application/json" \
  --data-raw "{\"email\":\"$UPPER_USER\",\"password\":\"$TEST_PASS\",\"rememberMe\":true}"
assert_status 200 "POST /api/auth/login (rememberMe=true, uppercase email alias)"
if grep -iq '^set-cookie:.*Max-Age=[1-9]' "$HDR_FILE"; then
  pass "rememberMe=true sets persistent cookie with positive Max-Age"
else
  fail "rememberMe=true missing positive Max-Age: $(grep -i '^set-cookie:' "$HDR_FILE" || true)"
fi

# ------------------------------------------------------------------ 3. Profile

section "3. Profile (/api/profile)"

if [ "$SELF_CONTAINED" = "1" ]; then
  req_auth "$COOKIE_JAR" GET "/api/profile"
  assert_error_code 404 "PROFILE_NOT_FOUND" "GET /api/profile before creation"

  LONG_STR="$(printf 'a%.0s' $(seq 1 201))"
  req_auth "$COOKIE_JAR" POST "/api/profile" \
    "{\"firstname\":\"$LONG_STR\",\"lastname\":\"Lovelace\",\"email\":\"\",\"cellphone\":\"\",\"phone\":\"\",\"gender\":\"\",\"address\":\"\",\"city\":\"\"}"
  assert_error_code 422 "VALIDATION_FAILED" "POST /api/profile rejects >200-char field"

  req_auth "$COOKIE_JAR" POST "/api/profile" \
    '{"firstname":"Ada","lastname":"Lovelace","email":"ada@example.com","cellphone":"+1 555 0100","phone":"","gender":"female","address":"12 St James Sq","city":"London"}'
  assert_status 204 "POST /api/profile creates profile"

  req_auth "$COOKIE_JAR" POST "/api/profile" \
    '{"firstname":"Ada","lastname":"Lovelace","email":"","cellphone":"","phone":"","gender":"","address":"","city":""}'
  assert_error_code 409 "PROFILE_ALREADY_EXISTS" "POST /api/profile duplicate returns 409"
fi

req_auth "$COOKIE_JAR" GET "/api/profile"
assert_status 200 "GET /api/profile"
assert_jq '.firstname and .lastname' "GET /api/profile returns ProfileDTO"

req_auth "$COOKIE_JAR" PUT "/api/profile" \
  '{"firstname":"Augusta","lastname":"King","email":"ada@example.com","cellphone":"+1 555 0199","phone":"","gender":"female","address":"12 St James Sq","city":"London"}'
assert_status 204 "PUT /api/profile updates profile"

req_auth "$COOKIE_JAR" GET "/api/profile"
assert_status 200 "GET /api/profile after PUT"
assert_jq '.firstname == "Augusta" and .lastname == "King"' "PUT /api/profile persisted changes"

# ------------------------------------------------------------------ 4. Preferences

section "4. Preferences (/api/preferences)"

req_auth "$COOKIE_JAR" GET "/api/preferences"
assert_status 200 "GET /api/preferences (default)"
assert_jq '.baseCurrency == "USD"' "default baseCurrency is USD"

req_auth "$COOKIE_JAR" PUT "/api/preferences" '{"baseCurrency":"usd"}'
assert_error_code 422 "VALIDATION_FAILED" "PUT /api/preferences rejects lowercase currency"

req_auth "$COOKIE_JAR" PUT "/api/preferences" '{"baseCurrency":"EUR"}'
assert_status 200 "PUT /api/preferences sets EUR"
assert_jq '.baseCurrency == "EUR"' "PUT /api/preferences returns EUR"

req_auth "$COOKIE_JAR" PATCH "/api/preferences" '{}'
assert_status 200 "PATCH /api/preferences empty keeps EUR"
assert_jq '.baseCurrency == "EUR"' "PATCH /api/preferences {} preserves baseCurrency"

req_auth "$COOKIE_JAR" PATCH "/api/preferences" '{"baseCurrency":"USD"}'
assert_status 200 "PATCH /api/preferences sets USD"
assert_jq '.baseCurrency == "USD"' "PATCH /api/preferences returns USD"

# ------------------------------------------------------------------ 5. Investor Profile & Gate

section "5. Investor Profile & Required Gate (/api/investor-profile)"

if [ "$SELF_CONTAINED" = "1" ]; then
  req_auth "$COOKIE_JAR" GET "/api/investor-profile"
  assert_error_code 404 "INVESTOR_PROFILE_NOT_FOUND" "GET /api/investor-profile before assessment"

  req_auth "$COOKIE_JAR" POST "/api/assets" \
    '{"kind":"asset","name":"Blocked","category":"cash","currency":"USD","notes":null,"value":100,"valuedAt":"2026-01-10"}'
  assert_error_code 403 "INVESTOR_PROFILE_REQUIRED" "POST /api/assets blocked without investor profile"

  req_auth "$COOKIE_JAR" POST "/api/expenses" \
    '{"date":"2026-01-10","amount":10,"currency":"USD","category":"groceries","description":null}'
  assert_error_code 403 "INVESTOR_PROFILE_REQUIRED" "POST /api/expenses blocked without investor profile"
fi

req_auth "$COOKIE_JAR" PUT "/api/investor-profile" \
  '{"capacity":{"timeHorizonYears":0,"emergencyFundMonths":6,"investableAmount":0,"monthlyContribution":-1,"currency":"us"},"tolerance":{"experienceLevel":"beginner","maxAcceptableLossPct":150,"marketDropReaction":"hold","esgPreference":false}}'
assert_error_code 422 "VALIDATION_FAILED" "PUT /api/investor-profile validates capacity.* and tolerance.*"
assert_jq '.errorDetails.fields["capacity.timeHorizonYears"] and .errorDetails.fields["tolerance.maxAcceptableLossPct"]' \
  "investor profile validation reports qualified field paths"

req_auth "$COOKIE_JAR" PUT "/api/investor-profile" \
  '{"capacity":{"timeHorizonYears":10,"emergencyFundMonths":6,"investableAmount":25000,"monthlyContribution":500,"currency":"USD"},"tolerance":{"experienceLevel":"intermediate","maxAcceptableLossPct":20,"marketDropReaction":"hold","esgPreference":true}}'
assert_status 200 "PUT /api/investor-profile scores and saves assessment"
assert_jq '.capacityScore == 76 and .toleranceScore == 60 and .riskScore == 60 and .riskTier == "growth" and .reviewRequired == false and .reviewDueAt' \
  "PUT /api/investor-profile computes scores, tier, and review status"
IP_CREATED_AT="$(jq -r '.createdAt' "$BODY_FILE")"

req_auth "$COOKIE_JAR" GET "/api/investor-profile"
assert_status 200 "GET /api/investor-profile"
assert_jq '.riskTier == "growth" and (.targetAllocation.equitiesPct + .targetAllocation.fixedIncomePct + .targetAllocation.alternativesPct + .targetAllocation.cashPct == 100)' \
  "GET /api/investor-profile returns allocation summing to 100"

# Retake keeps createdAt
req_auth "$COOKIE_JAR" PUT "/api/investor-profile" \
  '{"capacity":{"timeHorizonYears":15,"emergencyFundMonths":7,"investableAmount":50000,"monthlyContribution":1000,"currency":"USD"},"tolerance":{"experienceLevel":"advanced","maxAcceptableLossPct":35,"marketDropReaction":"buy_more","esgPreference":false}}'
assert_status 200 "PUT /api/investor-profile retake updates score"
assert_jq --arg c "$IP_CREATED_AT" '.riskScore == 100 and .riskTier == "aggressive" and .createdAt == $c' \
  "retake preserves createdAt and updates riskTier to aggressive"

# ------------------------------------------------------------------ 6. Assets & Debts

section "6. Assets & Debts (/api/assets)"

req_auth "$COOKIE_JAR" POST "/api/assets" \
  '{"kind":"liability","name":"Bad","category":"cash","currency":"USD","notes":null,"value":100,"valuedAt":"2026-01-10"}'
assert_error_code 422 "VALIDATION_FAILED" "POST /api/assets rejects asset category on liability"

req_auth "$COOKIE_JAR" POST "/api/assets" \
  '{"kind":"asset","name":"Checking","category":"bank_account","currency":"USD","notes":"Primary account","value":5000.00,"valuedAt":"2026-01-10"}'
assert_status 201 "POST /api/assets creates USD asset"
assert_jq '.id and .kind == "asset" and .currentValue == 5000 and .previousValue == null' "created asset shape"
ASSET_USD_ID="$(jq -r '.id' "$BODY_FILE")"

req_auth "$COOKIE_JAR" POST "/api/assets" \
  '{"kind":"asset","name":"Euro Savings","category":"cash","currency":"EUR","notes":null,"value":920.00,"valuedAt":"2026-01-10"}'
assert_status 201 "POST /api/assets creates EUR asset"
ASSET_EUR_ID="$(jq -r '.id' "$BODY_FILE")"

req_auth "$COOKIE_JAR" POST "/api/assets" \
  '{"kind":"asset","name":"Exotic Coin","category":"crypto","currency":"ZZZ","notes":null,"value":100.00,"valuedAt":"2026-01-10"}'
assert_status 201 "POST /api/assets creates unknown-FX asset (ZZZ)"
ASSET_ZZZ_ID="$(jq -r '.id' "$BODY_FILE")"

req_auth "$COOKIE_JAR" POST "/api/assets" \
  '{"kind":"liability","name":"Home Mortgage","category":"mortgage","currency":"USD","notes":"30y fixed","value":2000.00,"valuedAt":"2026-01-10"}'
assert_status 201 "POST /api/assets creates USD liability"
DEBT_ID="$(jq -r '.id' "$BODY_FILE")"

req_auth "$COOKIE_JAR" GET "/api/assets"
assert_status 200 "GET /api/assets"
assert_jq 'length >= 4' "GET /api/assets lists all holdings"

req_auth "$COOKIE_JAR" GET "/api/assets?kind=asset"
assert_status 200 "GET /api/assets?kind=asset"
assert_jq 'all(.[]; .kind == "asset") and length >= 3' "kind=asset filters to assets only"

req_auth "$COOKIE_JAR" GET "/api/assets?kind=liability"
assert_status 200 "GET /api/assets?kind=liability"
assert_jq 'all(.[]; .kind == "liability") and length >= 1' "kind=liability filters to liabilities only"

req_auth "$COOKIE_JAR" GET "/api/assets?kind=invalid"
assert_error_code 400 "INVALID_PATH_PARAMETER" "GET /api/assets?kind=invalid returns 400"

req_auth "$COOKIE_JAR" GET "/api/assets/${ASSET_USD_ID}"
assert_status 200 "GET /api/assets/{id}"
assert_jq --arg id "$ASSET_USD_ID" '.id == $id and .name == "Checking"' "GET /api/assets/{id} returns asset"

req_auth "$COOKIE_JAR" PUT "/api/assets/${ASSET_USD_ID}" \
  '{"name":"Main Checking","category":"bank_account","notes":"Updated note"}'
assert_status 200 "PUT /api/assets/{id}"
assert_jq '.name == "Main Checking" and .notes == "Updated note"' "PUT /api/assets/{id} updates fields"

req_auth "$COOKIE_JAR" PATCH "/api/assets/${ASSET_USD_ID}" '{"name":"Patched Checking"}'
assert_status 200 "PATCH /api/assets/{id} keeps omitted notes"
assert_jq '.name == "Patched Checking" and .notes == "Updated note"' "PATCH preserves notes when key absent"

req_auth "$COOKIE_JAR" PATCH "/api/assets/${ASSET_USD_ID}" '{"notes":null}'
assert_status 200 "PATCH /api/assets/{id} clears notes with null"
assert_jq '.name == "Patched Checking" and .notes == null' "PATCH clears notes when key is null"

# ------------------------------------------------------------------ 7. Valuations

section "7. Valuations (/api/assets/{id}/valuations & /api/valuations)"

req_auth "$COOKIE_JAR" GET "/api/assets/${ASSET_USD_ID}/valuations"
assert_status 200 "GET /api/assets/{id}/valuations"
assert_jq 'length == 1' "newly created asset has 1 valuation"
VAL_FIRST_ID="$(jq -r '.[0].id' "$BODY_FILE")"

req_auth "$COOKIE_JAR" DELETE "/api/assets/${ASSET_USD_ID}/valuations/${VAL_FIRST_ID}"
assert_error_code 409 "LAST_VALUATION" "DELETE last valuation returns 409 LAST_VALUATION"

req_auth "$COOKIE_JAR" POST "/api/assets/${ASSET_USD_ID}/valuations" \
  '{"value":5100.00,"valuedAt":"2026-01-10","note":"duplicate day"}'
assert_error_code 409 "VALUATION_ALREADY_EXISTS" "POST duplicate valuation date returns 409"

req_auth "$COOKIE_JAR" POST "/api/assets/${ASSET_USD_ID}/valuations" \
  '{"value":6000.00,"valuedAt":"2026-02-10","note":"Feb statement"}'
assert_status 201 "POST /api/assets/{id}/valuations"
assert_jq '.value == 6000 and .valuedAt == "2026-02-10" and .note == "Feb statement"' "created valuation fields"
VAL_SECOND_ID="$(jq -r '.id' "$BODY_FILE")"

req_auth "$COOKIE_JAR" GET "/api/assets/${ASSET_USD_ID}/valuations/${VAL_SECOND_ID}"
assert_status 200 "GET /api/assets/{id}/valuations/{valuationId}"
assert_jq --arg id "$VAL_SECOND_ID" '.id == $id and .value == 6000' "fetched single valuation"

req_auth "$COOKIE_JAR" PUT "/api/assets/${ASSET_USD_ID}/valuations/${VAL_SECOND_ID}" \
  '{"value":6200.50,"valuedAt":"2026-02-11","note":"Corrected"}'
assert_status 200 "PUT /api/assets/{id}/valuations/{valuationId}"
assert_jq '.value == 6200.5 and .valuedAt == "2026-02-11" and .note == "Corrected"' "PUT updated valuation"

req_auth "$COOKIE_JAR" PATCH "/api/assets/${ASSET_USD_ID}/valuations/${VAL_SECOND_ID}" '{"value":6500.00}'
assert_status 200 "PATCH /api/assets/{id}/valuations/{valuationId} keeps note"
assert_jq '.value == 6500 and .note == "Corrected"' "PATCH keeps omitted note"

req_auth "$COOKIE_JAR" PATCH "/api/assets/${ASSET_USD_ID}/valuations/${VAL_SECOND_ID}" '{"note":null}'
assert_status 200 "PATCH /api/assets/{id}/valuations/{valuationId} clears note"
assert_jq '.value == 6500 and .note == null' "PATCH clears note with null"

req_auth "$COOKIE_JAR" GET "/api/valuations"
assert_status 200 "GET /api/valuations (all valuations)"
assert_jq 'length >= 5' "GET /api/valuations returns valuations across holdings"

req_auth "$COOKIE_JAR" GET "/api/assets/${ASSET_USD_ID}"
assert_status 200 "GET /api/assets/{id} reflects updated valuation"
assert_jq '.currentValue == 6500 and .previousValue == 5000' "asset denormalized currentValue & previousValue"

# ------------------------------------------------------------------ 8. Expenses

section "8. Expenses (/api/expenses)"

req_auth "$COOKIE_JAR" POST "/api/expenses" \
  '{"date":"2026-02-01","amount":0,"currency":"USD","category":"groceries","description":null}'
assert_error_code 422 "VALIDATION_FAILED" "POST /api/expenses rejects amount=0"

req_auth "$COOKIE_JAR" POST "/api/expenses" \
  '{"date":"2026-02-01","amount":45.50,"currency":"USD","category":"groceries","description":"Weekly market"}'
assert_status 201 "POST /api/expenses creates expense #1"
EXP1_ID="$(jq -r '.id' "$BODY_FILE")"

req_auth "$COOKIE_JAR" POST "/api/expenses" \
  '{"date":"2026-02-15","amount":12.00,"currency":"USD","category":"dining","description":"Coffee"}'
assert_status 201 "POST /api/expenses creates expense #2"
EXP2_ID="$(jq -r '.id' "$BODY_FILE")"

req_auth "$COOKIE_JAR" GET "/api/expenses"
assert_status 200 "GET /api/expenses"
assert_jq 'length >= 2' "GET /api/expenses lists expenses"

req_auth "$COOKIE_JAR" GET "/api/expenses?from=2026-02-10&to=2026-02-20"
assert_status 200 "GET /api/expenses?from=&to="
assert_jq --arg id "$EXP2_ID" 'length == 1 and .[0].id == $id' "date range filters inclusively"

req_auth "$COOKIE_JAR" GET "/api/expenses/${EXP1_ID}"
assert_status 200 "GET /api/expenses/{id}"
assert_jq '.amount == 45.5 and .category == "groceries"' "GET /api/expenses/{id} returns expense"

req_auth "$COOKIE_JAR" PUT "/api/expenses/${EXP1_ID}" \
  '{"date":"2026-02-02","amount":50.00,"currency":"USD","category":"groceries","description":"Supermarket"}'
assert_status 200 "PUT /api/expenses/{id}"
assert_jq '.date == "2026-02-02" and .amount == 50 and .description == "Supermarket"' "PUT replaces expense"

req_auth "$COOKIE_JAR" PATCH "/api/expenses/${EXP1_ID}" '{"amount":55.25}'
assert_status 200 "PATCH /api/expenses/{id} keeps description"
assert_jq '.amount == 55.25 and .description == "Supermarket"' "PATCH preserves description"

req_auth "$COOKIE_JAR" PATCH "/api/expenses/${EXP1_ID}" '{"description":null}'
assert_status 200 "PATCH /api/expenses/{id} clears description"
assert_jq '.amount == 55.25 and .description == null' "PATCH clears description with null"

# ------------------------------------------------------------------ 9. FX & Net Worth

section "9. FX & Net Worth (/api/fx/rates, /api/net-worth)"

req_auth "$COOKIE_JAR" GET "/api/fx/rates"
assert_status 200 "GET /api/fx/rates (default USD)"
assert_jq '.base == "USD" and .rates.USD == 1 and (.rates | length) == 10' "FX default USD rates"

req_auth "$COOKIE_JAR" GET "/api/fx/rates?base=EUR"
assert_status 200 "GET /api/fx/rates?base=EUR"
assert_jq '.base == "EUR" and .rates.EUR == 1' "FX re-based to EUR"

req_auth "$COOKIE_JAR" GET "/api/fx/rates?base=ZZZ"
assert_status 200 "GET /api/fx/rates?base=ZZZ"
assert_jq '.base == "ZZZ" and (.rates | length) == 0' "unknown FX base returns empty rates"

req_auth "$COOKIE_JAR" GET "/api/net-worth"
assert_status 200 "GET /api/net-worth (default USD)"
# 6500 USD + (920 EUR / 0.92 = 1000 USD) = 7500 assets; 2000 liabilities; netWorth = 5500; ZZZ missing
assert_jq '.currency == "USD" and .totalAssets == 7500 and .totalLiabilities == 2000 and .netWorth == 5500 and .assetCount == 2 and .liabilityCount == 1 and .missingRates == ["ZZZ"] and (.history | length) == 2' \
  "GET /api/net-worth aggregates assets, liabilities, FX, history, and missingRates"

req_auth "$COOKIE_JAR" GET "/api/net-worth?currency=EUR"
assert_status 200 "GET /api/net-worth?currency=EUR"
assert_jq '.currency == "EUR" and .netWorth > 0 and .missingRates == ["ZZZ"]' "GET /api/net-worth converts to EUR"

# ------------------------------------------------------------------ 10. Owner Isolation & Expired Profile Gate

if [ "$SELF_CONTAINED" = "1" ]; then
  section "10. Owner Isolation (bob cannot read alice's data)"

  req POST "/api/auth/login" -c "$COOKIE_JAR_BOB" -H "Content-Type: application/json" \
    --data-raw "{\"username\":\"$BOB_USER\",\"password\":\"$BOB_PASS\"}"
  assert_status 200 "POST /api/auth/login as bob"

  req_auth "$COOKIE_JAR_BOB" GET "/api/assets/${ASSET_USD_ID}"
  assert_error_code 404 "ASSET_NOT_FOUND" "bob GET alice's asset -> 404"

  req_auth "$COOKIE_JAR_BOB" GET "/api/assets/${ASSET_USD_ID}/valuations"
  assert_error_code 404 "ASSET_NOT_FOUND" "bob GET alice's valuations -> 404"

  req_auth "$COOKIE_JAR_BOB" GET "/api/expenses/${EXP1_ID}"
  assert_error_code 404 "EXPENSE_NOT_FOUND" "bob GET alice's expense -> 404"

  req_auth "$COOKIE_JAR_BOB" GET "/api/profile"
  assert_error_code 404 "PROFILE_NOT_FOUND" "bob GET profile -> 404 (not alice's)"

  req_auth "$COOKIE_JAR_BOB" GET "/api/investor-profile"
  assert_error_code 404 "INVESTOR_PROFILE_NOT_FOUND" "bob GET investor-profile -> 404 (not alice's)"

  section "11. Expired Investor Profile Gate (403 INVESTOR_PROFILE_EXPIRED)"

  psql -X -q -v ON_ERROR_STOP=1 -h "$PGHOST" -p "$PGPORT" -U "$PGUSER" -d "$TEST_DB" \
    -c "UPDATE investor_profiles SET updated_at = now() - interval '400 days';"

  req_auth "$COOKIE_JAR" GET "/api/investor-profile"
  assert_status 200 "GET /api/investor-profile when expired"
  assert_jq '.reviewRequired == true' "expired investor profile sets reviewRequired=true"

  req_auth "$COOKIE_JAR" POST "/api/assets" \
    '{"kind":"asset","name":"New","category":"cash","currency":"USD","notes":null,"value":10,"valuedAt":"2026-02-01"}'
  assert_error_code 403 "INVESTOR_PROFILE_EXPIRED" "POST /api/assets blocked when expired"
  assert_jq '.errorDetails.reviewDueAt != null' "403 INVESTOR_PROFILE_EXPIRED includes reviewDueAt"

  req_auth "$COOKIE_JAR" PUT "/api/assets/${ASSET_USD_ID}" '{"name":"X","category":"bank_account","notes":null}'
  assert_error_code 403 "INVESTOR_PROFILE_EXPIRED" "PUT /api/assets/{id} blocked when expired"

  req_auth "$COOKIE_JAR" PATCH "/api/assets/${ASSET_USD_ID}" '{"name":"X"}'
  assert_error_code 403 "INVESTOR_PROFILE_EXPIRED" "PATCH /api/assets/{id} blocked when expired"

  req_auth "$COOKIE_JAR" POST "/api/assets/${ASSET_USD_ID}/valuations" '{"value":1,"valuedAt":"2026-03-01","note":null}'
  assert_error_code 403 "INVESTOR_PROFILE_EXPIRED" "POST valuation blocked when expired"

  req_auth "$COOKIE_JAR" PUT "/api/assets/${ASSET_USD_ID}/valuations/${VAL_SECOND_ID}" '{"value":1,"valuedAt":"2026-02-11","note":null}'
  assert_error_code 403 "INVESTOR_PROFILE_EXPIRED" "PUT valuation blocked when expired"

  req_auth "$COOKIE_JAR" PATCH "/api/assets/${ASSET_USD_ID}/valuations/${VAL_SECOND_ID}" '{"value":1}'
  assert_error_code 403 "INVESTOR_PROFILE_EXPIRED" "PATCH valuation blocked when expired"

  req_auth "$COOKIE_JAR" POST "/api/expenses" '{"date":"2026-02-01","amount":5,"currency":"USD","category":"other","description":null}'
  assert_error_code 403 "INVESTOR_PROFILE_EXPIRED" "POST /api/expenses blocked when expired"

  req_auth "$COOKIE_JAR" PUT "/api/expenses/${EXP1_ID}" '{"date":"2026-02-01","amount":5,"currency":"USD","category":"other","description":null}'
  assert_error_code 403 "INVESTOR_PROFILE_EXPIRED" "PUT /api/expenses/{id} blocked when expired"

  req_auth "$COOKIE_JAR" PATCH "/api/expenses/${EXP1_ID}" '{"amount":5}'
  assert_error_code 403 "INVESTOR_PROFILE_EXPIRED" "PATCH /api/expenses/{id} blocked when expired"
fi

# ------------------------------------------------------------------ 12. Deletes (allowed even when expired)

section "12. Deletes & Final Cleanup"

req_auth "$COOKIE_JAR" DELETE "/api/assets/${ASSET_USD_ID}/valuations/${VAL_SECOND_ID}"
assert_status 204 "DELETE /api/assets/{id}/valuations/{valuationId}"

req_auth "$COOKIE_JAR" GET "/api/assets/${ASSET_USD_ID}/valuations/${VAL_SECOND_ID}"
assert_error_code 404 "VALUATION_NOT_FOUND" "GET deleted valuation -> 404"

req_auth "$COOKIE_JAR" DELETE "/api/assets/${ASSET_USD_ID}"
assert_status 204 "DELETE /api/assets/{id} (USD asset)"

req_auth "$COOKIE_JAR" GET "/api/assets/${ASSET_USD_ID}"
assert_error_code 404 "ASSET_NOT_FOUND" "GET deleted asset -> 404"

req_auth "$COOKIE_JAR" DELETE "/api/assets/${ASSET_EUR_ID}"
assert_status 204 "DELETE /api/assets/{id} (EUR asset)"

req_auth "$COOKIE_JAR" DELETE "/api/assets/${ASSET_ZZZ_ID}"
assert_status 204 "DELETE /api/assets/{id} (ZZZ asset)"

req_auth "$COOKIE_JAR" DELETE "/api/assets/${DEBT_ID}"
assert_status 204 "DELETE /api/assets/{id} (liability)"

req_auth "$COOKIE_JAR" DELETE "/api/expenses/${EXP1_ID}"
assert_status 204 "DELETE /api/expenses/{id} (expense #1)"

req_auth "$COOKIE_JAR" GET "/api/expenses/${EXP1_ID}"
assert_error_code 404 "EXPENSE_NOT_FOUND" "GET deleted expense -> 404"

req_auth "$COOKIE_JAR" DELETE "/api/expenses/${EXP2_ID}"
assert_status 204 "DELETE /api/expenses/{id} (expense #2)"

req POST "/api/auth/logout" -b "$COOKIE_JAR" -c "$COOKIE_JAR"
assert_status 200 "POST /api/auth/logout final sign-out"

# ------------------------------------------------------------------ Summary

printf '\n%sSummary:%s %s%d passed%s, %s%d failed%s\n' \
  "$BOLD" "$RESET" \
  "$GREEN" "$PASS" "$RESET" \
  "$([ "$FAIL" -eq 0 ] && printf '%s' "$GREEN" || printf '%s' "$RED")" "$FAIL" "$RESET"

[ "$FAIL" -eq 0 ]
