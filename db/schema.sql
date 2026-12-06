-- wanaka_personal_financial schema. Apply with:
--   createdb wanaka_personal_financial && psql -d wanaka_personal_financial -f db/schema.sql
-- Every user-owned row references users (id); deleting a user deletes their data.

CREATE TABLE IF NOT EXISTS users (
    id             text        PRIMARY KEY,
    username       text        NOT NULL CHECK (length(username) BETWEEN 1 AND 120),
    password_hash  text        NOT NULL,              -- bcrypt ($2a$/$2b$)
    status         text        NOT NULL DEFAULT 'enabled' CHECK (status IN ('enabled', 'disabled')),
    created_at     timestamptz NOT NULL
);
-- Sign-in is case-insensitive on the username (an email or a plain name).
CREATE UNIQUE INDEX IF NOT EXISTS users_username_key ON users (lower(username));

-- Server-side sessions. The browser holds the random token in the httpOnly
-- wanaka_session cookie; only its SHA-256 is stored here.
CREATE TABLE IF NOT EXISTS sessions (
    token_hash  text        PRIMARY KEY,
    user_id     text        NOT NULL REFERENCES users (id) ON DELETE CASCADE,
    created_at  timestamptz NOT NULL,
    expires_at  timestamptz NOT NULL
);
CREATE INDEX IF NOT EXISTS sessions_user_id_idx ON sessions (user_id);
CREATE INDEX IF NOT EXISTS sessions_expires_at_idx ON sessions (expires_at);

-- At most one profile per user; empty string = not set.
CREATE TABLE IF NOT EXISTS profiles (
    user_id     text PRIMARY KEY REFERENCES users (id) ON DELETE CASCADE,
    first_name  text NOT NULL,
    last_name   text NOT NULL,
    email       text NOT NULL,
    cell_phone  text NOT NULL,
    phone       text NOT NULL,
    gender      text NOT NULL,
    address     text NOT NULL,
    city        text NOT NULL
);

CREATE TABLE IF NOT EXISTS assets (
    id          uuid PRIMARY KEY,
    user_id     text        NOT NULL REFERENCES users (id) ON DELETE CASCADE,
    kind        text        NOT NULL CHECK (kind IN ('asset', 'liability')),
    name        text        NOT NULL CHECK (length(name) BETWEEN 1 AND 80),
    category    text        NOT NULL,
    currency    text        NOT NULL CHECK (currency ~ '^[A-Z]{3}$'),
    notes       text,
    created_at  timestamptz NOT NULL,
    updated_at  timestamptz NOT NULL
);
CREATE INDEX IF NOT EXISTS assets_user_id_idx ON assets (user_id);

-- Value (assets) or balance owed (liabilities) on a date; one per asset per date.
CREATE TABLE IF NOT EXISTS valuations (
    id          uuid PRIMARY KEY,
    asset_id    uuid           NOT NULL REFERENCES assets (id) ON DELETE CASCADE,
    value       numeric(20, 2) NOT NULL CHECK (value >= 0),
    valued_at   date           NOT NULL,
    note        text,
    created_at  timestamptz    NOT NULL,
    CONSTRAINT valuations_asset_date_key UNIQUE (asset_id, valued_at)
);

CREATE TABLE IF NOT EXISTS expenses (
    id          uuid PRIMARY KEY,
    user_id     text           NOT NULL REFERENCES users (id) ON DELETE CASCADE,
    date        date           NOT NULL,
    amount      numeric(20, 2) NOT NULL CHECK (amount > 0),
    currency    text           NOT NULL CHECK (currency ~ '^[A-Z]{3}$'),
    category    text           NOT NULL,
    description text,
    created_at  timestamptz    NOT NULL,
    updated_at  timestamptz    NOT NULL
);
CREATE INDEX IF NOT EXISTS expenses_user_date_idx ON expenses (user_id, date DESC);

-- One row per user who saved preferences; others get the defaults (USD).
CREATE TABLE IF NOT EXISTS preferences (
    user_id       text        NOT NULL REFERENCES users (id) ON DELETE CASCADE,
    base_currency text        NOT NULL CHECK (base_currency ~ '^[A-Z]{3}$'),
    updated_at    timestamptz NOT NULL,
    CONSTRAINT preferences_pkey PRIMARY KEY (user_id)  -- named: PreferenceRepo upserts on it
);

-- Investor profile (risk assessment), at most one per user; replaced by each new
-- assessment. Inputs are the user's answers; scores, tier and target allocation
-- are what the scoring (InvestorScoring.evaluate) produced from them.
CREATE TABLE IF NOT EXISTS investor_profiles (
    user_id                 text           PRIMARY KEY REFERENCES users (id) ON DELETE CASCADE,
    -- financial capacity
    time_horizon_years      integer        NOT NULL CHECK (time_horizon_years BETWEEN 1 AND 60),
    emergency_fund_months   integer        NOT NULL CHECK (emergency_fund_months BETWEEN 0 AND 120),
    investable_amount       numeric(20, 2) NOT NULL CHECK (investable_amount > 0),
    monthly_contribution    numeric(20, 2) NOT NULL CHECK (monthly_contribution >= 0),
    currency                text           NOT NULL CHECK (currency ~ '^[A-Z]{3}$'),
    -- risk tolerance
    experience_level        text           NOT NULL CHECK (experience_level IN ('beginner', 'intermediate', 'advanced')),
    max_acceptable_loss_pct integer        NOT NULL CHECK (max_acceptable_loss_pct BETWEEN 0 AND 100),
    market_drop_reaction    text           NOT NULL CHECK (market_drop_reaction IN ('sell_everything', 'sell_some', 'hold', 'buy_more')),
    esg_preference          boolean        NOT NULL,
    -- result
    capacity_score          integer        NOT NULL CHECK (capacity_score BETWEEN 0 AND 100),
    tolerance_score         integer        NOT NULL CHECK (tolerance_score BETWEEN 0 AND 100),
    risk_score              integer        NOT NULL CHECK (risk_score BETWEEN 0 AND 100),
    risk_tier               text           NOT NULL CHECK (risk_tier IN ('conservative', 'moderate', 'balanced', 'growth', 'aggressive')),
    equities_pct            integer        NOT NULL CHECK (equities_pct >= 0),
    fixed_income_pct        integer        NOT NULL CHECK (fixed_income_pct >= 0),
    alternatives_pct        integer        NOT NULL CHECK (alternatives_pct >= 0),
    cash_pct                integer        NOT NULL CHECK (cash_pct >= 0),
    created_at              timestamptz    NOT NULL,
    updated_at              timestamptz    NOT NULL,
    CONSTRAINT investor_profiles_allocation_sum CHECK (equities_pct + fixed_income_pct + alternatives_pct + cash_pct = 100)
);
