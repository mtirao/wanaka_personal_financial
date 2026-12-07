-- Additive migration for the NudgeFin behavioral nudges & savings goal feature.
-- Safe to run on an existing Supabase / PostgreSQL database.

ALTER TABLE expenses
    ADD COLUMN IF NOT EXISTS spent_time text
    CHECK (spent_time IS NULL OR spent_time ~ '^([01][0-9]|2[0-3]):[0-5][0-9]$');

CREATE TABLE IF NOT EXISTS nudge_goals (
    user_id               text           NOT NULL REFERENCES users (id) ON DELETE CASCADE,
    goal_name             text           NOT NULL CHECK (length(goal_name) BETWEEN 1 AND 80),
    target_amount         numeric(20, 2) NOT NULL CHECK (target_amount > 0),
    current_amount        numeric(20, 2) NOT NULL DEFAULT 0 CHECK (current_amount >= 0),
    rescued_cash_total    numeric(20, 2) NOT NULL DEFAULT 0 CHECK (rescued_cash_total >= 0),
    currency              text           NOT NULL CHECK (currency ~ '^[A-Z]{3}$'),
    target_categories     text           NOT NULL DEFAULT 'dining,shopping,entertainment',
    notifications_enabled boolean        NOT NULL DEFAULT true,
    created_at            timestamptz    NOT NULL,
    updated_at            timestamptz    NOT NULL,
    CONSTRAINT nudge_goals_pkey PRIMARY KEY (user_id)
);

CREATE TABLE IF NOT EXISTS nudges_log (
    id                  uuid           PRIMARY KEY,
    user_id             text           NOT NULL REFERENCES users (id) ON DELETE CASCADE,
    critical_day        text           NOT NULL CHECK (critical_day IN (
                            'Monday', 'Tuesday', 'Wednesday', 'Thursday',
                            'Friday', 'Saturday', 'Sunday'
                        )),
    critical_category   text           NOT NULL,
    critical_hour       integer        NOT NULL CHECK (critical_hour BETWEEN 0 AND 23),
    trigger_day         text           NOT NULL CHECK (trigger_day IN (
                            'Monday', 'Tuesday', 'Wednesday', 'Thursday',
                            'Friday', 'Saturday', 'Sunday'
                        )),
    trigger_hour        integer        NOT NULL CHECK (trigger_hour BETWEEN 0 AND 23),
    trigger_minute      integer        NOT NULL CHECK (trigger_minute BETWEEN 0 AND 59),
    vulnerability_score numeric(4, 2)  NOT NULL CHECK (vulnerability_score BETWEEN 0 AND 1),
    nudge_message       text           NOT NULL,
    estimated_saved     numeric(20, 2) NOT NULL CHECK (estimated_saved >= 0),
    currency            text           NOT NULL CHECK (currency ~ '^[A-Z]{3}$'),
    outcome             text           NOT NULL DEFAULT 'pending'
                                       CHECK (outcome IN ('pending', 'avoided', 'spent', 'dismissed')),
    actual_saved        numeric(20, 2) CHECK (actual_saved IS NULL OR actual_saved >= 0),
    created_at          timestamptz    NOT NULL,
    resolved_at         timestamptz
);
CREATE INDEX IF NOT EXISTS nudges_log_user_created_idx
    ON nudges_log (user_id, created_at DESC);
