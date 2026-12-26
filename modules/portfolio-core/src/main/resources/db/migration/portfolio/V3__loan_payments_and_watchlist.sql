-- Give up rather than queue behind a long query, which would make every later query on the table wait too.
SET LOCAL lock_timeout = '5s';

-- annuity: the same payment every month. fixed_principal: the same principal every month plus the interest due.
ALTER TABLE portfolio.liabilities
    ADD COLUMN IF NOT EXISTS repayment VARCHAR(16) NOT NULL DEFAULT 'annuity' CHECK (repayment IN ('annuity', 'fixed_principal'));

-- Payments as they were made. Only the principal lowers the balance.
CREATE TABLE IF NOT EXISTS portfolio.loan_payments (
    id            UUID PRIMARY KEY,
    liability_id  UUID           NOT NULL REFERENCES portfolio.liabilities(id) ON DELETE CASCADE,
    payment_date  DATE           NOT NULL,
    principal     NUMERIC(20, 6) NOT NULL CHECK (principal >= 0),
    interest      NUMERIC(20, 6) NOT NULL CHECK (interest >= 0),
    fees          NUMERIC(20, 6) NOT NULL CHECK (fees >= 0),
    created_at    TIMESTAMPTZ    NOT NULL,
    CHECK (principal + interest + fees > 0)
);

CREATE INDEX IF NOT EXISTS loan_payments_liability_idx ON portfolio.loan_payments(liability_id, payment_date);

-- Assets a user follows without holding them.
CREATE TABLE IF NOT EXISTS portfolio.watchlist (
    owner_id  UUID        NOT NULL,
    asset_id  UUID        NOT NULL REFERENCES portfolio.assets(id) ON DELETE CASCADE,
    added_at  TIMESTAMPTZ NOT NULL,
    PRIMARY KEY (owner_id, asset_id)
);

CREATE INDEX IF NOT EXISTS watchlist_asset_id_fk_idx ON portfolio.watchlist(asset_id);
