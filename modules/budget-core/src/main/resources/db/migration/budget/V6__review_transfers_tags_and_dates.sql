-- Give up rather than queue behind a long query, which would make every later query on the table wait too.
SET LOCAL lock_timeout = '5s';

-- needs_review: nobody has looked at it yet (imported, or recorded by an automatic payment).
-- to_import_key: the import key of the receiving side of a transfer made from two imported transactions, so that
-- importing that wallet's statement again still recognises it.
ALTER TABLE budget.transactions
    ADD COLUMN IF NOT EXISTS needs_review  BOOLEAN NOT NULL DEFAULT false,
    ADD COLUMN IF NOT EXISTS to_import_key VARCHAR(64);

-- A split can carry tags of its own, and a split of income can give back one purchase (one refund, several purchases).
ALTER TABLE budget.transaction_splits
    ADD COLUMN IF NOT EXISTS tags      UUID[] NOT NULL DEFAULT '{}',
    ADD COLUMN IF NOT EXISTS refund_of UUID REFERENCES budget.transactions(id) ON DELETE SET NULL;

-- Tags that new transactions in the category start with.
ALTER TABLE budget.categories ADD COLUMN IF NOT EXISTS default_tags UUID[] NOT NULL DEFAULT '{}';

-- last_day_of_month: due on the month's last day, whatever its length.
-- moved_to: the next unpaid occurrence happens on this day instead; the ones after it stay where they are.
ALTER TABLE budget.schedules
    ADD COLUMN IF NOT EXISTS last_day_of_month BOOLEAN NOT NULL DEFAULT false
        CHECK (NOT last_day_of_month OR frequency IN ('monthly', 'yearly')),
    ADD COLUMN IF NOT EXISTS moved_to DATE;

-- Pairs the owner said are not one transfer, so they aren't suggested again.
CREATE TABLE IF NOT EXISTS budget.transfer_rejections (
    expense_id  UUID        NOT NULL REFERENCES budget.transactions(id) ON DELETE CASCADE,
    income_id   UUID        NOT NULL REFERENCES budget.transactions(id) ON DELETE CASCADE,
    owner_id    UUID        NOT NULL,
    created_at  TIMESTAMPTZ NOT NULL,
    PRIMARY KEY (expense_id, income_id)
);

CREATE INDEX IF NOT EXISTS transfer_rejections_income_id_fk_idx ON budget.transfer_rejections(income_id);
CREATE INDEX IF NOT EXISTS transfer_rejections_owner_idx ON budget.transfer_rejections(owner_id, created_at DESC);
