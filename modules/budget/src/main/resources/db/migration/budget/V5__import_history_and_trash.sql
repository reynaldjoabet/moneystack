-- Import history: each CSV import that added something, and the transactions it added, so it can be undone.
-- A transaction that leaves (deleted, or undone with its import) leaves its link too.
CREATE TABLE IF NOT EXISTS budget.imports (
    id          UUID PRIMARY KEY,
    owner_id    UUID        NOT NULL,
    wallet_id   UUID        NOT NULL REFERENCES budget.wallets(id) ON DELETE CASCADE,
    rows        INT         NOT NULL CHECK (rows >= 0),
    imported    INT         NOT NULL CHECK (imported >= 0),
    duplicates  INT         NOT NULL CHECK (duplicates >= 0),
    created_at  TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX IF NOT EXISTS imports_owner_idx ON budget.imports(owner_id, created_at DESC);
CREATE INDEX IF NOT EXISTS imports_wallet_id_fk_idx ON budget.imports(wallet_id);

CREATE TABLE IF NOT EXISTS budget.import_transactions (
    import_id       UUID NOT NULL REFERENCES budget.imports(id) ON DELETE CASCADE,
    transaction_id  UUID NOT NULL REFERENCES budget.transactions(id) ON DELETE CASCADE,
    PRIMARY KEY (import_id, transaction_id)
);

CREATE INDEX IF NOT EXISTS import_transactions_transaction_id_fk_idx ON budget.import_transactions(transaction_id);

-- Deleted transactions, kept whole (splits included) as JSON for 30 days so they can be restored.
CREATE TABLE IF NOT EXISTS budget.transaction_trash (
    id          UUID PRIMARY KEY,
    owner_id    UUID        NOT NULL,
    wallet_id   UUID        NOT NULL REFERENCES budget.wallets(id) ON DELETE CASCADE,
    deleted_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
    data        JSONB       NOT NULL
);

CREATE INDEX IF NOT EXISTS transaction_trash_owner_idx ON budget.transaction_trash(owner_id, deleted_at DESC);
CREATE INDEX IF NOT EXISTS transaction_trash_wallet_id_fk_idx ON budget.transaction_trash(wallet_id);
