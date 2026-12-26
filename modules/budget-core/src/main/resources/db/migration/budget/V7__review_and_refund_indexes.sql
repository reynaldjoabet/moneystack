-- Built CONCURRENTLY, so outside a transaction (see the .conf). If a build fails, see the note in V2.

-- What waits for review: few rows of a large table.
CREATE INDEX CONCURRENTLY IF NOT EXISTS transactions_review_idx ON budget.transactions(wallet_id, tx_date DESC) WHERE needs_review;

-- The referencing side of the foreign key added in V6.
CREATE INDEX CONCURRENTLY IF NOT EXISTS transaction_splits_refund_of_fk_idx ON budget.transaction_splits(refund_of) WHERE refund_of IS NOT NULL;
