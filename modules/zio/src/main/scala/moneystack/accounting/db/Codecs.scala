package moneystack.accounting.db

import moneystack.domain.*
import moneystack.accounting.domain.*
import moneystack.platform.CoreCodecs

import com.augustnagro.magnum.DbCodec
import com.augustnagro.magnum.pg.SqlArrayCodec

import java.time.{Instant, LocalDate}

/**
 * Magnum codecs for the accounting tables. Rows are read by position, in the order of each class's fields; a bank
 * rule is read without its conditions, which live in a table of their own.
 */
object Codecs {

  export CoreCodecs.given
  export com.augustnagro.magnum.pg.PgCodec.given

  // ---- identifiers ----
  given accountId: DbCodec[AccountId]                        = CoreCodecs.uuidOf(AccountId.assume, _.value)
  given journalEntryId: DbCodec[JournalEntryId]              = CoreCodecs.uuidOf(JournalEntryId.assume, _.value)
  given journalEntryIds: SqlArrayCodec[JournalEntryId]       = CoreCodecs.uuidArrayOf(JournalEntryId.assume, _.value)
  given contactId: DbCodec[ContactId]                        = CoreCodecs.uuidOf(ContactId.assume, _.value)
  given taxRateId: DbCodec[TaxRateId]                        = CoreCodecs.uuidOf(TaxRateId.assume, _.value)
  given itemId: DbCodec[ItemId]                              = CoreCodecs.uuidOf(ItemId.assume, _.value)
  given itemIds: SqlArrayCodec[ItemId]                       = CoreCodecs.uuidArrayOf(ItemId.assume, _.value)
  given adjustmentId: DbCodec[AdjustmentId]                  = CoreCodecs.uuidOf(AdjustmentId.assume, _.value)
  given documentId: DbCodec[DocumentId]                      = CoreCodecs.uuidOf(DocumentId.assume, _.value)
  given settlementId: DbCodec[SettlementId]                  = CoreCodecs.uuidOf(SettlementId.assume, _.value)
  given bankTransactionId: DbCodec[BankTransactionId]        = CoreCodecs.uuidOf(BankTransactionId.assume, _.value)
  given bankTransactionIds: SqlArrayCodec[BankTransactionId] = CoreCodecs.uuidArrayOf(BankTransactionId.assume, _.value)
  given bankRuleId: DbCodec[BankRuleId]                      = CoreCodecs.uuidOf(BankRuleId.assume, _.value)
  given draftId: DbCodec[DraftId]                            = CoreCodecs.uuidOf(DraftId.assume, _.value)
  given recurringId: DbCodec[RecurringId]                    = CoreCodecs.uuidOf(RecurringId.assume, _.value)
  given reconciliationId: DbCodec[ReconciliationId]          = CoreCodecs.uuidOf(ReconciliationId.assume, _.value)

  // ---- accounting scalars ----
  given accountCode: DbCodec[AccountCode]   = CoreCodecs.checked(DbCodec[String], AccountCode.either, _.value)
  given journalRef: DbCodec[JournalRef]     = CoreCodecs.checked(DbCodec[String], JournalRef.either, identity)
  given taxCode: DbCodec[TaxCode]           = CoreCodecs.checked(DbCodec[String], TaxCode.either, _.value)
  given sku: DbCodec[Sku]                   = CoreCodecs.checked(DbCodec[String], Sku.either, _.value)
  given exchangeRate: DbCodec[ExchangeRate] = CoreCodecs.checked(DbCodec[BigDecimal], ExchangeRate.positive, _.value)

  // ---- enums ----
  given accountType: DbCodec[AccountType]          = CoreCodecs.enumOf(AccountType.parse, AccountType.render)
  given side: DbCodec[Side]                        = CoreCodecs.enumOf(Side.parse, Side.render)
  given journalSource: DbCodec[JournalSource]      = CoreCodecs.enumOf(JournalSource.parse, JournalSource.render)
  given contactKind: DbCodec[ContactKind]          = CoreCodecs.enumOf(ContactKind.parse, ContactKind.render)
  given itemKind: DbCodec[ItemKind]                = CoreCodecs.enumOf(ItemKind.parse, ItemKind.render)
  given documentKind: DbCodec[DocumentKind]        = CoreCodecs.enumOf(DocumentKind.parse, DocumentKind.render)
  given bankTxStatus: DbCodec[BankTxStatus]        = CoreCodecs.enumOf(BankTxStatus.parse, BankTxStatus.render)
  given ruleApplyTo: DbCodec[RuleApplyTo]          = CoreCodecs.enumOf(RuleApplyTo.parse, RuleApplyTo.render)
  given conjunction: DbCodec[Conjunction]          = CoreCodecs.enumOf(Conjunction.parse, Conjunction.render)
  given ruleField: DbCodec[RuleField]              = CoreCodecs.enumOf(RuleField.parse, RuleField.render)
  given ruleOperator: DbCodec[RuleOperator]        = CoreCodecs.enumOf(RuleOperator.parse, RuleOperator.render)
  given eventKind: DbCodec[DocumentEventKind]      = CoreCodecs.enumOf(DocumentEventKind.parse, DocumentEventKind.render)
  given every: DbCodec[Every]                      = CoreCodecs.enumOf(Every.parse, Every.render)
  given reconStatus: DbCodec[ReconciliationStatus] = CoreCodecs.enumOf(ReconciliationStatus.parse, ReconciliationStatus.render)

  // ---- rows ----
  given account: DbCodec[Account]                         = DbCodec.derived
  given journalHeader: DbCodec[JournalHeader]             = DbCodec.derived
  given postedLine: DbCodec[PostedLine]                   = DbCodec.derived
  given fxRate: DbCodec[FxRate]                           = DbCodec.derived
  given accountTotals: DbCodec[AccountTotals]             = DbCodec.derived
  given ledgerRow: DbCodec[LedgerRow]                     = DbCodec.derived
  given ledgerLock: DbCodec[LedgerLock]                   = DbCodec.derived
  given contact: DbCodec[Contact]                         = DbCodec.derived
  given taxRate: DbCodec[TaxRate]                         = DbCodec.derived
  given item: DbCodec[Item]                               = DbCodec.derived
  given stock: DbCodec[Stock]                             = DbCodec.derived
  given inventoryMove: DbCodec[InventoryMove]             = DbCodec.derived
  given inventoryAdjustment: DbCodec[InventoryAdjustment] = DbCodec.derived
  given document: DbCodec[Document]                       = DbCodec.derived
  given documentLine: DbCodec[DocumentLine]               = DbCodec.derived
  given settlement: DbCodec[Settlement]                   = DbCodec.derived
  given allocation: DbCodec[Allocation]                   = DbCodec.derived
  given openItem: DbCodec[OpenItem]                       = DbCodec.derived
  given taxActivity: DbCodec[TaxActivity]                 = DbCodec.derived
  given bankTransaction: DbCodec[BankTransaction]         = DbCodec.derived
  given ruleCondition: DbCodec[RuleCondition]             = DbCodec.derived
  given draft: DbCodec[Draft]                             = DbCodec.derived
  given documentEvent: DbCodec[DocumentEvent]             = DbCodec.derived
  given recurring: DbCodec[Recurring]                     = DbCodec.derived
  given reconciliation: DbCodec[Reconciliation]           = DbCodec.derived

  /** The single `ledger_lock` row, whose columns are all NULL while the books are open. */
  final case class LockRow(
      lockThrough: Option[LocalDate],
      unlockFrom: Option[LocalDate],
      unlockTo: Option[LocalDate],
      reason: Option[Body],
      updatedBy: Option[UserId],
      updatedAt: Option[Instant]
  ) derives DbCodec {
    def toLock: Option[LedgerLock] =
      for {
        through <- lockThrough
        why     <- reason
        by      <- updatedBy
        at      <- updatedAt
      } yield LedgerLock(through, unlockFrom, unlockTo, why, by, at)
  }

  /** A bank rule as stored: its conditions are in `bank_rule_conditions`. */
  final case class RuleRow(
      id: BankRuleId,
      name: Title,
      priority: Int,
      applyTo: RuleApplyTo,
      conjunction: Conjunction,
      accountId: AccountId,
      contactId: Option[ContactId],
      autoCategorize: Boolean,
      active: Boolean,
      createdAt: Instant
  ) derives DbCodec {
    def toRule(conditions: List[RuleCondition]): BankRule =
      BankRule(id, name, priority, applyTo, conjunction, conditions, accountId, contactId, autoCategorize, active, createdAt)
  }

  object RuleRow {
    def of(r: BankRule): RuleRow =
      RuleRow(r.id, r.name, r.priority, r.applyTo, r.conjunction, r.accountId, r.contactId, r.autoCategorize, r.active, r.createdAt)
  }
}
