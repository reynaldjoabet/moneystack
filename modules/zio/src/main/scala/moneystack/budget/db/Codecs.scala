package moneystack.budget.db

import moneystack.domain.*
import moneystack.budget.domain.*
import moneystack.platform.{CoreCodecs, FxQuote, JsonHelper}

import com.augustnagro.magnum.DbCodec
import com.augustnagro.magnum.pg.SqlArrayCodec
import io.circe.syntax.*
import io.circe.{Decoder, Encoder}

import java.time.{Instant, LocalDate}

/**
 * Magnum codecs for the budget tables. Rows are read by position, in the order of each class's fields; a
 * transaction and a budget are read without their splits and limits, which live in tables of their own.
 */
object Codecs {

  export CoreCodecs.given
  export com.augustnagro.magnum.pg.PgCodec.given

  given walletId: DbCodec[WalletId]                  = CoreCodecs.uuidOf(WalletId.assume, _.value)
  given categoryId: DbCodec[CategoryId]              = CoreCodecs.uuidOf(CategoryId.assume, _.value)
  given payeeId: DbCodec[PayeeId]                    = CoreCodecs.uuidOf(PayeeId.assume, _.value)
  given tagId: DbCodec[TagId]                        = CoreCodecs.uuidOf(TagId.assume, _.value)
  given transactionId: DbCodec[TransactionId]        = CoreCodecs.uuidOf(TransactionId.assume, _.value)
  given budgetId: DbCodec[BudgetId]                  = CoreCodecs.uuidOf(BudgetId.assume, _.value)
  given scheduleId: DbCodec[ScheduleId]              = CoreCodecs.uuidOf(ScheduleId.assume, _.value)
  given objectiveId: DbCodec[ObjectiveId]            = CoreCodecs.uuidOf(ObjectiveId.assume, _.value)
  given ruleId: DbCodec[RuleId]                      = CoreCodecs.uuidOf(RuleId.assume, _.value)
  given importId: DbCodec[ImportId]                  = CoreCodecs.uuidOf(ImportId.assume, _.value)
  given walletIds: SqlArrayCodec[WalletId]           = CoreCodecs.uuidArrayOf(WalletId.assume, _.value)
  given categoryIds: SqlArrayCodec[CategoryId]       = CoreCodecs.uuidArrayOf(CategoryId.assume, _.value)
  given tagIds: SqlArrayCodec[TagId]                 = CoreCodecs.uuidArrayOf(TagId.assume, _.value)
  given budgetIds: SqlArrayCodec[BudgetId]           = CoreCodecs.uuidArrayOf(BudgetId.assume, _.value)
  given transactionIds: SqlArrayCodec[TransactionId] = CoreCodecs.uuidArrayOf(TransactionId.assume, _.value)

  given walletKind: DbCodec[WalletKind]         = CoreCodecs.enumOf(WalletKind.parse, WalletKind.render)
  given categoryKind: DbCodec[CategoryKind]     = CoreCodecs.enumOf(CategoryKind.parse, CategoryKind.render)
  given txKind: DbCodec[TxKind]                 = CoreCodecs.enumOf(TxKind.parse, TxKind.render)
  given categorySource: DbCodec[CategorySource] = CoreCodecs.enumOf(CategorySource.parse, CategorySource.render)
  given recurrence: DbCodec[Recurrence]         = CoreCodecs.enumOf(Recurrence.parse, Recurrence.render)
  given scheduleKind: DbCodec[ScheduleKind]     = CoreCodecs.enumOf(ScheduleKind.parse, ScheduleKind.render)
  given frequency: DbCodec[Frequency]           = CoreCodecs.enumOf(Frequency.parse, Frequency.render)
  given objectiveKind: DbCodec[ObjectiveKind]   = CoreCodecs.enumOf(ObjectiveKind.parse, ObjectiveKind.render)

  given wallet: DbCodec[Wallet]               = DbCodec.derived
  given share: DbCodec[WalletShare]           = DbCodec.derived
  given category: DbCodec[Category]           = DbCodec.derived
  given payee: DbCodec[Payee]                 = DbCodec.derived
  given tag: DbCodec[Tag]                     = DbCodec.derived
  given split: DbCodec[Split]                 = DbCodec.derived
  given limit: DbCodec[CategoryLimit]         = DbCodec.derived
  given periodMark: DbCodec[BudgetPeriodMark] = DbCodec.derived
  given schedule: DbCodec[Schedule]           = DbCodec.derived
  given objective: DbCodec[Objective]         = DbCodec.derived
  given fxQuote: DbCodec[FxQuote]             = DbCodec.derived
  given importRecord: DbCodec[ImportRecord]   = DbCodec.derived

  /** JSON in a text column; a value that doesn't decode is a bug, as with the other checked codecs. */
  private def json[A: Encoder: Decoder]: DbCodec[A] =
    CoreCodecs.checked(DbCodec[String], JsonHelper.decode[A](_).left.map(_.getMessage), a => JsonHelper.print(a.asJson))

  given rule: DbCodec[Rule] = {
    import RuleJson.given
    given conditions: DbCodec[List[Condition]] = json
    given actions: DbCodec[List[Action]]       = json
    DbCodec.derived
  }

  /** A whole transaction as JSON text; queries cast it to and from `jsonb`. */
  val transactionJson: DbCodec[Transaction] = {
    import TrashJson.given
    json[Transaction]
  }

  given trashed: DbCodec[TrashedTransaction] = {
    given DbCodec[Transaction] = transactionJson
    DbCodec.derived
  }

  /** The columns of `budget.transactions`: a transaction without its splits. */
  final case class TransactionRow(
      id: TransactionId,
      ownerId: UserId,
      walletId: WalletId,
      kind: TxKind,
      amountMinor: Long,
      date: LocalDate,
      title: Title,
      note: Option[Body],
      categoryId: Option[CategoryId],
      categorySource: CategorySource,
      payeeId: Option[PayeeId],
      tags: List[TagId],
      toWalletId: Option[WalletId],
      toAmountMinor: Option[Long],
      refundOf: Option[TransactionId],
      objectiveId: Option[ObjectiveId],
      scheduleId: Option[ScheduleId],
      dueDate: Option[LocalDate],
      excludedBudgets: List[BudgetId],
      importKey: Option[String],
      createdBy: UserId,
      createdAt: Instant,
      excludeFromStats: Boolean,
      needsReview: Boolean,
      toImportKey: Option[String]
  ) derives DbCodec {
    def toTransaction(splits: List[Split]): Transaction =
      Transaction(
        id,
        ownerId,
        walletId,
        kind,
        amountMinor,
        date,
        title,
        note,
        categoryId,
        categorySource,
        payeeId,
        tags,
        splits,
        toWalletId,
        toAmountMinor,
        refundOf,
        objectiveId,
        scheduleId,
        dueDate,
        excludedBudgets,
        importKey,
        createdBy,
        createdAt,
        excludeFromStats,
        needsReview,
        toImportKey
      )
  }

  object TransactionRow {
    def of(t: Transaction): TransactionRow =
      TransactionRow(
        t.id,
        t.ownerId,
        t.walletId,
        t.kind,
        t.amountMinor,
        t.date,
        t.title,
        t.note,
        t.categoryId,
        t.categorySource,
        t.payeeId,
        t.tags,
        t.toWalletId,
        t.toAmountMinor,
        t.refundOf,
        t.objectiveId,
        t.scheduleId,
        t.dueDate,
        t.excludedBudgets,
        t.importKey,
        t.createdBy,
        t.createdAt,
        t.excludeFromStats,
        t.needsReview,
        t.toImportKey
      )
  }

  /** The columns of `budget.budgets`: a budget without its category limits. */
  final case class BudgetRow(
      id: BudgetId,
      ownerId: UserId,
      name: Title,
      amountMinor: Long,
      currency: CurrencyCode,
      recurrence: Recurrence,
      periodLength: Int,
      startDate: LocalDate,
      endDate: Option[LocalDate],
      walletIds: List[WalletId],
      categoryIds: List[CategoryId],
      excludedCategoryIds: List[CategoryId],
      income: Boolean,
      rollover: Boolean,
      pinned: Boolean,
      archived: Boolean,
      createdAt: Instant
  ) derives DbCodec {
    def toBudget(limits: List[CategoryLimit]): Budget =
      Budget(
        id,
        ownerId,
        name,
        amountMinor,
        currency,
        recurrence,
        periodLength,
        startDate,
        endDate,
        walletIds,
        categoryIds,
        excludedCategoryIds,
        income,
        rollover,
        limits,
        pinned,
        archived,
        createdAt
      )
  }

  object BudgetRow {
    def of(b: Budget): BudgetRow =
      BudgetRow(
        b.id,
        b.ownerId,
        b.name,
        b.amountMinor,
        b.currency,
        b.recurrence,
        b.periodLength,
        b.startDate,
        b.endDate,
        b.walletIds,
        b.categoryIds,
        b.excludedCategoryIds,
        b.income,
        b.rollover,
        b.pinned,
        b.archived,
        b.createdAt
      )
  }
}
