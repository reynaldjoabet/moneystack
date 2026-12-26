package moneystack.budget.domain

import moneystack.domain.*

import java.time.{Instant, LocalDate}

private[domain] trait Keyed[A] {
  def values: Array[A]
  def key(a: A): String
  def parse(s: String): Either[String, A] = values.find(key(_) == s.toLowerCase).toRight(s"unknown value: $s")
  def render(a: A): String                = key(a)
}

// ---------- Wallets ----------

enum WalletKind(val key: String) {
  case Cash       extends WalletKind("cash")
  case Checking   extends WalletKind("checking")
  case Savings    extends WalletKind("savings")
  case CreditCard extends WalletKind("credit_card")
  case Loan       extends WalletKind("loan")
  case Investment extends WalletKind("investment")
  case Other      extends WalletKind("other")
}
object WalletKind extends Keyed[WalletKind] { def key(a: WalletKind) = a.key }

/** A place money sits. Amounts are minor units of `currency`; credit cards and loans run negative. */
final case class Wallet(
    id: WalletId,
    ownerId: UserId,
    name: Title,
    kind: WalletKind,
    currency: CurrencyCode,
    openingBalanceMinor: Long,
    archived: Boolean,
    createdAt: Instant
)

/** Read-only access to a wallet for another user (household sharing). */
final case class WalletShare(walletId: WalletId, userId: UserId, createdAt: Instant)

// ---------- Categories, payees, tags ----------

enum CategoryKind(val key: String) {
  case Income  extends CategoryKind("income")
  case Expense extends CategoryKind("expense")
}
object CategoryKind extends Keyed[CategoryKind] { def key(a: CategoryKind) = a.key }

/**
 * One level of nesting: a subcategory's totals roll up into its parent. An archived category keeps its transactions
 * but takes no new ones. New transactions in the category start with `defaultTags`.
 */
final case class Category(
    id: CategoryId,
    ownerId: UserId,
    name: Title,
    kind: CategoryKind,
    parentId: Option[CategoryId],
    colour: Option[String],
    archived: Boolean,
    defaultTags: List[TagId] = Nil
)

/** A merchant or counterparty. Titles matching its name or an alias pick it up, and its default category with it. */
final case class Payee(id: PayeeId, ownerId: UserId, name: Title, aliases: List[String], defaultCategoryId: Option[CategoryId])

/** `targetPct` is the most of income its spending should take, for the tag analysis. */
final case class Tag(id: TagId, ownerId: UserId, name: Title, targetPct: Option[BigDecimal] = None)

// ---------- Transactions ----------

enum TxKind(val key: String) {
  case Income   extends TxKind("income")
  case Expense  extends TxKind("expense")
  case Transfer extends TxKind("transfer")
}
object TxKind extends Keyed[TxKind] { def key(a: TxKind) = a.key }

/** Who set a transaction's category, so rules never overwrite a person's choice. */
enum CategorySource(val key: String) {
  case Manual   extends CategorySource("manual")
  case Payee    extends CategorySource("payee")
  case Rule     extends CategorySource("rule")
  case Schedule extends CategorySource("schedule")
  case Unset    extends CategorySource("unset")
}
object CategorySource extends Keyed[CategorySource] { def key(a: CategorySource) = a.key }

/**
 * One part of a transaction. Its `tags` cover only this part; the transaction's own tags cover all of them. In a
 * split of income, `refundOf` makes the part the refund of that purchase, so one refund can cover several.
 */
final case class Split(
    categoryId: CategoryId,
    amountMinor: Long,
    note: Option[Body],
    tags: List[TagId] = Nil,
    refundOf: Option[TransactionId] = None
)

/**
 * Income or expense on a wallet, or a transfer from `walletId` to
 * `toWalletId` (`toAmountMinor` differs across currencies). `refundOf`
 * marks income that gives back an earlier expense; `objectiveId` counts the
 * money toward a goal or loan; `scheduleId`/`dueDate` tie it to a recurring
 * payment.
 */
final case class Transaction(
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
    splits: List[Split],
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
    /** Left out of reports and budgets, still counted in balances. */
    excludeFromStats: Boolean = false,
    /** Imported or paid automatically, and not looked at yet. */
    needsReview: Boolean = false,
    /** On a transfer, the import key of its receiving side, when that was imported too. */
    toImportKey: Option[String] = None
) {

  /** Its own tags and those of its splits. */
  def allTags: List[TagId] = (tags ++ splits.flatMap(_.tags)).distinct

  /** The purchases it gives money back for. */
  def refunded: List[TransactionId] = (refundOf.toList ++ splits.flatMap(_.refundOf)).distinct

  /** Without its links to purchases other than `known`, which then stay plain income. */
  def keepingRefundsOf(known: Set[TransactionId]): Transaction =
    copy(refundOf = refundOf.filter(known), splits = splits.map(s => s.copy(refundOf = s.refundOf.filter(known))))
}

/** A deleted transaction, restorable until it is [[TrashedTransaction.KeepDays]] days old. */
final case class TrashedTransaction(transaction: Transaction, deletedAt: Instant)
object TrashedTransaction {
  val KeepDays = 30
}

/** One CSV import into a wallet. `remaining` of the transactions it added are still there to undo. */
final case class ImportRecord(
    id: ImportId,
    walletId: WalletId,
    rows: Int,
    imported: Int,
    duplicates: Int,
    remaining: Int,
    createdAt: Instant
)

/** What a user set on one period of a budget, keyed by the period's first day. */
final case class BudgetPeriodMark(budgetId: BudgetId, periodStart: LocalDate, note: Option[String], rolloverReset: Boolean)

// ---------- Budgets ----------

enum Recurrence(val key: String) {
  case Daily   extends Recurrence("daily")
  case Weekly  extends Recurrence("weekly")
  case Monthly extends Recurrence("monthly")
  case Yearly  extends Recurrence("yearly")

  /** One fixed window from `startDate` to `endDate`. */
  case Custom extends Recurrence("custom")
}
object Recurrence extends Keyed[Recurrence] { def key(a: Recurrence) = a.key }

/**
 * A spending (or, with `income`, earning) target per period. Periods are
 * `periodLength` units of `recurrence` from `startDate`. Empty filters mean
 * all wallets / all categories of the right kind; a category filter takes
 * its subcategories with it. With `rollover`, the previous period's unspent
 * amount is added.
 */
final case class Budget(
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
    categoryLimits: List[CategoryLimit],
    pinned: Boolean,
    archived: Boolean,
    createdAt: Instant
)

final case class CategoryLimit(categoryId: CategoryId, amountMinor: Long)

// ---------- Schedules (upcoming, subscriptions, bills, instalments) ----------

enum ScheduleKind(val key: String) {
  case Subscription extends ScheduleKind("subscription")
  case Bill         extends ScheduleKind("bill")
  case Installment  extends ScheduleKind("installment")
  case Repetitive   extends ScheduleKind("repetitive")
}
object ScheduleKind extends Keyed[ScheduleKind] { def key(a: ScheduleKind) = a.key }

enum Frequency(val key: String) {
  case Daily   extends Frequency("daily")
  case Weekly  extends Frequency("weekly")
  case Monthly extends Frequency("monthly")
  case Yearly  extends Frequency("yearly")
}
object Frequency extends Keyed[Frequency] { def key(a: Frequency) = a.key }

/**
 * A recurring transaction. Occurrence n is due `n x interval` units after
 * `startDate` (monthly dates keep the start's day, clamped to short months).
 * It ends after `maxOccurrences` or `endDate`. `nextIndex` is the next unpaid
 * occurrence; `autoPay` records it automatically once due. With
 * `lastDayOfMonth` it is due on the last day of its month. `movedTo` is another
 * day for the next occurrence only; the ones after it stay where they are.
 */
final case class Schedule(
    id: ScheduleId,
    ownerId: UserId,
    kind: ScheduleKind,
    title: Title,
    walletId: WalletId,
    txKind: TxKind,
    amountMinor: Long,
    categoryId: Option[CategoryId],
    payeeId: Option[PayeeId],
    note: Option[Body],
    frequency: Frequency,
    interval: Int,
    startDate: LocalDate,
    endDate: Option[LocalDate],
    maxOccurrences: Option[Int],
    autoPay: Boolean,
    remindDaysBefore: Int,
    nextIndex: Int,
    active: Boolean,
    createdAt: Instant,
    lastDayOfMonth: Boolean = false,
    movedTo: Option[LocalDate] = None
) {

  /** As it is once the next occurrence is paid or skipped. */
  def advanced: Schedule = copy(nextIndex = nextIndex + 1, movedTo = None)
}

// ---------- Objectives ----------

enum ObjectiveKind(val key: String) {

  /** Saving toward a target: linked expenses/transfers add, linked income withdraws. */
  case Goal extends ObjectiveKind("goal")

  /** Money lent: linked expenses are lent out, linked income is repaid. */
  case Lent extends ObjectiveKind("lent")

  /** Money borrowed: linked income is received, linked expenses repay it. */
  case Borrowed extends ObjectiveKind("borrowed")
}
object ObjectiveKind extends Keyed[ObjectiveKind] { def key(a: ObjectiveKind) = a.key }

final case class Objective(
    id: ObjectiveId,
    ownerId: UserId,
    kind: ObjectiveKind,
    name: Title,
    targetMinor: Long,
    currency: CurrencyCode,
    dueDate: Option[LocalDate],
    counterparty: Option[Title],
    archived: Boolean,
    createdAt: Instant
)

// ---------- Errors ----------

sealed trait BudgetError
object BudgetError {
  final case class WalletNotFound(id: WalletId)                        extends BudgetError
  final case class CategoryNotFound(id: CategoryId)                    extends BudgetError
  final case class PayeeNotFound(id: PayeeId)                          extends BudgetError
  final case class TagNotFound(id: TagId)                              extends BudgetError
  final case class TransactionNotFound(id: TransactionId)              extends BudgetError
  final case class BudgetNotFound(id: BudgetId)                        extends BudgetError
  final case class ScheduleNotFound(id: ScheduleId)                    extends BudgetError
  final case class ObjectiveNotFound(id: ObjectiveId)                  extends BudgetError
  final case class RuleNotFound(id: RuleId)                            extends BudgetError
  final case class ReadOnlyWallet(id: WalletId)                        extends BudgetError
  final case class Invalid(reason: String)                             extends BudgetError
  final case class MissingFxRate(from: CurrencyCode, to: CurrencyCode) extends BudgetError
  final case class ScheduleFinished(id: ScheduleId)                    extends BudgetError
  final case class AlreadyRecorded(id: ScheduleId, due: LocalDate)     extends BudgetError
  final case class ImportFailed(errors: List[String])                  extends BudgetError
  final case class ImportNotFound(id: ImportId)                        extends BudgetError

  /** A trashed transaction can't come back: one with its id, import key or schedule occurrence is there now. */
  final case class RestoreBlocked(id: TransactionId) extends BudgetError
}
