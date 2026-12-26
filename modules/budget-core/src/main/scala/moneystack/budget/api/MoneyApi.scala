package moneystack.budget.api

import moneystack.domain.*
import moneystack.budget.domain.*
import moneystack.platform.FxTable

import cats.syntax.all.*

import java.time.{Instant, LocalDate}

/**
 * The request and response shapes of the money routes (wallets, catalogue, transactions, rules, CSV), shared by
 * the cats and ZIO apps so both speak the same JSON.
 */
object MoneyApi {

  final case class WalletView(wallet: Wallet, shared: Boolean)

  final case class NewWallet(name: Title, kind: WalletKind, currency: CurrencyCode, openingBalanceMinor: Option[Long])
  final case class NewCategory(
      name: Title,
      kind: CategoryKind,
      parentId: Option[CategoryId],
      colour: Option[String],
      defaultTags: Option[List[TagId]] = None
  )
  final case class NewPayee(name: Title, aliases: Option[List[String]], defaultCategoryId: Option[CategoryId])
  final case class NewRule(
      name: Title,
      position: Option[Int],
      matchAll: Option[Boolean],
      conditions: List[Condition],
      actions: List[Action]
  )

  /**
   * Without `categoryId` an expense or income is categorised by its payee's
   * default, then by rules. `toAmountMinor` is needed for transfers between
   * currencies. A new transaction without `tags` starts with its category's
   * default tags. To refund several purchases at once, split the income and
   * give each split the purchase it refunds.
   */
  final case class NewTransaction(
      walletId: WalletId,
      kind: TxKind,
      amountMinor: Long,
      date: LocalDate,
      title: Title,
      note: Option[Body],
      categoryId: Option[CategoryId],
      payeeId: Option[PayeeId],
      tags: Option[List[TagId]],
      splits: Option[List[Split]],
      toWalletId: Option[WalletId],
      toAmountMinor: Option[Long],
      refundOf: Option[TransactionId],
      objectiveId: Option[ObjectiveId],
      excludedBudgets: Option[List[BudgetId]],
      /** Left out of reports and budgets. On an update, left as it was when absent. */
      excludeFromStats: Option[Boolean] = None
  )

  /** How many transactions one bulk change may touch. */
  val MaxBulk = 1000

  /** How many pairs may be linked or rejected at once. */
  val MaxPairs = 200

  /**
   * `search` finds text in the title or note, or an exact amount (`12.50`, `$1,234.56`). `minAmountMinor` and
   * `maxAmountMinor` are compared in `currency`, or in each wallet's own when it is absent. A transaction needs one
   * of `tags`, if there are any, and none of `excludedTags`; tags on its splits count.
   */
  final case class Filter(
      wallet: Option[WalletId],
      category: Option[CategoryId],
      search: Option[String],
      from: LocalDate,
      to: LocalDate,
      limit: Int,
      tags: List[TagId] = Nil,
      excludedTags: List[TagId] = Nil,
      minAmountMinor: Option[Long] = None,
      maxAmountMinor: Option[Long] = None,
      currency: Option[CurrencyCode] = None
  ) {

    /** Those of `txs` it lets through, newest first, at most `limit`. */
    def select(txs: List[Transaction], wallets: Map[WalletId, Wallet], fx: FxTable): Either[BudgetError, List[Transaction]] = {
      val text        = search.map(_.trim.toLowerCase).filter(_.nonEmpty)
      val searchMinor = text.flatMap(BudgetCsv.amount).map(_.abs * 100)

      def found(t: Transaction) = text.forall(q =>
        t.title.toLowerCase.contains(q) || t.note.exists(_.toLowerCase.contains(q)) ||
          searchMinor.exists(a => (t.amountMinor :: t.toAmountMinor.toList).exists(m => a == BigDecimal(m)))
      )
      def tagged(t: Transaction) = {
        val has = t.allTags
        (tags.isEmpty || has.exists(tags.contains)) && !has.exists(excludedTags.contains)
      }
      def inRange(t: Transaction): Either[BudgetError, Boolean] =
        if (minAmountMinor.isEmpty && maxAmountMinor.isEmpty) Right(true)
        else {
          val own = wallets.get(t.walletId).map(_.currency)
          (own, currency).mapN((from, to) => Reports.convert(fx, t.amountMinor, from, to, t.date)).getOrElse(Right(t.amountMinor))
            .map(a => minAmountMinor.forall(a >= _) && maxAmountMinor.forall(a <= _))
        }
      txs.filter(t => category.forall(c => t.categoryId.contains(c) || t.splits.exists(_.categoryId == c)) && tagged(t) && found(t))
        .filterA(inRange).map(_.sortBy(t => (t.date, t.createdAt)).reverse.take(limit))
    }
  }

  final case class DefaultTags(category: Category, updated: Int)

  /** A transaction nobody has looked at yet, and what is worth checking about it. */
  final case class ReviewItem(transaction: Transaction, missingCategory: Boolean, transfer: Option[TransferMatch])

  /** `waiting` counts everything that waits for review, also what `items` leaves out. */
  final case class Review(waiting: Int, items: List[ReviewItem])

  final case class TransferPair(expenseId: TransactionId, incomeId: TransactionId)

  /** A pair its owner said is not one transfer. */
  final case class RejectedTransfer(expense: Transaction, income: Transaction, rejectedAt: Instant)

  /** The most rejected pairs listed, and taken into account when suggesting. */
  val MaxRejectedListed = 500
  val MaxRejectedKept   = 10000

  /** `skipped` counts the pairs that can't be one transfer, or no longer can. */
  final case class LinkedTransfers(linked: Int, skipped: Int)

  /** What a bulk change to transfers did, or with `applied` false would do; `skipped` counts the rest by reason. */
  final case class BulkTransfer(converted: Int, skipped: Map[String, Int], applied: Boolean)

  final case class RuleRun(matched: Int, changed: Int, applied: Boolean, transactions: List[Transaction])

  /** `importId` names the import in the history, to undo it; a dry run, or one that added nothing, has none. */
  final case class ImportReport(
      rows: Int,
      imported: Int,
      duplicates: Int,
      createdCategories: List[String],
      errors: List[String],
      importId: Option[ImportId] = None
  )

  /** Starter categories, after Cashew's and Expense Manager's defaults. */
  val DefaultCategories: List[(String, CategoryKind)] =
    List(
      "Groceries",
      "Dining",
      "Transport",
      "Shopping",
      "Bills & Utilities",
      "Housing",
      "Entertainment",
      "Health",
      "Travel",
      "Education",
      "Gifts",
      "Subscriptions",
      "Personal care",
      "Fees"
    ).map(_ -> CategoryKind.Expense) ++
      List("Salary", "Business", "Investments", "Gifts received", "Refunds", "Other income").map(_ -> CategoryKind.Income)
}
