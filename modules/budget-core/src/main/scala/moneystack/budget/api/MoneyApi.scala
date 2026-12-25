package moneystack.budget.api

import moneystack.domain.*
import moneystack.budget.domain.*

import java.time.LocalDate

/**
 * The request and response shapes of the money routes (wallets, catalogue, transactions, rules, CSV), shared by
 * the cats and ZIO apps so both speak the same JSON.
 */
object MoneyApi {

  final case class WalletView(wallet: Wallet, shared: Boolean)

  final case class NewWallet(name: Title, kind: WalletKind, currency: CurrencyCode, openingBalanceMinor: Option[Long])
  final case class NewCategory(name: Title, kind: CategoryKind, parentId: Option[CategoryId], colour: Option[String])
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
   * currencies.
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

  final case class Filter(
      wallet: Option[WalletId],
      category: Option[CategoryId],
      search: Option[String],
      from: LocalDate,
      to: LocalDate,
      limit: Int
  )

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
