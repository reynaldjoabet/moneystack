package moneystack.accounting.api

import moneystack.domain.*
import moneystack.accounting.domain.*
import java.nio.charset.StandardCharsets.UTF_8
import java.time.LocalDate
import java.util.UUID

/** The request and response shapes of the chart of accounts, journal drafts and the system accounts, shared by the cats and ZIO apps. */
object LedgerApi {

  final case class NewAccount(
      code: AccountCode,
      name: Title,
      accountType: AccountType,
      currency: Option[CurrencyCode],
      parentId: Option[AccountId]
  )

  /** `exchangeRate` overrides the stored daily rate; ignored for base-currency entries. */
  final case class Draft(
      date: LocalDate,
      reference: Option[JournalRef],
      memo: Option[Body],
      currency: CurrencyCode,
      exchangeRate: Option[ExchangeRate],
      lines: List[JournalLine]
  )

  /** Accounts created by [[LedgerService.bootstrap]]; ids are derived from the code so they're stable. */
  final case class SystemAccount(code: AccountCode, name: Title, accountType: AccountType) {
    val id: AccountId = AccountId.assume(UUID.nameUUIDFromBytes(s"moneystack.ledger.${code.value}".getBytes(UTF_8)))
  }

  object SystemAccounts {
    def acct(code: String, name: String, t: AccountType) =
      SystemAccount(AccountCode.applyUnsafe(code), Title.applyUnsafe(name), t)

    val Cash                 = acct("1000", "Cash", AccountType.Cash)
    val PaymentClearing      = acct("1010", "Cloudpayments clearing", AccountType.Bank)
    val Receivables          = acct("1100", "Accounts receivable", AccountType.AccountsReceivable)
    val InputTax             = acct("1150", "Input tax recoverable", AccountType.OtherCurrentAsset)
    val Inventory            = acct("1300", "Inventory", AccountType.Inventory)
    val Payables             = acct("2000", "Accounts payable", AccountType.AccountsPayable)
    val TaxPayable           = acct("2100", "Sales tax payable", AccountType.TaxPayable)
    val OwnersEquity         = acct("3000", "Owner's equity", AccountType.Equity)
    val OpeningBalanceEquity = acct("3900", "Opening balance equity", AccountType.Equity)
    val SubscriptionRevenue  = acct("4000", "Subscription revenue", AccountType.Income)
    val CourseRevenue        = acct("4100", "Course revenue", AccountType.Income)
    val Sales                = acct("4200", "Sales", AccountType.Income)
    val ProcessingFees       = acct("5000", "Payment processing fees", AccountType.CostOfSales)
    val InventoryAdjustments = acct("5100", "Inventory adjustments", AccountType.CostOfSales)
    val CostOfGoodsSold      = acct("5200", "Cost of goods sold", AccountType.CostOfSales)
    val GeneralExpenses      = acct("6000", "General & administrative", AccountType.Expense)
    val ExchangeGainLoss     = acct("7000", "Exchange gain or loss", AccountType.OtherExpense)

    val all: List[SystemAccount] = List(
      Cash,
      PaymentClearing,
      Receivables,
      InputTax,
      Inventory,
      Payables,
      TaxPayable,
      OwnersEquity,
      OpeningBalanceEquity,
      SubscriptionRevenue,
      CourseRevenue,
      Sales,
      ProcessingFees,
      InventoryAdjustments,
      CostOfGoodsSold,
      GeneralExpenses,
      ExchangeGainLoss
    )
  }
}
