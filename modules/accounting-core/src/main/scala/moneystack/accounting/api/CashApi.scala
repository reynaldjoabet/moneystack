package moneystack.accounting.api

import moneystack.domain.*
import moneystack.accounting.domain.*
import java.time.LocalDate

/** The request and response shapes of money in and out, transfers and reconciliations, shared by the cats and ZIO apps. */
object CashApi {

  /**
   * Money into (or out of) `accountId`, a cash, bank or card account, against
   * `counterAccountId` (income for money in, expense for money out, or any
   * other non-money account). `currency` defaults to the money account's.
   */
  final case class NewMovement(
      accountId: AccountId,
      counterAccountId: AccountId,
      amountMinor: PriceMinor,
      date: LocalDate,
      currency: Option[CurrencyCode],
      exchangeRate: Option[ExchangeRate],
      contactId: Option[ContactId],
      reference: Option[JournalRef],
      memo: Option[Body]
  )

  /** Posted in the source account's currency; the destination must share it or be in base currency. */
  final case class NewTransfer(
      fromAccountId: AccountId,
      toAccountId: AccountId,
      amountMinor: PriceMinor,
      date: LocalDate,
      exchangeRate: Option[ExchangeRate],
      reference: Option[JournalRef],
      memo: Option[Body]
  )

  final case class NewReconciliation(accountId: AccountId, periodStart: LocalDate, periodEnd: LocalDate, closingMinor: Long)
}
