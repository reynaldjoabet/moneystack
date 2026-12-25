package moneystack.budget.api

import moneystack.domain.*
import moneystack.budget.domain.*

import java.time.LocalDate

/**
 * The response shapes of the insight routes that are not domain values, shared by the cats and ZIO apps.
 */
object InsightApi {

  /** `netWorthMinor` sums every wallet (credit cards and loans count as they stand, usually negative). */
  final case class Balances(asOf: LocalDate, currency: CurrencyCode, wallets: List[WalletBalance], netWorthMinor: Long)
}
