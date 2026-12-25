package moneystack.budget.service

import moneystack.domain.*
import moneystack.budget.domain.*
import moneystack.platform.FxTable

/** What the reading services need: the wallets a user can see, their transactions, categories and rates. */
final case class Snapshot(wallets: List[Wallet], transactions: List[Transaction], categories: List[Category], fx: FxTable) {
  val walletsById: Map[WalletId, Wallet] = wallets.map(w => w.id -> w).toMap

  /** Income and spending entries in `currency`, optionally limited to some wallets. */
  def entries(currency: CurrencyCode, only: Option[List[WalletId]] = None): Either[BudgetError, List[Entry]] =
    Reports.entries(transactions.filter(t => only.forall(_.contains(t.walletId))), walletsById, fx, currency)
}
