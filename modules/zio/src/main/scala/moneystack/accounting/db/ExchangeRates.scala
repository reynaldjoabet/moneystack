package moneystack.accounting.db

import moneystack.domain.*
import moneystack.accounting.domain.*
import moneystack.accounting.db.Codecs.given

import com.augustnagro.magnum.*

import java.time.LocalDate

/** Daily rates into the ledger's base currency. */
object ExchangeRates {

  def upsert(r: FxRate)(using DbCon): Unit = {
    val _ = sql"""INSERT INTO exchange_rates (currency, rate_date, rate) VALUES ($r)
                  ON CONFLICT (currency, rate_date) DO UPDATE SET rate = EXCLUDED.rate""".update.run()
  }

  /** The most recent rate published on or before `date`. */
  def rateOn(currency: CurrencyCode, date: LocalDate)(using DbCon): Option[ExchangeRate] =
    sql"""SELECT rate FROM exchange_rates WHERE currency = $currency AND rate_date <= $date
          ORDER BY rate_date DESC LIMIT 1""".query[ExchangeRate].run().headOption

  def history(currency: CurrencyCode, limit: Int)(using DbCon): List[FxRate] =
    sql"""SELECT currency, rate_date, rate FROM exchange_rates WHERE currency = $currency
          ORDER BY rate_date DESC LIMIT $limit""".query[FxRate].run().toList
}
