package moneystack.accounting.service

import moneystack.domain.*
import moneystack.accounting.domain.*
import moneystack.accounting.db.{ExchangeRates, Journals, LedgerAccounts}

import com.augustnagro.magnum.{DbCon, DbTx}

import java.time.{Instant, LocalDate}
import java.util.UUID

/**
 * Journal posting shared by the services that write entries as part of a larger transaction (documents, settlements,
 * inventory, bank feed). Every step runs inside the caller's transaction and answers a `Left` to roll it back.
 */
final class Posting(val baseCurrency: CurrencyCode) {

  def chart(using DbCon): Map[AccountId, Account] = LedgerAccounts.list.map(a => a.id -> a).toMap

  /** Base currency is always 1; otherwise an explicit rate wins over the stored daily rate. */
  def rate(currency: CurrencyCode, explicit: Option[ExchangeRate], date: LocalDate)(using DbCon): Either[LedgerError, ExchangeRate] =
    if (currency == baseCurrency) Right(ExchangeRate.One)
    else explicit.orElse(ExchangeRates.rateOn(currency, date)).toRight(LedgerError.MissingExchangeRate(currency, date))

  /** A header with a new id, written at `now`. */
  def header(
      date: LocalDate,
      reference: Option[JournalRef],
      memo: Option[Body],
      currency: CurrencyCode,
      rate: ExchangeRate,
      source: JournalSource,
      sourceId: Option[UUID],
      by: Option[UserId],
      now: Instant
  ): JournalHeader =
    JournalHeader(JournalEntryId.assume(UUID.randomUUID()), date, reference, memo, currency, rate, source, sourceId, by, now)

  /** Validates and posts; anything but a fresh posting is an error. */
  def post(header: JournalHeader, lines: List[JournalLine], chart: Map[AccountId, Account], allowInactive: Boolean = false)(using
      DbTx
  ): Either[LedgerError, JournalEntry] =
    Ledger.entry(header, lines, baseCurrency, chart, allowInactive).flatMap { entry =>
      Journals.post(entry) match {
        case Journals.Outcome.Posted(e)           => Right(e)
        case Journals.Outcome.Locked(l)           => Left(LedgerError.PeriodLocked(header.date, l.lockThrough))
        case Journals.Outcome.Duplicate(existing) =>
          val sid = header.sourceId.getOrElse(header.id.value)
          if (header.source == JournalSource.Reversal) Left(LedgerError.AlreadyReversed(JournalEntryId.assume(sid), existing))
          else Left(LedgerError.DuplicatePosting(header.source, sid))
      }
    }

  /** Posts the entry that cancels `entryId`, dated `date`. */
  def reverse(entryId: JournalEntryId, date: LocalDate, by: Option[UserId], chart: Map[AccountId, Account], now: Instant)(using
      DbTx
  ): Either[LedgerError, JournalEntry] =
    Journals.find(entryId).toRight(LedgerError.EntryNotFound(entryId)).flatMap { orig =>
      val h = header(
        date,
        orig.header.reference,
        Some(Body.assume(s"Reversal of entry ${entryId.value}")),
        orig.header.currency,
        orig.header.exchangeRate,
        JournalSource.Reversal,
        Some(entryId.value),
        by,
        now
      )
      post(h, Ledger.reversalOf(orig), chart, allowInactive = true)
    }
}
