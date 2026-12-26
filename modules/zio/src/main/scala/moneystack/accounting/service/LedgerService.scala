package moneystack.accounting.service

import moneystack.domain.*
import moneystack.accounting.api.LedgerApi
import moneystack.accounting.domain.*
import moneystack.accounting.db.{ExchangeRates, Journals, LedgerAccounts}
import moneystack.accounting.service.FinancialReports
import moneystack.platform.Db

import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

import java.time.LocalDate
import java.util.UUID

import Steps.*

/**
 * Double-entry general ledger: chart of accounts, balanced journal entries in any currency (valued in the base currency
 * at a recorded rate), reversals, period locking, and the core statements.
 */
final class LedgerService(xa: TransactorZIO, posting: Posting) {

  import LedgerService.*

  private val base = posting.baseCurrency

  /** Creates the system accounts that automated postings rely on. Idempotent. */
  val bootstrap: UIO[Unit] =
    Clock.instant.flatMap { now =>
      Db.transact(xa) {
        SystemAccounts.all.foreach(s => LedgerAccounts.ensure(Account(s.id, s.code, s.name, s.accountType, base, None, active = true, now)))
      }
    }

  def accounts: UIO[List[Account]] = Db.connect(xa)(LedgerAccounts.list)

  def createAccount(b: NewAccount): IO[LedgerError, Account] =
    Clock.instant.flatMap { now =>
      Db.transactE(xa) {
        val existing = LedgerAccounts.list
        for {
          _ <- check(!existing.exists(_.code == b.code), LedgerError.DuplicateAccountCode(b.code))
          p <- b.parentId match {
            case None      => Right(None)
            case Some(pid) => existing.find(_.id == pid).toRight(LedgerError.UnknownParent(pid)).map(Some(_))
          }
          _ <- p.filter(_.accountType.root != b.accountType.root)
            .map(pa => LedgerError.ParentTypeMismatch(pa.accountType.root, b.accountType.root))
            .toLeft(())
          a <- LedgerAccounts.create(Account(
            AccountId.assume(UUID.randomUUID()),
            b.code,
            b.name,
            b.accountType,
            b.currency.getOrElse(base),
            b.parentId,
            active = true,
            now
          )).toRight(LedgerError.DuplicateAccountCode(b.code)) // created at the same moment by another request
        } yield a
      }
    }

  def setActive(id: AccountId, active: Boolean): UIO[Option[Account]] = Db.connect(xa)(LedgerAccounts.setActive(id, active))

  def post(draft: LedgerApi.Draft, by: UserId): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap { now =>
      Db.transactE(xa) {
        posting.rate(draft.currency, draft.exchangeRate, draft.date).flatMap { rate =>
          val h = posting.header(draft.date, draft.reference, draft.memo, draft.currency, rate, JournalSource.Manual, None, Some(by), now)
          posting.post(h, draft.lines, posting.chart)
        }
      }
    }

  def reverse(id: JournalEntryId, date: LocalDate, by: UserId): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap(now => Db.transactE(xa)(posting.reverse(id, date, Some(by), posting.chart, now)))

  /** Posts on behalf of another system; re-posting the same `(source, sourceId)` answers the original entry. */
  def postAutomated(draft: LedgerApi.Draft, source: JournalSource, sourceId: UUID): IO[LedgerError, JournalEntry] =
    Clock.instant.flatMap { now =>
      Db.transactE(xa) {
        for {
          rate <- posting.rate(draft.currency, draft.exchangeRate, draft.date)
          h = posting.header(draft.date, draft.reference, draft.memo, draft.currency, rate, source, Some(sourceId), None, now)
          entry <- Ledger.entry(h, draft.lines, base, posting.chart)
          saved <- Journals.post(entry) match {
            case Journals.Outcome.Posted(e)           => Right(e)
            case Journals.Outcome.Locked(l)           => Left(LedgerError.PeriodLocked(draft.date, l.lockThrough))
            case Journals.Outcome.Duplicate(existing) => Journals.find(existing).toRight(LedgerError.EntryNotFound(existing))
          }
        } yield saved
      }
    }

  def entry(id: JournalEntryId): UIO[Option[JournalEntry]] = Db.connect(xa)(Journals.find(id))

  def entries(from: LocalDate, to: LocalDate, limit: Int): UIO[List[JournalEntry]] = Db.connect(xa)(Journals.list(from, to, limit))

  def setRate(r: FxRate): UIO[Unit] = Db.connect(xa)(ExchangeRates.upsert(r))

  def rates(currency: CurrencyCode): UIO[List[FxRate]] = Db.connect(xa)(ExchangeRates.history(currency, 90))

  def lock: UIO[Option[LedgerLock]]     = Db.connect(xa)(Journals.lock)
  def setLock(l: LedgerLock): UIO[Unit] = Db.transact(xa)(Journals.setLock(l))
  def clearLock: UIO[Unit]              = Db.transact(xa)(Journals.clearLock)

  def trialBalance(asOf: LocalDate): UIO[FinancialReports.TrialBalance] =
    Db.transact(xa)(FinancialReports.trialBalance(asOf, base, LedgerAccounts.list, Journals.totalsThrough(asOf)))

  def profitAndLoss(from: LocalDate, to: LocalDate): IO[LedgerError, FinancialReports.ProfitAndLoss] =
    ZIO.fromEither(period(from, to)) *>
      Db.transact(xa)(FinancialReports.profitAndLoss(from, to, base, LedgerAccounts.list, Journals.totalsBetween(from, to)))

  def balanceSheet(asOf: LocalDate): UIO[FinancialReports.BalanceSheet] =
    Db.transact(xa)(FinancialReports.balanceSheet(asOf, base, LedgerAccounts.list, Journals.totalsThrough(asOf)))

  def generalLedger(from: LocalDate, to: LocalDate, account: Option[AccountId]): IO[LedgerError, FinancialReports.GeneralLedger] =
    ZIO.fromEither(period(from, to)) *>
      Db.transact(xa) {
        val accts  = LedgerAccounts.list
        val scoped = account.fold(accts)(id => accts.filter(_.id == id))
        FinancialReports.generalLedger(from, to, base, scoped, Journals.totalsThrough(from.minusDays(1)), Journals.rows(from, to))
      }

  def revenueByUser(from: LocalDate, to: LocalDate): UIO[List[(UserId, Long)]] = Db.connect(xa)(Journals.revenueByUser(from, to))
}

object LedgerService {

  export LedgerApi.*
}
