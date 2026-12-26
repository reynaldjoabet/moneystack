package moneystack.accounting.it

import moneystack.domain.*
import moneystack.accounting.AccountingModule
import moneystack.accounting.domain.*
import moneystack.accounting.service.LedgerService
import moneystack.accounting.service.LedgerService.SystemAccounts
import moneystack.it.TestApp

import zio.*
import zio.test.*

import java.time.LocalDate
import java.util.UUID

/** The ledger over Postgres: balanced postings, reversals once, rates, locks and statements. */
object LedgerIntegrationSpec extends ZIOSpecDefault {

  private def d(m: Int, day: Int)                         = LocalDate.of(2026, m, day)
  private def amt(l: Long)                                = PriceMinor.assume(l)
  private def dr(a: LedgerService.SystemAccount, l: Long) = JournalLine(a.id, Side.Debit, amt(l), None)
  private def cr(a: LedgerService.SystemAccount, l: Long) = JournalLine(a.id, Side.Credit, amt(l), None)
  private def draft(date: LocalDate, lines: JournalLine*) = LedgerService.Draft(date, None, None, CurrencyCode.USD, None, lines.toList)

  /** The acting accountant; the module stores user ids without a users table. */
  private val accountant = UserId.assume(UUID.randomUUID())

  private val ledger = ZIO.serviceWith[AccountingModule](_.ledger)

  private def capital(on: LocalDate, minor: Long) = draft(on, dr(SystemAccounts.Cash, minor), cr(SystemAccounts.OwnersEquity, minor))

  def spec = suite("accounting ledger, over Postgres")(
    test("bootstrap creates the system chart and is idempotent") {
      for {
        l     <- ledger
        _     <- l.bootstrap
        accts <- l.accounts
      } yield assertTrue(accts.map(_.id).toSet == SystemAccounts.all.map(_.id).toSet, accts.size == SystemAccounts.all.size)
    },
    test("posts, reverses once, and keeps the trial balance balanced") {
      for {
        l     <- ledger
        e     <- l.post(capital(d(1, 5), 50_000), accountant)
        rev   <- l.reverse(e.header.id, d(1, 6), accountant)
        again <- l.reverse(e.header.id, d(1, 7), accountant).flip
        tb    <- l.trialBalance(d(12, 31))
      } yield assertTrue(
        rev.lines.map(_.side) == e.lines.map(_.side.opposite),
        again == LedgerError.AlreadyReversed(e.header.id, rev.header.id),
        (tb.totalDebitMinor.value: Long) == (tb.totalCreditMinor.value: Long),
        !tb.rows.exists(_.accountId == SystemAccounts.OwnersEquity.id)
      )
    },
    test("refused: reversing one entry from many requests at once; exactly one reversal") {
      for {
        l       <- ledger
        e       <- l.post(capital(d(1, 5), 1_000), accountant)
        results <- ZIO.foreachPar(1 to 8)(_ => l.reverse(e.header.id, d(1, 6), accountant).either)
      } yield assertTrue(
        results.count(_.isRight) == 1,
        results.collect { case Left(err) => err }.forall {
          case LedgerError.AlreadyReversed(id, _) => id == e.header.id
          case _                                  => false
        }
      )
    },
    test("foreign-currency entries use the stored rate on or before the entry date") {
      for {
        l       <- ledger
        _       <- l.setRate(FxRate(CurrencyCode.EUR, d(2, 1), ExchangeRate.assume(BigDecimal("1.1"))))
        _       <- l.setRate(FxRate(CurrencyCode.EUR, d(2, 10), ExchangeRate.assume(BigDecimal("1.2"))))
        e       <- l.post(capital(d(2, 9), 1_000).copy(currency = CurrencyCode.EUR), accountant)
        missing <- l.post(capital(d(1, 31), 1).copy(currency = CurrencyCode.EUR), accountant).flip
      } yield assertTrue(
        e.header.exchangeRate.value == BigDecimal("1.1"),
        e.lines.map(_.baseAmountMinor.value: Long) == List(1_100L, 1_100L),
        missing == LedgerError.MissingExchangeRate(CurrencyCode.EUR, d(1, 31))
      )
    },
    test("automated postings are idempotent per source, also when posted at the same moment") {
      val source = UUID.randomUUID()
      val pay    = draft(d(3, 1), dr(SystemAccounts.PaymentClearing, 999), cr(SystemAccounts.SubscriptionRevenue, 999))
      for {
        l       <- ledger
        entries <- ZIO.foreachPar(1 to 8)(_ => l.postAutomated(pay, JournalSource.Payment, source))
        tb      <- l.trialBalance(d(12, 31))
      } yield assertTrue(
        entries.map(_.header.id).distinct.size == 1,
        tb.rows.find(_.accountId == SystemAccounts.PaymentClearing.id).map(_.debitMinor.value: Long).contains(999L)
      )
    },
    test("refused: an unbalanced entry and one on an unknown account") {
      val unknown = AccountId.assume(UUID.randomUUID())
      for {
        l   <- ledger
        unb <- l.post(draft(d(4, 1), dr(SystemAccounts.Cash, 10), cr(SystemAccounts.OwnersEquity, 9)), accountant).flip
        unk <- l.post(draft(d(4, 1), dr(SystemAccounts.Cash, 10), JournalLine(unknown, Side.Credit, amt(10), None)), accountant).flip
      } yield assertTrue(unb == LedgerError.Unbalanced(10, 9), unk == LedgerError.UnknownAccount(unknown))
    },
    test("period lock blocks postings except inside the reopened window") {
      for {
        l      <- ledger
        now    <- Clock.instant
        _      <- l.setLock(LedgerLock(d(5, 31), Some(d(5, 1)), Some(d(5, 31)), Body("April close"), accountant, now))
        locked <- l.post(capital(d(4, 15), 1), accountant).flip
        _      <- l.post(capital(d(5, 15), 1), accountant)
        _      <- l.clearLock
        _      <- l.post(capital(d(4, 15), 1), accountant)
      } yield assertTrue(locked == LedgerError.PeriodLocked(d(4, 15), d(5, 31)))
    },
    test("refused: an account code taken, also by requests at the same moment") {
      val body = LedgerService.NewAccount(AccountCode("1990"), Title("Petty cash"), AccountType.Cash, None, None)
      for {
        l       <- ledger
        results <- ZIO.foreachPar(1 to 6)(_ => l.createAccount(body).either)
      } yield assertTrue(
        results.count(_.isRight) == 1,
        results.collect { case Left(err) => err }.forall(_ == LedgerError.DuplicateAccountCode(AccountCode("1990")))
      )
    },
    test("statements: balance sheet balances, general ledger runs, P&L reflects revenue") {
      for {
        l   <- ledger
        _   <- l.post(draft(d(6, 1), dr(SystemAccounts.Cash, 7_000), cr(SystemAccounts.Sales, 7_000)), accountant)
        _   <- l.post(draft(d(6, 2), dr(SystemAccounts.GeneralExpenses, 2_500), cr(SystemAccounts.Cash, 2_500)), accountant)
        bs  <- l.balanceSheet(d(12, 31))
        pl  <- l.profitAndLoss(d(6, 1), d(6, 30))
        gl  <- l.generalLedger(d(6, 1), d(6, 30), Some(SystemAccounts.Cash.id))
        bad <- l.profitAndLoss(d(6, 30), d(6, 1)).flip
        cash = gl.accounts.head
      } yield assertTrue(
        (bs.totalAssetsMinor.value: Long) == (bs.totalLiabilitiesAndEquityMinor.value: Long),
        (pl.netIncomeMinor.value: Long) == 4_500L,
        cash.lines.map(_.balanceMinor.value: Long) == List(cash.openingMinor.value + 7_000L, cash.openingMinor.value + 4_500L),
        bad == LedgerError.InvalidPeriod(d(6, 30), d(6, 1))
      )
    }
  ).provideLayer(TestApp.layer) @@ TestAspect.timeout(3.minutes)
}
