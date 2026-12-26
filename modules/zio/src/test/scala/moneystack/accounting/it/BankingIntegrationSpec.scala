package moneystack.accounting.it

import moneystack.domain.*
import moneystack.accounting.AccountingModule
import moneystack.accounting.domain.*
import moneystack.accounting.service.BankingService.{NewRule, NewTransaction}
import moneystack.accounting.service.LedgerService.SystemAccounts
import moneystack.it.TestApp

import zio.*
import zio.test.*

import java.time.LocalDate
import java.util.UUID

/** The bank feed over Postgres: import once, rules, categorising into the ledger and back. */
object BankingIntegrationSpec extends ZIOSpecDefault {

  private def d(m: Int, day: Int) = LocalDate.of(2026, m, day)
  private val bank                = SystemAccounts.PaymentClearing
  private val farFuture           = LocalDate.of(2030, 1, 1)
  private val accountant          = UserId.assume(UUID.randomUUID())

  private val books = ZIO.service[AccountingModule]

  private def row(day: Int, description: Title, amount: Long, ext: String) = NewTransaction(d(7, day), description, amount, Some(ext))

  private def rule(name: Title, priority: Int, auto: Boolean, account: AccountId, conditions: RuleCondition*) =
    NewRule(name, Some(priority), RuleApplyTo.Both, Conjunction.All, conditions.toList, account, None, auto)

  private def byExt(ext: String) =
    books.flatMap(_.banking.transactions(Some(bank.id), None, 100)).map(_.find(_.externalId.contains(ext))).someOrFailException

  private val bankBalance =
    books.flatMap(_.ledger.trialBalance(farFuture)).map(_.rows.find(_.accountId == bank.id).fold(0L)(r =>
      (r.debitMinor.value: Long) - r.creditMinor.value
    ))

  private val aws = rule(
    Title("AWS"),
    10,
    auto = true,
    SystemAccounts.GeneralExpenses.id,
    RuleCondition(RuleField.Description, RuleOperator.Contains, "amazon web services")
  )

  private val stripe = rule(
    Title("Stripe payouts"),
    20,
    auto = false,
    SystemAccounts.Sales.id,
    RuleCondition(RuleField.Description, RuleOperator.StartsWith, "stripe"),
    RuleCondition(RuleField.Amount, RuleOperator.GreaterThan, "1000")
  )

  private val rows = List(
    row(1, Title("AMAZON WEB SERVICES EMEA"), -12_000, "tx-1"),
    row(2, Title("STRIPE PAYOUT 8812"), 50_000, "tx-2"),
    row(3, Title("Coffee"), -450, "tx-3")
  )

  def spec = suite("accounting banking, over Postgres")(
    test("refused: a rule without conditions, and one on an unknown account") {
      val unknown = AccountId.assume(UUID.randomUUID())
      for {
        m     <- books
        empty <- m.banking.createRule(rule(Title("empty"), 1, auto = false, SystemAccounts.GeneralExpenses.id)).flip
        unk   <- m.banking.createRule(
          rule(Title("bad"), 1, auto = false, unknown, RuleCondition(RuleField.Description, RuleOperator.Contains, "x"))
        ).flip
      } yield assertTrue(
        empty match {
          case LedgerError.InvalidRule(_) => true
          case _                          => false
        },
        unk == LedgerError.UnknownAccount(unknown)
      )
    },
    test("import de-duplicates, auto-categorises matching rules and tags suggestions") {
      for {
        m      <- books
        _      <- m.banking.createRule(aws)
        _      <- m.banking.createRule(stripe)
        r1     <- m.banking.importTransactions(bank.id, rows, accountant)
        r2     <- m.banking.importTransactions(bank.id, rows.take(1), accountant)
        awsTx  <- byExt("tx-1")
        payout <- byExt("tx-2")
        coffee <- byExt("tx-3")
        bal    <- bankBalance
      } yield assertTrue(
        (r1.imported, r1.duplicates, r1.matched, r1.categorized) == (3, 0, 2, 1),
        (r2.imported, r2.duplicates) == (0, 1),
        awsTx.status == BankTxStatus.Categorized,
        awsTx.categoryAccountId.contains(SystemAccounts.GeneralExpenses.id),
        payout.status == BankTxStatus.Uncategorized,
        payout.ruleId.isDefined,
        coffee.ruleId.isEmpty,
        bal == -12_000L
      )
    },
    test("refused: the same rows imported by requests at the same moment are kept once") {
      for {
        m       <- books
        results <- ZIO.foreachPar(1 to 4)(_ => m.banking.importTransactions(bank.id, rows, accountant))
        feed    <- m.banking.transactions(Some(bank.id), None, 100)
      } yield assertTrue(results.map(_.imported).sum == 3, feed.size == 3)
    },
    test("manual categorise, uncategorise, exclude and restore") {
      for {
        m       <- books
        _       <- m.banking.importTransactions(bank.id, rows, accountant)
        payout  <- byExt("tx-2")
        coffee  <- byExt("tx-3")
        cat     <- m.banking.categorize(payout.id, SystemAccounts.Sales.id, None, accountant)
        twice   <- m.banking.categorize(payout.id, SystemAccounts.Sales.id, None, accountant).flip
        bal1    <- bankBalance
        unc     <- m.banking.uncategorize(payout.id, accountant)
        bal2    <- bankBalance
        exc     <- m.banking.exclude(coffee.id)
        exclCat <- m.banking.categorize(coffee.id, SystemAccounts.GeneralExpenses.id, None, accountant).flip
        res     <- m.banking.restore(coffee.id)
        again   <- m.banking.restore(coffee.id).flip
      } yield assertTrue(
        cat.status == BankTxStatus.Categorized,
        twice == LedgerError.InvalidTransactionState("categorized", "categorize"),
        bal1 == 50_000L,
        unc.status == BankTxStatus.Uncategorized,
        unc.entryId.isEmpty,
        bal2 == 0L,
        exc.status == BankTxStatus.Excluded,
        exclCat == LedgerError.InvalidTransactionState("excluded", "categorize"),
        res.status == BankTxStatus.Uncategorized,
        again == LedgerError.InvalidTransactionState("uncategorized", "restore")
      )
    },
    test("running rules again picks up newly created rules") {
      for {
        m <- books
        _ <- m.banking.importTransactions(bank.id, rows, accountant)
        _ <- m.banking.createRule(
          rule(
            Title("Coffee"),
            5,
            auto = true,
            SystemAccounts.GeneralExpenses.id,
            RuleCondition(RuleField.Description, RuleOperator.Equals, "coffee")
          )
        )
        res <- m.banking.runRules(accountant)
        cof <- byExt("tx-3")
      } yield assertTrue(res.categorized == 1, cof.status == BankTxStatus.Categorized)
    },
    test("refused: a bank feed into an account that doesn't hold money") {
      books.flatMap(_.banking.importTransactions(SystemAccounts.Sales.id, rows, accountant).flip).map {
        case LedgerError.WrongAccountType(_, _) => assertCompletes
        case other                              => assertNever(other.toString)
      }
    },
    test("a categorisation in a locked period is reported, not lost") {
      for {
        m   <- books
        now <- Clock.instant
        _   <- m.banking.createRule(
          rule(
            Title("Coffee"),
            5,
            auto = true,
            SystemAccounts.GeneralExpenses.id,
            RuleCondition(RuleField.Description, RuleOperator.Equals, "coffee")
          )
        )
        _   <- m.ledger.setLock(LedgerLock(d(7, 31), None, None, Body("July close"), accountant, now))
        res <- m.banking.importTransactions(bank.id, List(row(20, Title("COFFEE"), -300, "tx-20")), accountant)
        tx  <- byExt("tx-20")
      } yield assertTrue(
        (res.matched, res.categorized, res.failed.size) == (1, 0, 1),
        res.failed.head._2.contains("PeriodLocked"),
        tx.status == BankTxStatus.Uncategorized
      )
    }
  ).provideLayer(TestApp.layer) @@ TestAspect.timeout(3.minutes)
}
