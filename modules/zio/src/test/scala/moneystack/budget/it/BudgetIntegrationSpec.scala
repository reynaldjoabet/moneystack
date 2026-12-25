package moneystack.budget.it

import moneystack.domain.*
import moneystack.budget.BudgetModule
import moneystack.budget.domain.*
import moneystack.budget.service.MoneyService.{NewTransaction, NewWallet}
import moneystack.budget.service.PlanService.NewSchedule
import moneystack.it.TestApp
import moneystack.it.TestApp.*

import zio.*
import zio.http.*
import zio.test.*

import java.time.LocalDate
import java.util.UUID

/** The budget module over Postgres: who may see and change what, and the writes that must happen once. */
object BudgetIntegrationSpec extends ZIOSpecDefault {

  private val usd                 = CurrencyCode.USD
  private def d(m: Int, day: Int) = LocalDate.of(2026, m, day)
  private def newUser             = UserId.assume(UUID.randomUUID())

  private val module = ZIO.service[BudgetModule]

  private def wallet(owner: UserId, name: Title, opening: Long = 0L) =
    module.flatMap(_.money.createWallet(owner, NewWallet(name, WalletKind.Checking, usd, Some(opening))))

  private def expense(w: Wallet, amount: Long, date: LocalDate, title: Title) =
    NewTransaction(w.id, TxKind.Expense, amount, date, title, None, None, None, None, None, None, None, None, None, None)

  def spec = suite("budget, over Postgres")(
    test("a new wallet comes with the default categories") {
      val me = newUser
      for {
        _    <- wallet(me, Title("Main"))
        m    <- module
        cats <- m.money.categories(me)
      } yield assertTrue(cats.nonEmpty, cats.forall(_.ownerId == me))
    },
    test("refused: writing to a wallet shared read-only") {
      val (alice, bob) = (newUser, newUser)
      for {
        m    <- module
        w    <- wallet(alice, Title("Joint"))
        _    <- m.money.shareWallet(alice, w.id, bob)
        seen <- m.money.wallets(bob)
        err  <- m.money.addTransaction(bob, expense(w, 100, d(1, 2), Title("sneaky"))).flip
      } yield assertTrue(seen.exists(v => v.wallet.id == w.id && v.shared), err == BudgetError.WalletNotFound(w.id))
    },
    test("refused: another user's transaction can't be changed or deleted") {
      val (alice, bob) = (newUser, newUser)
      for {
        m   <- module
        w   <- wallet(alice, Title("Main"))
        t   <- m.money.addTransaction(alice, expense(w, 500, d(2, 1), Title("Lunch")))
        upd <- m.money.updateTransaction(bob, t.id, expense(w, 1, d(2, 1), Title("Lunch"))).flip
        del <- m.money.deleteTransaction(bob, t.id).flip
      } yield assertTrue(upd == BudgetError.TransactionNotFound(t.id), del == BudgetError.TransactionNotFound(t.id))
    },
    test("balances follow transactions and transfers") {
      val me = newUser
      for {
        m <- module
        a <- wallet(me, Title("Checking"), opening = 100_000)
        b <- wallet(me, Title("Savings"))
        _ <- m.money.addTransaction(me, expense(a, 2_500, d(3, 1), Title("Groceries")))
        _ <-
          m.money.addTransaction(me, expense(a, 10_000, d(3, 2), Title("To savings")).copy(kind = TxKind.Transfer, toWalletId = Some(b.id)))
        balance <- m.insights.balances(me, d(3, 31), usd)
      } yield assertTrue(
        balance.wallets.find(_.walletId == a.id).map(_.balanceMinor).contains(87_500L),
        balance.wallets.find(_.walletId == b.id).map(_.balanceMinor).contains(10_000L),
        balance.netWorthMinor == 97_500L
      )
    },
    test("a deleted transaction can be restored once") {
      val me = newUser
      for {
        m      <- module
        w      <- wallet(me, Title("Main"))
        t      <- m.money.addTransaction(me, expense(w, 700, d(4, 1), Title("Book")))
        _      <- m.money.deleteTransaction(me, t.id)
        trash  <- m.money.trash(me)
        back   <- m.money.restoreTransaction(me, t.id)
        again  <- m.money.restoreTransaction(me, t.id).flip
        listed <- m.money.transactions(me, moneystack.budget.service.MoneyService.Filter(None, None, None, d(1, 1), d(12, 31), 100))
      } yield assertTrue(
        trash.map(_.transaction.id) == List(t.id),
        back.id == t.id,
        again == BudgetError.TransactionNotFound(t.id),
        listed.map(_.id) == List(t.id)
      )
    },
    test("refused: recording one schedule occurrence twice, from many requests at once") {
      val me = newUser
      for {
        m <- module
        w <- wallet(me, Title("Main"))
        s <- m.plans.createSchedule(
          me,
          NewSchedule(
            ScheduleKind.Bill,
            Title("Rent"),
            w.id,
            TxKind.Expense,
            120_000,
            None,
            None,
            None,
            Frequency.Monthly,
            None,
            d(1, 1),
            None,
            None,
            None,
            None
          )
        )
        results <- ZIO.foreachPar(1 to 8)(_ => m.plans.pay(me, s.id, None, None).either)
        txs     <- m.money.transactions(me, moneystack.budget.service.MoneyService.Filter(None, None, None, d(1, 1), d(12, 31), 100))
        paid = txs.filter(_.scheduleId.contains(s.id)).flatMap(_.dueDate)
        // A request that reads the schedule after another one paid pays the next month, as it should; what must
        // not happen is one month recorded twice, or a success that recorded nothing.
      } yield assertTrue(
        paid.nonEmpty,
        paid.distinct == paid,
        results.count(_.isRight) == paid.size,
        results.collect { case Left(e) => e }.forall {
          case BudgetError.AlreadyRecorded(id, _) => id == s.id
          case _                                  => false
        }
      )
    },
    test("a CSV import skips rows already imported and can be undone") {
      val me  = newUser
      val csv = "date,description,amount\n2026-08-01,Coffee,-3.50\n2026-08-02,Tea,-2.00\n"
      for {
        m      <- module
        w      <- wallet(me, Title("Main"))
        first  <- m.money.importCsv(me, w.id, csv, dryRun = false)
        second <- m.money.importCsv(me, w.id, csv, dryRun = false)
        undone <- m.money.undoImport(me, first.importId.get)
        left   <- m.money.transactions(me, moneystack.budget.service.MoneyService.Filter(None, None, None, d(1, 1), d(12, 31), 100))
      } yield assertTrue(first.imported == 2, second.imported == 0, second.duplicates == 2, undone == 2, left.isEmpty)
    },
    test("refused: undoing another user's import") {
      val (alice, bob) = (newUser, newUser)
      for {
        m   <- module
        w   <- wallet(alice, Title("Main"))
        imp <- m.money.importCsv(alice, w.id, "date,description,amount\n2026-08-01,Coffee,-3.50\n", dryRun = false)
        err <- m.money.undoImport(bob, imp.importId.get).flip
      } yield assertTrue(err == BudgetError.ImportNotFound(imp.importId.get))
    },
    test("routes: 401 without a token, and the CSV export is text/csv") {
      for {
        none   <- get("/budget/wallets")
        signup <- sendJson(
          zio.http.Method.POST,
          "/auth/signup",
          io.circe.Json.obj(
            "email"       -> io.circe.Json.fromString("budget@example.com"),
            "password"    -> io.circe.Json.fromString("correct horse battery"),
            "displayName" -> io.circe.Json.fromString("Ada"),
            "locale"      -> io.circe.Json.fromString("en")
          )
        )
        token = signup.str("token")
        exported <- TestApp.send(Request.get("/budget/export").addHeader(Header.Authorization.Bearer(token)))
      } yield assertTrue(
        none.status == Status.Unauthorized,
        exported.status == Status.Ok,
        exported.headers.get("Content-Type").exists(_.startsWith("text/csv"))
      )
    }
  ).provideLayer(TestApp.layer) @@ TestAspect.timeout(3.minutes)
}
