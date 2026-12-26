package moneystack.budget.it

import moneystack.domain.*
import moneystack.budget.BudgetModule
import moneystack.budget.api.MoneyApi.{Filter, TransferPair}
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

  private def all = Filter(None, None, None, d(1, 1), d(12, 31), 100)

  private def income(w: Wallet, amount: Long, date: LocalDate, title: Title) = expense(w, amount, date, title).copy(kind = TxKind.Income)

  private def csv(rows: String*) = ("date,description,amount" +: rows).mkString("", "\n", "\n")

  private def category(owner: UserId, name: String) = module.flatMap(_.money.categories(owner)).map(_.find(_.name == name).get)

  private def signup(email: String) =
    sendJson(
      zio.http.Method.POST,
      "/auth/signup",
      io.circe.Json.obj(
        "email"       -> io.circe.Json.fromString(email),
        "password"    -> io.circe.Json.fromString("correct horse battery"),
        "displayName" -> io.circe.Json.fromString("Ada"),
        "locale"      -> io.circe.Json.fromString("en")
      )
    ).map(_.str("token"))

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
    },
    test("imports wait for review, and two sides linked by many requests at once become one transfer") {
      val (me, other) = (newUser, newUser)
      val outCsv      = csv("2026-03-01,To savings,-50.00", "2026-03-02,Coffee,-3.50")
      val inCsv       = csv("2026-03-02,From checking,50.00")
      for {
        m      <- module
        a      <- wallet(me, Title("Checking"), opening = 10_000)
        b      <- wallet(me, Title("Savings"))
        _      <- m.money.importCsv(me, a.id, outCsv, dryRun = false)
        _      <- m.money.importCsv(me, b.id, inCsv, dryRun = false)
        review <- m.money.review(me, 10)
        hidden <- m.money.review(other, 10)
        found  <- m.money.transferSuggestions(me, Period(d(1, 1), d(12, 31)), 0, 10)
        pair = TransferPair(found.head.expense.id, found.head.income.id)
        theirs <- m.money.linkTransfers(other, List(pair))
        links  <- ZIO.foreachPar(1 to 8)(_ => m.money.linkTransfers(me, List(pair)))
        again  <- m.money.importCsv(me, a.id, outCsv, dryRun = false)
        again2 <- m.money.importCsv(me, b.id, inCsv, dryRun = false)
        txs    <- m.money.transactions(me, all)
        bal    <- m.insights.balances(me, d(12, 31), usd)
        coffee = txs.find(_.title == "Coffee").get
        stolen <- m.money.markReviewed(other, List(coffee.id)).either
        done   <- m.money.markReviewed(me, List(coffee.id))
        twice  <- m.money.markReviewed(me, List(coffee.id))
        left   <- m.money.review(me, 10)
      } yield assertTrue(
        (review.waiting, review.items.count(_.transfer.isDefined)) == (3, 2),
        (hidden.waiting, hidden.items.size) == (0, 0),
        found.size == 1,
        theirs.linked == 0,
        links.map(_.linked).sum == 1,
        (again.imported, again2.imported) == (0, 0),
        txs.size == 2,
        bal.wallets.map(w => w.walletId -> w.balanceMinor).toMap == Map(a.id -> 4_650L, b.id -> 5_000L),
        stolen.forall(_ == 0),
        (done, twice, left.waiting) == (1, 0, 0)
      )
    },
    test("a rejected pair isn't suggested until it is restored, and only its owner can say so") {
      val (me, other) = (newUser, newUser)
      val year        = Period(d(1, 1), d(12, 31))
      for {
        m   <- module
        a   <- wallet(me, Title("Checking"))
        b   <- wallet(me, Title("Savings"))
        out <- m.money.addTransaction(me, expense(a, 900, d(3, 1), Title("Out")))
        in  <- m.money.addTransaction(me, income(b, 900, d(3, 1), Title("In")))
        pair = TransferPair(out.id, in.id)
        foreign  <- m.money.rejectTransfers(other, List(pair))
        first    <- m.money.rejectTransfers(me, List(pair))
        second   <- m.money.rejectTransfers(me, List(pair))
        none     <- m.money.transferSuggestions(me, year, 0, 10)
        listed   <- m.money.rejectedTransfers(me)
        restored <- m.money.restoreRejected(other, pair).either
        _        <- m.money.restoreRejected(me, pair)
        one      <- m.money.transferSuggestions(me, year, 0, 10)
      } yield assertTrue(
        (foreign, first, second) == (0, 1, 0),
        none.isEmpty,
        listed.map(r => (r.expense.id, r.income.id)) == List((out.id, in.id)),
        restored.isLeft,
        one.map(x => (x.expense.id, x.income.id)) == List((out.id, in.id))
      )
    },
    test("bulk conversion to transfers counts first, says what it skipped, and the import can still be undone") {
      val (me, other) = (newUser, newUser)
      val statement   = csv("2026-03-02,From checking,50.00")
      for {
        m       <- module
        a       <- wallet(me, Title("Checking"), opening = 10_000)
        b       <- wallet(me, Title("Savings"))
        theirs  <- wallet(other, Title("Theirs"))
        report  <- m.money.importCsv(me, b.id, statement, dryRun = false)
        in      <- m.money.transactions(me, all).map(_.head)
        already <- m.money.addTransaction(me, expense(a, 100, d(3, 3), Title("T")).copy(kind = TxKind.Transfer, toWalletId = Some(b.id)))
        ids = List(in.id, already.id)
        refused <- m.money.toTransfers(me, ids, theirs.id, dryRun = false).flip
        dry     <- m.money.toTransfers(me, ids, a.id, dryRun = true)
        same    <- m.money.transactions(me, all).map(_.find(_.id == in.id).get)
        done    <- m.money.toTransfers(me, ids, a.id, dryRun = false)
        after   <- m.money.transactions(me, all).map(_.find(_.id == in.id).get)
        again   <- m.money.importCsv(me, b.id, statement, dryRun = false)
        undone  <- m.money.undoImport(me, report.importId.get)
      } yield assertTrue(
        refused == BudgetError.WalletNotFound(theirs.id),
        (dry.converted, dry.skipped, dry.applied) == (1, Map("already_transfer" -> 1), false),
        same.kind == TxKind.Income,
        (done.converted, done.applied) == (1, true),
        (after.kind, after.walletId, after.toWalletId) == (TxKind.Transfer, a.id, Some(b.id)),
        again.imported == 0,
        undone == 1
      )
    },
    test("default tags, split tags and split refunds are stored; tags filter transactions") {
      val (me, other) = (newUser, newUser)
      for {
        m       <- module
        w       <- wallet(me, Title("Main"))
        food    <- category(me, "Groceries")
        pay     <- category(me, "Salary")
        work    <- m.money.createTag(me, Title("work"))
        trip    <- m.money.createTag(me, Title("trip"))
        theirs  <- m.money.createTag(other, Title("theirs"))
        before  <- m.money.addTransaction(me, expense(w, 1_000, d(2, 1), Title("Before")).copy(categoryId = Some(food.id)))
        foreign <- m.money.setDefaultTags(me, food.id, List(theirs.id), apply = false).flip
        notMine <- m.money.setDefaultTags(other, food.id, Nil, apply = true).flip
        set     <- m.money.setDefaultTags(me, food.id, List(work.id), apply = true)
        again   <- m.money.setDefaultTags(me, food.id, List(work.id), apply = true)
        after   <- m.money.addTransaction(me, expense(w, 2_000, d(2, 2), Title("After")).copy(categoryId = Some(food.id)))
        parts = List(Split(food.id, 300, None, List(trip.id), Some(before.id)), Split(pay.id, 200, None, Nil, None))
        refund <- m.money.addTransaction(me, income(w, 500, d(2, 3), Title("Refund")).copy(splits = Some(parts)))
        tagged <- m.money.transactions(me, all.copy(tags = List(trip.id)))
        rest   <- m.money.transactions(me, all.copy(excludedTags = List(trip.id)))
        _      <- m.money.deleteTransaction(me, refund.id)
        back   <- m.money.restoreTransaction(me, refund.id)
      } yield assertTrue(
        foreign == BudgetError.TagNotFound(theirs.id),
        notMine == BudgetError.CategoryNotFound(food.id),
        (set.updated, again.updated) == (1, 0),
        after.tags == List(work.id),
        tagged.map(x => (x.id, x.splits)) == List((refund.id, parts)),
        rest.map(x => (x.id, x.tags)).toSet == Set((before.id, List(work.id)), (after.id, List(work.id))),
        back.splits == parts
      )
    },
    test("refused: a new transaction in an archived category") {
      val me = newUser
      for {
        m    <- module
        w    <- wallet(me, Title("Main"))
        food <- category(me, "Groceries")
        _    <- m.money.setCategoryArchived(me, food.id, archived = true)
        err  <- m.money.addTransaction(me, expense(w, 1, d(2, 1), Title("After")).copy(categoryId = Some(food.id))).flip
      } yield assertTrue(err == BudgetError.Invalid("category Groceries is archived"))
    },
    test("a moved payment is paid once on its new day, the next one keeps its own, and the calendar shows it") {
      val (me, other) = (newUser, newUser)
      for {
        m <- module
        w <- wallet(me, Title("Main"), opening = 10_000)
        s <- m.plans.createSchedule(
          me,
          NewSchedule(
            ScheduleKind.Bill,
            Title("Rent"),
            w.id,
            TxKind.Expense,
            6_000,
            None,
            None,
            None,
            Frequency.Monthly,
            None,
            d(1, 31),
            None,
            None,
            Some(true),
            None,
            Some(true)
          )
        )
        notMine <- m.plans.moveNext(other, s.id, Some(d(1, 28))).flip
        tooFar  <- m.plans.moveNext(me, s.id, Some(d(2, 28))).either
        _       <- m.plans.moveNext(me, s.id, Some(d(1, 28)))
        cal     <- m.plans.calendar(me, Period(d(1, 1), d(2, 28)), d(1, 5), usd)
        runs    <- ZIO.foreachPar(1 to 4)(_ => m.plans.processDue(me, d(1, 28)))
        txs     <- m.money.transactions(me, all)
        left    <- m.plans.schedules(me)
        waiting <- m.money.review(me, 10)
      } yield assertTrue(
        notMine == BudgetError.ScheduleNotFound(s.id),
        tooFar.isLeft,
        cal.lowBalances.map(l => (l.date, l.balanceMinor)) == List((d(2, 28), -2_000L)),
        runs.sum == 1,
        txs.map(x => (x.date, x.dueDate)) == List((d(1, 28), Some(d(1, 31)))),
        left.map(v => (v.nextDue, v.schedule.movedTo)) == List((Some(d(2, 28)), None)),
        waiting.waiting == 1
      )
    },
    test("routes: review, transfers, calendar and the new filters answer; a wrong amount or an unknown pair is refused") {
      for {
        token  <- signup("review@example.com").map(Some(_))
        review <- get("/budget/review?limit=5", token)
        found  <- get("/budget/transfers/suggestions?from=2026-01-01&to=2026-12-31", token)
        cal    <- get("/budget/calendar?from=2026-03-01&to=2026-03-31&currency=USD", token)
        listed <- get("/budget/transactions?minAmountMinor=5&currency=USD", token)
        bad    <- get("/budget/transactions?minAmountMinor=many", token)
        none   <- get("/budget/review")
        x = UUID.randomUUID()
        unknown <- send(
          Request.delete(URL.decode(s"/budget/transfers/rejected/$x/$x").toOption.get).addHeader(Header.Authorization.Bearer(token.get))
        )
      } yield assertTrue(
        review.status == Status.Ok,
        review.json.hcursor.get[Int]("waiting") == Right(0),
        found.status == Status.Ok,
        cal.status == Status.Ok,
        cal.json.hcursor.downField("days").values.exists(_.size == 31),
        listed.status == Status.Ok,
        bad.status == Status.BadRequest,
        none.status == Status.Unauthorized,
        unknown.status == Status.NotFound
      )
    }
  ).provideLayer(TestApp.layer) @@ TestAspect.timeout(3.minutes)
}
