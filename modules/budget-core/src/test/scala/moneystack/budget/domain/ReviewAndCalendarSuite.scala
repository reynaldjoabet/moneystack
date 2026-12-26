package moneystack.budget.domain

import moneystack.domain.*
import moneystack.budget.api.MoneyApi.{Filter, NewTransaction}
import moneystack.budget.db.TrashJson
import moneystack.budget.service.Drafts
import moneystack.platform.{FxQuote, FxTable}
import Fixtures.*

import io.circe.syntax.*

import java.time.{Instant, LocalDate}
import java.util.UUID

/** Filters, default and split tags, split refunds, archived categories, transfer matching, moved dates and the calendar. */
class ReviewAndCalendarSuite extends munit.FunSuite {

  private val usd      = CurrencyCode.USD
  private val eur      = CurrencyCode.EUR
  private val checking = wallet(opening = 10_000)
  private val savings  = wallet(kind = WalletKind.Savings)
  private val euros    = wallet(ccy = eur)
  private val wallets  = List(checking, savings, euros).map(w => w.id -> w).toMap
  private val fx       = FxTable(List(FxQuote(eur, usd, d(1, 1), BigDecimal(2))))
  private val food     = category("Food")
  private val fun      = category("Fun")
  private val salary   = category("Salary", CategoryKind.Income)

  private def tag(name: Title) = Tag(TagId.assume(UUID.randomUUID()), owner, name)
  private val work             = tag(Title("work"))
  private val trip             = tag(Title("trip"))

  private def id = TransactionId.assume(UUID.randomUUID())

  // ---- filter ----

  private val all = Filter(None, None, None, d(1, 1), d(12, 31), 100)

  private def select(f: Filter, txs: List[Transaction]) = f.select(txs, wallets, fx).map(_.map(_.id).toSet)

  test("search finds an exact amount, however it is written") {
    val a = tx(checking, TxKind.Expense, 123_456, d(1, 2))
    val b = tx(checking, TxKind.Expense, 123_400, d(1, 2))
    List("1234.56", "$1,234.56", "1.234,56", "-1234.56").foreach(q =>
      assertEquals(select(all.copy(search = Some(q)), List(a, b)), Right(Set(a.id)), q)
    )
    assertEquals(select(all.copy(search = Some("1234")), List(a, b)), Right(Set(b.id)), "exact, not a prefix")
  }

  test("amount limits compare in the asked currency, and a missing rate is an error") {
    val dollars = tx(checking, TxKind.Expense, 1_500, d(1, 2))
    val inEuros = tx(euros, TxKind.Expense, 1_000, d(1, 2)) // 2,000 cents in USD
    val txs     = List(dollars, inEuros)
    assertEquals(select(all.copy(minAmountMinor = Some(1_800), currency = Some(usd)), txs), Right(Set(inEuros.id)))
    assertEquals(select(all.copy(minAmountMinor = Some(1_200)), txs), Right(Set(dollars.id)), "without a currency, each in its own")
    assertEquals(
      all.copy(maxAmountMinor = Some(1), currency = Some(CurrencyCode.GBP)).select(txs, wallets, fx),
      Left(BudgetError.MissingFxRate(usd, CurrencyCode.GBP))
    )
  }

  test("tags include and exclude, on splits too") {
    val onTx    = tx(checking, TxKind.Expense, 100, d(1, 2)).copy(tags = List(work.id))
    val onSplit = tx(checking, TxKind.Expense, 100, d(1, 2), splits = List(Split(food.id, 100, None, List(trip.id))))
    val none    = tx(checking, TxKind.Expense, 100, d(1, 2))
    val txs     = List(onTx, onSplit, none)
    assertEquals(select(all.copy(tags = List(trip.id)), txs), Right(Set(onSplit.id)))
    assertEquals(select(all.copy(excludedTags = List(trip.id, work.id)), txs), Right(Set(none.id)))
  }

  // ---- drafts ----

  private def owned(purchases: List[Transaction] = Nil, categories: List[Category] = List(food, fun, salary)) =
    Drafts.Owned(List(checking, savings, euros), categories, Nil, List(work, trip), Nil, Nil, purchases)

  private def request(kind: TxKind, amount: Long) =
    NewTransaction(checking.id, kind, amount, d(2, 1), Title("Shop"), None, None, None, None, None, None, None, None, None, None)

  private def draft(b: NewTransaction, has: Drafts.Owned = owned(), old: Option[Transaction] = None) =
    Drafts.transaction(owner, id, b, has, Instant.EPOCH, old)

  private val tagged = food.copy(defaultTags = List(work.id))

  test("a new transaction starts with its category's default tags, unless it names its own") {
    val has = owned(categories = List(tagged, fun))
    val b   = request(TxKind.Expense, 100).copy(categoryId = Some(food.id))
    assertEquals(draft(b, has).map(_.tags), Right(List(work.id)))
    assertEquals(draft(b.copy(tags = Some(Nil)), has).map(_.tags), Right(Nil))
    val split = request(TxKind.Expense, 100).copy(splits = Some(List(Split(food.id, 60, None), Split(fun.id, 40, None))))
    assertEquals(draft(split, has).map(t => (t.tags, t.splits.map(_.tags))), Right((Nil, List(List(work.id), Nil))))
  }

  test("an edit doesn't bring removed default tags back") {
    val old = tx(checking, TxKind.Expense, 100, d(2, 1), Some(food))
    assertEquals(
      draft(request(TxKind.Expense, 100).copy(categoryId = Some(food.id)), owned(categories = List(tagged)), Some(old)).map(_.tags),
      Right(Nil)
    )
  }

  test("refused: an archived category on a new transaction; an edit may keep it") {
    val has = owned(categories = List(food.copy(archived = true)))
    val b   = request(TxKind.Expense, 100).copy(categoryId = Some(food.id))
    assertEquals(draft(b, has).map(_.categoryId), Left(BudgetError.Invalid("category Food is archived")))
    assertEquals(
      draft(b, has, Some(tx(checking, TxKind.Expense, 100, d(2, 1), Some(food)))).map(_.categoryId),
      Right(Some(food.id))
    )
  }

  test("a rule doesn't put anything in an archived category") {
    val rule = Rule(
      RuleId.assume(UUID.randomUUID()),
      owner,
      Title("Food"),
      1,
      enabled = true,
      matchAll = true,
      List(Condition.Kind(TxKind.Expense)),
      List(Action.SetCategory(food.id), Action.AddTags(List(trip.id))),
      0L,
      Instant.EPOCH
    )
    val has = owned(categories = List(food.copy(archived = true))).copy(rules = List(rule))
    assertEquals(draft(request(TxKind.Expense, 100), has).map(t => (t.categoryId, t.tags)), Right((None, List(trip.id))))
  }

  test("one refund can cover several purchases, each lowering its own category and tags") {
    val meal   = tx(checking, TxKind.Expense, 5_000, d(2, 1), Some(food))
    val ticket = tx(checking, TxKind.Expense, 3_000, d(2, 1), Some(fun))
    val parts  = List(
      Split(food.id, 1_000, None, List(work.id), Some(meal.id)),
      Split(fun.id, 500, None, Nil, Some(ticket.id)),
      Split(salary.id, 200, None)
    )
    val refund = draft(request(TxKind.Income, 1_700).copy(splits = Some(parts)), owned(List(meal, ticket)))
      .fold(e => fail(e.toString), identity)
    val es = Reports.entries(List(meal, ticket, refund), wallets, fx, usd).fold(e => fail(e.toString), identity)
    val p  = Period(d(2, 1), d(2, 28))
    assertEquals(
      Reports.byCategory(es, p, CategoryKind.Expense, List(food, fun, salary)).map(c => c.name -> c.amountMinor),
      List("Food" -> 4_000L, "Fun" -> 2_500L)
    )
    assertEquals(Reports.summary(es, p, usd).incomeMinor, 200L)
    assertEquals(Reports.byTag(es, p, List(work)).map(_.amountMinor), List(-1_000L), "the tag covers only its split")

    val withoutMeal = Reports.entries(List(meal.copy(excludeFromStats = true), ticket, refund), wallets, fx, usd)
    assertEquals(
      withoutMeal.map(Reports.summary(_, p, usd).expenseMinor),
      Right(2_500L),
      "nor does the refund of an excluded purchase count"
    )
  }

  test("refused: a split that refunds someone else's purchase, or an expense that refunds") {
    val parts = List(Split(food.id, 100, None, Nil, Some(id)))
    val e     = BudgetError.Invalid("refundOf must be one of your expenses")
    assertEquals(draft(request(TxKind.Income, 100).copy(splits = Some(parts))), Left(e))
    val mine = tx(checking, TxKind.Expense, 100, d(2, 1), Some(food))
    assertEquals(
      draft(request(TxKind.Expense, 100).copy(splits = Some(List(Split(food.id, 100, None, Nil, Some(mine.id))))), owned(List(mine))),
      Left(BudgetError.Invalid("a refund is income"))
    )
  }

  test("trash written before a field existed still comes back") {
    import TrashJson.given
    val t    = tx(checking, TxKind.Expense, 100, d(2, 1), splits = List(Split(food.id, 100, None)))
    val json = t.asJson.mapObject(_.remove("needsReview").remove("toImportKey"))
      .hcursor.downField("splits").withFocus(_.mapArray(_.map(_.mapObject(_.remove("tags").remove("refundOf"))))).top.get
    assertEquals(json.as[Transaction], Right(t))
  }

  // ---- transfers ----

  private def suggest(txs: List[Transaction], rejected: Set[(TransactionId, TransactionId)] = Set.empty, minScore: Int = 0) =
    Transfers.suggest(txs, wallets, fx, Set.empty, rejected, minScore)

  private val out = tx(checking, TxKind.Expense, 5_000, d(3, 1), title = "To savings")

  test("the closest income of the same amount in another wallet is suggested, once") {
    val sameDay = tx(savings, TxKind.Income, 5_000, d(3, 1))
    val later   = tx(savings, TxKind.Income, 5_000, d(3, 3))
    val second  = tx(checking, TxKind.Expense, 5_000, d(3, 1))
    assertEquals(suggest(List(out, later, sameDay)).map(m => (m.income.id, m.score)), List((sameDay.id, 100)))
    assertEquals(suggest(List(out, second, sameDay, later)).map(_.score), List(100, 88), "no transaction is used twice")
    assertEquals(suggest(List(out, later), minScore = 90), Nil)
  }

  test("not suggested: another amount, the same wallet, too many days apart, a rejected pair") {
    val income = tx(savings, TxKind.Income, 5_000, d(3, 1))
    assertEquals(suggest(List(out, tx(savings, TxKind.Income, 4_999, d(3, 1)))), Nil)
    assertEquals(suggest(List(out, tx(checking, TxKind.Income, 5_000, d(3, 1)))), Nil)
    assertEquals(suggest(List(out, tx(savings, TxKind.Income, 5_000, d(3, 7)))), Nil)
    assertEquals(suggest(List(out, income), Set((out.id, income.id))), Nil)
  }

  test("between currencies the amount may be a little off the day's rate") {
    assertEquals(suggest(List(out, tx(euros, TxKind.Income, 2_475, d(3, 1)))).map(_.score), List(85), "1% off")
    assertEquals(suggest(List(out, tx(euros, TxKind.Income, 2_400, d(3, 1)))), Nil, "4% off")
  }

  test("merging keeps both import keys; income turned into a transfer leaves from the other wallet") {
    val income = tx(savings, TxKind.Income, 5_000, d(3, 2)).copy(importKey = Some("in"), needsReview = true)
    val merged = Transfers.merge(out.copy(importKey = Some("out")), income, Set.empty)
    assertEquals(
      merged.map(t => (t.id, t.kind, t.toWalletId, t.toAmountMinor, t.importKey, t.toImportKey)),
      Right((out.id, TxKind.Transfer, Some(savings.id), Some(5_000L), Some("out"), Some("in")))
    )
    val converted = Transfers.withWallet(income, checking, wallets, Set.empty)
    assertEquals(
      converted.map(t => (t.walletId, t.toWalletId, t.importKey, t.toImportKey, t.needsReview)),
      Right((checking.id, Some(savings.id), None, Some("in"), false))
    )
  }

  test("what can't become a transfer says why") {
    def why(t: Transaction, other: Wallet = savings, refunded: Set[TransactionId] = Set.empty) =
      Transfers.withWallet(t, other, wallets, refunded).left.toOption
    assertEquals(why(out, checking), Some(NotATransfer.SameWallet))
    assertEquals(why(out, euros), Some(NotATransfer.OtherCurrency))
    assertEquals(why(out, refunded = Set(out.id)), Some(NotATransfer.Refund))
    assertEquals(why(out.copy(splits = List(Split(food.id, 5_000, None)))), Some(NotATransfer.HasSplits))
    assertEquals(why(tx(checking, TxKind.Transfer, 1, d(3, 1), to = Some(savings))), Some(NotATransfer.AlreadyTransfer))
  }

  // ---- schedules ----

  private val monthly = schedule(Frequency.Monthly, d(1, 30)).copy(walletId = checking.id, amountMinor = 6_000)

  test("last day of the month, whatever its length") {
    val s = monthly.copy(startDate = d(1, 15), lastDayOfMonth = true)
    assertEquals((0 to 3).toList.flatMap(Periods.due(s, _)), List(d(1, 31), d(2, 28), d(3, 31), d(4, 30)))
  }

  test("a moved date changes one occurrence, and keeps the date that identifies it") {
    val s = monthly.copy(startDate = d(1, 10), nextIndex = 1, movedTo = Some(d(2, 6)))
    assertEquals(Periods.nextDue(s), Some(d(2, 6)))
    assertEquals(Periods.scheduled(s, 1), Some(d(2, 10)))
    assertEquals(Periods.occurrences(s, d(1, 1), d(3, 31)).map(_._2), List(d(2, 6), d(3, 10)))
    assertEquals(Periods.nextDue(s.advanced), Some(d(3, 10)))
    val Some((day, t)) = Drafts.payment(s, id, None, None, Nil, auto = true, Instant.EPOCH): @unchecked
    assertEquals((day, t.date, t.dueDate, t.needsReview), (d(2, 10), d(2, 6), Some(d(2, 10)), true))
  }

  test("refused: moving a payment past the ones around it") {
    val s = monthly.copy(startDate = d(1, 10), nextIndex = 1)
    assertEquals(List(d(1, 10), d(1, 11), d(3, 9), d(3, 10)).map(Periods.canMoveTo(s, _)), List(false, true, true, false))
  }

  // ---- calendar ----

  private def calendar(
      from: LocalDate,
      to: LocalDate,
      schedules: List[Schedule],
      today: LocalDate,
      moves: List[(WalletId, LocalDate, Long)] = Nil
  ) =
    Calendars.build(List(checking, euros), moves, schedules, Nil, Period(from, to), today, fx, usd).fold(e => fail(e.toString), identity)

  test("the balance follows what happened, then what is planned, and warns before a cash wallet goes below zero") {
    // 100.00 to start with, 10.00 spent on the 2nd, 60.00 due on the 10th of each month.
    val s   = monthly.copy(startDate = d(3, 10))
    val c   = calendar(d(3, 1), d(4, 30), List(s), today = d(3, 5), moves = List((checking.id, d(3, 2), -1_000L)))
    val bal = c.days.map(x => x.date -> x.balanceMinor).toMap
    assertEquals(
      List(d(3, 1), d(3, 2), d(3, 9), d(3, 10), d(4, 9), d(4, 10)).map(bal),
      List(10_000L, 9_000L, 9_000L, 3_000L, 3_000L, -3_000L)
    )
    assertEquals(
      c.lowBalances.map(l => (l.walletId, l.date, l.balanceMinor, l.causedBy.map(_.due))),
      List((checking.id, d(4, 10), -3_000L, Some(d(4, 10))))
    )
    assertEquals((c.expectedExpenseMinor, c.closingBalanceMinor), (12_000L, -3_000L))
  }

  test("an overdue payment counts tomorrow, a long overdue one doesn't, and today's balance is left alone") {
    val s = monthly.copy(startDate = d(3, 3), maxOccurrences = Some(1))
    assertEquals(calendar(d(3, 4), d(3, 6), List(s), today = d(3, 4)).days.map(_.balanceMinor), List(10_000L, 4_000L, 4_000L))
    assertEquals(calendar(d(5, 4), d(5, 6), List(s), today = d(5, 4)).days.map(_.balanceMinor), List(10_000L, 10_000L, 10_000L))
  }

  test("a calendar that starts later still counts the payments before it") {
    val s = monthly.copy(startDate = d(3, 10), maxOccurrences = Some(1))
    assertEquals(calendar(d(4, 1), d(4, 2), List(s), today = d(3, 5)).days.map(_.balanceMinor), List(4_000L, 4_000L))
  }

  test("a wallet already below zero isn't warned about again") {
    val s = monthly.copy(startDate = d(3, 10))
    assertEquals(calendar(d(3, 1), d(3, 31), List(s), today = d(3, 5), moves = List((checking.id, d(3, 2), -20_000L))).lowBalances, Nil)
  }
}
