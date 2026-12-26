package moneystack.budget.http

import moneystack.domain.*
import moneystack.budget.domain.*
import moneystack.budget.service.*
import moneystack.platform.{Auth, FxQuote, HttpSupport, JsonHelper}
import moneystack.platform.HttpSupport.{authed, bad, Handled}

import io.circe.{Decoder, Encoder}
import zio.{Schedule as _, Tag as _, *}
import zio.http.*

import java.time.{LocalDate, YearMonth}
import java.util.UUID
import scala.util.Try

/**
 * The caller's budget under `/budget`; shared wallets are readable but only their owners write. The same paths,
 * parameters, bodies and statuses as the cats app's `BudgetRoutes`.
 */
final class BudgetRoutes(
    auth: Auth,
    defaultCurrency: CurrencyCode,
    money: MoneyService,
    plans: PlanService,
    insights: InsightService
) {

  import BudgetJson.given
  import BudgetRoutes.*

  // ---- answering ----

  /** Runs `io` for the signed-in caller and answers its result with `status`, or the status its error maps to. */
  private def run[A: Encoder](req: Request, status: Status = Status.Ok)(io: UserId => IO[BudgetError, A]): Handled =
    authed(auth, req)(u => io(u).mapBoth(failed, JsonHelper.respond(status, _)))

  /** As [[run]], decoding the body first. */
  private def withBody[B: Decoder, A: Encoder](req: Request, status: Status = Status.Ok)(io: (UserId, B) => IO[BudgetError, A]): Handled =
    authed(auth, req)(u => JsonHelper.body[B](req).flatMap(b => io(u, b).mapBoth(failed, JsonHelper.respond(status, _))))

  private def noContent(req: Request)(io: UserId => IO[BudgetError, Unit]): Handled =
    authed(auth, req)(u => io(u).mapBoth(failed, _ => Response.status(Status.NoContent)))

  /** 200 with the value, or 404 without a body, as the cats app answers a missing row in a toggle. */
  private def orNotFound[A: Encoder](found: Option[A]): Response =
    found.fold(Response.status(Status.NotFound))(JsonHelper.ok(_))

  // ---- query parameters ----

  private def currency(req: Request): IO[Response, CurrencyCode] =
    HttpSupport.withDefault(req, "currency", defaultCurrency)(s => CurrencyCode.either(s.toUpperCase))

  private def walletFilter(req: Request): IO[Response, Option[List[WalletId]]] =
    HttpSupport.all(req, "wallet")(HttpSupport.uuid("wallet id", WalletId.assume)).map(ws => Option.when(ws.nonEmpty)(ws))

  /** Period, currency and wallet filter, the arguments most insight routes share. */
  private def scoped(req: Request, wallets: Boolean): IO[Response, (Period, CurrencyCode, Option[List[WalletId]])] =
    for {
      ws     <- if (wallets) walletFilter(req) else ZIO.none
      (a, b) <- HttpSupport.period(req)
      _      <- ZIO.fail(bad("from must not be after to")).when(a.isAfter(b))
      ccy    <- currency(req)
    } yield (Period(a, b), ccy, ws)

  private def optionalBoolean(req: Request, name: String): IO[Response, Boolean] =
    HttpSupport.withDefault(req, name, false)(HttpSupport.boolean)

  private def optionalInt(req: Request, name: String, default: Int): IO[Response, Int] =
    HttpSupport.withDefault(req, name, default)(HttpSupport.int)

  // ---- routes ----

  private val wallets = Routes(
    Method.GET / "budget" / "wallets"  -> handler((req: Request) => run(req)(u => money.wallets(u))),
    Method.POST / "budget" / "wallets" -> handler((req: Request) =>
      withBody[MoneyService.NewWallet, Wallet](req, Status.Created)((u, b) => money.createWallet(u, b))
    ),
    Method.POST / "budget" / "wallets" / uuid("id") / "archive" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(u =>
        JsonHelper.body[BudgetJson.ArchiveBody](req).flatMap(b =>
          money.setWalletArchived(u, WalletId.assume(id), b.archived).map(orNotFound)
        )
      )
    ),
    Method.POST / "budget" / "wallets" / uuid("id") / "shares" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(u =>
        JsonHelper.body[BudgetJson.ShareBody](req).flatMap(b =>
          money.shareWallet(u, WalletId.assume(id), b.userId).mapBoth(failed, _ => Response.status(Status.NoContent))
        )
      )
    ),
    Method.DELETE / "budget" / "wallets" / uuid("id") / "shares" / uuid("member") -> handler((id: UUID, member: UUID, req: Request) =>
      noContent(req)(u => money.unshareWallet(u, WalletId.assume(id), UserId.assume(member)))
    ),
    Method.POST / "budget" / "wallets" / uuid("id") / "import" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(u =>
        for {
          dry  <- optionalBoolean(req, "dryRun")
          body <- req.body.asString.orElseFail(bad("could not read the request body"))
          out  <- money.importCsv(u, WalletId.assume(id), body, dry).mapBoth(failed, JsonHelper.ok(_))
        } yield out
      )
    )
  )

  private val catalogue = Routes(
    Method.GET / "budget" / "categories"  -> handler((req: Request) => run(req)(u => money.categories(u))),
    Method.POST / "budget" / "categories" -> handler((req: Request) =>
      withBody[MoneyService.NewCategory, Category](req, Status.Created)((u, b) => money.createCategory(u, b))
    ),
    Method.POST / "budget" / "categories" / uuid("id") / "archive" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(u =>
        JsonHelper.body[BudgetJson.ArchiveBody](req).flatMap(b =>
          money.setCategoryArchived(u, CategoryId.assume(id), b.archived).map(orNotFound)
        )
      )
    ),
    Method.PUT / "budget" / "categories" / uuid("id") / "default-tags" -> handler((id: UUID, req: Request) =>
      withBody[BudgetJson.DefaultTagsBody, MoneyService.DefaultTags](req)((u, b) =>
        money.setDefaultTags(u, CategoryId.assume(id), b.tags, b.applyToExisting.getOrElse(false))
      )
    ),
    Method.GET / "budget" / "payees"  -> handler((req: Request) => run(req)(u => money.payees(u))),
    Method.POST / "budget" / "payees" -> handler((req: Request) =>
      withBody[MoneyService.NewPayee, Payee](req, Status.Created)((u, b) => money.createPayee(u, b))
    ),
    Method.GET / "budget" / "tags"  -> handler((req: Request) => run(req)(u => money.tags(u))),
    Method.POST / "budget" / "tags" -> handler((req: Request) =>
      withBody[BudgetJson.TagBody, Tag](req, Status.Created)((u, b) => money.createTag(u, b.name))
    ),
    Method.PUT / "budget" / "tags" / uuid("id") / "target" -> handler((id: UUID, req: Request) =>
      withBody[BudgetJson.TagTargetBody, Tag](req)((u, b) => money.setTagTarget(u, TagId.assume(id), b.targetPct))
    ),
    Method.PUT / "budget" / "fx-rates" -> handler((req: Request) =>
      withBody[List[FxQuote], Map[String, Int]](req)((_, rs) => money.addRates(rs).map(n => Map("saved" -> n)))
    )
  )

  private val transactions = Routes(
    Method.GET / "budget" / "transactions" -> handler((req: Request) =>
      authed(auth, req)(u =>
        for {
          ws     <- walletFilter(req)
          cat    <- HttpSupport.optional(req, "category")(HttpSupport.uuid("category id", CategoryId.assume))
          q      <- HttpSupport.optional(req, "q")(HttpSupport.text)
          (a, b) <- HttpSupport.period(req)
          l      <- HttpSupport.limit(req)
          tags   <- HttpSupport.all(req, "tag")(HttpSupport.uuid("tag id", TagId.assume))
          not    <- HttpSupport.all(req, "excludeTag")(HttpSupport.uuid("tag id", TagId.assume))
          min    <- HttpSupport.optional(req, "minAmountMinor")(HttpSupport.long)
          max    <- HttpSupport.optional(req, "maxAmountMinor")(HttpSupport.long)
          ccy    <- HttpSupport.optional(req, "currency")(s => CurrencyCode.either(s.toUpperCase))
          txs    <- money.transactions(u, MoneyService.Filter(ws.flatMap(_.headOption), cat, q, a, b, l, tags, not, min, max, ccy))
            .mapError(failed)
        } yield JsonHelper.ok(txs)
      )
    ),
    Method.POST / "budget" / "transactions" -> handler((req: Request) =>
      withBody[MoneyService.NewTransaction, Transaction](req, Status.Created)((u, b) => money.addTransaction(u, b))
    ),
    Method.PUT / "budget" / "transactions" / uuid("id") -> handler((id: UUID, req: Request) =>
      withBody[MoneyService.NewTransaction, Transaction](req)((u, b) => money.updateTransaction(u, TransactionId.assume(id), b))
    ),
    // Bulk: excludes the listed transactions from reports and budgets, or brings them back.
    Method.POST / "budget" / "transactions" / "exclude-from-stats" -> handler((req: Request) =>
      withBody[BudgetJson.ExcludeFromStatsBody, Map[String, Int]](req)((u, b) =>
        money.setExcludeFromStats(u, b.ids, b.excluded).map(n => Map("updated" -> n))
      )
    ),
    Method.DELETE / "budget" / "transactions" / uuid("id") -> handler((id: UUID, req: Request) =>
      noContent(req)(u => money.deleteTransaction(u, TransactionId.assume(id)))
    ),
    Method.GET / "budget" / "export" -> handler((req: Request) =>
      authed(auth, req)(u =>
        HttpSupport.period(req).flatMap((a, b) => money.exportCsv(u, a, b)).map(csv =>
          Response(Status.Ok, Headers(Header.ContentType(MediaType.text.csv)), zio.http.Body.fromString(csv))
        )
      )
    )
  )

  private def updated(n: Int): Map[String, Int] = Map("updated" -> n)

  private val reviewAndTransfers = Routes(
    Method.GET / "budget" / "review" -> handler((req: Request) =>
      authed(auth, req)(u => HttpSupport.limit(req).flatMap(l => money.review(u, l)).map(JsonHelper.ok(_)))
    ),
    Method.POST / "budget" / "review" / "done" -> handler((req: Request) =>
      withBody[BudgetJson.ReviewedBody, Map[String, Int]](req)((u, b) => money.markReviewed(u, b.ids).map(updated))
    ),
    // Bulk: makes the listed expenses transfers to a wallet, and the listed income transfers from it.
    Method.POST / "budget" / "transactions" / "to-transfers" -> handler((req: Request) =>
      withBody[BudgetJson.ToTransfersBody, MoneyService.BulkTransfer](req)((u, b) =>
        money.toTransfers(u, b.ids, b.walletId, b.dryRun.getOrElse(false))
      )
    ),
    Method.GET / "budget" / "transfers" / "suggestions" -> handler((req: Request) =>
      authed(auth, req)(u =>
        for {
          (a, b) <- HttpSupport.period(req)
          score  <- optionalInt(req, "minScore", 0)
          l      <- HttpSupport.limit(req)
          out    <- money.transferSuggestions(u, Period(a, b), score, l)
        } yield JsonHelper.ok(out)
      )
    ),
    Method.POST / "budget" / "transfers" / "link" -> handler((req: Request) =>
      withBody[BudgetJson.TransferPairsBody, MoneyService.LinkedTransfers](req)((u, b) => money.linkTransfers(u, b.pairs))
    ),
    Method.GET / "budget" / "transfers" / "rejected"  -> handler((req: Request) => run(req)(u => money.rejectedTransfers(u))),
    Method.POST / "budget" / "transfers" / "rejected" -> handler((req: Request) =>
      withBody[BudgetJson.TransferPairsBody, Map[String, Int]](req)((u, b) => money.rejectTransfers(u, b.pairs).map(updated))
    ),
    Method.DELETE / "budget" / "transfers" / "rejected" / uuid("expense") / uuid("income") ->
      handler((expense: UUID, income: UUID, req: Request) =>
        noContent(req)(u =>
          money.restoreRejected(u, MoneyService.TransferPair(TransactionId.assume(expense), TransactionId.assume(income)))
        )
      )
  )

  private val rules = Routes(
    Method.GET / "budget" / "rules"  -> handler((req: Request) => run(req)(u => money.rules(u))),
    Method.POST / "budget" / "rules" -> handler((req: Request) =>
      withBody[MoneyService.NewRule, Rule](req, Status.Created)((u, b) => money.createRule(u, b))
    ),
    Method.DELETE / "budget" / "rules" / uuid("id") -> handler((id: UUID, req: Request) =>
      noContent(req)(u => money.deleteRule(u, RuleId.assume(id)))
    ),
    Method.POST / "budget" / "rules" / uuid("id") / "run" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(u =>
        optionalBoolean(req, "apply").flatMap(apply =>
          money.runRuleOnHistory(u, RuleId.assume(id), apply).mapBoth(failed, JsonHelper.ok(_))
        )
      )
    )
  )

  private val importsAndTrash = Routes(
    Method.GET / "budget" / "imports"                 -> handler((req: Request) => run(req)(u => money.imports(u))),
    Method.DELETE / "budget" / "imports" / uuid("id") -> handler((id: UUID, req: Request) =>
      run(req)(u => money.undoImport(u, ImportId.assume(id)).map(n => Map("deleted" -> n)))
    ),
    Method.GET / "budget" / "trash"                           -> handler((req: Request) => run(req)(u => money.trash(u))),
    Method.POST / "budget" / "trash" / uuid("id") / "restore" -> handler((id: UUID, req: Request) =>
      run(req)(u => money.restoreTransaction(u, TransactionId.assume(id)))
    ),
    Method.DELETE / "budget" / "trash" -> handler((req: Request) => run(req)(u => money.emptyTrash(u).map(n => Map("deleted" -> n))))
  )

  private def periodStart(s: String): IO[Response, LocalDate] = ZIO.fromEither(HttpSupport.date(s)).mapError(bad)

  private val budgets = Routes(
    Method.GET / "budget" / "budgets" -> handler((req: Request) =>
      authed(auth, req)(u => HttpSupport.asOf(req).flatMap(d => plans.budgets(u, d).mapBoth(failed, JsonHelper.ok(_))))
    ),
    Method.POST / "budget" / "budgets" -> handler((req: Request) =>
      withBody[PlanService.NewBudget, Budget](req, Status.Created)((u, b) => plans.createBudget(u, b))
    ),
    Method.DELETE / "budget" / "budgets" / uuid("id") -> handler((id: UUID, req: Request) =>
      noContent(req)(u => plans.deleteBudget(u, BudgetId.assume(id)))
    ),
    Method.PUT / "budget" / "budgets" / uuid("id") / "periods" / string("start") / "note" ->
      handler((id: UUID, start: String, req: Request) =>
        periodStart(start).flatMap(day =>
          withBody[BudgetJson.PeriodNoteBody, BudgetPeriodMark](req)((u, b) => plans.setPeriodNote(u, BudgetId.assume(id), day, b.note))
        )
      ),
    Method.PUT / "budget" / "budgets" / uuid("id") / "periods" / string("start") / "rollover-reset" ->
      handler((id: UUID, start: String, req: Request) =>
        periodStart(start).flatMap(day =>
          withBody[BudgetJson.RolloverResetBody, BudgetPeriodMark](req)((u, b) =>
            plans.setRolloverReset(u, BudgetId.assume(id), day, b.reset)
          )
        )
      ),
    Method.GET / "budget" / "budgets" / uuid("id") / "history" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(u =>
        (HttpSupport.asOf(req) <*> optionalInt(req, "periods", 6)).flatMap((d, n) =>
          plans.budgetHistory(u, BudgetId.assume(id), d, n).mapBoth(failed, JsonHelper.ok(_))
        )
      )
    ),
    Method.GET / "budget" / "budgets" / uuid("id") / "averages" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(u =>
        (HttpSupport.asOf(req) <*> optionalInt(req, "periods", PlanService.MaxAveragePeriods)).flatMap((d, n) =>
          plans.budgetAverages(u, BudgetId.assume(id), d, n).mapBoth(failed, JsonHelper.ok(_))
        )
      )
    ),
    Method.GET / "budget" / "budgets" / uuid("id") / "transactions" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(u =>
        HttpSupport.asOf(req).flatMap(d => plans.budgetTransactions(u, BudgetId.assume(id), d).mapBoth(failed, JsonHelper.ok(_)))
      )
    )
  )

  private val schedules = Routes(
    Method.GET / "budget" / "schedules"  -> handler((req: Request) => run(req)(u => plans.schedules(u))),
    Method.POST / "budget" / "schedules" -> handler((req: Request) =>
      withBody[PlanService.NewSchedule, Schedule](req, Status.Created)((u, b) => plans.createSchedule(u, b))
    ),
    Method.POST / "budget" / "schedules" / "process" -> handler((req: Request) =>
      authed(auth, req)(u => HttpSupport.asOf(req).flatMap(d => plans.processDue(u, d)).map(n => JsonHelper.ok(Map("recorded" -> n))))
    ),
    Method.POST / "budget" / "schedules" / uuid("id") / "active" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(u =>
        JsonHelper.body[BudgetJson.ActiveBody](req).flatMap(b =>
          plans.setScheduleActive(u, ScheduleId.assume(id), b.active).map(orNotFound)
        )
      )
    ),
    Method.POST / "budget" / "schedules" / uuid("id") / "pay" -> handler((id: UUID, req: Request) =>
      withBody[BudgetJson.PayBody, Transaction](req, Status.Created)((u, b) => plans.pay(u, ScheduleId.assume(id), b.date, b.amountMinor))
    ),
    Method.POST / "budget" / "schedules" / uuid("id") / "skip" -> handler((id: UUID, req: Request) =>
      run(req)(u => plans.skip(u, ScheduleId.assume(id)).map(next => Map("nextDue" -> next)))
    ),
    Method.PUT / "budget" / "schedules" / uuid("id") / "next-date" -> handler((id: UUID, req: Request) =>
      withBody[BudgetJson.NextDateBody, Schedule](req)((u, b) => plans.moveNext(u, ScheduleId.assume(id), b.date))
    ),
    // From the first to the last day of this month, unless the caller says otherwise.
    Method.GET / "budget" / "calendar" -> handler((req: Request) =>
      authed(auth, req)(u =>
        for {
          t    <- HttpSupport.today
          from <- HttpSupport.withDefault(req, "from", t.withDayOfMonth(1))(HttpSupport.date)
          to   <- HttpSupport.withDefault(req, "to", YearMonth.from(from).atEndOfMonth)(HttpSupport.date)
          _    <- ZIO.fail(bad("from must not be after to")).when(from.isAfter(to))
          ccy  <- currency(req)
          out  <- plans.calendar(u, Period(from, to), t, ccy).mapBoth(failed, JsonHelper.ok(_))
        } yield out
      )
    ),
    Method.GET / "budget" / "upcoming" -> handler((req: Request) =>
      authed(auth, req)(u =>
        (HttpSupport.today <*> optionalInt(req, "days", 30)).flatMap((t, days) => plans.upcoming(u, t, days.max(0).min(366)))
          .map(JsonHelper.ok(_))
      )
    ),
    Method.GET / "budget" / "subscriptions" / "cost" -> handler((req: Request) =>
      authed(auth, req)(u =>
        (currency(req) <*> HttpSupport.today).flatMap((ccy, t) => plans.subscriptionCost(u, ccy, t).mapBoth(failed, JsonHelper.ok(_)))
      )
    )
  )

  private val objectives = Routes(
    Method.GET / "budget" / "objectives"  -> handler((req: Request) => run(req)(u => plans.objectives(u))),
    Method.POST / "budget" / "objectives" -> handler((req: Request) =>
      withBody[PlanService.NewObjective, Objective](req, Status.Created)((u, b) => plans.createObjective(u, b))
    ),
    Method.POST / "budget" / "objectives" / uuid("id") / "archive" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(u =>
        JsonHelper.body[BudgetJson.ArchiveBody](req).flatMap(b =>
          plans.setObjectiveArchived(u, ObjectiveId.assume(id), b.archived).map(orNotFound)
        )
      )
    )
  )

  /** An insight over `scoped` parameters, answered as JSON. */
  private def insight[A: Encoder](req: Request, wallets: Boolean = true)(
      io: (UserId, Period, CurrencyCode, Option[List[WalletId]]) => IO[BudgetError, A]
  ): Handled =
    authed(auth, req)(u => scoped(req, wallets).flatMap((p, ccy, ws) => io(u, p, ccy, ws).mapBoth(failed, JsonHelper.ok(_))))

  private val insightRoutes = Routes(
    Method.GET / "budget" / "insights" / "summary" -> handler((req: Request) =>
      insight(req)((u, p, ccy, ws) => insights.summary(u, p, ccy, ws))
    ),
    Method.GET / "budget" / "insights" / "categories" -> handler((req: Request) =>
      HttpSupport.withDefault(req, "kind", CategoryKind.Expense)(CategoryKind.parse).flatMap(kind =>
        insight(req)((u, p, ccy, ws) => insights.categories(u, p, kind, ccy, ws))
      )
    ),
    Method.GET / "budget" / "insights" / "trend" -> handler((req: Request) =>
      HttpSupport.withDefault(req, "bucket", Bucket.Month)(Bucket.parse).flatMap(bucket =>
        insight(req)((u, p, ccy, ws) => insights.trend(u, p, bucket, ccy, ws))
      )
    ),
    // These take no wallet filter; like the cats app, they ignore a `wallet` parameter.
    Method.GET / "budget" / "insights" / "compare" -> handler((req: Request) =>
      insight(req, wallets = false)((u, p, ccy, _) => insights.compare(u, p, ccy))
    ),
    Method.GET / "budget" / "insights" / "cashflow" -> handler((req: Request) =>
      insight(req, wallets = false)((u, p, ccy, _) => insights.cashflow(u, p, ccy))
    ),
    Method.GET / "budget" / "insights" / "balances" -> handler((req: Request) =>
      authed(auth, req)(u =>
        (HttpSupport.asOf(req) <*> currency(req)).flatMap((d, ccy) => insights.balances(u, d, ccy).mapBoth(failed, JsonHelper.ok(_)))
      )
    ),
    Method.GET / "budget" / "insights" / "balance-history" -> handler((req: Request) =>
      insight(req, wallets = false)((u, p, ccy, _) => insights.balanceHistory(u, p, ccy))
    ),
    Method.GET / "budget" / "insights" / "streak" -> handler((req: Request) =>
      authed(auth, req)(u => HttpSupport.today.flatMap(insights.streak(u, _)).map(JsonHelper.ok(_)))
    ),
    Method.GET / "budget" / "insights" / "tags" -> handler((req: Request) =>
      (HttpSupport.all(req, "tag")(HttpSupport.uuid("tag id", TagId.assume)) <*> optionalBoolean(req, "transfers")).flatMap((tags, tr) =>
        insight(req, wallets = false)((u, p, ccy, _) => insights.tags(u, p, tags, ccy, tr))
      )
    ),
    Method.GET / "budget" / "insights" / "unbudgeted" -> handler((req: Request) =>
      insight(req, wallets = false)((u, p, ccy, _) => plans.unbudgeted(u, p, ccy))
    ),
    Method.GET / "budget" / "insights" / "unbudgeted" / "transactions" -> handler((req: Request) =>
      insight(req, wallets = false)((u, p, ccy, _) => plans.unbudgetedTransactions(u, p, ccy))
    ),
    Method.GET / "budget" / "insights" / "recap" -> handler((req: Request) =>
      authed(auth, req)(u =>
        for {
          t     <- HttpSupport.today
          month <- HttpSupport.withDefault(req, "month", YearMonth.from(t))(s =>
            Try(YearMonth.parse(s)).toOption.toRight(s"invalid month: $s (expected YYYY-MM)")
          )
          ccy <- currency(req)
          out <- insights.recap(u, month, ccy).mapBoth(failed, JsonHelper.ok(_))
        } yield out
      )
    )
  )

  val routes: Routes[Any, Response] =
    wallets ++ catalogue ++ transactions ++ reviewAndTransfers ++ rules ++ importsAndTrash ++ budgets ++ schedules ++ objectives ++
      insightRoutes
}

object BudgetRoutes {

  /**
   * The status each error answers with. No `case _`: a new error doesn't compile until it has one. The body is the
   * error's own description, as in the cats app; none of them hold anything internal.
   */
  def failed(err: BudgetError): Response = {
    import BudgetError.*
    val body = Map("error" -> err.toString)
    err match {
      case WalletNotFound(_) | CategoryNotFound(_) | PayeeNotFound(_) | TagNotFound(_) | TransactionNotFound(_) | BudgetNotFound(_) |
          ScheduleNotFound(_) | ObjectiveNotFound(_) | RuleNotFound(_) | ImportNotFound(_) => JsonHelper.respond(Status.NotFound, body)
      case ReadOnlyWallet(_)                                               => JsonHelper.respond(Status.Forbidden, body)
      case ScheduleFinished(_) | AlreadyRecorded(_, _) | RestoreBlocked(_) => JsonHelper.respond(Status.Conflict, body)
      case ImportFailed(errors)                                            => JsonHelper.respond(Status.BadRequest, Map("errors" -> errors))
      case Invalid(_) | MissingFxRate(_, _)                                => JsonHelper.respond(Status.BadRequest, body)
    }
  }
}
