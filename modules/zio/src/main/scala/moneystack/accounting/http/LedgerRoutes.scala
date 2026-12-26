package moneystack.accounting.http

import moneystack.domain.*
import moneystack.accounting.domain.*
import moneystack.accounting.service.LedgerService
import moneystack.platform.{Auth, HttpSupport, JsonHelper}
import moneystack.platform.HttpSupport.authed

import zio.*
import zio.http.*

import java.util.UUID

import AccountingRoutes.reply

/** Chart of accounts, journal, exchange rates, period lock, and the core statements. */
final class LedgerRoutes(auth: Auth, ledger: LedgerService) {

  import AccountingJson.given

  private val support = AccountingRoutes.support(auth)
  import support.*

  private val accounts = Routes(
    Method.GET / "accountant" / "ledger" / "accounts"  -> handler((req: Request) => run(req)(_ => ledger.accounts)),
    Method.POST / "accountant" / "ledger" / "accounts" -> handler((req: Request) =>
      withBody[AccountingJson.CreateAccountBody, Account](req, Status.Created)((_, b) =>
        ledger.createAccount(LedgerService.NewAccount(b.code, b.name, b.accountType, b.currency, b.parentId))
      )
    ),
    Method.POST / "accountant" / "ledger" / "accounts" / uuid("id") / "active" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(_ =>
        JsonHelper.body[AccountingJson.ActiveBody](req).flatMap(b => ledger.setActive(AccountId.assume(id), b.active).map(orNotFound))
      )
    )
  )

  private val journal = Routes(
    Method.GET / "accountant" / "ledger" / "entries" -> handler((req: Request) =>
      authed(auth, req)(_ =>
        for {
          (f, t) <- HttpSupport.period(req)
          n      <- HttpSupport.limit(req)
          es     <- ledger.entries(f, t, n)
        } yield JsonHelper.ok(es)
      )
    ),
    Method.GET / "accountant" / "ledger" / "entries" / uuid("id") -> handler((id: UUID, req: Request) =>
      authed(auth, req)(_ => ledger.entry(JournalEntryId.assume(id)).map(orNotFound))
    ),
    Method.POST / "accountant" / "ledger" / "entries" -> handler((req: Request) =>
      withBody[AccountingJson.PostJournalBody, JournalEntry](req, Status.Created)((u, b) =>
        ledger.post(LedgerService.Draft(b.date, b.reference, b.memo, b.currency, b.exchangeRate, b.lines), u)
      )
    ),
    Method.POST / "accountant" / "ledger" / "entries" / uuid("id") / "reverse" -> handler((id: UUID, req: Request) =>
      withBody[AccountingJson.DateBody, JournalEntry](req, Status.Created)((u, b) => ledger.reverse(JournalEntryId.assume(id), b.date, u))
    )
  )

  private val rates = Routes(
    Method.PUT / "accountant" / "ledger" / "rates" -> handler((req: Request) =>
      authed(auth, req)(_ =>
        JsonHelper.body[AccountingJson.SetRateBody](req).flatMap(b =>
          ledger.setRate(FxRate(b.currency, b.date, b.rate)).as(Response.status(Status.NoContent))
        )
      )
    ),
    Method.GET / "accountant" / "ledger" / "rates" / string("currency") -> handler((currency: String, req: Request) =>
      authed(auth, req)(_ =>
        ZIO.fromEither(CurrencyCode.either(currency)).mapError(HttpSupport.bad).flatMap(c => ledger.rates(c).map(JsonHelper.ok(_)))
      )
    )
  )

  private val lock = Routes(
    Method.GET / "accountant" / "ledger" / "lock" -> handler((req: Request) =>
      authed(auth, req)(_ => ledger.lock.map(_.fold(Response.status(Status.NoContent))(JsonHelper.ok(_))))
    ),
    Method.PUT / "accountant" / "ledger" / "lock" -> handler((req: Request) =>
      authed(auth, req)(u =>
        JsonHelper.body[AccountingJson.SetLockBody](req).flatMap { b =>
          (b.unlockFrom, b.unlockTo) match {
            case (Some(f), Some(t)) if f.isAfter(t) => ZIO.fail(HttpSupport.bad("unlockFrom must not be after unlockTo"))
            case (Some(_), None) | (None, Some(_))  => ZIO.fail(HttpSupport.bad("unlockFrom and unlockTo must be given together"))
            case _                                  =>
              for {
                now <- Clock.instant
                l = LedgerLock(b.lockThrough, b.unlockFrom, b.unlockTo, b.reason, u, now)
                _ <- ledger.setLock(l)
              } yield JsonHelper.ok(l)
          }
        }
      )
    ),
    Method.DELETE / "accountant" / "ledger" / "lock" -> handler((req: Request) =>
      authed(auth, req)(_ => ledger.clearLock.as(Response.status(Status.NoContent)))
    )
  )

  private val statements = Routes(
    Method.GET / "accountant" / "reports" / "trial-balance" -> handler((req: Request) =>
      authed(auth, req)(_ => HttpSupport.asOf(req).flatMap(ledger.trialBalance).map(JsonHelper.ok(_)))
    ),
    Method.GET / "accountant" / "reports" / "balance-sheet" -> handler((req: Request) =>
      authed(auth, req)(_ => HttpSupport.asOf(req).flatMap(ledger.balanceSheet).map(JsonHelper.ok(_)))
    ),
    Method.GET / "accountant" / "reports" / "profit-and-loss" -> handler((req: Request) =>
      authed(auth, req)(_ => HttpSupport.period(req).flatMap((f, t) => reply(ledger.profitAndLoss(f, t))))
    ),
    // `from` defaults to the first of this month here, not of the year.
    Method.GET / "accountant" / "reports" / "general-ledger" -> handler((req: Request) =>
      authed(auth, req)(_ =>
        for {
          today   <- HttpSupport.today
          from    <- HttpSupport.withDefault(req, "from", today.withDayOfMonth(1))(HttpSupport.date)
          to      <- HttpSupport.withDefault(req, "to", today)(HttpSupport.date)
          account <- HttpSupport.optional(req, "account")(HttpSupport.uuid("account id", AccountId.assume))
          out     <- reply(ledger.generalLedger(from, to, account))
        } yield out
      )
    )
  )

  val routes: Routes[Any, Response] = accounts ++ journal ++ rates ++ lock ++ statements
}
