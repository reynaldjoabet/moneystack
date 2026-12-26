package moneystack.accounting.http

import moneystack.accounting.domain.*
import moneystack.accounting.service.BankingService
import moneystack.platform.{Auth, HttpSupport, JsonHelper}
import moneystack.platform.HttpSupport.authed

import zio.*
import zio.http.*

import java.util.UUID

import AccountingRoutes.reply

/** Bank rules and the bank feed. */
final class BankingRoutes(auth: Auth, banking: BankingService) {

  import AccountingJson.given

  private val support = AccountingRoutes.support(auth)
  import support.*

  private val rules = Routes(
    Method.GET / "accountant" / "banking" / "rules"  -> handler((req: Request) => run(req)(_ => banking.rules)),
    Method.POST / "accountant" / "banking" / "rules" -> handler((req: Request) =>
      withBody[BankingService.NewRule, BankRule](req, Status.Created)((_, b) => banking.createRule(b))
    ),
    Method.POST / "accountant" / "banking" / "rules" / "run" -> handler((req: Request) => run(req)(u => banking.runRules(u))),
    Method.POST / "accountant" / "banking" / "rules" / uuid("id") / "active" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(_ =>
        JsonHelper.body[AccountingJson.ActiveBody](req).flatMap(b =>
          banking.setRuleActive(BankRuleId.assume(id), b.active).map(found =>
            Response.status(if (found) Status.NoContent else Status.NotFound)
          )
        )
      )
    )
  )

  private def transaction(id: UUID) = BankTransactionId.assume(id)

  private val feed = Routes(
    Method.POST / "accountant" / "banking" / "accounts" / uuid("id") / "transactions" -> handler((id: UUID, req: Request) =>
      withBody[List[BankingService.NewTransaction], BankingService.ImportResult](req)((u, rows) =>
        banking.importTransactions(AccountId.assume(id), rows, u)
      )
    ),
    Method.GET / "accountant" / "banking" / "transactions" -> handler((req: Request) =>
      authed(auth, req)(_ =>
        for {
          account <- HttpSupport.optional(req, "account")(HttpSupport.uuid("account id", AccountId.assume))
          status  <- HttpSupport.optional(req, "status")(BankTxStatus.parse)
          n       <- HttpSupport.limit(req)
          txs     <- banking.transactions(account, status, n)
        } yield JsonHelper.ok(txs)
      )
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid("id") / "categorize" -> handler((id: UUID, req: Request) =>
      withBody[AccountingJson.CategorizeBody, BankTransaction](req)((u, b) =>
        banking.categorize(transaction(id), b.accountId, b.contactId, u)
      )
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid("id") / "uncategorize" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(u => reply(banking.uncategorize(transaction(id), u)))
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid("id") / "exclude" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(_ => reply(banking.exclude(transaction(id))))
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid("id") / "restore" -> handler((id: UUID, req: Request) =>
      authed(auth, req)(_ => reply(banking.restore(transaction(id))))
    )
  )

  val routes: Routes[Any, Response] = rules ++ feed
}
