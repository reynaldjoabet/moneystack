package moneystack.accounting.http

import moneystack.accounting.domain.LedgerError
import moneystack.accounting.service.*
import moneystack.platform.{Auth, JsonHelper, RouteSupport}

import io.circe.Encoder
import zio.*
import zio.http.*

/** Every accountant route under `/accountant`, with the statuses the cats app's `RouteSupport` answers. */
object AccountingRoutes {

  def apply(
      auth: Auth,
      ledger: LedgerService,
      catalog: CatalogService,
      trade: TradeService,
      banking: BankingService,
      workflow: WorkflowService,
      cash: CashService
  ): Routes[Any, Response] =
    LedgerRoutes(auth, ledger).routes ++
      TradeRoutes(auth, catalog, trade).routes ++
      BankingRoutes(auth, banking).routes ++
      WorkflowRoutes(auth, workflow, cash).routes

  private[http] def support(auth: Auth): RouteSupport[LedgerError] = RouteSupport[LedgerError](auth, failed)

  /** Answers a service result with `status`, or the status of its domain error. */
  private[http] def reply[A: Encoder](io: IO[LedgerError, A], status: Status = Status.Ok): IO[Response, Response] =
    io.mapBoth(failed, JsonHelper.respond(status, _))

  /** The status each domain error maps to; a new error that isn't listed doesn't compile. */
  def failed(err: LedgerError): Response = {
    import LedgerError.*
    val status = err match {
      case EntryNotFound(_) | DocumentNotFound(_) | SettlementNotFound(_) | BankTransactionNotFound(_) | DraftNotFound(_) |
          RecurringNotFound(_) | ReconciliationNotFound(_) => Status.NotFound
      case PeriodLocked(_, _) | AlreadyReversed(_, _) | DuplicateAccountCode(_) | DuplicateCode(_, _) | DuplicatePosting(_, _) |
          AlreadyVoided(_) | DocumentHasPayments | InvalidTransactionState(_, _) | InsufficientStock(_, _, _) |
          StockAlreadyConsumed(_, _, _) | OverAllocation(_, _, _) | ReconciliationClosed | ReconciliationUnbalanced(_) =>
        Status.Conflict
      case TooFewLines | Unbalanced(_, _) | UnknownAccount(_) | InactiveAccount(_) | CurrencyMismatch(_, _, _) |
          MissingExchangeRate(_, _) | UnknownParent(_) | ParentTypeMismatch(_, _) | InvalidPeriod(_, _) | UnknownContact(_) |
          InactiveContact(_) | ContactKindMismatch(_, _) | UnknownTaxRate(_) | InactiveTaxRate(_) | UnknownItem(_) | InactiveItem(_) |
          NotAnInventoryItem(_) | WrongAccountType(_, _) | NoLines | ZeroTotal | LineAccountRequired(_) | LinePriceRequired(_) |
          DueBeforeIssue(_, _) | VoidBeforeIssue(_, _) | AllocationMismatch(_, _) | InvalidRule(_) | InvalidDraft(_) |
          LineNotOnAccount(_, _) =>
        Status.BadRequest
    }
    JsonHelper.error(status, err.toString)
  }
}
