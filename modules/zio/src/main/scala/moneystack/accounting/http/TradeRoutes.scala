package moneystack.accounting.http

import moneystack.accounting.domain.*
import moneystack.accounting.service.{CatalogService, TradeService}
import moneystack.platform.{Auth, HttpSupport, JsonHelper}
import moneystack.platform.HttpSupport.authed

import zio.*
import zio.http.*

import java.util.UUID

import AccountingRoutes.reply

/** Contacts, tax rates, items and inventory, invoices and bills, receipts and bill payments, and their reports. */
final class TradeRoutes(auth: Auth, catalog: CatalogService, trade: TradeService) {

  import AccountingJson.given

  private val support = AccountingRoutes.support(auth)
  import support.*

  /** `POST .../{id}/active` with `{"active": ...}`: 200 with the row, 404 without one. */
  private def toggle[A: io.circe.Encoder](req: Request)(set: Boolean => UIO[Option[A]]): HttpSupport.Handled =
    authed(auth, req)(_ => JsonHelper.body[AccountingJson.ActiveBody](req).flatMap(b => set(b.active)).map(orNotFound))

  private val catalogue = Routes(
    Method.GET / "accountant" / "contacts" -> handler((req: Request) =>
      authed(auth, req)(_ =>
        HttpSupport.optional(req, "kind")(ContactKind.parse).flatMap(k => catalog.contacts(k)).map(JsonHelper.ok(_))
      )
    ),
    Method.POST / "accountant" / "contacts" -> handler((req: Request) =>
      withBody[CatalogService.NewContact, Contact](req, Status.Created)((_, b) => catalog.createContact(b))
    ),
    Method.POST / "accountant" / "contacts" / uuid("id") / "active" -> handler((id: UUID, req: Request) =>
      toggle(req)(catalog.setContactActive(ContactId.assume(id), _))
    ),
    Method.GET / "accountant" / "tax-rates"  -> handler((req: Request) => run(req)(_ => catalog.taxRates)),
    Method.POST / "accountant" / "tax-rates" -> handler((req: Request) =>
      withBody[CatalogService.NewTaxRate, TaxRate](req, Status.Created)((_, b) => catalog.createTaxRate(b))
    ),
    Method.POST / "accountant" / "tax-rates" / uuid("id") / "active" -> handler((id: UUID, req: Request) =>
      toggle(req)(catalog.setTaxRateActive(TaxRateId.assume(id), _))
    ),
    Method.GET / "accountant" / "items"  -> handler((req: Request) => run(req)(_ => catalog.items)),
    Method.POST / "accountant" / "items" -> handler((req: Request) =>
      withBody[CatalogService.NewItem, Item](req, Status.Created)((_, b) => catalog.createItem(b))
    ),
    Method.POST / "accountant" / "items" / uuid("id") / "active" -> handler((id: UUID, req: Request) =>
      toggle(req)(catalog.setItemActive(ItemId.assume(id), _))
    ),
    Method.GET / "accountant" / "inventory" / "adjustments" -> handler((req: Request) =>
      authed(auth, req)(_ => HttpSupport.limit(req).flatMap(trade.adjustments).map(JsonHelper.ok(_)))
    ),
    Method.POST / "accountant" / "inventory" / "adjustments" -> handler((req: Request) =>
      withBody[TradeService.NewAdjustment, InventoryAdjustment](req, Status.Created)((u, b) => trade.adjustStock(b, u))
    )
  )

  /** `/accountant/invoices` or `/accountant/bills`. */
  private def documents(segment: String, kind: DocumentKind) = Routes(
    Method.GET / "accountant" / segment -> handler((req: Request) =>
      authed(auth, req)(_ =>
        for {
          contact <- HttpSupport.optional(req, "contact")(HttpSupport.uuid("contact id", ContactId.assume))
          (f, t)  <- HttpSupport.period(req)
          n       <- HttpSupport.limit(req)
          ds      <- trade.documents(kind, f, t, contact, n)
        } yield JsonHelper.ok(ds)
      )
    ),
    Method.POST / "accountant" / segment -> handler((req: Request) =>
      withBody[TradeService.NewDocument, DocumentDetails](req, Status.Created)((u, b) => trade.createDocument(kind, b, u))
    ),
    Method.GET / "accountant" / segment / uuid("id") -> handler((id: UUID, req: Request) =>
      authed(auth, req)(_ => trade.document(DocumentId.assume(id)).map(d => orNotFound(d.filter(_.document.kind == kind))))
    ),
    Method.POST / "accountant" / segment / uuid("id") / "void" -> handler((id: UUID, req: Request) =>
      withBody[AccountingJson.DateBody, DocumentDetails](req)((u, b) => trade.voidDocument(DocumentId.assume(id), b.date, u))
    )
  )

  /** `/accountant/receipts` or `/accountant/bill-payments`. */
  private def settlements(segment: String, kind: DocumentKind) = Routes(
    Method.GET / "accountant" / segment -> handler((req: Request) =>
      authed(auth, req)(_ =>
        for {
          (f, t) <- HttpSupport.period(req)
          n      <- HttpSupport.limit(req)
          ss     <- trade.settlements(kind, f, t, n)
        } yield JsonHelper.ok(ss)
      )
    ),
    Method.POST / "accountant" / segment -> handler((req: Request) =>
      withBody[TradeService.NewSettlement, SettlementDetails](req, Status.Created)((u, b) => trade.settle(kind, b, u))
    ),
    Method.GET / "accountant" / segment / uuid("id") -> handler((id: UUID, req: Request) =>
      authed(auth, req)(_ => trade.settlement(SettlementId.assume(id)).map(s => orNotFound(s.filter(_.settlement.kind == kind))))
    ),
    Method.POST / "accountant" / segment / uuid("id") / "void" -> handler((id: UUID, req: Request) =>
      withBody[AccountingJson.DateBody, SettlementDetails](req)((u, b) => trade.voidSettlement(SettlementId.assume(id), b.date, u))
    )
  )

  private val reports = Routes(
    Method.GET / "accountant" / "reports" / "ar-aging" -> handler((req: Request) =>
      authed(auth, req)(_ => HttpSupport.asOf(req).flatMap(trade.aging(DocumentKind.Invoice, _)).map(JsonHelper.ok(_)))
    ),
    Method.GET / "accountant" / "reports" / "ap-aging" -> handler((req: Request) =>
      authed(auth, req)(_ => HttpSupport.asOf(req).flatMap(trade.aging(DocumentKind.Bill, _)).map(JsonHelper.ok(_)))
    ),
    Method.GET / "accountant" / "reports" / "sales-tax" -> handler((req: Request) =>
      authed(auth, req)(_ => HttpSupport.period(req).flatMap((f, t) => reply(trade.salesTax(f, t))))
    ),
    Method.GET / "accountant" / "reports" / "inventory-valuation" -> handler((req: Request) =>
      authed(auth, req)(_ => HttpSupport.asOf(req).flatMap(trade.inventoryValuation).map(JsonHelper.ok(_)))
    )
  )

  val routes: Routes[Any, Response] =
    catalogue ++
      documents("invoices", DocumentKind.Invoice) ++ documents("bills", DocumentKind.Bill) ++
      settlements("receipts", DocumentKind.Invoice) ++ settlements("bill-payments", DocumentKind.Bill) ++
      reports
}
