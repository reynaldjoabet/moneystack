package moneystack.accounting.it

import moneystack.domain.*
import moneystack.accounting.AccountingModule
import moneystack.accounting.domain.*
import moneystack.accounting.service.{CatalogService, TradeService}
import moneystack.accounting.service.LedgerService.SystemAccounts
import moneystack.accounting.service.TradeService.{NewAllocation, NewDocument, NewLine, NewSettlement}
import moneystack.it.TestApp
import moneystack.accounting.db.Codecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*
import zio.test.*

import java.time.LocalDate
import java.util.UUID

/** Invoices, bills, settlements and stock over Postgres: postings, numbering, voids, and the checks that refuse. */
object TradeIntegrationSpec extends ZIOSpecDefault {

  private def d(m: Int, day: Int) = LocalDate.of(2026, m, day)
  private def q(s: String)        = Quantity.assume(BigDecimal(s))
  private def p(l: Long)          = PriceMinor.assume(l)
  private val farFuture           = LocalDate.of(2030, 1, 1)
  private val accountant          = UserId.assume(UUID.randomUUID())

  private val books = ZIO.service[AccountingModule]

  private def contact(kind: ContactKind, name: Title, currency: CurrencyCode = CurrencyCode.USD) =
    books.flatMap(_.catalog.createContact(CatalogService.NewContact(kind, name, None, Some(currency))))

  private def stockItem(sku: Sku, sell: Long, cost: Long) =
    books.flatMap(_.catalog.createItem(CatalogService.NewItem(
      sku,
      Title("Stock item"),
      ItemKind.Inventory,
      Some(p(sell)),
      Some(p(cost)),
      None,
      None,
      None
    )))

  private def serviceItem(sku: Sku, sell: Long) =
    books.flatMap(_.catalog.createItem(CatalogService.NewItem(
      sku,
      Title("Service"),
      ItemKind.Service,
      Some(p(sell)),
      None,
      None,
      None,
      None
    )))

  private def itemLine(i: Item, qty: String, price: Option[Long] = None, tax: Option[TaxRate] = None) =
    NewLine(Some(i.id), None, q(qty), price.map(p), None, tax.map(_.id))

  private def doc(kind: DocumentKind, c: Contact, date: LocalDate, lines: NewLine*) =
    books.flatMap(_.trade.createDocument(kind, NewDocument(c.id, date, None, None, None, None, lines.toList), accountant))

  private def settle(kind: DocumentKind, c: Contact, date: LocalDate, rate: Option[String], allocs: (DocumentDetails, Long)*) =
    books.flatMap(_.trade.settle(
      kind,
      NewSettlement(
        c.id,
        date,
        SystemAccounts.Cash.id,
        None,
        None,
        rate.map(r => ExchangeRate.assume(BigDecimal(r))),
        allocs.toList.map((dd, amt) => NewAllocation(dd.document.id, p(amt)))
      ),
      accountant
    ))

  private def stockOf(i: Item) =
    books.flatMap(_.trade.inventoryValuation(farFuture)).map(_.rows.find(_.itemId == i.id).fold((BigDecimal(0), 0L))(r =>
      (r.quantity, r.valueMinor.value)
    ))

  private def status(dd: DocumentDetails) = books.flatMap(_.trade.document(dd.document.id)).map(_.map(_.status))

  /** Base-currency balance of the receivable or payable lines tagged with `c`. */
  private def controlBalance(account: AccountId, c: Contact) =
    ZIO.serviceWithZIO[TransactorZIO](xa =>
      Db.connect(xa)(
        sql"""SELECT COALESCE(SUM(CASE WHEN side = 'debit' THEN base_amount_minor ELSE -base_amount_minor END), 0)::int8
              FROM journal_lines WHERE account_id = $account AND contact_id = ${c.id}""".query[Long].run().head
      )
    )

  def spec = suite("accounting trade, over Postgres")(
    test("bills receive stock at cost; invoices issue it at moving average and post cost of goods sold") {
      for {
        m        <- books
        vendor   <- contact(ContactKind.Vendor, Title("Widget Works"))
        customer <- contact(ContactKind.Customer, Title("Acme"))
        widget   <- stockItem(Sku("W-1"), sell = 2_500, cost = 1_000)
        vat      <- m.catalog.createTaxRate(CatalogService.NewTaxRate(TaxCode("VAT20"), Title("VAT 20%"), Bps(2_000)))
        bill1    <- doc(DocumentKind.Bill, vendor, d(1, 10), itemLine(widget, "10", tax = Some(vat)))
        _        <- doc(DocumentKind.Bill, vendor, d(1, 11), itemLine(widget, "10", price = Some(1_300)))
        inv      <- doc(DocumentKind.Invoice, customer, d(1, 20), itemLine(widget, "5", tax = Some(vat)))
        stock    <- stockOf(widget)
        short    <- doc(DocumentKind.Invoice, customer, d(1, 21), itemLine(widget, "100")).flip
        next     <- doc(DocumentKind.Invoice, customer, d(1, 22), itemLine(widget, "1"))
      } yield assertTrue(
        (bill1.document.totalMinor.value: Long) == 12_000L,
        bill1.document.number == "BILL-000001",
        (inv.document.totalMinor.value: Long) == 15_000L,
        stock == (BigDecimal(15), 23_000L - 5_750L), // 5 of 20 at 23,000
        short == LedgerError.InsufficientStock(Sku("W-1"), BigDecimal(15), BigDecimal(100)),
        next.document.number == "INV-000002" // the refused invoice took no number
      )
    },
    test("invoices issued at the same moment get distinct numbers with no gaps") {
      for {
        c    <- contact(ContactKind.Customer, Title("Busy"))
        svc  <- serviceItem(Sku("S-1"), 1_000)
        docs <- ZIO.foreachPar(1 to 8)(_ => doc(DocumentKind.Invoice, c, d(1, 5), itemLine(svc, "1")))
      } yield assertTrue(docs.map(_.document.number).sorted == (1 to 8).map(n => f"INV-$n%06d").toList)
    },
    test("receipts settle invoices: partial, over-allocation, voids and status") {
      for {
        m      <- books
        c      <- contact(ContactKind.Customer, Title("Beta"))
        svc    <- serviceItem(Sku("SETUP-1"), 10_000)
        inv    <- doc(DocumentKind.Invoice, c, d(2, 1), itemLine(svc, "1"))
        r1     <- settle(DocumentKind.Invoice, c, d(2, 5), None, inv -> 4_000)
        s1     <- status(inv)
        over   <- settle(DocumentKind.Invoice, c, d(2, 6), None, inv -> 7_000).flip
        r2     <- settle(DocumentKind.Invoice, c, d(2, 7), None, inv -> 6_000)
        s2     <- status(inv)
        paid   <- m.trade.voidDocument(inv.document.id, d(2, 8), accountant).flip
        _      <- m.trade.voidSettlement(r2.settlement.id, d(2, 9), accountant)
        twice  <- m.trade.voidSettlement(r2.settlement.id, d(2, 9), accountant).flip
        s3     <- status(inv)
        _      <- m.trade.voidSettlement(r1.settlement.id, d(2, 9), accountant)
        voided <- m.trade.voidDocument(inv.document.id, d(2, 10), accountant)
        ar     <- controlBalance(SystemAccounts.Receivables.id, c)
      } yield assertTrue(
        r1.settlement.number.startsWith("RCPT-"),
        List(s1, s2, s3).flatten == List(DocumentStatus.PartiallyPaid, DocumentStatus.Paid, DocumentStatus.PartiallyPaid),
        over == LedgerError.OverAllocation(inv.document.id, 6_000L, 7_000L),
        paid == LedgerError.DocumentHasPayments,
        twice == LedgerError.AlreadyVoided(d(2, 9)),
        voided.status == DocumentStatus.Void,
        ar == 0L
      )
    },
    test("refused: two receipts at once that together pay more than is open; one is refused") {
      for {
        c       <- contact(ContactKind.Customer, Title("Racer"))
        svc     <- serviceItem(Sku("RACE-1"), 10_000)
        inv     <- doc(DocumentKind.Invoice, c, d(2, 1), itemLine(svc, "1"))
        results <- ZIO.foreachPar(1 to 2)(_ => settle(DocumentKind.Invoice, c, d(2, 5), None, inv -> 6_000).either)
        st      <- status(inv)
      } yield assertTrue(
        results.count(_.isRight) == 1,
        results.collect { case Left(err) => err } == List(LedgerError.OverAllocation(inv.document.id, 4_000L, 6_000L)),
        st.contains(DocumentStatus.PartiallyPaid)
      )
    },
    test("refused: a receipt for another customer's invoice") {
      for {
        alice <- contact(ContactKind.Customer, Title("Alice"))
        bob   <- contact(ContactKind.Customer, Title("Bob"))
        svc   <- serviceItem(Sku("X-1"), 1_000)
        inv   <- doc(DocumentKind.Invoice, alice, d(2, 1), itemLine(svc, "1"))
        err   <- settle(DocumentKind.Invoice, bob, d(2, 2), None, inv -> 500).flip
      } yield assertTrue(err == LedgerError.AllocationMismatch(inv.document.id, "not a invoice of this contact"))
    },
    test("foreign-currency receipts realise exchange differences and clear the receivable exactly") {
      for {
        m    <- books
        c    <- contact(ContactKind.Customer, Title("Gamma GmbH"), CurrencyCode.EUR)
        svc  <- serviceItem(Sku("AUDIT-1"), 99_999)
        _    <- m.ledger.setRate(FxRate(CurrencyCode.EUR, d(3, 1), ExchangeRate.assume(BigDecimal("1.0833"))))
        inv  <- doc(DocumentKind.Invoice, c, d(3, 2), itemLine(svc, "1"))
        a    <- settle(DocumentKind.Invoice, c, d(3, 10), Some("1.2"), inv -> 33_333)
        b    <- settle(DocumentKind.Invoice, c, d(3, 11), Some("0.9777"), inv -> 33_333)
        last <- settle(DocumentKind.Invoice, c, d(3, 12), Some("1.0833"), inv -> 33_333)
        ar   <- controlBalance(SystemAccounts.Receivables.id, c)
        st   <- status(inv)
        aged <- m.trade.aging(DocumentKind.Invoice, farFuture)
      } yield assertTrue(
        inv.document.currency == CurrencyCode.EUR,
        (inv.document.controlBaseMinor.value: Long) == 108_329L, // round(99,999 x 1.0833)
        a.settlement.fxEntryId.isDefined,
        b.settlement.fxEntryId.isDefined,
        ar == 0L,
        st.contains(DocumentStatus.Paid),
        !aged.documents.exists(_.documentId == inv.document.id),
        last.allocations.map(_.amountMinor.value: Long) == List(33_333L)
      )
    },
    test("voiding an invoice returns its stock; voiding a bill needs that stock on hand") {
      for {
        m         <- books
        vendor    <- contact(ContactKind.Vendor, Title("Parts Inc"))
        customer  <- contact(ContactKind.Customer, Title("Delta"))
        part      <- stockItem(Sku("P-1"), sell = 900, cost = 500)
        bill      <- doc(DocumentKind.Bill, vendor, d(4, 1), itemLine(part, "4"))
        inv       <- doc(DocumentKind.Invoice, customer, d(4, 2), itemLine(part, "3"))
        afterSale <- stockOf(part)
        consumed  <- m.trade.voidDocument(bill.document.id, d(4, 3), accountant).flip
        _         <- m.trade.voidDocument(inv.document.id, d(4, 3), accountant)
        restored  <- stockOf(part)
        _         <- m.trade.voidDocument(bill.document.id, d(4, 4), accountant)
        emptied   <- stockOf(part)
        again     <- m.trade.voidDocument(bill.document.id, d(4, 5), accountant).flip
      } yield assertTrue(
        consumed == LedgerError.StockAlreadyConsumed(Sku("P-1"), BigDecimal(1), BigDecimal(4)),
        afterSale == (BigDecimal(1), 500L),
        restored == (BigDecimal(4), 2_000L),
        emptied == (BigDecimal(0), 0L),
        again == LedgerError.AlreadyVoided(d(4, 4))
      )
    },
    test("stock adjustments value increases at cost and decreases at average") {
      def adj(i: Item, qty: String, value: Option[Long]) =
        books.flatMap(_.trade.adjustStock(
          TradeService.NewAdjustment(i.id, d(5, 1), BigDecimal(qty), value.map(p), None, Body("count")),
          accountant
        ))
      for {
        item   <- stockItem(Sku("A-1"), sell = 1_000, cost = 700)
        up     <- adj(item, "5", None)
        up2    <- adj(item, "5", Some(4_000))
        down   <- adj(item, "-2", None)
        short  <- adj(item, "-100", None).flip
        svc    <- serviceItem(Sku("S-ADJ"), 100)
        notInv <- adj(svc, "1", Some(1)).flip
        left   <- stockOf(item)
      } yield assertTrue(
        up.valueMinor == 3_500L,
        up2.valueMinor == 4_000L,
        down.valueMinor == -1_500L, // 2 of 10 at 7,500
        short == LedgerError.InsufficientStock(Sku("A-1"), BigDecimal(8), BigDecimal(100)),
        notInv == LedgerError.NotAnInventoryItem(Sku("S-ADJ")),
        left == (BigDecimal(8), 6_000L)
      )
    },
    test("refused: a SKU taken, also by requests at the same moment") {
      for {
        results <- ZIO.foreachPar(1 to 6)(_ => serviceItem(Sku("DUP-1"), 100).either)
      } yield assertTrue(
        results.count(_.isRight) == 1,
        results.collect { case Left(err) => err }.forall(_ == LedgerError.DuplicateCode("item", "DUP-1"))
      )
    }
  ).provideLayer(TestApp.layer) @@ TestAspect.timeout(3.minutes)
}
