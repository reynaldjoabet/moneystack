package moneystack.accounting.it

import moneystack.domain.*
import moneystack.accounting.AccountingModule
import moneystack.accounting.domain.*
import moneystack.accounting.service.{CashService, CatalogService, LedgerService, WorkflowService}
import moneystack.accounting.service.LedgerService.SystemAccounts
import moneystack.accounting.service.TradeService.{NewDocument, NewLine}
import moneystack.it.TestApp

import zio.*
import zio.test.*

import java.time.LocalDate
import java.util.UUID

/** Drafts, recurring documents, cash movements and reconciliation over Postgres. */
object WorkflowIntegrationSpec extends ZIOSpecDefault {

  private def d(m: Int, day: Int) = LocalDate.of(2026, m, day)
  private val accountant          = UserId.assume(UUID.randomUUID())

  private val books = ZIO.service[AccountingModule]

  private def customer(name: Title) =
    books.flatMap(_.catalog.createContact(CatalogService.NewContact(ContactKind.Customer, name, None, Some(CurrencyCode.USD))))

  private def consulting(c: Contact, date: LocalDate, due: Option[LocalDate] = None, amount: Long = 50_000) =
    NewDocument(
      c.id,
      date,
      due,
      None,
      None,
      None,
      List(NewLine(
        None,
        Some(Body("Consulting")),
        Quantity.assume(BigDecimal(1)),
        Some(PriceMinor.assume(amount)),
        Some(SystemAccounts.Sales.id),
        None
      ))
    )

  private def events(id: DocumentId) = books.flatMap(_.workflow.history(id)).map(_.map(_.kind))

  private def retainer(c: Contact) =
    WorkflowService.NewRecurring(Every.Month, None, None, Some(4), consulting(c, d(1, 31), Some(d(2, 14)), 20_000))

  def spec = suite("accounting workflow, over Postgres")(
    test("drafts post nothing until issued; issuing numbers the document and starts its history") {
      for {
        m      <- books
        acme   <- customer(Title("Acme Drafts"))
        vendor <- m.catalog.createContact(CatalogService.NewContact(ContactKind.Vendor, Title("Wrong side"), None, None))
        before <- m.ledger.trialBalance(d(12, 31))
        draft  <- m.workflow.saveDraft(DocumentKind.Invoice, None, consulting(acme, d(1, 5)), accountant)
        edited <- m.workflow.saveDraft(DocumentKind.Invoice, Some(draft.draft.id), consulting(acme, d(1, 6), amount = 70_000), accountant)
        wrong  <- m.workflow.saveDraft(DocumentKind.Invoice, None, consulting(vendor, d(1, 6)), accountant).flip
        list   <- m.workflow.drafts(DocumentKind.Invoice)
        after  <- m.ledger.trialBalance(d(12, 31))
        issued <- m.workflow.issueDraft(draft.draft.id, accountant)
        again  <- m.workflow.issueDraft(draft.draft.id, accountant).flip
        _      <- m.workflow.markSent(issued.document.id, Some(Body("emailed to ap@acme")), accountant)
        hist   <- events(issued.document.id)
        left   <- m.workflow.drafts(DocumentKind.Invoice)
      } yield assertTrue(
        edited.draft.id == draft.draft.id,
        wrong == LedgerError.ContactKindMismatch(vendor.id, "customer"),
        list.map(_.document.lines.head.unitPriceMinor.map(p => p.value: Long)) == List(Some(70_000L)),
        after.totalDebitMinor == before.totalDebitMinor, // a draft posts nothing
        (issued.document.totalMinor.value: Long) == 70_000L,
        issued.document.number.startsWith("INV-"),
        again == LedgerError.DraftNotFound(draft.draft.id),
        hist == List(DocumentEventKind.Issued, DocumentEventKind.Sent),
        left.isEmpty
      )
    },
    test("recurring invoices issue each due occurrence once, keeping payment terms") {
      for {
        m     <- books
        club  <- customer(Title("Monthly Retainer Ltd"))
        rec   <- m.workflow.createRecurring(DocumentKind.Invoice, retainer(club), accountant)
        first <- m.workflow.runRecurring(d(3, 31), accountant)
        again <- m.workflow.runRecurring(d(3, 31), accountant)
        later <- m.workflow.runRecurring(d(12, 31), accountant)
        docs  <- ZIO.foreach(first.issued)(id => m.trade.document(id).someOrFailException.map(_.document))
        view  <- m.workflow.recurring.map(_.find(_.recurring.id == rec.recurring.id))
        _     <- m.trade.voidDocument(first.issued(1), d(3, 1), accountant)
        voidH <- events(first.issued(1))
      } yield assertTrue(
        docs.map(x => (x.date, x.dueDate)) == List(d(1, 31) -> d(2, 14), d(2, 28) -> d(3, 14), d(3, 31) -> d(4, 14)),
        again.issued.isEmpty,
        later.issued.size == 1, // at most four occurrences
        view.exists(_.nextDue.isEmpty),
        voidH == List(DocumentEventKind.Issued, DocumentEventKind.Voided)
      )
    },
    test("refused: runs of the same template at once issue each occurrence once") {
      for {
        m       <- books
        club    <- customer(Title("Raced Retainer"))
        _       <- m.workflow.createRecurring(DocumentKind.Invoice, retainer(club), accountant)
        reports <- ZIO.foreachPar(1 to 6)(_ => m.workflow.runRecurring(d(3, 31), accountant))
        listed  <- m.trade.documents(DocumentKind.Invoice, d(1, 1), d(12, 31), Some(club.id), 100)
      } yield assertTrue(
        reports.flatMap(_.issued).size == 3,
        reports.forall(_.failed.isEmpty),
        listed.size == 3,
        listed.map(_.document.number).sorted == List("INV-000001", "INV-000002", "INV-000003")
      )
    },
    test("reconciliation ticks lines off against the statement, then carries the balance forward") {
      for {
        m    <- books
        bank <-
          m.ledger.createAccount(LedgerService.NewAccount(AccountCode("1050"), Title("Reconciled bank"), AccountType.Bank, None, None))
        mv = (amount: Long, date: LocalDate, inbound: Boolean) => {
          val body = CashService.NewMovement(
            bank.id,
            if (inbound) SystemAccounts.Sales.id else SystemAccounts.GeneralExpenses.id,
            PriceMinor.assume(amount),
            date,
            None,
            None,
            None,
            None,
            None
          )
          if (inbound) m.cash.moneyIn(body, accountant) else m.cash.moneyOut(body, accountant)
        }
        e1        <- mv(50_000, d(5, 5), true)
        e2        <- mv(12_000, d(5, 10), false)
        e3        <- mv(3_000, d(6, 2), true)
        may       <- m.cash.startReconciliation(CashService.NewReconciliation(bank.id, d(5, 1), d(5, 31), 38_000), accountant)
        stillOpen <- m.cash.startReconciliation(CashService.NewReconciliation(bank.id, d(6, 1), d(6, 30), 0), accountant).flip
        part      <- m.cash.setCleared(may.reconciliation.id, List(e1.header.id -> 1), cleared = true)
        unbal     <- m.cash.closeReconciliation(may.reconciliation.id).flip
        notOn     <- m.cash.setCleared(may.reconciliation.id, List(e3.header.id -> 1), cleared = true).flip
        _         <- m.cash.setCleared(may.reconciliation.id, List(e2.header.id -> 2), cleared = true)
        done      <- m.cash.closeReconciliation(may.reconciliation.id)
        closed    <- m.cash.setCleared(may.reconciliation.id, List(e2.header.id -> 2), cleared = false).flip
        overlap   <- m.cash.startReconciliation(CashService.NewReconciliation(bank.id, d(5, 20), d(6, 30), 0), accountant).flip
        june      <- m.cash.startReconciliation(CashService.NewReconciliation(bank.id, d(6, 1), d(6, 30), 41_000), accountant)
        fin       <- m.cash.setCleared(june.reconciliation.id, List(e3.header.id -> 1), cleared = true)
      } yield assertTrue(
        may.lines.map(_.amountMinor) == List(50_000L, -12_000L), // e3 is after the period
        stillOpen == LedgerError.InvalidDraft("finish the open reconciliation on this account first"),
        (part.clearedMinor, part.differenceMinor) == (50_000L, -12_000L),
        unbal == LedgerError.ReconciliationUnbalanced(-12_000L),
        notOn == LedgerError.LineNotOnAccount(e3.header.id, 1),
        done.reconciliation.status == ReconciliationStatus.Closed,
        closed == LedgerError.ReconciliationClosed,
        overlap == LedgerError.InvalidPeriod(d(5, 20), d(6, 30)),
        june.reconciliation.openingMinor == 38_000L,
        june.lines.map(_.entryId) == List(e3.header.id), // last period's lines are settled
        fin.differenceMinor == 0L
      )
    },
    test("refused: a transfer between one account and itself, and money in to a non-money account") {
      for {
        m    <- books
        same <- m.cash.transfer(
          CashService.NewTransfer(SystemAccounts.Cash.id, SystemAccounts.Cash.id, PriceMinor(100L), d(7, 1), None, None, None),
          accountant
        ).flip
        notMoney <- m.cash.moneyIn(
          CashService.NewMovement(
            SystemAccounts.Sales.id,
            SystemAccounts.OwnersEquity.id,
            PriceMinor(100L),
            d(7, 1),
            None,
            None,
            None,
            None,
            None
          ),
          accountant
        ).flip
      } yield assertTrue(
        same == LedgerError.InvalidDraft("a transfer needs two different accounts"),
        notMoney match {
          case LedgerError.WrongAccountType(_, expected) => expected == "cash, bank or credit card"
          case _                                         => false
        }
      )
    }
  ).provideLayer(TestApp.layer) @@ TestAspect.timeout(3.minutes)
}
