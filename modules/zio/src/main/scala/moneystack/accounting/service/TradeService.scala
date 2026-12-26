package moneystack.accounting.service

import moneystack.domain.*
import moneystack.accounting.api.TradeApi
import moneystack.accounting.api.LedgerApi.SystemAccounts
import moneystack.accounting.domain.*
import moneystack.accounting.db.{Contacts, Documents, Items, Journals, Office, Settlements, TaxRates}
import moneystack.platform.Db

import cats.syntax.all.*
import com.augustnagro.magnum.DbTx
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

import java.time.{Instant, LocalDate}
import java.util.UUID

import Steps.*

/**
 * Invoices and bills, receipts and bill payments, and the inventory they move. Each operation runs in one transaction:
 * the document, its journal entries, its stock moves and its history event are written together or not at all.
 */
final class TradeService(xa: TransactorZIO, posting: Posting) {

  import TradeService.*

  private val base = posting.baseCurrency

  // ---- documents ----

  def createDocument(kind: DocumentKind, b: NewDocument, by: UserId): IO[LedgerError, DocumentDetails] =
    Clock.instant.flatMap(now => Db.transactE(xa)(createDocumentIn(kind, b, by, now)))

  /** Issues a document inside the caller's transaction, with its Issued event. */
  def createDocumentIn(kind: DocumentKind, b: NewDocument, by: UserId, now: Instant)(using DbTx): R[DocumentDetails] = {
    val itemMap = Items.list.map(i => i.id -> i).toMap
    val due     = b.dueDate.getOrElse(b.date.plusDays(30))
    for {
      c       <- contactFor(Contacts.find(b.contactId), b.contactId, kind.contactKind)
      _       <- check(b.lines.nonEmpty, LedgerError.NoLines)
      _       <- check(!due.isBefore(b.date), LedgerError.DueBeforeIssue(b.date, due))
      lines   <- resolveLines(kind, b.lines, itemMap, TaxRates.list.map(r => r.id -> r).toMap)
      _       <- check(lines.map(l => l.amountMinor.value + l.taxMinor.value).sum > 0L, LedgerError.ZeroTotal)
      rate    <- posting.rate(c.currency, b.exchangeRate, b.date)
      details <- issue(kind, DocumentId.assume(UUID.randomUUID()), c, b, due, rate, lines, itemMap, posting.chart, by, now)
      _ = Office.addEvent(DocumentEvent(details.document.id, DocumentEventKind.Issued, None, Some(by), now))
    } yield details
  }

  private def issue(
      kind: DocumentKind,
      id: DocumentId,
      c: Contact,
      b: NewDocument,
      due: LocalDate,
      rate: ExchangeRate,
      lines: List[DocumentLine],
      itemMap: Map[ItemId, Item],
      chart: Map[AccountId, Account],
      by: UserId,
      now: Instant
  )(using DbTx): R[DocumentDetails] = {
    val subtotal = lines.map(_.amountMinor.value: Long).sum
    val tax      = lines.map(_.taxMinor.value: Long).sum
    val number   = f"${kind.prefix}-${Documents.nextNumber(kind.key)}%06d"
    val header   =
      posting.header(b.date, JournalRef.option(number), b.memo, c.currency, rate, kind.documentSource, Some(id.value), Some(by), now)
    for {
      entry <- posting.post(header, Trade.postingLines(kind, c.id, lines, controlAccount(kind), taxAccount(kind)), chart)
      doc = Document(
        id,
        kind,
        number,
        c.id,
        b.date,
        due,
        c.currency,
        rate,
        b.reference,
        b.memo,
        AmountMinor.assume(subtotal),
        AmountMinor.assume(tax),
        PriceMinor.assume(subtotal + tax),
        entry.lines.head.baseAmountMinor,
        entry.header.id,
        None,
        Some(by),
        now
      )
      _ = Documents.insert(doc, lines)
      _ <- moveStock(doc, lines, entry, itemMap, chart, by, now)
    } yield DocumentDetails(doc, lines, AmountMinor.assume(0L), DocumentStatus.Open)
  }

  /** Bills receive stock at the lines' booked base value; invoices issue it at moving average and post COGS. */
  private def moveStock(
      doc: Document,
      lines: List[DocumentLine],
      entry: JournalEntry,
      itemMap: Map[ItemId, Item],
      chart: Map[AccountId, Account],
      by: UserId,
      now: Instant
  )(using DbTx): R[Unit] = {
    val stocked = lines.flatMap(l => l.itemId.flatMap(itemMap.get).filter(_.kind == ItemKind.Inventory).map(l -> _))
    if (stocked.isEmpty) unit
    else {
      val stocks = Items.lockStock(stocked.map(_._2.id))
      doc.kind match {
        case DocumentKind.Bill =>
          val bases = Trade.lineBases(entry.lines, lines)
          val _     = stocked.foldLeft(stocks) { case (st, (l, it)) =>
            val value = bases.getOrElse(l.lineNo, 0L)
            val after = st(it.id).add(l.quantity.value, value)
            Items.move(InventoryMove(it.id, doc.date, l.quantity.value, value, JournalSource.Bill, doc.id.value), after)
            st.updated(it.id, after)
          }
          unit

        case DocumentKind.Invoice =>
          for {
            issued <- stocked.foldLeftM((stocks, List.empty[(Item, Long)])) { case ((st, acc), (l, it)) =>
              val stock = st(it.id)
              val qty   = l.quantity.value
              if (stock.quantity < qty) Left(LedgerError.InsufficientStock(it.sku, stock.quantity, qty))
              else {
                val cost  = stock.costOf(qty)
                val after = stock.add(-qty, -cost)
                Items.move(InventoryMove(it.id, doc.date, -qty, -cost, JournalSource.InventoryIssue, doc.id.value), after)
                Right((st.updated(it.id, after), acc :+ (it -> cost)))
              }
            }
            cogs = issued._2.flatMap { (it, cost) =>
              Ledger.line(it.expenseAccountId, Side.Debit, cost, None).toList ++
                Ledger.line(it.inventoryAccountId.getOrElse(SystemAccounts.Inventory.id), Side.Credit, cost, None).toList
            }
            _ <-
              if (cogs.isEmpty) unit
              else {
                val h = posting.header(
                  doc.date,
                  JournalRef.option(doc.number),
                  None,
                  base,
                  ExchangeRate.One,
                  JournalSource.InventoryIssue,
                  Some(doc.id.value),
                  Some(by),
                  now
                )
                posting.post(h, cogs, chart).void
              }
          } yield ()
      }
    }
  }

  def document(id: DocumentId): UIO[Option[DocumentDetails]] =
    Db.transact(xa) {
      Documents.find(id).map { d =>
        val (paid, _) = Documents.paid(id)
        DocumentDetails(d, Documents.lines(id), AmountMinor.assume(paid), Trade.status(d, paid))
      }
    }

  def documents(kind: DocumentKind, from: LocalDate, to: LocalDate, contact: Option[ContactId], limit: Int): UIO[List[DocumentSummary]] =
    Db.connect(xa)(Documents.list(kind, from, to, contact, limit)).map(_.map { (d, paid) =>
      DocumentSummary(d, AmountMinor.assume(paid), Trade.status(d, paid))
    })

  def voidDocument(id: DocumentId, date: LocalDate, by: UserId): IO[LedgerError, DocumentDetails] =
    Clock.instant.flatMap { now =>
      Db.transactE(xa) {
        val chart = posting.chart
        for {
          doc <- Documents.findForUpdate(id).toRight(LedgerError.DocumentNotFound(id))
          _   <- doc.voidedOn.fold(unit)(on => Left(LedgerError.AlreadyVoided(on)))
          _   <- check(!date.isBefore(doc.date), LedgerError.VoidBeforeIssue(doc.date, date))
          _   <- check(Documents.paid(id)._1 == 0L, LedgerError.DocumentHasPayments)
          _   <- posting.reverse(doc.entryId, date, Some(by), chart, now)
          _   <- doc.kind match {
            case DocumentKind.Invoice =>
              for {
                _ <- Journals.bySource(JournalSource.InventoryIssue, doc.id.value).traverse_(e =>
                  posting.reverse(e, date, Some(by), chart, now)
                )
                _ <- restock(doc, JournalSource.InventoryIssue, date)
              } yield ()
            case DocumentKind.Bill => restock(doc, JournalSource.Bill, date)
          }
          _ = Documents.markVoided(id, date)
          _ = Office.addEvent(DocumentEvent(id, DocumentEventKind.Voided, Body.option(s"voided on $date"), Some(by), now))
        } yield DocumentDetails(doc.copy(voidedOn = Some(date)), Documents.lines(id), AmountMinor.assume(0L), DocumentStatus.Void)
      }
    }

  /** Undoes the stock moves `doc` made. A bill's stock must still be on hand at its received value. */
  private def restock(doc: Document, source: JournalSource, date: LocalDate)(using DbTx): R[Unit] = {
    val moves = Items.movesFor(source, doc.id.value)
    if (moves.isEmpty) unit
    else {
      lazy val skus = Items.list.map(i => i.id -> i.sku).toMap
      moves.foldLeftM(Items.lockStock(moves.map(_.itemId))) { (st, m) =>
        val stock = st(m.itemId)
        val after = stock.add(-m.quantity, -m.valueMinor)
        if (after.quantity < 0 || after.valueMinor < 0L || (after.quantity == 0 && after.valueMinor != 0L))
          Left(LedgerError.StockAlreadyConsumed(skus.getOrElse(m.itemId, Sku.assume("?")), stock.quantity, m.quantity))
        else {
          Items.move(InventoryMove(m.itemId, date, -m.quantity, -m.valueMinor, JournalSource.Reversal, doc.id.value), after)
          Right(st.updated(m.itemId, after))
        }
      }.void
    }
  }

  // ---- settlements ----

  def settle(kind: DocumentKind, b: NewSettlement, by: UserId): IO[LedgerError, SettlementDetails] =
    Clock.instant.flatMap { now =>
      Db.transactE(xa) {
        val chart = posting.chart
        val ids   = b.allocations.map(_.documentId)
        for {
          c       <- contactFor(Contacts.find(b.contactId), b.contactId, kind.contactKind)
          _       <- check(b.allocations.nonEmpty, LedgerError.NoLines)
          _       <- ids.diff(ids.distinct).headOption.map(d => LedgerError.AllocationMismatch(d, "allocated more than once")).toLeft(())
          acct    <- chart.get(b.accountId).toRight(LedgerError.UnknownAccount(b.accountId))
          _       <- check(acct.accountType.isMoney, LedgerError.WrongAccountType(acct.code, "cash, bank or credit card"))
          rate    <- posting.rate(c.currency, b.exchangeRate, b.date)
          details <- record(kind, SettlementId.assume(UUID.randomUUID()), c, b, rate, chart, by, now)
          _ = details.allocations.foreach(a =>
            Office.addEvent(DocumentEvent(
              a.documentId,
              DocumentEventKind.Payment,
              Body.option(s"${details.settlement.number}: ${a.amountMinor.value}"),
              Some(by),
              now
            ))
          )
        } yield details
      }
    }

  private def record(
      kind: DocumentKind,
      id: SettlementId,
      c: Contact,
      b: NewSettlement,
      rate: ExchangeRate,
      chart: Map[AccountId, Account],
      by: UserId,
      now: Instant
  )(using DbTx): R[SettlementDetails] =
    for {
      // Documents are locked in id order, so two settlements of the same documents can't deadlock.
      allocs <- b.allocations.sortBy(_.documentId.value).traverse(a => allocate(kind, c, b.date, a))
      number = f"${kind.settlementPrefix}-${Documents.nextNumber(settlementSeries(kind))}%06d"
      total  = allocs.map(_.amountMinor.value: Long).sum
      header =
        posting.header(b.date, JournalRef.option(number), b.memo, c.currency, rate, kind.settlementSource, Some(id.value), Some(by), now)
      lines = JournalLine(b.accountId, kind.controlSide, PriceMinor.assume(total), None) ::
        allocs.map(a => JournalLine(controlAccount(kind), kind.controlSide.opposite, a.amountMinor, Some(c.id)))
      entry <- posting.post(header, lines, chart)
      booked = allocs.zip(entry.lines.drop(1)).map((a, p) => a.copy(baseMinor = p.baseAmountMinor))
      diff   = booked.map(a => a.baseMinor.value - a.documentBaseMinor.value).sum
      fx <-
        if (diff == 0L) Right(None)
        else {
          val h = posting.header(
            b.date,
            JournalRef.option(number),
            None,
            base,
            ExchangeRate.One,
            JournalSource.FxRealized,
            Some(id.value),
            Some(by),
            now
          )
          posting.post(h, Trade.fxLines(kind, c.id, diff, controlAccount(kind), SystemAccounts.ExchangeGainLoss.id), chart).map(e =>
            Some(e.header.id)
          )
        }
      st = Settlement(
        id,
        kind,
        number,
        c.id,
        b.date,
        c.currency,
        rate,
        b.accountId,
        b.reference,
        b.memo,
        PriceMinor.assume(total),
        entry.header.id,
        fx,
        None,
        Some(by),
        now
      )
      _ = Settlements.insert(st, booked)
    } yield SettlementDetails(st, booked)

  /** Locks the document and checks the allocation fits; the base at settlement rate is filled in after posting. */
  private def allocate(kind: DocumentKind, c: Contact, date: LocalDate, a: NewAllocation)(using DbTx): R[Allocation] =
    for {
      d <- Documents.findForUpdate(a.documentId).toRight(LedgerError.DocumentNotFound(a.documentId))
      _ <- check(d.kind == kind && d.contactId == c.id, LedgerError.AllocationMismatch(d.id, s"not a ${kind.key} of this contact"))
      _ <- check(d.voidedOn.isEmpty, LedgerError.AllocationMismatch(d.id, "document is void"))
      _ <- check(!date.isBefore(d.date), LedgerError.AllocationMismatch(d.id, "settlement predates the document"))
      (paid, paidBase) = Documents.paid(d.id)
      open             = d.totalMinor.value - paid
      _ <- check(a.amountMinor.value <= open, LedgerError.OverAllocation(d.id, open, a.amountMinor.value))
    } yield Allocation(
      d.id,
      a.amountMinor,
      AmountMinor.assume(0L),
      AmountMinor.assume(Trade.documentBase(d, paid, paidBase, a.amountMinor.value))
    )

  def settlement(id: SettlementId): UIO[Option[SettlementDetails]] = Db.transact(xa)(Settlements.find(id))

  def settlements(kind: DocumentKind, from: LocalDate, to: LocalDate, limit: Int): UIO[List[Settlement]] =
    Db.connect(xa)(Settlements.list(kind, from, to, limit))

  def voidSettlement(id: SettlementId, date: LocalDate, by: UserId): IO[LedgerError, SettlementDetails] =
    Clock.instant.flatMap { now =>
      Db.transactE(xa) {
        val chart = posting.chart
        for {
          sd <- Settlements.findForUpdate(id).toRight(LedgerError.SettlementNotFound(id))
          st = sd.settlement
          _ <- st.voidedOn.fold(unit)(on => Left(LedgerError.AlreadyVoided(on)))
          _ <- check(!date.isBefore(st.date), LedgerError.VoidBeforeIssue(st.date, date))
          _ <- posting.reverse(st.entryId, date, Some(by), chart, now)
          _ <- st.fxEntryId.traverse_(e => posting.reverse(e, date, Some(by), chart, now))
          _ = Settlements.markVoided(id, date)
        } yield sd.copy(settlement = st.copy(voidedOn = Some(date)))
      }
    }

  // ---- inventory adjustments ----

  def adjustStock(b: NewAdjustment, by: UserId): IO[LedgerError, InventoryAdjustment] =
    Clock.instant.flatMap { now =>
      Db.transactE(xa) {
        for {
          it  <- Items.list.find(_.id == b.itemId).toRight(LedgerError.UnknownItem(b.itemId))
          _   <- check(it.active, LedgerError.InactiveItem(it.sku))
          _   <- check(it.kind == ItemKind.Inventory, LedgerError.NotAnInventoryItem(it.sku))
          _   <- check(b.quantity != 0, LedgerError.ZeroTotal)
          adj <- adjust(it, AdjustmentId.assume(UUID.randomUUID()), b, posting.chart, by, now)
        } yield adj
      }
    }

  private def adjust(it: Item, id: AdjustmentId, b: NewAdjustment, chart: Map[AccountId, Account], by: UserId, now: Instant)(using
      DbTx
  ): R[InventoryAdjustment] = {
    val stock = Items.lockStock(List(it.id))(it.id)
    for {
      value <-
        if (b.quantity > 0)
          b.valueMinor.map(v => v.value: Long)
            .orElse(it.costPriceMinor.map(c => Trade.lineAmount(b.quantity, c.value)))
            .toRight(LedgerError.LinePriceRequired(1))
        else if (stock.quantity < -b.quantity) Left(LedgerError.InsufficientStock(it.sku, stock.quantity, -b.quantity))
        else Right(-stock.costOf(-b.quantity))
      offset = b.accountId.getOrElse(SystemAccounts.InventoryAdjustments.id)
      lines  = Ledger.line(it.inventoryAccountId.getOrElse(SystemAccounts.Inventory.id), Side.Debit, value, None).toList ++
        Ledger.line(offset, Side.Credit, value, None).toList
      header = posting.header(
        b.date,
        None,
        Some(b.reason),
        base,
        ExchangeRate.One,
        JournalSource.InventoryAdjustment,
        Some(id.value),
        Some(by),
        now
      )
      entry <- posting.post(header, lines, chart)
      _ = Items.move(
        InventoryMove(it.id, b.date, b.quantity, value, JournalSource.InventoryAdjustment, id.value),
        stock.add(b.quantity, value)
      )
      adj = InventoryAdjustment(id, it.id, b.date, b.quantity, value, offset, b.reason, entry.header.id, Some(by), now)
      _   = Items.insertAdjustment(adj)
    } yield adj
  }

  def adjustments(limit: Int): UIO[List[InventoryAdjustment]] = Db.connect(xa)(Items.adjustments(limit))

  // ---- reports ----

  def aging(kind: DocumentKind, asOf: LocalDate): UIO[TradeReports.Aging] =
    Db.transact(xa)(TradeReports.aging(kind, asOf, base, Contacts.list(Some(kind.contactKind)), Documents.openItems(kind, asOf)))

  def salesTax(from: LocalDate, to: LocalDate): IO[LedgerError, TradeReports.SalesTax] =
    ZIO.fromEither(period(from, to)) *>
      Db.transact(xa)(TradeReports.salesTax(from, to, base, TaxRates.list, Documents.taxActivity(from, to)))

  def inventoryValuation(asOf: LocalDate): UIO[TradeReports.InventoryValuation] =
    Db.transact(xa)(TradeReports.inventoryValuation(asOf, base, Items.list, Items.valuation(asOf)))
}

object TradeService {

  export TradeApi.*
}
