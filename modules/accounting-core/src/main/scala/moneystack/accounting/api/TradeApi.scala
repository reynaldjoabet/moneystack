package moneystack.accounting.api

import moneystack.domain.*
import moneystack.accounting.domain.*
import moneystack.accounting.api.LedgerApi.SystemAccounts
import cats.syntax.all.*
import java.time.LocalDate

/** The request and response shapes of invoices, bills, settlements and stock adjustments, with the line resolution both apps share, shared by the cats and ZIO apps. */
object TradeApi {

  /** Item lines default their account and price from the item; free lines need both. */
  final case class NewLine(
      itemId: Option[ItemId],
      description: Option[Body],
      quantity: Quantity,
      unitPriceMinor: Option[PriceMinor],
      accountId: Option[AccountId],
      taxRateId: Option[TaxRateId]
  )

  /** Issued in the contact's currency; `dueDate` defaults to 30 days after `date`. */
  final case class NewDocument(
      contactId: ContactId,
      date: LocalDate,
      dueDate: Option[LocalDate],
      reference: Option[JournalRef],
      memo: Option[Body],
      exchangeRate: Option[ExchangeRate],
      lines: List[NewLine]
  )

  final case class NewAllocation(documentId: DocumentId, amountMinor: PriceMinor)

  /** `accountId` is the cash, bank or card account the money moved through. */
  final case class NewSettlement(
      contactId: ContactId,
      date: LocalDate,
      accountId: AccountId,
      reference: Option[JournalRef],
      memo: Option[Body],
      exchangeRate: Option[ExchangeRate],
      allocations: List[NewAllocation]
  )

  /**
   * Positive `quantity` adds stock at `valueMinor` (default: quantity x item
   * cost price); negative removes it at moving average cost. The offset goes
   * to `accountId` (default: Inventory adjustments).
   */
  final case class NewAdjustment(
      itemId: ItemId,
      date: LocalDate,
      quantity: BigDecimal,
      valueMinor: Option[PriceMinor],
      accountId: Option[AccountId],
      reason: Body
  )

  final case class DocumentSummary(document: Document, paidMinor: AmountMinor, status: DocumentStatus)

  def controlAccount(kind: DocumentKind): AccountId = kind match {
    case DocumentKind.Invoice => SystemAccounts.Receivables.id
    case DocumentKind.Bill    => SystemAccounts.Payables.id
  }

  def taxAccount(kind: DocumentKind): AccountId = kind match {
    case DocumentKind.Invoice => SystemAccounts.TaxPayable.id
    case DocumentKind.Bill    => SystemAccounts.InputTax.id
  }

  def settlementSeries(kind: DocumentKind): String = kind match {
    case DocumentKind.Invoice => "receipt"
    case DocumentKind.Bill    => "bill_payment"
  }

  /** Resolves submitted lines against the catalogue: accounts, prices, tax and amounts. */
  def resolveLines(
      kind: DocumentKind,
      lines: List[NewLine],
      items: Map[ItemId, Item],
      rates: Map[TaxRateId, TaxRate]
  ): Either[LedgerError, List[DocumentLine]] =
    lines.zipWithIndex.traverse { case (l, i) =>
      val no = i + 1
      for {
        item <- l.itemId.traverse(id =>
          items.get(id).toRight(LedgerError.UnknownItem(id)).flatMap(it => Either.cond(it.active, it, LedgerError.InactiveItem(it.sku)))
        )
        account <- item match {
          case Some(it) if it.kind == ItemKind.Inventory =>
            Right(if (kind == DocumentKind.Invoice) it.incomeAccountId else it.inventoryAccountId.getOrElse(SystemAccounts.Inventory.id))
          case Some(it) =>
            Right(l.accountId.getOrElse(if (kind == DocumentKind.Invoice) it.incomeAccountId else it.expenseAccountId))
          case None =>
            l.accountId.toRight(LedgerError.LineAccountRequired(no))
        }
        price <- l.unitPriceMinor
          .orElse(item.flatMap(it => if (kind == DocumentKind.Invoice) it.sellPriceMinor else it.costPriceMinor))
          .toRight(LedgerError.LinePriceRequired(no))
        rate <- l.taxRateId.traverse(id =>
          rates.get(id).toRight(LedgerError.UnknownTaxRate(id)).flatMap(r => Either.cond(r.active, r, LedgerError.InactiveTaxRate(r.code)))
        )
      } yield {
        val amount = Trade.lineAmount(l.quantity.value, price.value)
        val tax    = Trade.lineTax(amount, rate.map(_.rateBps))
        DocumentLine(
          no,
          l.itemId,
          l.description,
          l.quantity,
          price,
          account,
          l.taxRateId,
          rate.map(_.rateBps),
          AmountMinor.assume(amount),
          AmountMinor.assume(tax)
        )
      }
    }

  def contactFor(c: Option[Contact], id: ContactId, kind: ContactKind): Either[LedgerError, Contact] =
    c match {
      case None                      => Left(LedgerError.UnknownContact(id))
      case Some(x) if x.kind != kind => Left(LedgerError.ContactKindMismatch(id, kind.key))
      case Some(x) if !x.active      => Left(LedgerError.InactiveContact(id))
      case Some(x)                   => Right(x)
    }
}
