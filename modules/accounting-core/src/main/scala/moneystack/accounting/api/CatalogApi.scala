package moneystack.accounting.api

import moneystack.domain.*
import moneystack.accounting.domain.*

/** The request and response shapes of contacts, tax rates and items, shared by the cats and ZIO apps. */
object CatalogApi {

  final case class NewContact(kind: ContactKind, name: Title, email: Option[Email], currency: Option[CurrencyCode])

  final case class NewTaxRate(code: TaxCode, name: Title, rateBps: Bps)

  /** Accounts default to Sales / COGS or G&A / Inventory from the system chart. */
  final case class NewItem(
      sku: Sku,
      name: Title,
      kind: ItemKind,
      sellPriceMinor: Option[PriceMinor],
      costPriceMinor: Option[PriceMinor],
      incomeAccountId: Option[AccountId],
      expenseAccountId: Option[AccountId],
      inventoryAccountId: Option[AccountId]
  )
}
