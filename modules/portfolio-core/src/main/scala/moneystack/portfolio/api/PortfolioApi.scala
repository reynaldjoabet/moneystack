package moneystack.portfolio.api

import moneystack.domain.*
import moneystack.portfolio.domain.*

import java.time.{Instant, LocalDate}

/**
 * The request and response shapes of the investment routes (accounts, catalogue, activities, read models, limits),
 * shared by the cats and ZIO apps so both speak the same JSON.
 */
object PortfolioApi {

  /** An asset the user follows, with its latest price and how it moved since the quote before; none without quotes. */
  final case class WatchedAsset(
      asset: Asset,
      addedAt: Instant,
      price: Option[BigDecimal],
      priceDate: Option[LocalDate],
      changePct: Option[BigDecimal]
  )

  /** `quotes` may hold those of other assets; the two latest of each are enough. */
  def watched(asset: Asset, addedAt: Instant, quotes: List[Quote]): WatchedAsset = {
    val mine   = quotes.filter(_.assetId == asset.id).sortBy(_.date).reverse
    val change = mine match {
      case last :: before :: _ if before.close > 0 =>
        Some(((last.close - before.close) / before.close * 100).setScale(2, BigDecimal.RoundingMode.HALF_EVEN))
      case _ => None
    }
    WatchedAsset(asset, addedAt, mine.headOption.map(_.close), mine.headOption.map(_.date), change)
  }

  final case class NewAccount(name: Title, kind: AccountKind, tracking: Option[Tracking], currency: CurrencyCode, group: Option[Title])

  final case class NewAsset(symbol: Symbol, name: Title, kind: AssetKind, currency: CurrencyCode)

  /** `symbol` may stand in for `assetId`; an unknown symbol is an error (create the asset first). */
  final case class NewActivity(
      accountId: InvestmentAccountId,
      assetId: Option[AssetId],
      symbol: Option[Symbol],
      kind: ActivityType,
      date: LocalDate,
      quantity: Option[BigDecimal],
      unitPrice: Option[BigDecimal],
      amount: Option[BigDecimal],
      fee: Option[BigDecimal],
      currency: CurrencyCode,
      external: Option[Boolean],
      counterAccountId: Option[InvestmentAccountId],
      note: Option[Body]
  )

  final case class NewLimit(
      name: Title,
      year: Int,
      limitAmount: BigDecimal,
      currency: CurrencyCode,
      accountIds: List[InvestmentAccountId],
      startDate: Option[LocalDate],
      endDate: Option[LocalDate]
  )

  /** Unknown symbols in an import become new assets of kind `other` in the row's currency. */
  final case class ImportReport(rows: Int, imported: Int, duplicates: Int, createdAssets: List[Symbol], errors: List[String])

  final case class Holdings(
      asOf: LocalDate,
      currency: CurrencyCode,
      positions: List[HoldingView],
      cash: BigDecimal,
      investments: BigDecimal,
      total: BigDecimal,
      costBasis: BigDecimal,
      unrealized: BigDecimal
  )

  final case class PerformanceReport(currency: CurrencyCode, returns: Option[Returns], curve: List[ReturnPoint])

  final case class RealizedReport(
      currency: CurrencyCode,
      disposals: List[Disposal],
      proceedsBase: BigDecimal,
      costBase: BigDecimal,
      realizedBase: BigDecimal
  )

  /** Amounts in answers are rounded to cents, half to even. */
  def money(x: BigDecimal): BigDecimal = x.setScale(2, BigDecimal.RoundingMode.HALF_EVEN)
}
