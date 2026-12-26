package moneystack.portfolio.api

import moneystack.domain.*
import moneystack.portfolio.domain.*

import java.time.LocalDate
import java.util.UUID

/** The request and response shapes of the net-worth routes, shared by the cats and ZIO apps. */
object NetWorthApi {

  final case class NewAltAsset(
      kind: AltAssetKind,
      name: Title,
      currency: CurrencyCode,
      purchasePrice: BigDecimal,
      purchaseDate: LocalDate,
      ownershipBps: Option[Bps],
      acquisitionCosts: Option[BigDecimal],
      vehicleClass: Option[VehicleClass],
      pace: Option[DepreciationPace],
      notes: Option[Body]
  )

  final case class NewLiability(
      kind: LiabilityKind,
      name: Title,
      currency: CurrencyCode,
      principal: BigDecimal,
      annualRate: BigDecimal,
      termMonths: Int,
      startDate: LocalDate,
      extraMonthlyPayment: Option[BigDecimal],
      securedBy: Option[AltAssetId],
      /** `annuity` unless given. */
      repayment: Option[Repayment] = None
  )

  /** A payment of `amount`; the parts left out are worked out (see `Amortization.split`). */
  final case class NewLoanPayment(
      date: LocalDate,
      amount: BigDecimal,
      principal: Option[BigDecimal],
      interest: Option[BigDecimal],
      fees: Option[BigDecimal]
  )

  final case class Schedule(
      liability: Liability,
      monthlyPayment: BigDecimal,
      totalInterest: BigDecimal,
      payoffDate: Option[LocalDate],
      rows: List[AmortizationRow]
  )

  final case class Line(id: UUID, name: Title, kind: String, value: BigDecimal)

  final case class NetWorth(
      asOf: LocalDate,
      currency: CurrencyCode,
      accounts: List[Line],
      assets: List[Line],
      liabilities: List[Line],
      totalAssets: BigDecimal,
      totalLiabilities: BigDecimal,
      netWorth: BigDecimal
  )

  final case class Point(date: LocalDate, investments: BigDecimal, otherAssets: BigDecimal, liabilities: BigDecimal, netWorth: BigDecimal)

  /**
   * The owner's share of an asset on `date`: the latest valuation, else a
   * vehicle's depreciated price, else the purchase price; nothing before purchase.
   */
  def assetValue(a: AltAsset, valuations: List[AltValuation], date: LocalDate): BigDecimal =
    if (date.isBefore(a.purchaseDate)) BigDecimal(0)
    else {
      val gross = valuations.filter(v => v.assetId == a.id && !v.date.isAfter(date)).maxByOption(_.date).map(_.value)
        .orElse(a.vehicleClass.map(c =>
          Depreciation.value(a.purchasePrice, a.purchaseDate, c, a.pace.getOrElse(DepreciationPace.Average), date)
        ))
        .getOrElse(a.purchasePrice)
      gross * a.ownershipBps.value / 10_000
    }
}
