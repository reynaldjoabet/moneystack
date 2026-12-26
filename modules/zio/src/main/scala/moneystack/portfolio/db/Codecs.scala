package moneystack.portfolio.db

import moneystack.domain.*
import moneystack.portfolio.domain.*
import moneystack.portfolio.domain.Quote // not the root app's moneystack.domain.Quote
import moneystack.platform.CoreCodecs

import com.augustnagro.magnum.DbCodec
import com.augustnagro.magnum.pg.SqlArrayCodec

import java.time.{Instant, LocalDate}

/**
 * Magnum codecs for the portfolio tables. Rows are read by position, in the order of each class's fields; a limit and
 * a goal are read without their accounts and funding, which live in tables of their own.
 */
object Codecs {

  export CoreCodecs.given
  export com.augustnagro.magnum.pg.PgCodec.given

  given accountId: DbCodec[InvestmentAccountId]        = CoreCodecs.uuidOf(InvestmentAccountId.assume, _.value)
  given accountIds: SqlArrayCodec[InvestmentAccountId] = CoreCodecs.uuidArrayOf(InvestmentAccountId.assume, _.value)
  given assetId: DbCodec[AssetId]                      = CoreCodecs.uuidOf(AssetId.assume, _.value)
  given assetIds: SqlArrayCodec[AssetId]               = CoreCodecs.uuidArrayOf(AssetId.assume, _.value)
  given activityId: DbCodec[ActivityId]                = CoreCodecs.uuidOf(ActivityId.assume, _.value)
  given activityIds: SqlArrayCodec[ActivityId]         = CoreCodecs.uuidArrayOf(ActivityId.assume, _.value)
  given targetId: DbCodec[TargetId]                    = CoreCodecs.uuidOf(TargetId.assume, _.value)
  given limitId: DbCodec[LimitId]                      = CoreCodecs.uuidOf(LimitId.assume, _.value)
  given goalId: DbCodec[GoalId]                        = CoreCodecs.uuidOf(GoalId.assume, _.value)
  given altAssetId: DbCodec[AltAssetId]                = CoreCodecs.uuidOf(AltAssetId.assume, _.value)
  given liabilityId: DbCodec[LiabilityId]              = CoreCodecs.uuidOf(LiabilityId.assume, _.value)

  given loanPaymentId: DbCodec[LoanPaymentId] = CoreCodecs.uuidOf(LoanPaymentId.assume, _.value)

  given symbol: DbCodec[Symbol]     = CoreCodecs.checked(DbCodec[String], Symbol.either, identity)
  given taxonomy: DbCodec[Taxonomy] = CoreCodecs.checked(DbCodec[String], Taxonomy.either, _.value)

  given accountKind: DbCodec[AccountKind]     = CoreCodecs.enumOf(AccountKind.parse, AccountKind.render)
  given tracking: DbCodec[Tracking]           = CoreCodecs.enumOf(Tracking.parse, Tracking.render)
  given assetKind: DbCodec[AssetKind]         = CoreCodecs.enumOf(AssetKind.parse, AssetKind.render)
  given activityType: DbCodec[ActivityType]   = CoreCodecs.enumOf(ActivityType.parse, ActivityType.render)
  given altAssetKind: DbCodec[AltAssetKind]   = CoreCodecs.enumOf(AltAssetKind.parse, AltAssetKind.render)
  given vehicleClass: DbCodec[VehicleClass]   = CoreCodecs.enumOf(VehicleClass.parse, VehicleClass.render)
  given pace: DbCodec[DepreciationPace]       = CoreCodecs.enumOf(DepreciationPace.parse, DepreciationPace.render)
  given liabilityKind: DbCodec[LiabilityKind] = CoreCodecs.enumOf(LiabilityKind.parse, LiabilityKind.render)

  given repayment: DbCodec[Repayment] = CoreCodecs.enumOf(Repayment.parse, Repayment.render)

  given account: DbCodec[InvestmentAccount]     = DbCodec.derived
  given snapshot: DbCodec[BalanceSnapshot]      = DbCodec.derived
  given asset: DbCodec[Asset]                   = DbCodec.derived
  given classification: DbCodec[Classification] = DbCodec.derived
  given quote: DbCodec[Quote]                   = DbCodec.derived
  given fxRate: DbCodec[FxRate]                 = DbCodec.derived
  given activity: DbCodec[Activity]             = DbCodec.derived
  given target: DbCodec[AllocationTarget]       = DbCodec.derived
  given funding: DbCodec[GoalFunding]           = DbCodec.derived
  given altAsset: DbCodec[AltAsset]             = DbCodec.derived
  given altValuation: DbCodec[AltValuation]     = DbCodec.derived
  given liability: DbCodec[Liability]           = DbCodec.derived
  given statement: DbCodec[LiabilityStatement]  = DbCodec.derived
  given loanPayment: DbCodec[LoanPayment]       = DbCodec.derived

  /** A contribution limit as stored: its accounts are in `contribution_limit_accounts`. */
  final case class LimitRow(
      id: LimitId,
      ownerId: UserId,
      name: Title,
      year: Int,
      limitAmount: BigDecimal,
      currency: CurrencyCode,
      startDate: Option[LocalDate],
      endDate: Option[LocalDate]
  ) derives DbCodec {
    def toLimit(accounts: List[InvestmentAccountId]): ContributionLimit =
      ContributionLimit(id, ownerId, name, year, limitAmount, currency, accounts, startDate, endDate)
  }

  object LimitRow {
    def of(l: ContributionLimit): LimitRow =
      LimitRow(l.id, l.ownerId, l.name, l.year, l.limitAmount, l.currency, l.startDate, l.endDate)
  }

  /** A goal as stored: its funding is in `goal_funding`. */
  final case class GoalRow(
      id: GoalId,
      ownerId: UserId,
      name: Title,
      targetAmount: BigDecimal,
      currency: CurrencyCode,
      targetDate: Option[LocalDate],
      monthlyContribution: BigDecimal,
      expectedAnnualReturn: BigDecimal,
      createdAt: Instant
  ) derives DbCodec {
    def toGoal(funding: List[GoalFunding]): Goal =
      Goal(id, ownerId, name, targetAmount, currency, targetDate, monthlyContribution, expectedAnnualReturn, funding, createdAt)
  }

  object GoalRow {
    def of(g: Goal): GoalRow =
      GoalRow(g.id, g.ownerId, g.name, g.targetAmount, g.currency, g.targetDate, g.monthlyContribution, g.expectedAnnualReturn, g.createdAt)
  }
}
