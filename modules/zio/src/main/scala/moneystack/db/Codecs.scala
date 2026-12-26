package moneystack.db

import moneystack.domain.*
import moneystack.platform.CoreCodecs
import moneystack.platform.CoreCodecs.{checked, enumOf, uuidOf}

import com.augustnagro.magnum.DbCodec

/** Magnum codecs for the root app's tables, reading what the cats app's skunk codecs read. */
object Codecs {

  export CoreCodecs.given

  given portfolioId: DbCodec[PortfolioId]           = uuidOf(PortfolioId.assume, _.value)
  given modelPortfolioId: DbCodec[ModelPortfolioId] = uuidOf(ModelPortfolioId.assume, _.value)
  given holdingId: DbCodec[HoldingId]               = uuidOf(HoldingId.assume, _.value)
  given recommendationId: DbCodec[RecommendationId] = uuidOf(RecommendationId.assume, _.value)
  given subscriptionId: DbCodec[SubscriptionId]     = uuidOf(SubscriptionId.assume, _.value)
  given paymentId: DbCodec[PaymentId]               = uuidOf(PaymentId.assume, _.value)
  given planId: DbCodec[PlanId]                     = uuidOf(PlanId.assume, _.value)
  given courseId: DbCodec[CourseId]                 = uuidOf(CourseId.assume, _.value)

  given ticker: DbCodec[Ticker]       = checked(DbCodec[String], Ticker.either, identity)
  given exchange: DbCodec[Exchange]   = checked(DbCodec[String], Exchange.either, identity)
  given unitPrice: DbCodec[UnitPrice] = checked(DbCodec[BigDecimal], UnitPrice.positive, _.value)

  given portfolioStrategy: DbCodec[PortfolioStrategy] = enumOf(
    {
      case "conservative" => Right(PortfolioStrategy.Conservative)
      case "balanced"     => Right(PortfolioStrategy.Balanced)
      case "growth"       => Right(PortfolioStrategy.Growth)
      case "aggressive"   => Right(PortfolioStrategy.Aggressive)
      case "income"       => Right(PortfolioStrategy.Income)
      case o              => Left(s"unknown strategy: $o")
    },
    _.toString.toLowerCase
  )

  given tradeAction: DbCodec[TradeAction] = enumOf(
    {
      case "buy"  => Right(TradeAction.Buy)
      case "sell" => Right(TradeAction.Sell)
      case "hold" => Right(TradeAction.Hold)
      case o      => Left(s"unknown action: $o")
    },
    _.toString.toLowerCase
  )

  given billingInterval: DbCodec[BillingInterval] = enumOf(
    {
      case "monthly" => Right(BillingInterval.Monthly)
      case "annual"  => Right(BillingInterval.Annual)
      case o         => Left(s"unknown interval: $o")
    },
    _.toString.toLowerCase
  )

  given subscriptionStatus: DbCodec[SubscriptionStatus] = enumOf(
    {
      case "active"    => Right(SubscriptionStatus.Active)
      case "past_due"  => Right(SubscriptionStatus.PastDue)
      case "cancelled" => Right(SubscriptionStatus.Cancelled)
      case "expired"   => Right(SubscriptionStatus.Expired)
      case o           => Left(s"unknown subscription status: $o")
    },
    {
      case SubscriptionStatus.Active    => "active"
      case SubscriptionStatus.PastDue   => "past_due"
      case SubscriptionStatus.Cancelled => "cancelled"
      case SubscriptionStatus.Expired   => "expired"
    }
  )

  given paymentStatus: DbCodec[PaymentStatus] = enumOf(
    {
      case "authorised" => Right(PaymentStatus.Authorised)
      case "captured"   => Right(PaymentStatus.Captured)
      case "failed"     => Right(PaymentStatus.Failed)
      case "refunded"   => Right(PaymentStatus.Refunded)
      case o            => Left(s"unknown payment status: $o")
    },
    _.toString.toLowerCase
  )

  // Rows are read by position, in the order of the case class's fields.
  given modelPortfolio: DbCodec[ModelPortfolio]   = DbCodec.derived
  given modelAllocation: DbCodec[ModelAllocation] = DbCodec.derived
  given portfolio: DbCodec[Portfolio]             = DbCodec.derived
  given holding: DbCodec[Holding]                 = DbCodec.derived
  given recommendation: DbCodec[Recommendation]   = DbCodec.derived
  given plan: DbCodec[Plan]                       = DbCodec.derived
  given subscription: DbCodec[Subscription]       = DbCodec.derived
  given payment: DbCodec[Payment]                 = DbCodec.derived
}
