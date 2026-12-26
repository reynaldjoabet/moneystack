package moneystack.api

import moneystack.domain.*

import java.time.Instant
import java.time.temporal.ChronoUnit

/** Subscriptions: what both apps' `SubscriptionService` answer, and the billing rules. */
object SubscriptionApi {

  enum SubscriptionError {
    case UserNotFound, PlanNotFound
    case GatewayFailure(msg: String)
  }

  def nextPeriodEnd(start: Instant, interval: BillingInterval): Instant = interval match {
    case BillingInterval.Monthly => start.plus(30, ChronoUnit.DAYS)
    case BillingInterval.Annual  => start.plus(365, ChronoUnit.DAYS)
  }

  /** The gateway's idempotency key: the same user, plan and hour, so a retry within the hour isn't charged twice. */
  def idempotencyKey(userId: UserId, planId: PlanId, now: Instant): String =
    s"${userId.value}:${planId.value}:${now.toEpochMilli / (1000 * 60 * 60)}"
}
