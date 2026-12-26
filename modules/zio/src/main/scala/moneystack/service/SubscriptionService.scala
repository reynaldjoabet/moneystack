package moneystack.service

import moneystack.api.SubscriptionApi
import moneystack.api.SubscriptionApi.SubscriptionError
import moneystack.db.{Subscriptions, Users}
import moneystack.domain.*
import moneystack.external.{Accounting, Crm, PaymentGateway}
import moneystack.platform.LogContext

import zio.*

import java.util.UUID

/**
 * Subscription lifecycle: charges the user through the payment gateway, opens the subscription with its first
 * payment, and mirrors the change into the CRM and the general ledger.
 */
final class SubscriptionService(users: Users, subscriptions: Subscriptions, gateway: PaymentGateway, crm: Crm, accounting: Accounting) {

  def subscribe(userId: UserId, planId: PlanId): IO[SubscriptionError, Subscription] =
    for {
      u     <- users.find(userId).someOrFail(SubscriptionError.UserNotFound)
      plan  <- subscriptions.findPlan(planId).someOrFail(SubscriptionError.PlanNotFound)
      now   <- Clock.instant
      setup <- gateway
        .startRecurring(u.email, plan.priceMinor, plan.currency, plan.interval, SubscriptionApi.idempotencyKey(userId, planId, now))
        .tapErrorCause(cause =>
          ZIO.logWarningCause("Payment gateway refused a subscription", cause) @@ LogContext.kv("userId" -> userId.value)
        )
        // The caller gets a fixed message; the gateway's own is in the log.
        .orElseFail(SubscriptionError.GatewayFailure("the payment gateway did not accept the subscription"))
      subId = SubscriptionId.assume(UUID.randomUUID())
      (sub, payment) <- subscriptions.open(
        Subscription(
          subId,
          userId,
          planId,
          SubscriptionStatus.Active,
          now,
          SubscriptionApi.nextPeriodEnd(now, plan.interval),
          None,
          Some(setup.ref)
        ),
        Payment(
          PaymentId.assume(UUID.randomUUID()),
          userId,
          Some(subId),
          None,
          plan.priceMinor,
          plan.currency,
          PaymentStatus.Captured,
          setup.ref,
          now
        )
      )
      // The subscription stands whether or not these work; each failure is logged. Ledger posting is idempotent per
      // payment, so it can be replayed.
      _ <- mirror("CRM subscription change not recorded", sub)(crm.recordSubscriptionChange(userId, sub))
      _ <- mirror("CRM contact not updated", sub)(crm.upsertContact(userId, u.email, u.displayName))
      _ <- mirror("CRM payment not recorded", sub)(crm.recordPayment(userId, payment))
      _ <- mirror("Revenue not posted to the ledger", sub)(accounting.postRevenue(userId, payment))
    } yield sub

  private def mirror(what: String, sub: Subscription)(step: Task[Unit]): UIO[Unit] =
    step.catchAllCause(cause => ZIO.logWarningCause(what, cause) @@ LogContext.kv("subscriptionId" -> sub.id.value))
}

object SubscriptionService {

  val layer: URLayer[Users & Subscriptions & PaymentGateway & Crm & Accounting, SubscriptionService] = ZLayer.derive[SubscriptionService]
}
