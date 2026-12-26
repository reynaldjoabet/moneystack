package moneystack.external

import moneystack.domain.*

import zio.*

import java.util.UUID

/** Cloudpayments: recurring billing for subscriptions. */
trait PaymentGateway {

  /** Sets up recurring billing and answers the gateway's reference for it. */
  def startRecurring(
      userEmail: Email,
      amount: PriceMinor,
      currency: CurrencyCode,
      interval: BillingInterval,
      idempotencyKey: String
  ): Task[PaymentGateway.RecurringSetup]
}

object PaymentGateway {
  final case class RecurringSetup(ref: String)
}

/** Accepts everything with a made-up reference, as the cats app's sandbox. */
object SandboxPaymentGateway extends PaymentGateway {

  def startRecurring(
      userEmail: Email,
      amount: PriceMinor,
      currency: CurrencyCode,
      interval: BillingInterval,
      idempotencyKey: String
  ): Task[PaymentGateway.RecurringSetup] =
    ZIO.succeed(PaymentGateway.RecurringSetup("cp_" + UUID.randomUUID().toString.take(20)))

  val layer: ULayer[PaymentGateway] = ZLayer.succeed(SandboxPaymentGateway)
}
