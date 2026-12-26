package moneystack.db

import moneystack.domain.*
import moneystack.db.Codecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

/** Plans, subscriptions and payments. */
final class Subscriptions(xa: TransactorZIO) {

  import Subscriptions.*

  /** Active plans, cheapest first. */
  def listPlans: UIO[List[Plan]] =
    Db.connect(xa)(sql"SELECT $PlanCols FROM plans WHERE active ORDER BY price_minor".query[Plan].run().toList)

  def findPlan(id: PlanId): UIO[Option[Plan]] =
    Db.connect(xa)(sql"SELECT $PlanCols FROM plans WHERE id = $id AND active".query[Plan].run().headOption)

  /** Creates the plan, or updates the one with the same code. */
  def upsertPlan(p: Plan): UIO[Plan] =
    Db.connect(xa)(
      sql"""INSERT INTO plans ($PlanCols) VALUES ($p)
            ON CONFLICT (code) DO UPDATE
              SET name = EXCLUDED.name, price_minor = EXCLUDED.price_minor,
                  currency = EXCLUDED.currency, interval = EXCLUDED.interval, active = EXCLUDED.active
            RETURNING $PlanCols""".returning[Plan].run().head
    )

  /** The subscription and its first payment, together. */
  def open(s: Subscription, p: Payment): UIO[(Subscription, Payment)] =
    Db.transact(xa) {
      (
        sql"INSERT INTO subscriptions ($SubscriptionCols) VALUES ($s) RETURNING $SubscriptionCols".returning[Subscription].run().head,
        sql"INSERT INTO payments ($PaymentCols) VALUES ($p) RETURNING $PaymentCols".returning[Payment].run().head
      )
    }

  def listPaymentsFor(userId: UserId, limit: Int): UIO[List[Payment]] =
    Db.connect(xa)(
      sql"SELECT $PaymentCols FROM payments WHERE user_id = $userId ORDER BY created_at DESC LIMIT $limit".query[Payment].run().toList
    )
}

object Subscriptions {

  private val PlanCols         = SqlLiteral("id, code, name, price_minor, currency, interval, active")
  private val SubscriptionCols =
    SqlLiteral("id, user_id, plan_id, status, current_period_start, current_period_end, cancel_at, cloudpayments_ref")
  private val PaymentCols =
    SqlLiteral("id, user_id, subscription_id, course_id, amount_minor, currency, status, cloudpayments_ref, created_at")

  val layer: URLayer[TransactorZIO, Subscriptions] = ZLayer.derive[Subscriptions]
}
