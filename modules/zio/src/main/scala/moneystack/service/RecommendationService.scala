package moneystack.service

import moneystack.db.{Portfolios, Recommendations}
import moneystack.domain.*
import moneystack.external.{Push, Telegram}
import moneystack.platform.LogContext

import zio.*

import java.util.UUID

/**
 * Publishes a recommendation, then notifies every investor whose portfolio is backed by its model: a push to each,
 * and a Telegram message to those who linked a chat. Notifying runs in the background, so publishing doesn't wait
 * for it, and a failed send is logged without affecting the publish or anyone else's notification.
 */
final class RecommendationService(recs: Recommendations, pending: Queue[Recommendation]) {

  def publish(
      analystId: UserId,
      modelId: ModelPortfolioId,
      ticker: Ticker,
      exchange: Exchange,
      action: TradeAction,
      rationale: Body,
      targetWeight: Option[WeightBps]
  ): UIO[Recommendation] =
    for {
      now   <- Clock.instant
      saved <- recs.publish(Recommendation(
        RecommendationId.assume(UUID.randomUUID()),
        modelId,
        ticker,
        exchange,
        action,
        rationale,
        targetWeight,
        now,
        analystId
      ))
      queued <- pending.offer(saved)
      _      <-
      (ZIO.logWarning("Followers not notified: too many recommendations waiting") @@
        LogContext.kv("recommendationId" -> saved.id.value)).unless(queued)
    } yield saved
}

object RecommendationService {

  /** At most this many followers are notified at once. */
  inline val Parallelism = 8

  /** Followers are read this many at a time. */
  inline val PageSize = 500

  /**
   * Recommendations waiting to be announced. `dropping`: publishing must not wait for notifications, so when this
   * many are already waiting the newest isn't announced, and that is logged.
   */
  inline val Waiting = 256

  /** What notifications still waiting at shutdown get before the process ends. */
  val ShutdownGrace: Duration = 5.seconds

  final class Notifier(portfolios: Portfolios, telegram: Telegram, push: Push) {

    private def attempt(what: String, r: Recommendation, user: UserId)(send: Task[Unit]): UIO[Unit] =
      send.catchAllCause(cause =>
        ZIO.logWarningCause(what, cause) @@ LogContext.kv("recommendationId" -> r.id.value, "userId" -> user.value)
      )

    /** Never fails: every send that fails is logged, and the others go on. */
    def notifyFollowers(r: Recommendation): UIO[Unit] = {
      val title = Title.assume(s"New ${r.action.toString.toLowerCase} signal: ${r.ticker}")
      val text  = s"${title.value}\n${r.rationale.value}"

      def from(after: Option[UserId]): UIO[Unit] =
        portfolios.followers(r.modelPortfolioId, after, PageSize).flatMap { page =>
          ZIO.foreachParDiscard(page) { (user, chat) =>
            attempt("Recommendation push not sent", r, user)(push.send(user, title, r.rationale)) *>
              ZIO.foreachDiscard(chat)(c => attempt("Recommendation Telegram message not sent", r, user)(telegram.sendMessage(c, text)))
          }.withParallelism(Parallelism) *>
            from(page.lastOption.map(_._1)).when(page.size == PageSize).unit
        }

      from(None).catchAllCause(cause =>
        ZIO.logErrorCause("Followers not notified", cause) @@ LogContext.kv("recommendationId" -> r.id.value)
      )
    }
  }

  /** Starts the worker that announces recommendations; it stops when the layer is released. */
  val layer: URLayer[Recommendations & Portfolios & Telegram & Push, RecommendationService] =
    ZLayer.scoped {
      for {
        recs     <- ZIO.service[Recommendations]
        notifier <-
          ZIO.environmentWith[Portfolios & Telegram & Push](env => Notifier(env.get[Portfolios], env.get[Telegram], env.get[Push]))
        pending <- Queue.dropping[Recommendation](Waiting)
        _       <- pending.take.flatMap(notifier.notifyFollowers).forever.forkScoped
        // Released before the worker is interrupted: what is still waiting is announced, within a limit.
        _ <- ZIO.addFinalizer(
          pending.takeAll.flatMap(ZIO.foreachDiscard(_)(notifier.notifyFollowers)).timeout(ShutdownGrace).flatMap(done =>
            ZIO.logWarning("Shutdown cut off recommendation notifications").when(done.isEmpty)
          )
        )
      } yield RecommendationService(recs, pending)
    }
}
