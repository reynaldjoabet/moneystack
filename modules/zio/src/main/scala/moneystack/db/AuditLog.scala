package moneystack.db

import moneystack.domain.*
import moneystack.platform.CoreCodecs.given
import moneystack.platform.{Db, LogContext}

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

/** An append-only record of security events: sign-ups, logins and password changes. */
final class AuditLog(xa: TransactorZIO) {

  /** Never fails: an event that can't be saved is logged instead, so auditing can't take sign-in down. */
  def record(
      action: String,
      origin: AuditLog.Origin,
      actor: Option[UserId],
      subject: Option[UserId],
      detail: Option[String] = None
  ): UIO[Unit] = {
    val requestId    = origin.requestId.take(64)
    val forwardedFor = origin.forwardedFor.map(_.take(200))
    val note         = detail.map(_.take(200))
    xa.connect(
      sql"""INSERT INTO audit_events (action, actor_id, subject_id, request_id, forwarded_for, detail)
            VALUES ($action, $actor, $subject, $requestId, $forwardedFor, $note)""".update.run()
    ).unit
      .catchAllCause(cause =>
        ZIO.logErrorCause("Audit event not saved", cause) @@ LogContext.kv("action" -> action, "requestId" -> requestId)
      )
  }

  /** The newest events first, about `subject` when given. */
  def recent(subject: Option[UserId], limit: Int): UIO[List[AuditLog.Event]] = {
    val about: Frag = subject.fold(sql"")(s => sql"WHERE subject_id = $s")
    Db.connect(xa)(
      sql"""SELECT id, at, action, actor_id, subject_id, request_id, forwarded_for, detail FROM audit_events
            $about ORDER BY id DESC LIMIT $limit""".query[AuditLog.Event].run().toList
    )
  }
}

object AuditLog {

  val Signup                 = "signup"
  val LoginSucceeded         = "login.succeeded"
  val LoginFailed            = "login.failed"
  val PasswordChanged        = "password.changed"
  val PasswordChangeRefused  = "password.change_refused"
  val PasswordResetRequested = "password.reset_requested"
  val PasswordReset          = "password.reset"
  val PasswordResetRefused   = "password.reset_refused"
  val TokensRevoked          = "tokens.revoked"
  val RoleChanged            = "role.changed"

  final case class Event(
      id: Long,
      at: java.time.Instant,
      action: String,
      actorId: Option[UserId],
      subjectId: Option[UserId],
      requestId: Option[String],
      forwardedFor: Option[String],
      detail: Option[String]
  ) derives DbCodec

  /**
   * Where a request came from. `forwardedFor` is the `X-Forwarded-For` header as received: it names the real client
   * only when the gateway in front sets it, and is whatever the caller sent otherwise.
   */
  final case class Origin(requestId: String, forwardedFor: Option[String])

  val layer: URLayer[TransactorZIO, AuditLog] = ZLayer.derive[AuditLog]
}
