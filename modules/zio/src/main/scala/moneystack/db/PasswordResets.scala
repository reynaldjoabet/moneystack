package moneystack.db

import moneystack.domain.*
import moneystack.platform.CoreCodecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

import java.time.Instant

/** One-time password reset tokens, stored as hashes. */
final class PasswordResets(xa: TransactorZIO) {

  /**
   * Records a token for `user`, replacing any they already had, and drops everyone's expired ones. Does nothing and
   * answers false if the user was given a token within `cooldown`: that one stays valid.
   */
  def create(user: UserId, tokenHash: String, expiresAt: Instant, now: Instant, cooldown: Duration): UIO[Boolean] =
    Db.transact(xa) {
      // Lock the user first: two requests at once would otherwise both see no recent token, and both send one.
      val _      = sql"SELECT id FROM users WHERE id = $user FOR NO KEY UPDATE".query[UserId].run()
      val since  = now.minus(cooldown)
      val recent = sql"SELECT count(*) FROM password_resets WHERE user_id = $user AND created_at > $since".query[Long].run().head
      if (recent > 0) false
      else {
        val _ = sql"DELETE FROM password_resets WHERE user_id = $user OR expires_at < $now".update.run()
        val _ = sql"""INSERT INTO password_resets (token_hash, user_id, expires_at, created_at)
                      VALUES ($tokenHash::char(64), $user, $expiresAt, $now)""".update.run()
        true
      }
    }

  /** Marks the token used and answers its user, unless it is unknown, expired or already used. */
  def consume(tokenHash: String, now: Instant): UIO[Option[UserId]] =
    // One statement, so two requests with the same token can't both succeed. The cast keeps the comparison on
    // char(64), so the primary key is used.
    Db.connect(xa)(
      sql"""UPDATE password_resets SET used_at = $now
            WHERE token_hash = $tokenHash::char(64) AND used_at IS NULL AND expires_at > $now
            RETURNING user_id""".returning[UserId].run().headOption
    )
}

object PasswordResets {
  val layer: URLayer[TransactorZIO, PasswordResets] = ZLayer.derive[PasswordResets]
}
