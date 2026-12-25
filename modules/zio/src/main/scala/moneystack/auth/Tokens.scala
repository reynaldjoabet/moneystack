package moneystack.auth

import moneystack.domain.UserId
import moneystack.platform.JsonHelper

import io.circe.Json
import pdi.jwt.{JwtAlgorithm, JwtCirce, JwtClaim}
import zio.*

import java.time.{Clock as JClock, Instant, ZoneOffset}
import java.util.UUID
import scala.util.Try

/**
 * Signed access tokens (HS256 JWTs) naming the user they were issued to, and the user's token version at the
 * time: bumping the version in the database revokes every token issued before. The same tokens as the cats app's.
 */
final class Tokens(secret: Config.Secret, issuer: String, ttl: Duration) {

  def issue(user: UserId, version: Int): UIO[Tokens.Issued] =
    Clock.instant.map { now =>
      val expiresAt = now.plusSeconds(ttl.toSeconds)
      val claim     = JwtClaim(
        content = JsonHelper.print(Json.obj("ver" -> Json.fromInt(version))),
        issuer = Some(issuer),
        subject = Some(user.value.toString),
        issuedAt = Some(now.getEpochSecond),
        expiration = Some(expiresAt.getEpochSecond),
        // A jti is never guessable: from UUID.randomUUID, which uses SecureRandom, not zio.Random.
        jwtId = Some(UUID.randomUUID().toString)
      )
      Tokens.Issued(JwtCirce.encode(claim, secret.stringValue, JwtAlgorithm.HS256), expiresAt)
    }

  /** Who a token was issued to, if it is well formed, signed with our key, ours, and not expired. */
  def verify(token: String): UIO[Option[Tokens.Claims]] =
    // Only HS256 is accepted, so a token can't pick its own algorithm ("none", or RS256 keyed with our secret).
    Clock.instant.map { now =>
      JwtCirce(JClock.fixed(now, ZoneOffset.UTC))
        .decode(token, secret.stringValue, Seq(JwtAlgorithm.HS256))
        .toOption
        .filter(_.issuer.contains(issuer))
        .flatMap { claim =>
          for {
            user    <- claim.subject.flatMap(s => Try(UUID.fromString(s)).toOption).map(UserId.assume)
            version <- JsonHelper.parse(claim.content).flatMap(_.hcursor.get[Int]("ver")).toOption
          } yield Tokens.Claims(user, version)
        }
    }
}

object Tokens {

  final case class Issued(token: String, expiresAt: Instant)

  final case class Claims(user: UserId, version: Int)

  /** Below this, an HMAC-SHA256 key is weaker than the hash (RFC 7518 §3.2). */
  val MinSecretBytes = 32
}
