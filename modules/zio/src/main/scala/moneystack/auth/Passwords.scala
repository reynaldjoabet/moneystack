package moneystack.auth

import moneystack.domain.PasswordHash

import com.github.t3hnar.bcrypt.*
import zio.*

import java.nio.charset.StandardCharsets.UTF_8

/**
 * bcrypt password hashing. A hash takes ~250 ms of CPU on the blocking pool, which has no size limit, so `permits`
 * caps how many run at once; more callers wait for a place.
 */
final class Passwords(permits: Semaphore) {

  def hash(password: String): UIO[PasswordHash] =
    permits.withPermit(ZIO.attemptBlocking(PasswordHash.assume(password.bcryptBounded(Passwords.Rounds)))).orDie

  /**
   * Whether `password` matches `hash`. With no stored hash it still checks against a dummy one,
   * so an unknown email takes as long as a wrong password and can't be told apart by timing.
   */
  def verify(password: String, hash: Option[PasswordHash]): UIO[Boolean] =
    permits.withPermit(ZIO.attemptBlocking {
      val matches = password.isBcryptedSafeBounded(hash.fold(Passwords.Dummy)(_.encoded)).getOrElse(false)
      matches && hash.isDefined
    }).orDie
}

object Passwords {

  val MinLength = 12

  /** bcrypt ignores everything past 72 bytes; longer passwords are refused rather than silently truncated. */
  val MaxBytes = 72

  private val Rounds = 12

  def validate(password: String): Either[String, String] =
    if (password.length < MinLength) Left(s"password must be at least $MinLength characters")
    else if (password.getBytes(UTF_8).length > MaxBytes) Left(s"password must be at most $MaxBytes bytes")
    else Right(password)

  private lazy val Dummy: String = "dummy password".bcryptBounded(Rounds)

  /**
   * At most one hash per CPU at a time. The dummy hash is built at startup, so the first login isn't the slow one.
   */
  val layer: ULayer[Passwords] = ZLayer {
    for {
      cpus    <- ZIO.succeed(java.lang.Runtime.getRuntime.availableProcessors())
      permits <- Semaphore.make(cpus.toLong.max(1))
      _       <- ZIO.attemptBlocking(Dummy).orDie
    } yield new Passwords(permits)
  }
}
