package moneystack.auth

import moneystack.domain.UserId

import pdi.jwt.{JwtAlgorithm, JwtCirce, JwtClaim}
import zio.*
import zio.test.*

import java.util.UUID

/** Each test changes one thing in a valid token, so it is refused for that reason. */
object TokensSpec extends ZIOSpecDefault {

  private val secret = "s" * Tokens.MinSecretBytes
  private val tokens = Tokens(Config.Secret(secret), "moneystack", 1.hour)
  private val user   = UserId.assume(UUID.fromString("00000000-0000-0000-0000-000000000001"))

  /** A token as `tokens` would issue, unless one of the arguments says otherwise. */
  private def signed(
      key: String = secret,
      alg: JwtAlgorithm = JwtAlgorithm.HS256,
      issuer: String = "moneystack",
      subject: String = user.value.toString,
      content: String = """{"ver":3}"""
  ): UIO[String] =
    Clock.instant.map { now =>
      val claim = JwtClaim(
        content = content,
        issuer = Some(issuer),
        subject = Some(subject),
        issuedAt = Some(now.getEpochSecond),
        expiration = Some(now.plusSeconds(3600).getEpochSecond)
      )
      JwtCirce.encode(claim, key, alg)
    }

  def spec = suite("Tokens")(
    test("an issued token names its user and version") {
      for {
        issued <- tokens.issue(user, 3)
        claims <- tokens.verify(issued.token)
      } yield assertTrue(claims.contains(Tokens.Claims(user, 3)))
    },
    test("a token signed the same way by hand is accepted, so the refusals below are for their one change") {
      signed().flatMap(tokens.verify).map(c => assertTrue(c.contains(Tokens.Claims(user, 3))))
    },
    test("refused: signed with another key") {
      signed(key = "x" * Tokens.MinSecretBytes).flatMap(tokens.verify).map(c => assertTrue(c.isEmpty))
    },
    test("refused: another algorithm, even keyed with our secret") {
      signed(alg = JwtAlgorithm.HS512).flatMap(tokens.verify).map(c => assertTrue(c.isEmpty))
    },
    test("refused: unsigned (alg none)") {
      Clock.instant.flatMap { now =>
        val claim = JwtClaim(content = """{"ver":3}""", issuer = Some("moneystack"), subject = Some(user.value.toString))
          .expiresAt(now.plusSeconds(3600).getEpochSecond)
        tokens.verify(JwtCirce.encode(claim))
      }.map(c => assertTrue(c.isEmpty))
    },
    test("refused: another issuer") {
      signed(issuer = "someone-else").flatMap(tokens.verify).map(c => assertTrue(c.isEmpty))
    },
    test("refused: expired") {
      for {
        issued <- tokens.issue(user, 0)
        _      <- TestClock.adjust(1.hour + 1.second)
        claims <- tokens.verify(issued.token)
      } yield assertTrue(claims.isEmpty)
    },
    test("refused: a subject that isn't a user id") {
      signed(subject = "admin").flatMap(tokens.verify).map(c => assertTrue(c.isEmpty))
    },
    test("refused: no token version") {
      signed(content = "{}").flatMap(tokens.verify).map(c => assertTrue(c.isEmpty))
    },
    test("refused: payload changed after signing") {
      for {
        issued <- tokens.issue(user, 0)
        Array(header, _, signature) = issued.token.split('.'): @unchecked
        other <- signed(content = """{"ver":0}""", subject = UUID.randomUUID().toString)
        forged = s"$header.${other.split('.')(1)}.$signature"
        claims <- tokens.verify(forged)
      } yield assertTrue(claims.isEmpty)
    }
  )
}
