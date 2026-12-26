package moneystack.domain

import java.time.Instant
import java.util.UUID

class PasswordHashSuite extends munit.FunSuite {

  private val encoded = "$2a$12$R9h/cIPz0gi.URNNX3kh2OPST9/PgBkqquzi.Ss7KIUgO2t0jWMUW"

  test("toString never shows the hash") {
    assertEquals(PasswordHash.assume(encoded).toString, "PasswordHash(<hidden>)")
  }

  test("a user's toString doesn't show its hash either") {
    val user = User(
      UserId(UUID.randomUUID()),
      Email("ada@example.com"),
      PasswordHash.assume(encoded),
      DisplayName("Ada"),
      Role.Investor,
      Locale.EN,
      None,
      Instant.EPOCH
    )
    assert(!user.toString.contains(encoded), user.toString)
    assert(!s"$user".contains("R9h/cIPz0gi"), "interpolation goes through toString too")
  }

  test("equal when the encoded hashes are equal") {
    assertEquals(PasswordHash.assume(encoded), PasswordHash.assume(encoded))
    assertEquals(PasswordHash.assume(encoded).hashCode, PasswordHash.assume(encoded).hashCode)
    assertNotEquals(PasswordHash.assume(encoded), PasswordHash.assume(encoded.reverse))
  }

  test("either accepts a bcrypt hash") {
    assertEquals(PasswordHash.either(encoded).map(_.encoded), Right(encoded))
  }

  test("refused: a blank hash") {
    assertEquals(PasswordHash.either("   "), Left("password hash must not be blank"))
    assertEquals(PasswordHash.either(""), Left("password hash must not be blank"))
  }

  test("refused: a hash longer than the column") {
    assertEquals(PasswordHash.either("x" * 121), Left("password hash must be at most 120 characters"))
    assert(PasswordHash.either("x" * 120).isRight)
  }
}
