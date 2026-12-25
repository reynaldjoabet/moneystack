package moneystack.http

import moneystack.domain.*

import io.circe.*
import io.circe.generic.semiauto.*
import io.github.iltotore.iron.circe.given

/**
 * The JSON of the auth routes (signup, login, password changes and resets), shared by the cats and ZIO apps so both
 * answer the same. A user is written without their password hash.
 */
object AuthJson {

  given Encoder[Locale] = Encoder.encodeString.contramap(Locale.render)
  given Decoder[Locale] = Decoder.decodeString.emap(Locale.parse)
  given Encoder[Role]   = Encoder.encodeString.contramap(Role.render)
  given Decoder[Role]   = Decoder.decodeString.emap(Role.parse)

  // ---- aggregate encoders (never serialise password hashes) ----
  given Encoder[User] = Encoder.instance { u =>
    io.circe.Json.obj(
      "id"          -> Encoder.encodeString.apply(u.id.value.toString),
      "email"       -> Encoder.encodeString.apply(u.email),
      "displayName" -> Encoder.encodeString.apply(u.displayName.value),
      "role"        -> Encoder[Role].apply(u.role),
      "locale"      -> Encoder[Locale].apply(u.locale),
      "createdAt"   -> Encoder[java.time.Instant].apply(u.createdAt)
    )
  }
  val userEncoder: Encoder[User] = summon[Encoder[User]]

  /** No `role`: every account starts as an investor, and only an admin can change that. */
  final case class SignupBody(email: Email, password: String, displayName: DisplayName, locale: Locale)
  given Decoder[SignupBody] = deriveDecoder

  final case class ChangePasswordBody(currentPassword: String, newPassword: String)
  given Decoder[ChangePasswordBody] = deriveDecoder

  final case class ForgotPasswordBody(email: Email)
  given Decoder[ForgotPasswordBody] = deriveDecoder

  final case class ResetPasswordBody(token: String, newPassword: String)
  given Decoder[ResetPasswordBody] = deriveDecoder

  /** What signup and login answer with: a bearer token for the `Authorization` header, and who it is for. */
  final case class AuthSession(token: String, expiresAt: java.time.Instant, user: User)
  given Encoder[AuthSession] = Encoder.instance(s =>
    io.circe.Json.obj(
      "token"     -> Encoder.encodeString(s.token),
      "tokenType" -> Encoder.encodeString("Bearer"),
      "expiresAt" -> Encoder[java.time.Instant].apply(s.expiresAt),
      "user"      -> Encoder[User].apply(s.user)
    )
  )

  final case class LoginBody(email: Email, password: String)
  given Decoder[LoginBody] = deriveDecoder
}
