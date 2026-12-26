package moneystack.platform

import moneystack.domain.*

import zio.*
import zio.http.*

import java.time.{LocalDate, ZoneOffset}
import java.util.UUID
import scala.util.Try

/**
 * Route plumbing shared by every module. A handler answers `IO[Response, Response]`: the error side is a response
 * already, such as a 400 for a bad parameter or the status a domain error maps to, so handlers can stop early with
 * `ZIO.fail`. Query parameters follow the cats app: dates are `YYYY-MM-DD`, `from` defaults to the start of the
 * year and `to` to today, and `limit` is 1-500 (100 when absent).
 */
object HttpSupport {

  type Handled = IO[Response, Response]

  /** 401 with the `WWW-Authenticate` challenge RFC 9110 requires. */
  val unauthorized: Response =
    JsonHelper.error(Status.Unauthorized, "unauthenticated")
      .addHeader(Header.WWWAuthenticate.Bearer(realm = "moneystack"))

  val forbidden: Response = JsonHelper.error(Status.Forbidden, "forbidden")

  def bad(message: String): Response = JsonHelper.error(Status.BadRequest, message)

  /** Runs `f` for an authorised caller; 401 without valid credentials, 403 for a caller who may not. */
  def authed(auth: Auth, req: Request)(f: UserId => Handled): Handled =
    auth(req).flatMap {
      case Right(user)                       => f(user)
      case Left(AuthFailure.Unauthenticated) => ZIO.succeed(unauthorized)
      case Left(AuthFailure.Forbidden)       => ZIO.succeed(forbidden)
    }

  /** A path segment's UUID as one of our ids. */
  def id[A](wrap: UUID => A)(uuid: UUID): A = wrap(uuid)

  /** Query parameter `name` read with `parse`; `None` when absent, 400 when present and refused. */
  def optional[A](req: Request, name: String)(parse: String => Either[String, A]): IO[Response, Option[A]] =
    req.url.queryParams.getAll(name).headOption match {
      case None    => ZIO.none
      case Some(s) => ZIO.fromEither(parse(s)).mapBoth(bad, Some(_))
    }

  def withDefault[A](req: Request, name: String, default: => A)(parse: String => Either[String, A]): IO[Response, A] =
    optional(req, name)(parse).map(_.getOrElse(default))

  /** Every value of a repeated parameter (`?wallet=a&wallet=b`). */
  def all[A](req: Request, name: String)(parse: String => Either[String, A]): IO[Response, List[A]] =
    ZIO.foreach(req.url.queryParams.getAll(name).toList)(s => ZIO.fromEither(parse(s)).mapError(bad))

  def text(s: String): Either[String, String] = Right(s)

  def int(s: String): Either[String, Int] = s.toIntOption.toRight(s"invalid number: $s")

  def long(s: String): Either[String, Long] = s.toLongOption.toRight(s"invalid number: $s")

  def boolean(s: String): Either[String, Boolean] = s.toBooleanOption.toRight(s"invalid boolean: $s")

  def date(s: String): Either[String, LocalDate] =
    Try(LocalDate.parse(s)).toOption.toRight(s"invalid date: $s (expected YYYY-MM-DD)")

  def uuid[A](what: String, wrap: UUID => A)(s: String): Either[String, A] =
    Try(UUID.fromString(s)).toOption.map(wrap).toRight(s"invalid $what: $s")

  val today: UIO[LocalDate] = Clock.instant.map(LocalDate.ofInstant(_, ZoneOffset.UTC))

  /** `from` and `to`, defaulting to the start of the year and today. */
  def period(req: Request): IO[Response, (LocalDate, LocalDate)] =
    for {
      t    <- today
      from <- withDefault(req, "from", t.withDayOfYear(1))(date)
      to   <- withDefault(req, "to", t)(date)
    } yield (from, to)

  /** `asOf`, defaulting to today. */
  def asOf(req: Request): IO[Response, LocalDate] = today.flatMap(t => withDefault(req, "asOf", t)(date))

  def limit(req: Request): IO[Response, Int] = withDefault(req, "limit", 100)(int).map(_.max(1).min(500))
}
