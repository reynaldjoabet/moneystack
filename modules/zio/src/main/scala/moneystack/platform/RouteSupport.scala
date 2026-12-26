package moneystack.platform

import moneystack.domain.UserId
import moneystack.platform.HttpSupport.{authed, Handled}

import io.circe.{Decoder, Encoder}
import zio.*
import zio.http.*

/**
 * How a module's routes answer: run a service call for the signed-in caller and answer its result as JSON, or the
 * status its domain error `E` maps to with `failed`. The same answers as the cats app's `HttpSupport`.
 */
final class RouteSupport[E](auth: Auth, failed: E => Response) {

  /** Runs `io` for the signed-in caller and answers its result with `status`. */
  def run[A: Encoder](req: Request, status: Status = Status.Ok)(io: UserId => IO[E, A]): Handled =
    authed(auth, req)(u => io(u).mapBoth(failed, JsonHelper.respond(status, _)))

  /** As [[run]], decoding the body first: 400 when it isn't JSON of the right shape. */
  def withBody[B: Decoder, A: Encoder](req: Request, status: Status = Status.Ok)(io: (UserId, B) => IO[E, A]): Handled =
    authed(auth, req)(u => JsonHelper.body[B](req).flatMap(b => io(u, b).mapBoth(failed, JsonHelper.respond(status, _))))

  /** 204 when `io` succeeds. */
  def noContent(req: Request)(io: UserId => IO[E, Unit]): Handled =
    authed(auth, req)(u => io(u).mapBoth(failed, _ => Response.status(Status.NoContent)))

  /** Answers an already computed result, or its error. */
  def answer[A: Encoder](result: Either[E, A], status: Status = Status.Ok): Response =
    result.fold(failed, JsonHelper.respond(status, _))

  /** 200 with the value, or 404 without a body, as the cats app answers a missing row in a toggle. */
  def orNotFound[A: Encoder](found: Option[A]): Response =
    found.fold(Response.status(Status.NotFound))(JsonHelper.ok(_))

  /** The request body as text, such as a CSV upload. */
  def text(req: Request): IO[Response, String] =
    req.body.asString.orElseFail(HttpSupport.bad("could not read the request body"))
}
