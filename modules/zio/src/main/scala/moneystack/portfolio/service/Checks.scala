package moneystack.portfolio.service

import moneystack.portfolio.domain.PortfolioError

import zio.*

import java.util.UUID

/** The small steps the portfolio services are written in. */
private[service] object Checks {

  inline def check(ok: Boolean, err: => PortfolioError): IO[PortfolioError, Unit] =
    if (ok) ZIO.unit else ZIO.fail(err)

  inline def found[A](value: Option[A], err: => PortfolioError): IO[PortfolioError, A] =
    ZIO.fromOption(value).orElseFail(err)

  /** A domain result that is already computed. */
  inline def from[A](result: Either[PortfolioError, A]): IO[PortfolioError, A] = ZIO.fromEither(result)

  /** A new row id. Ids aren't secrets, but `randomUUID` is what the cats app uses too. */
  val uuid: UIO[UUID] = ZIO.succeed(UUID.randomUUID())
}
