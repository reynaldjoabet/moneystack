package moneystack.budget.service

import moneystack.budget.domain.BudgetError

import zio.*

import java.util.UUID

/** The small steps the budget services are written in. */
private[service] object Checks {

  inline def check(ok: Boolean, err: => BudgetError): IO[BudgetError, Unit] =
    if (ok) ZIO.unit else ZIO.fail(err)

  inline def found[A](value: Option[A], err: => BudgetError): IO[BudgetError, A] =
    ZIO.fromOption(value).orElseFail(err)

  /** A new row id. Ids aren't secrets, but `randomUUID` is what the cats app uses too. */
  val uuid: UIO[UUID] = ZIO.succeed(UUID.randomUUID())
}
