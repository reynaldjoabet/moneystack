package moneystack.portfolio.service

import moneystack.domain.*
import moneystack.portfolio.domain.*
import moneystack.portfolio.db.{Accounts, Plans}

import zio.*

import java.time.LocalDate

import Checks.*

/** Savings goals funded by account shares, save-up projections and FIRE planning. */
final class PlanningService(portfolio: PortfolioService, accounts: Accounts, plans: Plans) {

  import PlanningService.*

  def createGoal(owner: UserId, b: NewGoal): IO[PortfolioError, Goal] =
    for {
      _ <- check(b.targetAmount > 0, PortfolioError.InvalidInput("the target must be positive"))
      _ <- check(b.monthlyContribution.forall(_ >= 0), PortfolioError.InvalidInput("the monthly contribution must not be negative"))
      _ <- check(validReturn(b.expectedAnnualReturn), PortfolioError.InvalidInput("expected return must be between -20% and 50%"))
      _ <-
        check(b.funding.map(_.accountId).distinct.size == b.funding.size, PortfolioError.InvalidInput("each account may fund a goal once"))
      owned <- accounts.list(owner)
      _     <- ZIO.foreachDiscard(b.funding)(f => found(owned.find(_.id == f.accountId), PortfolioError.AccountNotFound(f.accountId)))
      id    <- uuid
      now   <- Clock.instant
      g     <- plans.createGoal(Goal(
        GoalId.assume(id),
        owner,
        b.name,
        b.targetAmount,
        b.currency,
        b.targetDate,
        b.monthlyContribution.getOrElse(BigDecimal(0)),
        b.expectedAnnualReturn.getOrElse(BigDecimal(0)),
        b.funding,
        now
      ))
    } yield g

  def deleteGoal(owner: UserId, id: GoalId): IO[PortfolioError, Unit] =
    plans.deleteGoal(owner, id).flatMap(deleted => check(deleted, PortfolioError.GoalNotFound(id)))

  /** Each goal's funded value on `asOf` and its projection. Goals in the same currency share one valuation. */
  def goals(owner: UserId, asOf: LocalDate): IO[PortfolioError, List[GoalProgress]] =
    for {
      gs     <- plans.goals(owner)
      values <- ZIO.foreach(gs.map(_.currency).distinct)(ccy => portfolio.accountValues(owner, asOf, ccy).map(ccy -> _)).map(_.toMap)
    } yield gs.map { g =>
      val byAccount = values(g.currency)
      val current   = g.funding.map(f => byAccount.getOrElse(f.accountId, BigDecimal(0)) * f.shareBps.value / 10_000).sum
        .setScale(2, BigDecimal.RoundingMode.HALF_EVEN)
      GoalProgress(
        g,
        current,
        SaveUp.overview(SaveUpInput(current, g.targetAmount, g.targetDate, g.monthlyContribution, g.expectedAnnualReturn), asOf)
      )
    }

  def saveUp(in: SaveUpInput, asOf: LocalDate): Either[PortfolioError, SaveUpOverview] =
    for {
      _ <- Either.cond(
        in.targetAmount > 0 && in.currentValue >= 0 && in.monthlyContribution >= 0,
        (),
        PortfolioError.InvalidInput("amounts must not be negative and the target must be positive")
      )
      _ <- Either.cond(
        validReturn(Some(in.expectedAnnualReturn)),
        (),
        PortfolioError.InvalidInput("expected return must be between -20% and 50%")
      )
    } yield SaveUp.overview(in, asOf)

  def fire(in: FireInput): Either[PortfolioError, FireResult] = Fire.validate(in).map(_ => Fire.run(in))

  private def validReturn(r: Option[BigDecimal]): Boolean = r.forall(r => r >= -0.2 && r <= 0.5)
}

object PlanningService {

  export moneystack.portfolio.api.PlanningApi.*

  val layer: URLayer[PortfolioService & Accounts & Plans, PlanningService] = ZLayer.derive[PlanningService]
}
