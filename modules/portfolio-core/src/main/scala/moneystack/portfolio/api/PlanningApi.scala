package moneystack.portfolio.api

import moneystack.domain.*
import moneystack.portfolio.domain.*

import java.time.LocalDate

/** The request and response shapes of the goal and planning routes, shared by the cats and ZIO apps. */
object PlanningApi {

  final case class NewGoal(
      name: Title,
      targetAmount: BigDecimal,
      currency: CurrencyCode,
      targetDate: Option[LocalDate],
      monthlyContribution: Option[BigDecimal],
      expectedAnnualReturn: Option[BigDecimal],
      funding: List[GoalFunding]
  )

  final case class GoalProgress(goal: Goal, currentValue: BigDecimal, overview: SaveUpOverview)
}
