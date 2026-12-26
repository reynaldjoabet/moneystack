package moneystack.budget.api

import moneystack.domain.*
import moneystack.budget.domain.*

import java.time.LocalDate

/**
 * The request and response shapes of the planning routes (budgets, schedules, objectives), shared by the cats and
 * ZIO apps so both speak the same JSON.
 */
object PlanApi {

  final case class NewBudget(
      name: Title,
      amountMinor: Long,
      currency: CurrencyCode,
      recurrence: Recurrence,
      periodLength: Option[Int],
      startDate: LocalDate,
      endDate: Option[LocalDate],
      walletIds: Option[List[WalletId]],
      categoryIds: Option[List[CategoryId]],
      excludedCategoryIds: Option[List[CategoryId]],
      income: Option[Boolean],
      rollover: Option[Boolean],
      categoryLimits: Option[List[CategoryLimit]],
      pinned: Option[Boolean]
  )

  final case class BudgetView(budget: Budget, status: Option[BudgetStatus])

  final case class PeriodSpend(period: Period, spentMinor: Long, amountMinor: Long)

  final case class PeriodTransactions(period: Period, transactions: List[Transaction])

  /** Most periods [[PlanService.budgetAverages]] looks back over. */
  val MaxAveragePeriods = 12

  final case class NewSchedule(
      kind: ScheduleKind,
      title: Title,
      walletId: WalletId,
      txKind: TxKind,
      amountMinor: Long,
      categoryId: Option[CategoryId],
      payeeId: Option[PayeeId],
      note: Option[Body],
      frequency: Frequency,
      interval: Option[Int],
      startDate: LocalDate,
      endDate: Option[LocalDate],
      maxOccurrences: Option[Int],
      autoPay: Option[Boolean],
      remindDaysBefore: Option[Int],
      /** Due on the last day of the month, for monthly and yearly schedules. */
      lastDayOfMonth: Option[Boolean] = None
  )

  final case class ScheduleView(schedule: Schedule, nextDue: Option[LocalDate], monthlyCostMinor: Long)

  final case class Upcoming(
      scheduleId: ScheduleId,
      title: Title,
      kind: ScheduleKind,
      txKind: TxKind,
      due: LocalDate,
      amountMinor: Long,
      currency: CurrencyCode,
      overdue: Boolean,
      remind: Boolean
  )

  final case class SubscriptionCost(currency: CurrencyCode, monthlyMinor: Long, yearlyMinor: Long, count: Int)

  final case class NewObjective(
      kind: ObjectiveKind,
      name: Title,
      targetMinor: Long,
      currency: CurrencyCode,
      dueDate: Option[LocalDate],
      counterparty: Option[Title]
  )
}
