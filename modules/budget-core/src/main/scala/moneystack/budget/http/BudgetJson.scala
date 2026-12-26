package moneystack.budget.http

import moneystack.domain.*
import moneystack.budget.domain.*
import moneystack.budget.api.*
import moneystack.platform.FxQuote
import moneystack.platform.EnumCodec

import io.circe.*
import io.circe.generic.semiauto.*
import io.circe.syntax.*
import io.github.iltotore.iron.circe.given

import java.time.LocalDate

object BudgetJson {

  export RuleJson.given
  export SplitJson.given

  given Codec[WalletKind]     = EnumCodec(WalletKind.render, WalletKind.parse)
  given Codec[CategoryKind]   = EnumCodec(CategoryKind.render, CategoryKind.parse)
  given Codec[CategorySource] = EnumCodec(CategorySource.render, CategorySource.parse)
  given Codec[Recurrence]     = EnumCodec(Recurrence.render, Recurrence.parse)
  given Codec[ScheduleKind]   = EnumCodec(ScheduleKind.render, ScheduleKind.parse)
  given Codec[Frequency]      = EnumCodec(Frequency.render, Frequency.parse)
  given Codec[ObjectiveKind]  = EnumCodec(ObjectiveKind.render, ObjectiveKind.parse)
  given Codec[Bucket]         = EnumCodec(Bucket.render, Bucket.parse)

  given Encoder[Wallet]                    = deriveEncoder
  given Encoder[MoneyApi.WalletView]       = deriveEncoder
  given Encoder[Category]                  = deriveEncoder
  given Encoder[Payee]                     = deriveEncoder
  given Encoder[Tag]                       = deriveEncoder
  given Encoder[Transaction]               = deriveEncoder
  given Encoder[Rule]                      = deriveEncoder
  given Encoder[MoneyApi.RuleRun]          = deriveEncoder
  given Encoder[MoneyApi.ImportReport]     = deriveEncoder
  given Encoder[MoneyApi.DefaultTags]      = deriveEncoder
  given Encoder[TransferMatch]             = deriveEncoder
  given Encoder[MoneyApi.ReviewItem]       = deriveEncoder
  given Encoder[MoneyApi.Review]           = deriveEncoder
  given Codec[MoneyApi.TransferPair]       = deriveCodec
  given Encoder[MoneyApi.RejectedTransfer] = deriveEncoder
  given Encoder[MoneyApi.LinkedTransfers]  = deriveEncoder
  given Encoder[MoneyApi.BulkTransfer]     = deriveEncoder
  given Encoder[ImportRecord]              = deriveEncoder
  given Encoder[TrashedTransaction]        = deriveEncoder
  given Codec[FxQuote]                     = deriveCodec

  given Codec[CategoryLimit]                = deriveCodec
  given Encoder[Budget]                     = deriveEncoder
  given Encoder[Period]                     = deriveEncoder
  given Encoder[LimitStatus]                = deriveEncoder
  given Encoder[Pace]                       = deriveEncoder
  given Encoder[BudgetStatus]               = deriveEncoder
  given Encoder[BudgetPeriodMark]           = deriveEncoder
  given Encoder[TagTotal]                   = deriveEncoder
  given Encoder[PlanApi.BudgetView]         = deriveEncoder
  given Encoder[PlanApi.PeriodSpend]        = deriveEncoder
  given Encoder[PlanApi.PeriodTransactions] = deriveEncoder
  given Encoder[ScheduledBill]              = deriveEncoder
  given Encoder[BudgetAverages]             = deriveEncoder
  given Encoder[Schedule]                   = deriveEncoder
  given Encoder[PlanApi.ScheduleView]       = deriveEncoder
  given Encoder[PlanApi.Upcoming]           = deriveEncoder
  given Encoder[PlanApi.SubscriptionCost]   = deriveEncoder
  given Encoder[CalendarPayment]            = deriveEncoder
  given Encoder[CalendarDay]                = deriveEncoder
  given Encoder[LowBalance]                 = deriveEncoder
  given Encoder[BudgetCalendar]             = deriveEncoder
  given Encoder[Objective]                  = deriveEncoder
  given Encoder[ObjectiveProgress]          = deriveEncoder

  given Encoder[Summary]             = deriveEncoder
  given Encoder[CategoryTotal]       = deriveEncoder
  given Encoder[TrendPoint]          = deriveEncoder
  given Encoder[CategoryChange]      = deriveEncoder
  given Encoder[FlowLink]            = deriveEncoder
  given Encoder[WalletBalance]       = deriveEncoder
  given Encoder[InsightApi.Balances] = deriveEncoder
  given Encoder[Streak]              = deriveEncoder
  given Encoder[Recap]               = Encoder.instance { r =>
    deriveEncoder[Recap].apply(r).deepMerge(Json.obj("month" -> r.month.toString.asJson))
  }
  given Encoder[(LocalDate, Long)] = Encoder.instance { case (d, v) => Json.obj("date" -> d.asJson, "balanceMinor" -> v.asJson) }

  given Decoder[MoneyApi.NewWallet]      = deriveDecoder
  given Decoder[MoneyApi.NewCategory]    = deriveDecoder
  given Decoder[MoneyApi.NewPayee]       = deriveDecoder
  given Decoder[MoneyApi.NewTransaction] = deriveDecoder
  given Decoder[MoneyApi.NewRule]        = deriveDecoder
  given Decoder[PlanApi.NewBudget]       = deriveDecoder
  given Decoder[PlanApi.NewSchedule]     = deriveDecoder
  given Decoder[PlanApi.NewObjective]    = deriveDecoder

  final case class ExcludeFromStatsBody(ids: List[TransactionId], excluded: Boolean)
  given Decoder[ExcludeFromStatsBody] = deriveDecoder

  final case class DefaultTagsBody(tags: List[TagId], applyToExisting: Option[Boolean])
  given Decoder[DefaultTagsBody] = deriveDecoder

  final case class ReviewedBody(ids: List[TransactionId])
  given Decoder[ReviewedBody] = deriveDecoder

  final case class ToTransfersBody(ids: List[TransactionId], walletId: WalletId, dryRun: Option[Boolean])
  given Decoder[ToTransfersBody] = deriveDecoder

  final case class TransferPairsBody(pairs: List[MoneyApi.TransferPair])
  given Decoder[TransferPairsBody] = deriveDecoder

  /** Without a date, the occurrence goes back to its scheduled day. */
  final case class NextDateBody(date: Option[LocalDate])
  given Decoder[NextDateBody] = deriveDecoder

  final case class PeriodNoteBody(note: Option[String])
  given Decoder[PeriodNoteBody] = deriveDecoder

  final case class RolloverResetBody(reset: Boolean)
  given Decoder[RolloverResetBody] = deriveDecoder

  final case class ArchiveBody(archived: Boolean)
  given Decoder[ArchiveBody] = deriveDecoder

  final case class ActiveBody(active: Boolean)
  given Decoder[ActiveBody] = deriveDecoder

  final case class ShareBody(userId: UserId)
  given Decoder[ShareBody] = deriveDecoder

  final case class TagBody(name: Title)
  given Decoder[TagBody] = deriveDecoder

  final case class TagTargetBody(targetPct: Option[BigDecimal])
  given Decoder[TagTargetBody] = deriveDecoder

  final case class PayBody(date: Option[LocalDate], amountMinor: Option[Long])
  given Decoder[PayBody] = deriveDecoder
}
