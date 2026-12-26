package moneystack.accounting.api

import moneystack.domain.*
import moneystack.accounting.domain.*
import cats.syntax.all.*
import io.circe.{Codec, Decoder, Encoder}
import io.circe.generic.semiauto.deriveCodec
import io.circe.syntax.*
import io.github.iltotore.iron.circe.given
import java.time.LocalDate

/** The request and response shapes of drafts awaiting approval and recurring documents, shared by the cats and ZIO apps. */
object WorkflowApi {

  final case class DraftView(draft: Draft, document: TradeApi.NewDocument)

  /** `document.date` and `dueDate` give the first issue and its payment terms; later issues keep the same gap. */
  final case class NewRecurring(
      every: Every,
      interval: Option[Int],
      endDate: Option[LocalDate],
      maxOccurrences: Option[Int],
      document: TradeApi.NewDocument
  )

  final case class RecurringView(recurring: Recurring, document: TradeApi.NewDocument, nextDue: Option[LocalDate])

  final case class RunReport(issued: List[DocumentId], failed: List[(RecurringId, String)])

  /** JSON for stored document requests. Quantities and rates must be positive, as on the wire. */
  object Payload {
    private given Decoder[Quantity]     = Decoder.decodeBigDecimal.emap(Quantity.positive)
    private given Encoder[Quantity]     = Encoder.encodeBigDecimal.contramap(_.value)
    private given Decoder[ExchangeRate] = Decoder.decodeBigDecimal.emap(ExchangeRate.positive)
    private given Encoder[ExchangeRate] = Encoder.encodeBigDecimal.contramap(_.value)
    given Codec[TradeApi.NewLine]       = deriveCodec
    given Codec[TradeApi.NewDocument]   = deriveCodec

    def write(d: TradeApi.NewDocument): String                     = d.asJson.noSpaces
    def read(s: String): Either[LedgerError, TradeApi.NewDocument] =
      io.circe.parser.decode[TradeApi.NewDocument](s).leftMap(e => LedgerError.InvalidDraft(e.getMessage))
  }
}
