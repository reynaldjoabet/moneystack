package moneystack.platform

import cats.data.EitherT
import cats.effect.Concurrent
import cats.syntax.all.*
import com.github.plokhotnyuk.jsoniter_scala.circe.JsoniterScalaCodec
import com.github.plokhotnyuk.jsoniter_scala.core.*
import fs2.Chunk
import io.circe.{Decoder, Encoder, Json, ParsingFailure}
import io.circe.syntax.*
import org.http4s.{EntityDecoder, EntityEncoder, InvalidMessageBodyFailure, MalformedMessageBodyFailure, MediaType}
import org.http4s.headers.`Content-Type`

/**
 * JSON text in and out through jsoniter-scala, with circe kept for everything else.
 *
 * circe does two jobs: turning text into its `Json` tree (and back), and turning that tree into case classes with
 * `Encoder`/`Decoder`. jsoniter-scala's circe module takes over only the first, reading bytes straight into circe's
 * `Json` and writing it straight out as bytes. Every codec, `.asJson` and `HCursor` stays as it was.
 *
 * Routes import `JsonHelper.given` instead of http4s-circe's `CirceEntityCodec.*`; code that keeps JSON as text (database
 * columns) calls [[decode]] and [[print]].
 */
object JsonHelper {

  /**
   * Parses numbers exactly, as circe does (no rounding, so money stays exact), but refuses absurd ones (over 308
   * digits) instead of building them; writes them back as they are. Nulls are written, as circe's `noSpaces` does.
   */
  private val codec: JsonValueCodec[Json] = JsoniterScalaCodec.jsonCodec()

  /** No hex dump of the input in parse errors: those go back to the client, and the input may be theirs to keep. */
  private val reading = ReaderConfig.withAppendHexDumpToParseException(false)

  def parse(bytes: Array[Byte]): Either[ParsingFailure, Json] =
    Either.catchOnly[JsonReaderException](readFromArray(bytes, reading)(using codec))
      .leftMap(e => ParsingFailure(e.getMessage, e))

  def parse(text: String): Either[ParsingFailure, Json] =
    Either.catchOnly[JsonReaderException](readFromString(text, reading)(using codec))
      .leftMap(e => ParsingFailure(e.getMessage, e))

  def decode[A: Decoder](text: String): Either[io.circe.Error, A] = parse(text).flatMap(_.as[A])

  /** Compact, like circe's `noSpaces`. */
  def print(json: Json): String = writeToString(json)(using codec)

  def bytes(json: Json): Array[Byte] = writeToArray(json)(using codec)

  /**
   * Request bodies, as http4s-circe decodes them: a body that isn't JSON fails as malformed, and JSON of the wrong
   * shape as invalid, each with the cause `HttpSupport.decoded` turns into a 400.
   */
  given entityDecoder[F[_]: Concurrent, A: Decoder]: EntityDecoder[F, A] =
    EntityDecoder.decodeBy[F, A](MediaType.application.json) { media =>
      EitherT(media.body.compile.to(Array).map { in =>
        parse(in)
          .leftMap(e => MalformedMessageBodyFailure("Invalid JSON", Some(e)))
          .flatMap(_.as[A].leftMap(e => InvalidMessageBodyFailure("Could not decode JSON", Some(e))))
      })
    }

  /** Response bodies as `application/json`. */
  given entityEncoder[F[_], A: Encoder]: EntityEncoder[F, A] =
    EntityEncoder.simple[F, A](`Content-Type`(MediaType.application.json))(a => Chunk.array(bytes(a.asJson)))
}
