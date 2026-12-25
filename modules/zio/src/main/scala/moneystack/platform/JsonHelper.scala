package moneystack.platform

import com.github.plokhotnyuk.jsoniter_scala.circe.JsoniterScalaCodec
import com.github.plokhotnyuk.jsoniter_scala.core.*
import io.circe.{Decoder, Encoder, Json, ParsingFailure}
import io.circe.syntax.*
import zio.*
import zio.http.*

/**
 * JSON text read and written by jsoniter-scala, through circe's `Json`, as in the cats app: the circe codecs shared
 * by both apps turn it into our types. Request bodies are read whole, after the server's size limit.
 */
object JsonHelper {

  private val codec: JsonValueCodec[Json] = JsoniterScalaCodec.jsonCodec()

  // A parse error would otherwise quote the body around the failing byte, and the body may hold a password.
  private val reading = ReaderConfig.withAppendHexDumpToParseException(false)

  def parse(bytes: Array[Byte]): Either[ParsingFailure, Json] =
    try Right(readFromArray(bytes, reading)(using codec))
    catch { case e: JsonReaderException => Left(ParsingFailure(e.getMessage, e)) }

  def parse(text: String): Either[ParsingFailure, Json] =
    try Right(readFromString(text, reading)(using codec))
    catch { case e: JsonReaderException => Left(ParsingFailure(e.getMessage, e)) }

  def decode[A: Decoder](text: String): Either[io.circe.Error, A] = parse(text).flatMap(_.as[A])

  def print(json: Json): String = writeToString(json)(using codec)

  def bytes(json: Json): Array[Byte] = writeToArray(json)(using codec)

  /** A JSON response with `status`. */
  def respond[A: Encoder](status: Status, a: A): Response =
    Response(status, Headers(Header.ContentType(MediaType.application.json)), Body.fromArray(bytes(a.asJson)))

  def ok[A: Encoder](a: A): Response = respond(Status.Ok, a)

  def created[A: Encoder](a: A): Response = respond(Status.Created, a)

  /** `{"error": "..."}` with `status`. */
  def error(status: Status, message: String): Response = respond(status, Map("error" -> message))

  /**
   * The body as an `A`: 400 when it isn't JSON, naming the field when it is JSON of the wrong shape, as the cats app
   * answers.
   */
  def body[A: Decoder](req: Request): IO[Response, A] =
    req.body.asArray.orElseFail(error(Status.BadRequest, "could not read the request body")).flatMap { in =>
      parse(in) match {
        case Left(_)     => ZIO.fail(error(Status.BadRequest, "Invalid JSON"))
        case Right(json) => ZIO.fromEither(json.as[A]).mapError(e => error(Status.BadRequest, e.getMessage))
      }
    }
}
