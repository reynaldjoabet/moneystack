package moneystack.http

import moneystack.platform.JsonHelper
import moneystack.platform.JsonHelper.given

import cats.effect.IO
import io.circe.{Decoder, Json}
import io.circe.generic.semiauto.deriveDecoder
import io.circe.syntax.*
import org.http4s.*
import org.http4s.headers.`Content-Type`

/**
 * jsoniter-scala must read and write JSON exactly as circe did: the API's bytes, the JSON already stored in the
 * database (rules, trash, drafts), and money amounts to the last digit.
 */
class JsonHelperSuite extends munit.CatsEffectSuite {

  private val samples: List[Json] = List(
    Json.Null,
    Json.True,
    Json.obj(),
    Json.arr(),
    Json.obj("a" -> Json.Null, "b" -> Json.arr(Json.Null, Json.False), "c" -> Json.obj("d" -> Json.obj())),
    "plain".asJson,
    "quote \" backslash \\ slash / tab \t newline \n return \r".asJson,
    "control \u0000 \u0001 \u001f \u007f".asJson,
    "unicode é ü 中文 € 😀    ".asJson,
    0.asJson,
    (-1).asJson,
    Long.MaxValue.asJson,
    Long.MinValue.asJson,
    BigDecimal("12.50").asJson,
    BigDecimal("0.10").asJson,
    BigDecimal("-0.00").asJson,
    BigDecimal("100").asJson,
    BigDecimal("1E+3").asJson,
    BigDecimal("1E-7").asJson,
    BigDecimal("123456789012345678901234567890.123456789").asJson,
    BigDecimal("0.000000000000000000000000000001").asJson,
    1.5.asJson,
    0.1.asJson,
    1e21.asJson,
    1e-7.asJson,
    Json.obj(
      "id"          -> "6f1c2c1e-2b1a-4a7e-9f43-1c1b2a3d4e5f".asJson,
      "amountMinor" -> 123_456L.asJson,
      "rate"        -> BigDecimal("1.2345678901").asJson,
      "date"        -> "2026-03-01".asJson,
      "createdAt"   -> "2026-03-01T10:15:30.123456Z".asJson,
      "tags"        -> List("a", "b").asJson,
      "note"        -> Json.Null
    )
  )

  test("writes every sample byte for byte as circe's noSpaces") {
    samples.foreach(j => assertEquals(JsonHelper.print(j), j.noSpaces, j.noSpaces))
  }

  test("reads back what circe reads, from circe's text and from its own") {
    samples.foreach { j =>
      val text = j.noSpaces
      assertEquals(JsonHelper.parse(text), io.circe.parser.parse(text), text)
      // As values: jsoniter reads 1.0E21 as a decimal, so circe would re-print it 1.0E+21; equal all the same.
      assertEquals(JsonHelper.parse(JsonHelper.print(j)), Right(j), text)
    }
  }

  test("money keeps every digit and its scale, as circe's parser does") {
    List("12.50", "0.1000000000000000000000000000000000001", "-0.00", "-12.5", "99999999999999999999.99", "1E+3").foreach { s =>
      val circe = io.circe.parser.decode[BigDecimal](s).map(_.bigDecimal.toPlainString)
      assertEquals(JsonHelper.decode[BigDecimal](s).map(_.bigDecimal.toPlainString), circe, s)
    }
    assertEquals(JsonHelper.decode[BigDecimal]("12.50").map(_.bigDecimal.toPlainString), Right("12.50"))
    assertEquals(
      JsonHelper.decode[BigDecimal]("0.1000000000000000000000000000000000001").map(_.bigDecimal.toPlainString),
      Right("0.1000000000000000000000000000000000001")
    )
  }

  test("refuses what isn't JSON, including trailing junk and absurd numbers") {
    List("", "{", "{\"a\":1} x", "[1,]", "nul", "1" * 400).foreach(s => assert(JsonHelper.parse(s).isLeft, s))
  }

  final private case class Body(name: String, amountMinor: Long)
  private given Decoder[Body] = deriveDecoder

  /** Raw text: with `JsonHelper.given` in scope a `String` body would be encoded as a JSON string, as with http4s-circe. */
  private def post(body: String) =
    Request[IO](
      Method.POST
    ).withEntity(body)(using EntityEncoder.stringEncoder[IO]).withContentType(`Content-Type`(MediaType.application.json))

  test("request bodies decode, and fail as http4s-circe's did: malformed or invalid, without echoing the body") {
    for {
      good    <- post("""{"name":"x","amountMinor":5}""").attemptAs[Body].value
      broken  <- post("""{"name":"secret-value""").attemptAs[Body].value
      invalid <- post("""{"name":"x"}""").attemptAs[Body].value
    } yield {
      assertEquals(good, Right(Body("x", 5)))
      broken match {
        case Left(f: MalformedMessageBodyFailure) => assert(!f.cause.get.getMessage.contains("secret"), f.cause.get.getMessage)
        case other                                => fail(s"expected malformed, got $other")
      }
      invalid match {
        case Left(f: InvalidMessageBodyFailure) => assert(f.cause.get.getMessage.contains("amountMinor"), f.cause.get.getMessage)
        case other                              => fail(s"expected invalid, got $other")
      }
    }
  }

  test("responses are application/json with the same bytes circe would send") {
    val body = samples.last
    val res  = Response[IO](Status.Ok).withEntity(body)
    res.bodyText.compile.string.map { text =>
      assertEquals(res.contentType.map(_.mediaType), Some(MediaType.application.json))
      assertEquals(text, body.noSpaces)
    }
  }
}
