package moneystack.http

import moneystack.config.HttpConfig

import zio.*
import zio.http.*
import zio.test.*

object MiddlewareSpec extends ZIOSpecDefault {

  private val config = HttpConfig("127.0.0.1", 0, 30.seconds, 60.seconds, 20.seconds, 1024, List("https://app.example"), 0.seconds)

  private val app: Routes[Any, Response] = Routes(
    Method.GET / "ok"    -> handler(Response.text("fine")),
    Method.GET / "boom"  -> handler(ZIO.dieMessage("database password is hunter2")),
    Method.GET / "echo"  -> handler((req: Request) => Response.text(moneystack.http.Middleware.requestId(req))),
    Method.GET / "slow"  -> handler(ZIO.sleep(1.minute).as(Response.ok)),
    Method.GET / "cache" -> handler(Response.ok.addHeader("Cache-Control", "max-age=60"))
  ) @@ moneystack.http.Middleware(config)

  private def run(req: Request) = ZIO.scoped(app.runZIO(req))

  def spec = suite("Middleware")(
    test("a defect answers 500 with the request id and none of its message") {
      for {
        resp <- run(Request.get("/boom"))
        body <- resp.body.asString
        id = resp.rawHeader("X-Request-ID")
      } yield assertTrue(
        resp.status == Status.InternalServerError,
        id.isDefined,
        body.contains(id.get),
        !body.contains("hunter2")
      )
    },
    test("security headers on every response, and no caching unless the route says so") {
      for {
        ok     <- run(Request.get("/ok"))
        cached <- run(Request.get("/cache"))
      } yield assertTrue(
        ok.rawHeader("X-Content-Type-Options").contains("nosniff"),
        ok.rawHeader("X-Frame-Options").contains("DENY"),
        ok.rawHeader("Referrer-Policy").contains("no-referrer"),
        ok.rawHeader("Content-Security-Policy").contains("default-src 'none'; frame-ancestors 'none'"),
        ok.rawHeader("Cache-Control").contains("no-store"),
        cached.rawHeader("Cache-Control").contains("max-age=60")
      )
    },
    test("a plain request id from the caller is kept and passed to the route") {
      for {
        resp <- run(Request.get("/echo").addHeader("X-Request-ID", "abc-123"))
        body <- resp.body.asString
      } yield assertTrue(resp.rawHeader("X-Request-ID").contains("abc-123"), body == "abc-123")
    },
    test("refused: a request id that could break a log line is replaced") {
      for {
        resp <- run(Request.get("/echo").addHeader("X-Request-ID", "a b\" c"))
        body <- resp.body.asString
      } yield assertTrue(!resp.rawHeader("X-Request-ID").contains("a b\" c"), resp.rawHeader("X-Request-ID").contains(body))
    },
    test("CORS answers the configured origin") {
      run(Request.get("/ok").addHeader("Origin", "https://app.example")).map(resp =>
        assertTrue(resp.rawHeader("Access-Control-Allow-Origin").contains("https://app.example"))
      )
    },
    test("refused: CORS for another origin") {
      run(Request.get("/ok").addHeader("Origin", "https://evil.example")).map(resp =>
        assertTrue(resp.rawHeader("Access-Control-Allow-Origin").isEmpty)
      )
    },
    test("a request running past the timeout is answered 408") {
      for {
        fiber <- run(Request.get("/slow")).fork
        _     <- TestClock.adjust(31.seconds)
        resp  <- fiber.join
      } yield assertTrue(resp.status == Status.RequestTimeout)
    }
  )
}
