package moneystack.http

import moneystack.config.HttpConfig
import moneystack.platform.{JsonHelper, LogContext}

import zio.*
import zio.http.{Middleware as HttpMiddleware, *}

/**
 * The middleware every request passes through, outermost first: a request id with access logging and error
 * rendering, security headers, CORS when configured, then the timeout. Bodies over the limit are refused with 413 by
 * the server itself (`Server.Config.disableRequestStreaming`), before a route reads them.
 */
object Middleware {

  val RequestIdHeader = "X-Request-ID"

  def apply(cfg: HttpConfig): HttpMiddleware[Any] = {
    val timeout = HttpMiddleware.timeout(cfg.requestTimeout)
    val inner   = if (cfg.corsOrigins.isEmpty) timeout else cors(cfg.corsOrigins) @@ timeout
    requestIdAndErrors @@ securityHeaders @@ inner
  }

  /** The request's id, as `requestIdAndErrors` set it. */
  def requestId(req: Request): String = req.rawHeader(RequestIdHeader).getOrElse("-")

  /** An id the caller sent is kept when it is short and plain, so it can't break a log line. */
  private def acceptable(id: String): Boolean =
    id.nonEmpty && id.length <= 64 && id.forall(c => c.isLetterOrDigit || c == '-' || c == '_' || c == '.')

  private def isProbe(req: Request): Boolean = req.path.segments.headOption.contains("health")

  private def internalError(id: String): Response =
    JsonHelper.respond(Status.InternalServerError, Map("error" -> "internal error", "requestId" -> id))

  /**
   * Gives every request an id, sent back in `X-Request-ID` and put on every log line written for it; logs each
   * request except probes (method, path, status and time, never headers or bodies); and turns a defect into a 500
   * whose body carries only the request id, so internals never leak and the log line can be found. Defects are
   * logged here, once.
   */
  private val requestIdAndErrors: HttpMiddleware[Any] = new HttpMiddleware[Any] {
    def apply[Env1, Err](routes: Routes[Env1, Err]): Routes[Env1, Err] =
      routes.transform[Env1] { h =>
        // The handler runs in the request's scope, which zio-http provides.
        Handler.scoped[Env1](Handler.fromFunctionZIO[Request] { (req: Request) =>
          // A request id may come from zio.Random: it is not a secret.
          req.rawHeader(RequestIdHeader).filter(acceptable).fold(Random.nextUUID.map(_.toString))(ZIO.succeed(_)).flatMap { id =>
            val answered =
              for {
                start <- Clock.nanoTime
                resp  <- h(req.removeHeader(RequestIdHeader).addHeader(RequestIdHeader, id)).catchAllCause(cause =>
                  cause.failureOption match {
                    case Some(resp) => ZIO.succeed(resp)
                    case None       => ZIO.logErrorCause("Request failed", cause).as(internalError(id))
                  }
                )
                end <- Clock.nanoTime
                _   <-
                (ZIO.logInfo("Request answered") @@ LogContext.kv(
                  "method" -> req.method,
                  "path"   -> req.path.encode,
                  "status" -> resp.status.code,
                  "millis" -> (end - start) / 1_000_000
                )).unless(isProbe(req))
              } yield resp.addHeader(RequestIdHeader, id)
            answered @@ LogContext.kv("requestId" -> id)
          }
        })
      }
  }

  private val SecurityHeaders = Headers(
    Header.Custom("X-Content-Type-Options", "nosniff"),
    Header.Custom("X-Frame-Options", "DENY"),
    Header.Custom("Referrer-Policy", "no-referrer"),
    Header.Custom("Content-Security-Policy", "default-src 'none'; frame-ancestors 'none'")
  )

  /** Headers for a JSON API: never sniffed, framed or cached unless a route says otherwise. */
  private val securityHeaders: HttpMiddleware[Any] = new HttpMiddleware[Any] {
    def apply[Env1, Err](routes: Routes[Env1, Err]): Routes[Env1, Err] =
      routes.transform[Env1](_.map { resp =>
        val cached = if (resp.headers.contains(Header.CacheControl.name)) resp else resp.addHeader("Cache-Control", "no-store")
        cached.addHeaders(SecurityHeaders)
      })
  }

  /** Browsers on `origins` may call the API. Credentials travel in the Authorization header, not cookies. */
  private def cors(origins: List[String]): HttpMiddleware[Any] = {
    val allowed = origins.toSet
    HttpMiddleware.cors(
      HttpMiddleware.CorsConfig(
        allowedOrigin = origin =>
          Option.when(allowed.contains(Header.Origin.render(origin)))(Header.AccessControlAllowOrigin.Specific(origin)),
        allowedMethods = Header.AccessControlAllowMethods(Method.GET, Method.POST, Method.PUT, Method.PATCH, Method.DELETE),
        allowedHeaders = Header.AccessControlAllowHeaders("Authorization", "Content-Type"),
        allowCredentials = Header.AccessControlAllowCredentials.DoNotAllow,
        exposedHeaders = Header.AccessControlExposeHeaders.Some(NonEmptyChunk(RequestIdHeader))
      )
    )
  }
}
