package moneystack.platform

import zio.ZIOAspect

/**
 * Log details as key/value annotations, so the message stays a constant sentence that logs can be searched and
 * grouped by: `ZIO.logInfo("Migrations applied") @@ LogContext.kv("count" -> n)`. Use the same key for the same
 * thing everywhere, and never log tokens, passwords or request bodies.
 */
object LogContext {

  def kv(pairs: (String, Any)*): ZIOAspect[Nothing, Any, Nothing, Any, Nothing, Any] =
    ZIOAspect.annotated(pairs.map((key, value) => key -> value.toString)*)
}
