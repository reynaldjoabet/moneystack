package moneystack.http

import io.circe.*
import io.circe.generic.semiauto.*
import io.github.iltotore.iron.circe.given

/** The cats app's JSON: auth and the shared app JSON, plus the audit log's events. */
object Json {

  export AuthJson.{*, given}
  export AppJson.{*, given}

  given Encoder[moneystack.db.AuditLog.Event] = deriveEncoder
}
