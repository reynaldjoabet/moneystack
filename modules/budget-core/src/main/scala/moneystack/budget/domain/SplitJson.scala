package moneystack.budget.domain

import io.circe.Codec
import io.circe.derivation.{Configuration, ConfiguredCodec}
import io.github.iltotore.iron.circe.given

/** Splits as JSON, in requests and in the trash; `tags` and `refundOf` may be left out. */
object SplitJson {
  private given Configuration = Configuration.default.withDefaults

  given Codec[Split] = ConfiguredCodec.derived
}
