package moneystack.budget.db

import moneystack.budget.domain.*
import moneystack.platform.EnumCodec

import io.circe.Codec
import io.circe.derivation.{Configuration, ConfiguredCodec}
import io.github.iltotore.iron.circe.given

/** A whole transaction as JSON, as the trash keeps it. */
object TrashJson {
  import RuleJson.given
  import SplitJson.given

  // Trash is kept for 30 days, so it can hold transactions from before a field was added: those get its default.
  private given Configuration = Configuration.default.withDefaults

  given Codec[CategorySource] = EnumCodec(CategorySource.render, CategorySource.parse)
  given Codec[Transaction]    = ConfiguredCodec.derived
}
