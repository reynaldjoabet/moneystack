package moneystack.budget.db

import moneystack.budget.domain.*
import moneystack.platform.EnumCodec

import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec
import io.github.iltotore.iron.circe.given

/** A whole transaction as JSON, as the trash keeps it. */
object TrashJson {
  import RuleJson.given

  given Codec[CategorySource] = EnumCodec(CategorySource.render, CategorySource.parse)
  given Codec[Split]          = deriveCodec
  given Codec[Transaction]    = deriveCodec
}
