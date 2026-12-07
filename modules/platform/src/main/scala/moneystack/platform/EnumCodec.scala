package moneystack.platform

import io.circe.{Codec, Decoder, Encoder}

/** circe codecs for enums written as their string keys, such as `"expense"` for `TxKind.Expense`. */
object EnumCodec {

  /** Writes `render(a)`; reads a string back with `parse`, failing with its message for an unknown key. */
  def apply[A](render: A => String, parse: String => Either[String, A]): Codec[A] =
    Codec.from(Decoder.decodeString.emap(parse), Encoder.encodeString.contramap(render))
}
