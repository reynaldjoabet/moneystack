package moneystack.platform

import moneystack.domain.*

import com.augustnagro.magnum.DbCodec
import com.augustnagro.magnum.pg.SqlArrayCodec

import java.util.UUID
import scala.reflect.ClassTag

/**
 * Magnum codecs for the shared `core` types, used by every module's own `Codecs`. Refined text is checked as it is
 * read, as the cats app's skunk codecs do: a row that fails is a bug, not a user error. Ids and hashes have no rule
 * to check.
 */
object CoreCodecs {

  /** Reads a column with `check`; a value it refuses means the schema and the type disagree. */
  def checked[A, B](codec: DbCodec[A], check: A => Either[String, B], unwrap: B => A): DbCodec[B] =
    codec.biMap(a => check(a).fold(err => throw new IllegalStateException(s"unexpected value in the database: $err"), identity), unwrap)

  /** An id over a `uuid` column. */
  def uuidOf[A](wrap: UUID => A, unwrap: A => UUID): DbCodec[A] = DbCodec[UUID].biMap(wrap, unwrap)

  /** An id inside a `uuid[]` column or parameter, such as `= ANY(?)`. */
  def uuidArrayOf[A: ClassTag](wrap: UUID => A, unwrap: A => UUID): SqlArrayCodec[A] = new SqlArrayCodec[A] {
    val jdbcTypeName: String = "uuid"
    // PgJDBC reads a uuid[] as a UUID[].
    def readArray(array: Object): Array[A] = array.asInstanceOf[Array[UUID]].map(wrap)
    def toArrayObj(entity: A): Object      = unwrap(entity)
  }

  /** A text column holding one of an enum's keys. */
  def enumOf[A](parse: String => Either[String, A], render: A => String): DbCodec[A] = checked(DbCodec[String], parse, render)

  given userId: DbCodec[UserId]               = uuidOf(UserId.assume, _.value)
  given userIdArray: SqlArrayCodec[UserId]    = uuidArrayOf(UserId.assume, _.value)
  given email: DbCodec[Email]                 = checked(DbCodec[String], Email.either, identity)
  given title: DbCodec[Title]                 = checked(DbCodec[String], Title.either, identity)
  given body: DbCodec[Body]                   = checked(DbCodec[String], Body.either, identity)
  given currency: DbCodec[CurrencyCode]       = checked(DbCodec[String], CurrencyCode.either, identity)
  given displayName: DbCodec[DisplayName]     = checked(DbCodec[String], DisplayName.either, identity)
  given passwordHash: DbCodec[PasswordHash]   = DbCodec[String].biMap(PasswordHash.assume, _.encoded)
  given telegramChat: DbCodec[TelegramChatId] = DbCodec[Long].biMap(TelegramChatId.assume, _.value)
  given locale: DbCodec[Locale]               = enumOf(Locale.parse, Locale.render)
  given role: DbCodec[Role]                   = enumOf(Role.parse, Role.render)

  given amountMinor: DbCodec[AmountMinor] = DbCodec[Long].biMap(AmountMinor.assume, _.value)
  given priceMinor: DbCodec[PriceMinor]   = checked(DbCodec[Long], PriceMinor.either, _.value)
  given bps: DbCodec[Bps]                 = checked(DbCodec[Int], Bps.either, _.value)
  given weightBps: DbCodec[WeightBps]     = checked(DbCodec[Int], WeightBps.either, _.value)
  given quantity: DbCodec[Quantity]       = checked(DbCodec[BigDecimal], Quantity.positive, _.value)

  // Plain decimals (money, units, prices and rates) need no codec of ours: Magnum reads and writes `BigDecimal`
  // as it is, at whatever scale the NUMERIC column has.
}
