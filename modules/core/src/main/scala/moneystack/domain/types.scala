package moneystack.domain

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*

import java.util.UUID

// ---------- Identifiers ----------

type UserId = UserId.T
object UserId extends RefinedType[UUID, Pure] {}

type PortfolioId = PortfolioId.T
object PortfolioId extends RefinedType[UUID, Pure] {}

type ModelPortfolioId = ModelPortfolioId.T
object ModelPortfolioId extends RefinedType[UUID, Pure] {}

type HoldingId = HoldingId.T
object HoldingId extends RefinedType[UUID, Pure] {}

type RecommendationId = RecommendationId.T
object RecommendationId extends RefinedType[UUID, Pure] {}

type SubscriptionId = SubscriptionId.T
object SubscriptionId extends RefinedType[UUID, Pure] {}

type PaymentId = PaymentId.T
object PaymentId extends RefinedType[UUID, Pure] {}

type PlanId = PlanId.T
object PlanId extends RefinedType[UUID, Pure] {}

type CourseId = CourseId.T
object CourseId extends RefinedType[UUID, Pure] {}

type WebinarId = WebinarId.T
object WebinarId extends RefinedType[UUID, Pure] {}

type EnrollmentId = EnrollmentId.T
object EnrollmentId extends RefinedType[UUID, Pure] {}

type NewsId = NewsId.T
object NewsId extends RefinedType[UUID, Pure] {}

type AlertId = AlertId.T
object AlertId extends RefinedType[UUID, Pure] {}

// ---------- People & contact ----------

type EmailConstraint = Not[Blank] & MaxLength[254] & Match["""^[^@\s]+@[^@\s]+\.[^@\s]+$"""]
type Email           = Email.T
object Email extends RefinedSubtype[String, EmailConstraint] {}

type DisplayName = DisplayName.T
object DisplayName extends RefinedSubtype[String, Not[Blank] & MaxLength[120]] {}

/**
 * A bcrypt hash, in its encoded form (`$2a$12$...`). Not an iron type, because those print their value, and `User` is
 * a case class whose `toString` would then show the hash in any log line or failed assertion that prints a user.
 * `encoded` is only for the database codec and for bcrypt.
 */
final class PasswordHash private (val encoded: String) {
  override def toString: String = "PasswordHash(<hidden>)"

  override def equals(other: Any): Boolean = other match {
    case that: PasswordHash => that.encoded == encoded
    case _                  => false
  }

  override def hashCode: Int = encoded.hashCode
}

object PasswordHash {

  /** The column is `varchar(120)`; a bcrypt hash is 60 characters. */
  inline val MaxChars = 120

  /** For a value from outside: not blank and at most `MaxChars` characters. */
  def either(encoded: String): Either[String, PasswordHash] =
    if (encoded.isBlank) Left("password hash must not be blank")
    else if (encoded.length > MaxChars) Left(s"password hash must be at most $MaxChars characters")
    else Right(new PasswordHash(encoded))

  /** For a value already known to be a hash: what bcrypt returned, or a row read from our own table. */
  def assume(encoded: String): PasswordHash = new PasswordHash(encoded)
}

/** Telegram chat id, signed Long. */
type TelegramChatId = TelegramChatId.T
object TelegramChatId extends RefinedType[Long, Pure] {}

// ---------- Market instruments ----------

/** Ticker symbol: 1..10 uppercase letters/digits/dots (e.g. BRK.B). */
type Ticker = Ticker.T
object Ticker extends RefinedSubtype[String, Match["^[A-Z][A-Z0-9.]{0,9}$"]] {}

/** ISIN (12 chars: 2 letters + 9 alphanumerics + 1 check digit). */
type Isin = Isin.T
object Isin extends RefinedSubtype[String, FixedLength[12] & Match["^[A-Z]{2}[A-Z0-9]{9}[0-9]$"]] {}

/** Exchange code (e.g. NASDAQ, NYSE, LSE). */
type Exchange = Exchange.T
object Exchange extends RefinedSubtype[String, Not[Blank] & MaxLength[16]] {}

/** ISO-4217 currency code. */
type CurrencyCode = CurrencyCode.T
object CurrencyCode extends RefinedSubtype[String, Match["^[A-Z]{3}$"]] {
  val USD: CurrencyCode = CurrencyCode("USD")
  val EUR: CurrencyCode = CurrencyCode("EUR")
  val GBP: CurrencyCode = CurrencyCode("GBP")
}

// ---------- Money & quantitative scalars ----------

/** Money in minor units. Sign carries meaning (-ve = outflow / loss). */
type AmountMinor = AmountMinor.T
object AmountMinor extends RefinedType[Long, Pure] {

  val Zero: AmountMinor = AmountMinor(0L)

  // The arithmetic throws ArithmeticException on overflow instead of wrapping around to a wrong amount.
  extension (amount: AmountMinor) {
    inline def plus(other: AmountMinor): AmountMinor  = assume(Math.addExact(amount.value, other.value))
    inline def minus(other: AmountMinor): AmountMinor = assume(Math.subtractExact(amount.value, other.value))
    inline def negate: AmountMinor                    = assume(Math.negateExact(amount.value))

    inline def isZero: Boolean     = amount.value == 0L
    inline def isPositive: Boolean = amount.value > 0L
    inline def isNegative: Boolean = amount.value < 0L

    /** `amount` as a share of `base`, in basis points rounded half up; `None` when `base` is zero. */
    def bpsOf(base: AmountMinor): Option[BigDecimal] =
      Option.when(base.value != 0L)(
        (BigDecimal(amount.value) * 10_000 / base.value).setScale(0, BigDecimal.RoundingMode.HALF_UP)
      )
  }

  extension (amounts: Iterable[AmountMinor]) {

    /** The sum, with overflow checked. The accumulator is a primitive `long`, so only the elements are boxed. */
    def total: AmountMinor = {
      var sum = 0L
      val it  = amounts.iterator
      while (it.hasNext) sum = Math.addExact(sum, it.next().value)
      assume(sum)
    }
  }
}

/** Strictly-positive amount (subscription prices, payment values). */
type PriceMinor = PriceMinor.T
object PriceMinor extends RefinedType[Long, Positive] {}

/**
 * Share quantity. BigDecimal because fractional shares are routine.
 * Enforced positive via the smart constructor (Iron's numeric constraints
 * don't compose cleanly with BigDecimal singletons).
 */
type Quantity = Quantity.T
object Quantity extends RefinedType[BigDecimal, Pure] {
  def positive(b: BigDecimal): Either[String, Quantity] =
    if (b > 0) Right(Quantity.assume(b)) else Left(s"quantity must be > 0: $b")
}

/** Per-unit price in instrument's currency. */
type UnitPrice = UnitPrice.T
object UnitPrice extends RefinedType[BigDecimal, Pure] {
  def positive(b: BigDecimal): Either[String, UnitPrice] =
    if (b > 0) Right(UnitPrice.assume(b)) else Left(s"price must be > 0: $b")
}

/** Basis points, 0..100_000 (= 0% .. 1000%). Used for allocation weights and bps yields. */
type Bps = Bps.T
object Bps extends RefinedType[Int, GreaterEqual[0] & LessEqual[100_000]] {}

/**
 * Allocation weight in basis points; an allocation table for a portfolio
 * must sum to 10_000 (= 100%). Stored as a refined Int because we want both
 * compile-time bounds and frictionless arithmetic.
 */
type WeightBps = WeightBps.T
object WeightBps extends RefinedType[Int, GreaterEqual[0] & LessEqual[10_000]] {}

/** Free-text description capped at a sensible length. */
type Body = Body.T
object Body extends RefinedSubtype[String, Not[Blank] & MaxLength[8000]] {}

/** Headline / short title. */
type Title = Title.T
object Title extends RefinedSubtype[String, Not[Blank] & MaxLength[200]] {}

// ---------- Domain enums (shared types) ----------

enum Locale {
  case EN, ES, FR, RU
}
object Locale {
  def parse(s: String): Either[String, Locale] = s.toLowerCase match {
    case "en" => Right(EN)
    case "es" => Right(ES)
    case "fr" => Right(FR)
    case "ru" => Right(RU)
    case o    => Left(s"unsupported locale: $o")
  }
  def render(l: Locale): String = l.toString.toLowerCase
}

enum Role {
  case Investor, Analyst, Accountant, Admin
}
object Role {
  def parse(s: String): Either[String, Role] = s.toLowerCase match {
    case "investor"   => Right(Investor)
    case "analyst"    => Right(Analyst)
    case "accountant" => Right(Accountant)
    case "admin"      => Right(Admin)
    case o            => Left(s"unknown role: $o")
  }
  def render(r: Role): String = r.toString.toLowerCase
}
