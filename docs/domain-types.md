# Domain types

Scalar domain types (ids, emails, tickers, currency codes) live in
`modules/core/src/main/scala/moneystack/domain/types.scala`. They are opaque types: a distinct type at
compile time, the plain underlying value at runtime, with no wrapper object or boxing.

## Opaque types with an upper bound

```scala
opaque type Email <: String = String
object Email {
  def apply(s: String): Email = s   // the only way in
}

val e: Email = Email("a@b.c")

val s: String = e          // ✓ compiles: every Email is a String
e.length                   // ✓ String methods work directly
e.toUpperCase              // ✓ but it returns String, not Email
log(e)                     // ✓ passes to any def log(s: String)

val bad: Email = "a@b.c"   // ✗ doesn't compile: a String is not an Email
def send(to: Email) = ...
send("x")                  // ✗ doesn't compile
send(displayName)          // ✗ doesn't compile, even if DisplayName <: String too
```

The `<: String` bound means the separation works in one direction only:

- **Out is free.** An `Email` goes anywhere a `String` does (logs, interpolation, Java APIs), and
  `Encoder[String]` already works as an `Encoder[Email]`, because `Encoder` is contravariant.
- **In is guarded.** A `String` becomes an `Email` only through `Email(...)`.
- **Operations lose the type.** `e.trim` or `e.toLowerCase` returns a plain `String`. You have to call
  `Email(...)` again, which is correct, because the result might not be valid any more.

Without the bound (`opaque type Email = String`), `String` is hidden as well: no `String` methods
outside the defining scope, and getting the raw value back needs an explicit `.value`.

## Neither form validates

A plain opaque type separates types; it does not check values, so `Email("")` succeeds. That is why
this project uses iron, whose refined types are opaque types with a constraint on top:

Iron has both variants:

- `RefinedType[String, C]` is like the plain opaque type: it hides `String`, and you get the value back
  with `.value`.
- `RefinedSubtype[String, C]` is like `<: String`: it can be used as a `String`, and you still get
  validation, literal checks at compile time and codecs.

Construct with `.either` for untrusted input, `.assume`/`applyUnsafe` only for trusted data. Ids use
the `Pure` constraint, which accepts any value: they are just separate types.

## Which one to use

`RefinedType` unless the value is text or goes straight to a library. When unsure, pick `RefinedType`.

- **`RefinedType`:** ids, keys, money, rates, percentages and quantities. Here: every id,
  `AccountCode`, `Sku`, `TaxCode`, `Taxonomy`, `AmountMinor`, `PriceMinor`, `Quantity`, `UnitPrice`,
  `ExchangeRate`, `Bps` and `WeightBps`.
- **`RefinedSubtype`:** labels, names, URLs and limits (time, size). Here: `Title`, `DisplayName`,
  `Body`, `JournalRef`, `Email`, and the instrument codes `Ticker`, `Symbol`, `Isin`, `Exchange` and
  `CurrencyCode`.
- **Neither:** `PasswordHash` and tokens. Iron's types print their value (`s"$hash"` works with either
  kind), so a value that must not reach a log is a small final class with its own `toString`.
  `PasswordHash` is one: its `toString` is `PasswordHash(<hidden>)`, so a `User` printed in a log or a
  failed assertion doesn't show the hash, and `encoded` gives the hash to the database codec and bcrypt.

### What each kind refuses

|                                                                    | `RefinedType` | `RefinedSubtype` |
|--------------------------------------------------------------------|---------------|------------------|
| `String` where a `Title` is expected                               | refused       | refused          |
| `Title` where a `DisplayName` is expected                          | refused       | refused          |
| `Title` used as a `String` (`title.trim`, passing it to a library) | refused       | allowed          |

So a `RefinedSubtype` doesn't let bad data in, and it doesn't let two refined types mix. All it gives
up is using the value as its underlying type. The question is therefore whether using the value as its
underlying type is a mistake worth refusing:

- **Money and quantities: yes.** `amount.value + quantity.value` gives a `Long` that means nothing, and
  if they were subtypes, `amount + quantity` would compile without even a `.value`. This is the case
  `RefinedType` exists for.
- **Ids: yes, once `strictEquality` is on** (see below). As `RefinedType`s, `userId == walletId` then
  doesn't compile. As subtypes of `UUID`, it compiles as soon as a `CanEqual[UUID, UUID]` exists.
- **Text such as `Title`, `Body` and `Exchange`: no.** Using it as a `String` (sorting, matching, CSV,
  trimming) is the whole point of the value. Refusing it doesn't prevent a mistake: everyone writes
  `.value`, every time, and the one `.value` that matters (on money) no longer stands out.

With a `RefinedType`, `.value` belongs only in the companion (`plus`, `total` on money) and in the
database codecs. A `.value` in a service means an operation is missing from the companion; a `.value`
on text means the type should be a `RefinedSubtype`.

`AmountMinor` has `Zero`, `plus`, `minus`, `negate`, `isZero`, `isPositive`, `isNegative`, `bpsOf` and,
on a collection, `total`. The arithmetic throws on overflow instead of wrapping around. The ledger
engine (`Ledger.line`, `Ledger.balance`, `AccountTotals`) still calculates in plain `Long`, so amounts
handed to it are unwrapped with `.value` there.

There is no runtime difference. Checked with `javap`: both kinds compile to the underlying type (a
`Ticker` and an `Exchange` field are both `java.lang.String`, an `AmountMinor` field is a primitive
`long`), and `.value` and `assume` are inlined, with no call left. Boxing happens only in generic
code (`List[AmountMinor]`), exactly as for `List[Long]`.

### Equality

Equality depends on `-language:strictEquality`, which this project doesn't turn on. With these
definitions:

```scala
import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*
import java.util.UUID

// Ids as RefinedType
type UserId = UserId.T
object UserId extends RefinedType[UUID, Pure]
type WalletId = WalletId.T
object WalletId extends RefinedType[UUID, Pure]

// The same ids as RefinedSubtype
type UserSub = UserSub.T
object UserSub extends RefinedSubtype[UUID, Pure]
type WalletSub = WalletSub.T
object WalletSub extends RefinedSubtype[UUID, Pure]

// Text as RefinedSubtype
type Title = Title.T
object Title extends RefinedSubtype[String, Not[Blank]]
type Name = Name.T
object Name extends RefinedSubtype[String, Not[Blank]]

// Text as RefinedType
type TitleT = TitleT.T
object TitleT extends RefinedType[String, Not[Blank]]
type NameT = NameT.T
object NameT extends RefinedType[String, Not[Blank]]
```

the compiler (Scala 3.9.0, iron 3.4.1) answers:

| Comparison                                          | Default (this project) | `strictEquality` | `strictEquality` + `given CanEqual[UUID, UUID]` |
|-----------------------------------------------------|------------------------|------------------|-------------------------------------------------|
| `UserId == WalletId` (`RefinedType`)                | compiles               | refused          | refused                                         |
| `UserSub == WalletSub` (`RefinedSubtype` of `UUID`) | compiles               | refused          | compiles                                        |
| `UserId == UserId`                                  | compiles               | refused          | refused                                         |
| `Title == Name` (`RefinedSubtype` of `String`)      | compiles               | compiles         | compiles                                        |
| `TitleT == NameT` (`RefinedType` of `String`)       | compiles               | refused          | refused                                         |

- **Without `strictEquality`** every comparison compiles, whichever kind: Scala 3 allows `==` unless a
  `CanEqual` rules it out. `userId == walletId` compiles today and always answers `false`.
- **With `strictEquality`** a `RefinedType` is comparable only through a `CanEqual` written for it,
  even with itself: `given CanEqual[UserId, UserId] = CanEqual.derived` in the companion.
- **A `RefinedSubtype` inherits its underlying type's equality**, because `CanEqual[-L, -R]` is
  contravariant: an instance for a parent type covers its subtypes. For `String`, Scala itself ships
  `CanEqual[String, String]`, so `Title == Name` compiles even under `strictEquality`. For `UUID` there
  is none until someone adds one, and then every pair of `UUID` subtypes becomes comparable.

So under `strictEquality`, text subtypes compare with each other and with plain strings, with nothing
written for it: Scala ships `CanEqual[String, String]`, and since `CanEqual[-L, -R]` is contravariant,
that one instance covers every pair of `String` subtypes, with plain `String` included.

| Comparison under `strictEquality`     | Result   |
|---------------------------------------|----------|
| `Title == Title`                      | compiles |
| `Title == Name`                       | compiles |
| `Title == "a"`                        | compiles |
| `Title == UserSub` (a `UUID` subtype) | refused  |

The last row is refused because a `Title` and a `UUID` subtype have no common `CanEqual`.

`title == name` compares the two strings, which is usually what text is for: the budget rules match a
payee's name against a transaction's title. Two text types that must never be compared (keys such as
`AccountCode` and `Sku`) have to be `RefinedType`s, with their own `CanEqual` givens.
