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

- **Bounded (`<: String`, `RefinedSubtype`):** values you read as strings freely, where only creation
  must be controlled. Here: `Email`, `Ticker` and `CurrencyCode`.
- **Unbounded (plain opaque, `RefinedType`):** values that would be a mistake to use as raw values.
  `PasswordHash` and tokens, so they can't reach a log line without an explicit `.value`; ids, which
  are only carried around, and passing the wrong one is expensive; amounts, so `amount + quantity`
  doesn't compile.
