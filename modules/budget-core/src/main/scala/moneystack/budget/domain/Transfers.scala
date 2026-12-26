package moneystack.budget.domain

import moneystack.platform.FxTable

import java.time.LocalDate
import java.time.temporal.ChronoUnit

/** An expense and an income that look like the two sides of one transfer; `score` is 0 to 100. */
final case class TransferMatch(expense: Transaction, income: Transaction, score: Int)

/** Why a transaction can't become a transfer; `key` names the reason in responses. */
enum NotATransfer(val key: String) derives CanEqual {
  case NotFound        extends NotATransfer("not_found")
  case AlreadyTransfer extends NotATransfer("already_transfer")
  case SameWallet      extends NotATransfer("same_wallet")

  /** Only for a bulk change: nobody has said what arrives in the other currency. */
  case OtherCurrency extends NotATransfer("other_currency")
  case HasSplits     extends NotATransfer("has_splits")

  /** It is a refund, or a purchase with one. */
  case Refund extends NotATransfer("refund")

  /** It pays a schedule or counts toward an objective, which a transfer would lose. */
  case Linked extends NotATransfer("linked")
}

/** Turning income and expenses that only move money between one's own wallets into transfers. */
object Transfers {

  /** How many days the two sides may be apart. */
  val MaxDaysApart = 5

  /** Between currencies, how far the received amount may be from the sent one at the day's rate, in percent. */
  val MaxRateGapPct = 3

  /** What keeps `t` from becoming one side of a transfer; `refunded` are the purchases that have a refund. */
  private def blocked(t: Transaction, refunded: Set[TransactionId]): Option[NotATransfer] =
    if (t.kind == TxKind.Transfer) Some(NotATransfer.AlreadyTransfer)
    else if (t.refunded.nonEmpty || refunded(t.id)) Some(NotATransfer.Refund)
    else if (t.splits.nonEmpty) Some(NotATransfer.HasSplits)
    else if (t.scheduleId.isDefined || t.objectiveId.isDefined) Some(NotATransfer.Linked)
    else None

  private def uncategorised(t: Transaction): Transaction =
    t.copy(kind = TxKind.Transfer, categoryId = None, categorySource = CategorySource.Unset, payeeId = None, needsReview = false)

  /** `t` as a transfer between its wallet and `other`: to `other` if it was an expense, from it if it was income. */
  def withWallet(
      t: Transaction,
      other: Wallet,
      wallets: Map[WalletId, Wallet],
      refunded: Set[TransactionId]
  ): Either[NotATransfer, Transaction] =
    wallets.get(t.walletId).toRight(NotATransfer.NotFound).flatMap { own =>
      blocked(t, refunded) match {
        case Some(reason)                           => Left(reason)
        case None if own.id == other.id             => Left(NotATransfer.SameWallet)
        case None if own.currency != other.currency => Left(NotATransfer.OtherCurrency)
        case None if t.kind == TxKind.Income        =>
          Right(uncategorised(t).copy(
            walletId = other.id,
            toWalletId = Some(own.id),
            toAmountMinor = Some(t.amountMinor),
            // The key belongs to the wallet it was imported into, which is now the receiving one.
            importKey = None,
            toImportKey = t.importKey
          ))
        case None => Right(uncategorised(t).copy(toWalletId = Some(other.id), toAmountMinor = Some(t.amountMinor)))
      }
    }

  /** The transfer that `expense` and `income` make together, keeping the expense's id, date and title. */
  def merge(expense: Transaction, income: Transaction, refunded: Set[TransactionId]): Either[NotATransfer, Transaction] =
    blocked(expense, refunded).orElse(blocked(income, refunded))
      .orElse(Option.when(expense.walletId == income.walletId)(NotATransfer.SameWallet))
      .orElse(Option.when(expense.kind != TxKind.Expense || income.kind != TxKind.Income)(NotATransfer.NotFound))
      .toLeft(uncategorised(expense).copy(
        note = expense.note.orElse(income.note),
        tags = (expense.tags ++ income.tags).distinct,
        toWalletId = Some(income.walletId),
        toAmountMinor = Some(income.amountMinor),
        excludeFromStats = expense.excludeFromStats || income.excludeFromStats,
        toImportKey = income.importKey
      ))

  /**
   * 100 for the same amount, currency and day; 6 less for each day apart. Between currencies 10 less, and 5 less for
   * each percent the amounts differ at the day's rate. `None` when they are too far apart to be one transfer.
   */
  private def score(e: Transaction, i: Transaction, wallets: Map[WalletId, Wallet], fx: FxTable): Option[Int] = {
    val days = ChronoUnit.DAYS.between(e.date, i.date).abs
    for {
      from <- wallets.get(e.walletId)
      to   <- wallets.get(i.walletId)
      if from.id != to.id && days <= MaxDaysApart
      lost <-
        if (from.currency == to.currency) Option.when(e.amountMinor == i.amountMinor)(BigDecimal(0))
        else
          Reports.convert(fx, e.amountMinor, from.currency, to.currency, e.date).toOption.filter(_ > 0)
            .map(sent => BigDecimal((i.amountMinor - sent).abs) * 100 / sent)
            .filter(_ <= MaxRateGapPct).map(gap => gap * 5 + 10)
    } yield (BigDecimal(100) - days * 6 - lost).setScale(0, BigDecimal.RoundingMode.HALF_EVEN).toInt
  }

  /** The likely transfers among `txs`, best first, each transaction in at most one; `rejected` pairs are left out. */
  def suggest(
      txs: List[Transaction],
      wallets: Map[WalletId, Wallet],
      fx: FxTable,
      refunded: Set[TransactionId],
      rejected: Set[(TransactionId, TransactionId)],
      minScore: Int
  ): List[TransferMatch] = {
    val open                                       = txs.filter(blocked(_, refunded).isEmpty)
    val incomes: Map[LocalDate, List[Transaction]] = open.filter(_.kind == TxKind.Income).groupBy(_.date)
    val pairs                                      = for {
      e <- open if e.kind == TxKind.Expense
      d <- (-MaxDaysApart to MaxDaysApart).toList
      i <- incomes.getOrElse(e.date.plusDays(d.toLong), Nil)
      if !rejected((e.id, i.id))
      s <- score(e, i, wallets, fx) if s >= minScore
    } yield TransferMatch(e, i, s)
    // The id breaks ties, so that the same data always gives the same pairs.
    pairs.sortBy(m => (-m.score, m.expense.date, m.expense.id.value, m.income.id.value))
      .foldLeft((List.empty[TransferMatch], Set.empty[TransactionId])) { case ((kept, used), m) =>
        if (used(m.expense.id) || used(m.income.id)) (kept, used) else (m :: kept, used + m.expense.id + m.income.id)
      }._1.reverse
  }
}
