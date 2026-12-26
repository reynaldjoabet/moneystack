package moneystack.accounting.service

import moneystack.accounting.domain.LedgerError

import java.time.LocalDate

/** The small checks the accounting services are written in, over plain `Either` inside a transaction. */
private[service] object Steps {

  type R[A] = Either[LedgerError, A]

  val unit: R[Unit] = Right(())

  inline def check(ok: Boolean, err: => LedgerError): R[Unit] = if (ok) unit else Left(err)

  def period(from: LocalDate, to: LocalDate): R[Unit] = check(!from.isAfter(to), LedgerError.InvalidPeriod(from, to))
}
