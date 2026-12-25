package moneystack.platform

import cats.data.EitherT
import cats.effect.*
import cats.syntax.all.*
import skunk.Session
import skunk.data.Completion

import scala.util.control.NoStackTrace

/** Session access for work that spans several repositories in one transaction. */
final class Db[F[_]: MonadCancelThrow](val pool: Resource[F, Session[F]]) {

  def session[A](f: Session[F] => F[A]): F[A] = pool.use(f)

  def tx[A](f: Session[F] => F[A]): F[A] =
    pool.use(s => s.transaction.use(_ => f(s)))

  /** Runs `f` in a transaction that rolls back when it yields a domain error `E`. */
  def txE[E, A](f: Session[F] => EitherT[F, E, A]): F[Either[E, A]] =
    tx(s =>
      f(s).value.flatMap {
        case Left(err) => MonadCancelThrow[F].raiseError[A](Db.Rollback(err))
        case Right(a)  => MonadCancelThrow[F].pure(a)
      }
    ).map(_.asRight[E]).recover { case Db.Rollback(err) => Left(err.asInstanceOf[E]) }
}

object Db {
  private final case class Rollback(err: Any) extends RuntimeException(err.toString) with NoStackTrace

  /** An `UPDATE` or `DELETE` by key changed some other number of rows than one: a bug, not a domain error. */
  final case class UnexpectedRowCount(count: Int)
      extends RuntimeException(s"expected to change exactly one row, changed $count")
      with NoStackTrace

  /**
   * Checks that a statement by key changed exactly one row. Run it inside the transaction, so that any other count
   * fails it and rolls the change back. For rows that may be gone, map zero to a domain error instead.
   */
  def expectOne[F[_]: MonadCancelThrow](completion: Completion): F[Unit] = completion match {
    case Completion.Update(1) | Completion.Delete(1) => MonadCancelThrow[F].unit
    case Completion.Update(n)                        => MonadCancelThrow[F].raiseError(UnexpectedRowCount(n))
    case Completion.Delete(n)                        => MonadCancelThrow[F].raiseError(UnexpectedRowCount(n))
    case other                                       => MonadCancelThrow[F].raiseError(
        new IllegalStateException(s"expected an UPDATE or DELETE, got $other")
      )
  }
}
