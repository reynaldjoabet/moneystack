package moneystack.platform

import com.augustnagro.magnum.{DbCon, DbTx}
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

import java.sql.SQLException
import scala.util.control.NoStackTrace

/**
 * Running Magnum code from ZIO. Repositories answer `UIO`: a database that fails or can't be reached is not
 * something a caller can act on, so it becomes a defect, logged once where the request is answered.
 */
object Db {

  /** An `UPDATE` or `DELETE` by key changed some other number of rows than one: a bug, not a domain error. */
  final case class UnexpectedRowCount(count: Int)
      extends RuntimeException(s"expected to change exactly one row, changed $count")
      with NoStackTrace

  /** Checks that a statement by key changed exactly one row; inside `transact`, any other count rolls it back. */
  def expectOne(count: Int): Unit =
    if (count != 1) throw UnexpectedRowCount(count)

  def connect[A](xa: TransactorZIO)(f: DbCon ?=> A): UIO[A] = xa.connect(f).orDie

  def transact[A](xa: TransactorZIO)(f: DbTx ?=> A): UIO[A] = xa.transact(f).orDie

  private final case class Rollback(err: Any) extends RuntimeException with NoStackTrace

  /** Runs `f` in a transaction that rolls back when it answers a domain error `E`, which is then the failure. */
  def transactE[E, A](xa: TransactorZIO)(f: DbTx ?=> Either[E, A]): IO[E, A] =
    xa.transact(f.fold(err => throw Rollback(err), identity)).foldZIO(
      {
        case Rollback(err) => ZIO.fail(err.asInstanceOf[E])
        case other         => ZIO.die(other)
      },
      ZIO.succeed(_)
    )

  /** Whether `t`, or what caused it, is PostgreSQL's unique violation (SQLSTATE 23505). */
  def isUniqueViolation(t: Throwable): Boolean =
    Iterator.iterate(t)(_.getCause).takeWhile(_ != null).exists {
      case e: SQLException => e.getSQLState == "23505"
      case _               => false
    }
}
