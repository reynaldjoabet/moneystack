package moneystack.budget.db

import moneystack.domain.*
import moneystack.budget.domain.*
import moneystack.budget.db.Codecs.given
import moneystack.platform.{Db, FxQuote}

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.{Tag as _, *}

/** Categories, payees, tags and exchange rates. */
final class Catalog(xa: TransactorZIO) {

  private val CatCols   = SqlLiteral("id, owner_id, name, kind, parent_id, colour, archived, default_tags")
  private val PayeeCols = SqlLiteral("id, owner_id, name, aliases, default_category_id")
  private val TagCols   = SqlLiteral("id, owner_id, name, target_pct")

  def createCategory(c: Category): UIO[Category] =
    Db.connect(xa)(sql"INSERT INTO budget.categories ($CatCols) VALUES ($c) RETURNING $CatCols".returning[Category].run().head)

  /** Inserts those of `cs` the owner has no category of that kind and name for, in one transaction. */
  def ensureCategories(cs: List[Category]): UIO[Unit] =
    Db.transact(xa)(
      cs.foreach(c => sql"INSERT INTO budget.categories ($CatCols) VALUES ($c) ON CONFLICT (owner_id, kind, name) DO NOTHING".update.run())
    )

  def categories(owner: UserId): UIO[List[Category]] = categoriesOf(List(owner))

  /** The categories of all of `owners`, in one query rather than one per owner. */
  def categoriesOf(owners: List[UserId]): UIO[List[Category]] =
    Db.connect(xa)(
      sql"SELECT $CatCols FROM budget.categories WHERE owner_id = ANY($owners) ORDER BY owner_id, kind, name".query[Category].run().toList
    )

  def setCategoryArchived(owner: UserId, id: CategoryId, archived: Boolean): UIO[Option[Category]] =
    Db.connect(xa)(
      sql"UPDATE budget.categories SET archived = $archived WHERE id = $id AND owner_id = $owner RETURNING $CatCols"
        .returning[Category].run().headOption
    )

  /**
   * Sets the category's default tags; with `apply` it also adds them to `owner`'s transactions and splits in the
   * category that lack one. Answers how many transactions changed; `None` if `owner` has no such category.
   */
  def setDefaultTags(owner: UserId, id: CategoryId, tags: List[TagId], apply: Boolean): UIO[Option[(Category, Int)]] =
    Db.transact(xa) {
      sql"UPDATE budget.categories SET default_tags = $tags WHERE id = $id AND owner_id = $owner RETURNING $CatCols"
        .returning[Category].run().headOption.map { c =>
          if (!apply || tags.isEmpty) (c, 0)
          else {
            val whole = sql"""UPDATE budget.transactions
                              SET tags = tags || ARRAY(SELECT x FROM unnest($tags) AS x WHERE x <> ALL (tags))
                              WHERE category_id = $id AND owner_id = $owner AND NOT tags @> $tags""".update.run()
            val split = sql"""UPDATE budget.transaction_splits s
                              SET tags = s.tags || ARRAY(SELECT x FROM unnest($tags) AS x WHERE x <> ALL (s.tags))
                              FROM budget.transactions t
                              WHERE t.id = s.transaction_id AND t.owner_id = $owner AND s.category_id = $id
                                AND NOT (s.tags || t.tags) @> $tags
                              RETURNING s.transaction_id""".returning[TransactionId].run()
            (c, whole + split.distinct.size)
          }
        }
    }

  def createPayee(p: Payee): UIO[Payee] =
    Db.connect(xa)(sql"INSERT INTO budget.payees ($PayeeCols) VALUES ($p) RETURNING $PayeeCols".returning[Payee].run().head)

  def payees(owner: UserId): UIO[List[Payee]] = payeesOf(List(owner))

  def payeesOf(owners: List[UserId]): UIO[List[Payee]] =
    Db.connect(xa)(
      sql"SELECT $PayeeCols FROM budget.payees WHERE owner_id = ANY($owners) ORDER BY owner_id, name".query[Payee].run().toList
    )

  def updatePayee(p: Payee): UIO[Option[Payee]] =
    Db.connect(xa)(
      sql"""UPDATE budget.payees SET ($PayeeCols) = ($p) WHERE id = ${p.id} AND owner_id = ${p.ownerId}
            RETURNING $PayeeCols""".returning[Payee].run().headOption
    )

  def createTag(t: Tag): UIO[Tag] =
    Db.connect(xa)(sql"INSERT INTO budget.tags ($TagCols) VALUES ($t) RETURNING $TagCols".returning[Tag].run().head)

  def tags(owner: UserId): UIO[List[Tag]] = tagsOf(List(owner))

  def tagsOf(owners: List[UserId]): UIO[List[Tag]] =
    Db.connect(xa)(sql"SELECT $TagCols FROM budget.tags WHERE owner_id = ANY($owners) ORDER BY owner_id, name".query[Tag].run().toList)

  /** `None` if `owner` has no such tag. */
  def setTagTarget(owner: UserId, id: TagId, pct: Option[BigDecimal]): UIO[Option[Tag]] =
    Db.connect(xa)(
      sql"UPDATE budget.tags SET target_pct = $pct WHERE id = $id AND owner_id = $owner RETURNING $TagCols".returning[Tag].run().headOption
    )

  def upsertRates(rs: List[FxQuote]): UIO[Unit] =
    Db.transact(xa)(
      rs.foreach(r =>
        sql"""INSERT INTO budget.fx_rates (from_ccy, to_ccy, rate_date, rate) VALUES ($r)
              ON CONFLICT (from_ccy, to_ccy, rate_date) DO UPDATE SET rate = EXCLUDED.rate""".update.run()
      )
    )

  /** Every rate: the table holds one row per pair and day, written by the rates import. */
  def rates(): UIO[List[FxQuote]] =
    Db.connect(xa)(sql"SELECT from_ccy, to_ccy, rate_date, rate FROM budget.fx_rates".query[FxQuote].run().toList)
}

object Catalog {
  val layer: URLayer[TransactorZIO, Catalog] = ZLayer.derive[Catalog]
}
