package moneystack.accounting.db

import moneystack.accounting.domain.*
import moneystack.accounting.db.Codecs.given

import com.augustnagro.magnum.*

/** Customers and vendors. */
object Contacts {

  private val Cols = SqlLiteral("id, kind, name, email, currency, user_id, active, created_at")

  def create(c: Contact)(using DbCon): Contact =
    sql"INSERT INTO contacts ($Cols) VALUES ($c) RETURNING $Cols".returning[Contact].run().head

  /** Inserts unless a contact with the same id exists, and answers the stored one. */
  def ensure(c: Contact)(using DbCon): Contact = {
    val _ = sql"INSERT INTO contacts ($Cols) VALUES ($c) ON CONFLICT DO NOTHING".update.run()
    sql"SELECT $Cols FROM contacts WHERE id = ${c.id}".query[Contact].run().head
  }

  def list(kind: Option[ContactKind])(using DbCon): List[Contact] =
    kind.fold(sql"SELECT $Cols FROM contacts ORDER BY name")(k => sql"SELECT $Cols FROM contacts WHERE kind = $k ORDER BY name")
      .query[Contact].run().toList

  def find(id: ContactId)(using DbCon): Option[Contact] =
    sql"SELECT $Cols FROM contacts WHERE id = $id".query[Contact].run().headOption

  def setActive(id: ContactId, active: Boolean)(using DbCon): Option[Contact] =
    sql"UPDATE contacts SET active = $active WHERE id = $id RETURNING $Cols".returning[Contact].run().headOption
}
