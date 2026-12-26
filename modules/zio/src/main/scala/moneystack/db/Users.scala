package moneystack.db

import moneystack.domain.*
import moneystack.platform.CoreCodecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

/** Accounts. The same table and statements as the cats app's `Users`. */
final class Users(xa: TransactorZIO) {

  import Users.{Cols, given}

  /** The new user, or `None` when the email is taken (also when another request took it a moment ago). */
  def create(u: User): UIO[Option[User]] =
    Db.connect(xa)(
      sql"INSERT INTO users ($Cols) VALUES ($u) ON CONFLICT (email) DO NOTHING RETURNING $Cols".returning[User].run().headOption
    )

  def find(id: UserId): UIO[Option[User]] =
    Db.connect(xa)(sql"SELECT $Cols FROM users WHERE id = $id".query[User].run().headOption)

  def findByEmail(email: Email): UIO[Option[User]] =
    Db.connect(xa)(sql"SELECT $Cols FROM users WHERE email = $email".query[User].run().headOption)

  def setRole(id: UserId, role: Role): UIO[Option[User]] =
    Db.connect(xa)(sql"UPDATE users SET role = $role WHERE id = $id RETURNING $Cols".returning[User].run().headOption)

  /** Replaces the password hash and revokes every token issued so far. */
  def setPassword(id: UserId, hash: PasswordHash): UIO[Option[User]] =
    Db.connect(xa)(
      sql"""UPDATE users SET password_hash = $hash, token_version = token_version + 1 WHERE id = $id RETURNING $Cols"""
        .returning[User].run().headOption
    )

  /** Revokes every token issued so far ("sign out everywhere"), answering the user at their new token version. */
  def revokeTokens(id: UserId): UIO[Option[User]] =
    Db.connect(xa)(
      sql"UPDATE users SET token_version = token_version + 1 WHERE id = $id RETURNING $Cols".returning[User].run().headOption
    )
}

object Users {

  private given DbCodec[User] = DbCodec.derived[User]

  /** In the order of `User`'s fields, which the derived codec reads and writes. */
  private val Cols = SqlLiteral("id, email, password_hash, display_name, role, locale, telegram_chat_id, created_at, token_version")

  val layer: URLayer[TransactorZIO, Users] = ZLayer.derive[Users]
}
