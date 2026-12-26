package moneystack.accounting.service

import moneystack.domain.*
import moneystack.accounting.api.CatalogApi
import moneystack.accounting.api.LedgerApi.SystemAccounts
import moneystack.accounting.domain.*
import moneystack.accounting.db.{Contacts, Items, TaxRates}
import moneystack.platform.Db

import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

import java.nio.charset.StandardCharsets.UTF_8
import java.util.UUID

import Steps.*

/** Contacts, tax rates and the item catalogue. */
final class CatalogService(xa: TransactorZIO, posting: Posting) {

  import CatalogService.*

  def contacts(kind: Option[ContactKind]): UIO[List[Contact]] = Db.connect(xa)(Contacts.list(kind))

  def createContact(b: NewContact): UIO[Contact] =
    Clock.instant.flatMap { now =>
      val id = ContactId.assume(UUID.randomUUID())
      Db.connect(xa)(Contacts.create(Contact(
        id,
        b.kind,
        b.name,
        b.email,
        b.currency.getOrElse(posting.baseCurrency),
        None,
        active = true,
        now
      )))
    }

  /** The contact that stands for one of our users, with an id derived from the user's, created on first use. */
  def contactForUser(kind: ContactKind, userId: UserId, name: Title, email: Option[Email], currency: CurrencyCode): UIO[Contact] = {
    val id = ContactId.assume(UUID.nameUUIDFromBytes(s"moneystack.user.${kind.key}.${userId.value}".getBytes(UTF_8)))
    Clock.instant.flatMap(now =>
      Db.connect(xa)(Contacts.ensure(Contact(id, kind, name, email, currency, Some(userId), active = true, now)))
    )
  }

  def setContactActive(id: ContactId, active: Boolean): UIO[Option[Contact]] = Db.connect(xa)(Contacts.setActive(id, active))

  def taxRates: UIO[List[TaxRate]] = Db.connect(xa)(TaxRates.list)

  /** A code taken, also by a request at the same moment, is `DuplicateCode`. */
  def createTaxRate(b: NewTaxRate): IO[LedgerError, TaxRate] =
    Clock.instant.flatMap { now =>
      val id = TaxRateId.assume(UUID.randomUUID())
      Db.connect(xa)(TaxRates.create(TaxRate(id, b.code, b.name, b.rateBps, active = true, now)))
        .someOrFail(LedgerError.DuplicateCode("tax rate", b.code.value))
    }

  def setTaxRateActive(id: TaxRateId, active: Boolean): UIO[Option[TaxRate]] = Db.connect(xa)(TaxRates.setActive(id, active))

  def items: UIO[List[Item]] = Db.connect(xa)(Items.list)

  def createItem(b: NewItem): IO[LedgerError, Item] =
    Clock.instant.flatMap { now =>
      Db.transactE(xa) {
        val chart     = posting.chart
        val inventory = b.kind == ItemKind.Inventory
        val duplicate = LedgerError.DuplicateCode("item", b.sku.value)

        def account(id: AccountId, expected: String)(ok: AccountType => Boolean): R[AccountId] =
          chart.get(id) match {
            case None                          => Left(LedgerError.UnknownAccount(id))
            case Some(a) if !ok(a.accountType) => Left(LedgerError.WrongAccountType(a.code, expected))
            case Some(_)                       => Right(id)
          }

        for {
          income  <- account(b.incomeAccountId.getOrElse(SystemAccounts.Sales.id), "income")(_.root == RootType.Income)
          expense <- account(
            b.expenseAccountId.getOrElse(if (inventory) SystemAccounts.CostOfGoodsSold.id else SystemAccounts.GeneralExpenses.id),
            if (inventory) "cost of sales or expense" else "expense or asset"
          )(t => t.root == RootType.Expense || (!inventory && t.root == RootType.Asset))
          stock <-
            if (inventory)
              account(b.inventoryAccountId.getOrElse(SystemAccounts.Inventory.id), "inventory")(_ == AccountType.Inventory).map(Some(_))
            else Right(None)
          item <- Items.create(Item(
            ItemId.assume(UUID.randomUUID()),
            b.sku,
            b.name,
            b.kind,
            b.sellPriceMinor,
            b.costPriceMinor,
            income,
            expense,
            stock,
            active = true,
            now
          )).toRight(duplicate)
        } yield item
      }
    }

  def setItemActive(id: ItemId, active: Boolean): UIO[Option[Item]] = Db.connect(xa)(Items.setActive(id, active))
}

object CatalogService {

  export CatalogApi.*
}
