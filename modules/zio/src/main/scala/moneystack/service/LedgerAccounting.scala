package moneystack.service

import moneystack.accounting.AccountingModule
import moneystack.accounting.domain.{ContactKind, JournalLine, JournalRef, JournalSource, Side}
import moneystack.accounting.service.LedgerService
import moneystack.accounting.service.LedgerService.SystemAccounts
import moneystack.db.Users
import moneystack.domain.*
import moneystack.external.Accounting

import zio.*

import java.time.{LocalDate, ZoneOffset}

/**
 * [[Accounting]] backed by the accounting module. Each paying user gets a customer contact; a captured payment posts
 * payment clearing against subscription or course revenue, once per payment.
 */
final class LedgerAccounting(users: Users, books: AccountingModule) extends Accounting {

  def postRevenue(userId: UserId, payment: Payment): Task[Unit] =
    ZIO.when(payment.status == PaymentStatus.Captured) {
      for {
        user    <- users.find(userId).someOrFail(new IllegalStateException(s"unknown user ${userId.value}"))
        contact <- books.catalog.contactForUser(
          ContactKind.Customer,
          userId,
          Title.assume(user.displayName.value),
          Some(user.email),
          payment.currency
        )
        revenue = if (payment.courseId.isDefined) SystemAccounts.CourseRevenue else SystemAccounts.SubscriptionRevenue
        draft   = LedgerService.Draft(
          date = LocalDate.ofInstant(payment.createdAt, ZoneOffset.UTC),
          reference = JournalRef.option(payment.cloudpaymentsRef.take(64)),
          memo = None,
          currency = payment.currency,
          exchangeRate = None,
          lines = List(
            JournalLine(SystemAccounts.PaymentClearing.id, Side.Debit, payment.amountMinor, Some(contact.id)),
            JournalLine(revenue.id, Side.Credit, payment.amountMinor, Some(contact.id))
          )
        )
        _ <- books.ledger.postAutomated(draft, JournalSource.Payment, payment.id.value)
          .mapError(err => new IllegalStateException(s"ledger rejected payment ${payment.id.value}: $err"))
      } yield ()
    }.unit
}

object LedgerAccounting {

  val layer: URLayer[Users & AccountingModule, Accounting] = ZLayer.derive[LedgerAccounting]
}
