package moneystack.accounting.service

import moneystack.domain.*
import moneystack.accounting.api.{TradeApi, WorkflowApi}
import moneystack.accounting.domain.*
import moneystack.accounting.db.{Contacts, Documents, Office}
import moneystack.platform.Db

import cats.syntax.all.*
import com.augustnagro.magnum.DbCon
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

import java.time.LocalDate
import java.time.temporal.ChronoUnit
import java.util.UUID

import Steps.*

/** Document drafts, history events and recurring documents. */
final class WorkflowService(xa: TransactorZIO, trade: TradeService) {

  import WorkflowService.*

  private def checkContact(kind: DocumentKind, id: ContactId)(using DbCon): R[Unit] =
    Contacts.find(id) match {
      case None                                  => Left(LedgerError.UnknownContact(id))
      case Some(c) if c.kind != kind.contactKind => Left(LedgerError.ContactKindMismatch(id, kind.contactKind.key))
      case Some(_)                               => unit
    }

  private def view(d: Draft): R[DraftView] = Payload.read(d.payload).map(DraftView(d, _))

  def saveDraft(kind: DocumentKind, id: Option[DraftId], b: TradeApi.NewDocument, by: UserId): IO[LedgerError, DraftView] =
    Clock.instant.flatMap { now =>
      Db.transactE(xa) {
        for {
          _        <- checkContact(kind, b.contactId)
          existing <- id.traverse(i => Office.findDraft(i).toRight(LedgerError.DraftNotFound(i)))
          _        <- check(existing.forall(_.kind == kind), LedgerError.InvalidDraft("a draft can't change between invoice and bill"))
          saved = Office.saveDraft(Draft(
            existing.fold(DraftId.assume(UUID.randomUUID()))(_.id),
            kind,
            b.contactId,
            Payload.write(b),
            existing.fold(by)(_.createdBy),
            existing.fold(now)(_.createdAt),
            now
          ))
        } yield DraftView(saved, b)
      }
    }

  /** Drafts whose stored request can't be read any more are left out. */
  def drafts(kind: DocumentKind): UIO[List[DraftView]] = Db.connect(xa)(Office.drafts(kind)).map(_.flatMap(d => view(d).toOption))

  def deleteDraft(id: DraftId): IO[LedgerError, Unit] =
    Db.connect(xa)(Office.deleteDraft(id)).filterOrFail(identity)(LedgerError.DraftNotFound(id)).unit

  /** Issues the draft and deletes it, together. */
  def issueDraft(id: DraftId, by: UserId): IO[LedgerError, DocumentDetails] =
    Clock.instant.flatMap { now =>
      Db.transactE(xa) {
        for {
          d      <- Office.findDraft(id).toRight(LedgerError.DraftNotFound(id))
          body   <- Payload.read(d.payload)
          issued <- trade.createDocumentIn(d.kind, body, by, now)
          _ = Office.deleteDraft(id)
        } yield issued
      }
    }

  private def event(document: DocumentId, kind: DocumentEventKind, note: Option[Body], by: UserId): IO[LedgerError, DocumentEvent] =
    Clock.instant.flatMap { now =>
      Db.transactE(xa) {
        for {
          doc <- Documents.find(document).toRight(LedgerError.DocumentNotFound(document))
          _   <- doc.voidedOn.fold(unit)(on => Left(LedgerError.AlreadyVoided(on)))
          e = DocumentEvent(document, kind, note, Some(by), now)
          _ = Office.addEvent(e)
        } yield e
      }
    }

  def markSent(document: DocumentId, note: Option[Body], by: UserId): IO[LedgerError, DocumentEvent] =
    event(document, DocumentEventKind.Sent, note, by)

  def remind(document: DocumentId, note: Option[Body], by: UserId): IO[LedgerError, DocumentEvent] =
    event(document, DocumentEventKind.Reminder, note, by)

  def history(document: DocumentId): IO[LedgerError, List[DocumentEvent]] =
    Db.transactE(xa)(Documents.find(document).toRight(LedgerError.DocumentNotFound(document)).map(_ => Office.events(document)))

  private def recurringView(r: Recurring): Option[RecurringView] =
    Payload.read(r.payload).toOption.map(RecurringView(r, _, Option.when(r.active)(r.due(r.nextIndex)).flatten))

  def createRecurring(kind: DocumentKind, b: NewRecurring, by: UserId): IO[LedgerError, RecurringView] =
    Clock.instant.flatMap { now =>
      Db.transactE(xa) {
        for {
          _ <- checkContact(kind, b.document.contactId)
          _ <- check(b.interval.forall(i => i >= 1 && i <= 366), LedgerError.InvalidDraft("interval must be 1-366"))
          _ <- check(b.maxOccurrences.forall(_ > 0), LedgerError.InvalidDraft("max occurrences must be positive"))
          _ <- check(b.endDate.forall(!_.isBefore(b.document.date)), LedgerError.InvalidDraft("the end date is before the first issue"))
          _ <- check(b.document.lines.nonEmpty, LedgerError.NoLines)
          r = Office.createRecurring(Recurring(
            RecurringId.assume(UUID.randomUUID()),
            kind,
            b.document.contactId,
            Payload.write(b.document),
            b.every,
            b.interval.getOrElse(1),
            b.document.date,
            b.endDate,
            b.maxOccurrences,
            0,
            active = true,
            by,
            now
          ))
        } yield RecurringView(r, b.document, r.due(0))
      }
    }

  def recurring: UIO[List[RecurringView]] = Db.connect(xa)(Office.recurring).map(_.flatMap(recurringView))

  def setRecurringActive(id: RecurringId, active: Boolean): UIO[Option[RecurringView]] =
    Db.connect(xa)(Office.setRecurringActive(id, active)).map(_.flatMap(recurringView))

  /**
   * Issues every occurrence due on or before `asOf`, each in a transaction of its own that locks the template, issues
   * the document and moves the template on. A run at the same time waits for the lock and then finds the occurrence
   * done, so none is issued twice. A template stops at its first failure, so no occurrence is skipped.
   */
  def runRecurring(asOf: LocalDate, by: UserId): UIO[RunReport] =
    Db.connect(xa)(Office.recurring).flatMap { all =>
      ZIO.foldLeft(all.filter(_.active))(RunReport(Nil, Nil)) { (report, r) =>
        Payload.read(r.payload) match {
          case Left(err)       => ZIO.succeed(report.copy(failed = report.failed :+ (r.id -> err.toString)))
          case Right(template) =>
            val terms = template.dueDate.map(d => ChronoUnit.DAYS.between(template.date, d))

            /** The next occurrence, issued; `None` when nothing more is due. */
            val issueNext: IO[LedgerError, Option[DocumentId]] =
              Clock.instant.flatMap { now =>
                Db.transactE(xa) {
                  Office.nextIndexForUpdate(r.id).flatMap(n => r.due(n).filter(!_.isAfter(asOf)).map(n -> _)) match {
                    case None            => Right(None)
                    case Some((n, date)) =>
                      trade.createDocumentIn(r.kind, template.copy(date = date, dueDate = terms.map(date.plusDays)), by, now).map { doc =>
                        Office.recordRun(r.id, n, doc.document.id)
                        Some(doc.document.id)
                      }
                  }
                }
              }

            def loop(acc: RunReport): UIO[RunReport] =
              issueNext.foldZIO(
                err => ZIO.succeed(acc.copy(failed = acc.failed :+ (r.id -> err.toString))),
                {
                  case None     => ZIO.succeed(acc)
                  case Some(id) => loop(acc.copy(issued = acc.issued :+ id))
                }
              )

            loop(report)
        }
      }
    }
}

object WorkflowService {

  export WorkflowApi.*
}
