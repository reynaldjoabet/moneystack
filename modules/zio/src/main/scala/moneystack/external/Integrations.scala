package moneystack.external

import moneystack.domain.*
import moneystack.platform.LogContext

import zio.*

/** Salesforce CRM: contacts, subscription changes and payments are mirrored there. */
trait Crm {
  def upsertContact(userId: UserId, email: Email, displayName: DisplayName): Task[Unit]
  def recordSubscriptionChange(userId: UserId, sub: Subscription): Task[Unit]
  def recordPayment(userId: UserId, payment: Payment): Task[Unit]
}

object SandboxCrm extends Crm {
  def upsertContact(userId: UserId, email: Email, displayName: DisplayName): Task[Unit] = ZIO.unit
  def recordSubscriptionChange(userId: UserId, sub: Subscription): Task[Unit]           = ZIO.unit
  def recordPayment(userId: UserId, payment: Payment): Task[Unit]                       = ZIO.unit

  val layer: ULayer[Crm] = ZLayer.succeed(SandboxCrm)
}

/** The general ledger, where a captured payment is booked as revenue. */
trait Accounting {

  /** Books `payment` once; posting it again changes nothing. */
  def postRevenue(userId: UserId, payment: Payment): Task[Unit]
}

/** Telegram bot messages to the chats investors linked. */
trait Telegram {
  def sendMessage(chatId: TelegramChatId, text: String): Task[Unit]
}

/** Native push notifications. */
trait Push {
  def send(userId: UserId, title: Title, body: Body): Task[Unit]
}

/**
 * Keeps Telegram messages and pushes in memory instead of sending them, for development and tests, which read them
 * from `telegram` and `pushes`. Unlike the cats app's sandboxes it doesn't log the text, only who it was for.
 */
final class SandboxNotifications(telegramRef: Ref[List[SandboxNotifications.Message]], pushRef: Ref[List[SandboxNotifications.Pushed]])
    extends Telegram
    with Push {

  import SandboxNotifications.*

  def sendMessage(chatId: TelegramChatId, text: String): Task[Unit] =
    telegramRef.update(Message(chatId, text) :: _.take(Kept - 1)) *>
      (ZIO.logInfo("Telegram message kept in the sandbox, not sent") @@ LogContext.kv("chatId" -> chatId.value))

  def send(userId: UserId, title: Title, body: Body): Task[Unit] =
    pushRef.update(Pushed(userId, title, body) :: _.take(Kept - 1)) *>
      (ZIO.logInfo("Push kept in the sandbox, not sent") @@ LogContext.kv("userId" -> userId.value))

  /** Newest first. */
  def telegram: UIO[List[Message]] = telegramRef.get

  /** Newest first. */
  def pushes: UIO[List[Pushed]] = pushRef.get
}

object SandboxNotifications {

  final case class Message(chatId: TelegramChatId, text: String)
  final case class Pushed(userId: UserId, title: Title, body: Body)

  /** Only the newest are kept, so a long-running development server doesn't grow. */
  inline val Kept = 500

  /** As `Telegram` and `Push` for the app, and as itself for tests. */
  val layer: ULayer[Telegram & Push & SandboxNotifications] =
    ZLayer.fromZIOEnvironment(
      (Ref.make(List.empty[Message]) <*> Ref.make(List.empty[Pushed])).map { (t, p) =>
        val sandbox = SandboxNotifications(t, p)
        ZEnvironment[Telegram, Push, SandboxNotifications](sandbox, sandbox, sandbox)
      }
    )
}
