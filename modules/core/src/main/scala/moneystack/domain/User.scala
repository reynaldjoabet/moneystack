package moneystack.domain

import java.time.Instant

/** An account; shared by the cats and ZIO apps. */
final case class User(
    id: UserId,
    email: Email,
    passwordHash: PasswordHash,
    displayName: DisplayName,
    role: Role,
    locale: Locale,
    telegramChatId: Option[TelegramChatId],
    createdAt: Instant,
    /** Tokens issued at an older version are refused; see `Users.revokeTokens`. */
    tokenVersion: Int = 0
)
