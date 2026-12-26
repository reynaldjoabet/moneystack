package moneystack.accounting.api

import moneystack.domain.*
import moneystack.accounting.domain.*

/** The request and response shapes of bank feeds: rules, imported transactions and the import report, shared by the cats and ZIO apps. */
object BankingApi {

  final case class NewRule(
      name: Title,
      priority: Option[Int],
      applyTo: RuleApplyTo,
      conjunction: Conjunction,
      conditions: List[RuleCondition],
      accountId: AccountId,
      contactId: Option[ContactId],
      autoCategorize: Boolean
  )

  final case class NewTransaction(date: java.time.LocalDate, description: Title, amountMinor: Long, externalId: Option[String])

  /** `failed` lists auto-categorisations that a rule matched but posting rejected (e.g. a locked period). */
  final case class ImportResult(imported: Int, duplicates: Int, matched: Int, categorized: Int, failed: List[(BankTransactionId, String)])
}
