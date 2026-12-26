package moneystack.accounting.db

import moneystack.accounting.domain.*
import moneystack.accounting.db.Codecs.{given, *}
import moneystack.platform.Db

import com.augustnagro.magnum.*

/** Bank feed transactions and the rules that categorise them. */
object Banking {

  private val RuleCols =
    SqlLiteral("id, name, priority, apply_to, conjunction, account_id, contact_id, auto_categorize, active, created_at")

  def createRule(r: BankRule)(using DbTx): BankRule = {
    val row = RuleRow.of(r)
    val _   = sql"INSERT INTO bank_rules ($RuleCols) VALUES ($row)".update.run()
    val _   = batchUpdate(r.conditions.zipWithIndex)((c, i) =>
      sql"""INSERT INTO bank_rule_conditions (rule_id, position, field, operator, value)
            VALUES (${r.id}, ${i + 1}, $c)""".update
    )
    r
  }

  def rules(using DbCon): List[BankRule] = {
    val rs = sql"SELECT $RuleCols FROM bank_rules ORDER BY priority, created_at".query[RuleRow].run()
    val cs = sql"SELECT rule_id, field, operator, value FROM bank_rule_conditions ORDER BY rule_id, position"
      .query[(BankRuleId, RuleCondition)].run()
    val byRule = cs.groupMap(_._1)(_._2)
    rs.map(r => r.toRule(byRule.getOrElse(r.id, Vector.empty).toList)).toList
  }

  def setRuleActive(id: BankRuleId, active: Boolean)(using DbCon): Boolean =
    sql"UPDATE bank_rules SET active = $active WHERE id = $id".update.run() > 0

  private val TxCols = SqlLiteral(
    """id, account_id, tx_date, description, amount_minor, external_id, status, rule_id,
       category_account_id, contact_id, entry_id, posting_id, created_at"""
  )

  /**
   * Inserts each transaction unless `(accountId, externalId)` was already imported, in one batch, and answers the new
   * ones. Their ids are new, so reading them back by id finds exactly the inserted ones.
   */
  def insertTransactions(txs: List[BankTransaction])(using DbTx): List[BankTransaction] =
    if (txs.isEmpty) Nil
    else {
      val _ = batchUpdate(txs)(tx =>
        sql"INSERT INTO bank_transactions ($TxCols) VALUES ($tx) ON CONFLICT (account_id, external_id) DO NOTHING".update
      )
      val ids = txs.map(_.id)
      sql"SELECT $TxCols FROM bank_transactions WHERE id = ANY($ids) ORDER BY tx_date, created_at, id".query[BankTransaction].run().toList
    }

  def transactions(account: Option[AccountId], status: Option[BankTxStatus], limit: Int)(using DbCon): List[BankTransaction] = {
    val byAccount: Frag = account.fold(sql"")(a => sql"AND account_id = $a")
    val byStatus: Frag  = status.fold(sql"")(s => sql"AND status = $s")
    sql"""SELECT $TxCols FROM bank_transactions WHERE true $byAccount $byStatus
          ORDER BY tx_date DESC, created_at DESC LIMIT $limit""".query[BankTransaction].run().toList
  }

  def findForUpdate(id: BankTransactionId)(using DbTx): Option[BankTransaction] =
    sql"SELECT $TxCols FROM bank_transactions WHERE id = $id FOR NO KEY UPDATE".query[BankTransaction].run().headOption

  def update(tx: BankTransaction)(using DbTx): Unit =
    Db.expectOne(
      sql"""UPDATE bank_transactions
            SET status = ${tx.status}, rule_id = ${tx.ruleId}, category_account_id = ${tx.categoryAccountId},
                contact_id = ${tx.contactId}, entry_id = ${tx.entryId}, posting_id = ${tx.postingId}
            WHERE id = ${tx.id}""".update.run()
    )

  def setRule(id: BankTransactionId, rule: Option[BankRuleId])(using DbCon): Unit =
    Db.expectOne(sql"UPDATE bank_transactions SET rule_id = $rule WHERE id = $id".update.run())
}
