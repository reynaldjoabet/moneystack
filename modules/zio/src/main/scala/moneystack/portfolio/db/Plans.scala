package moneystack.portfolio.db

import moneystack.domain.*
import moneystack.portfolio.domain.*
import moneystack.portfolio.db.Codecs.{given, *}
import moneystack.platform.Db

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

/** Allocation targets, contribution limits and goals, per owner. */
final class Plans(xa: TransactorZIO) {

  /** Replaces the owner's targets under one taxonomy. */
  def setTargets(owner: UserId, taxonomy: Taxonomy, ts: List[AllocationTarget]): UIO[Unit] =
    Db.transact(xa) {
      val _ = sql"DELETE FROM portfolio.allocation_targets WHERE owner_id = $owner AND taxonomy = $taxonomy".update.run()
      val _ = batchUpdate(ts)(t =>
        sql"INSERT INTO portfolio.allocation_targets (id, owner_id, taxonomy, category, weight_bps) VALUES ($t)".update
      )
    }

  def targets(owner: UserId, taxonomy: Taxonomy): UIO[List[AllocationTarget]] =
    Db.connect(xa)(
      sql"""SELECT id, owner_id, taxonomy, category, weight_bps FROM portfolio.allocation_targets
            WHERE owner_id = $owner AND taxonomy = $taxonomy ORDER BY category""".query[AllocationTarget].run().toList
    )

  private val LimitCols = SqlLiteral("id, owner_id, name, contribution_year, limit_amount, currency, start_date, end_date")

  def createLimit(l: ContributionLimit): UIO[ContributionLimit] =
    Db.transact(xa) {
      val row = LimitRow.of(l)
      val _   = sql"INSERT INTO portfolio.contribution_limits ($LimitCols) VALUES ($row)".update.run()
      val _   = batchUpdate(l.accountIds)(a =>
        sql"INSERT INTO portfolio.contribution_limit_accounts (limit_id, account_id) VALUES (${l.id}, $a)".update
      )
      l
    }

  def limits(owner: UserId): UIO[List[ContributionLimit]] =
    Db.transact(xa) {
      val ls = sql"""SELECT $LimitCols FROM portfolio.contribution_limits WHERE owner_id = $owner
                           ORDER BY contribution_year DESC, name""".query[LimitRow].run()
      val accounts = sql"""SELECT la.limit_id, la.account_id FROM portfolio.contribution_limit_accounts la
                           JOIN portfolio.contribution_limits l ON l.id = la.limit_id WHERE l.owner_id = $owner
                           ORDER BY la.account_id""".query[(LimitId, InvestmentAccountId)].run()
      val byLimit = accounts.groupMap(_._1)(_._2)
      ls.map(l => l.toLimit(byLimit.getOrElse(l.id, Vector.empty).toList)).toList
    }

  def deleteLimit(owner: UserId, id: LimitId): UIO[Boolean] =
    Db.connect(xa)(sql"DELETE FROM portfolio.contribution_limits WHERE id = $id AND owner_id = $owner".update.run() > 0)

  private val GoalCols =
    SqlLiteral("id, owner_id, name, target_amount, currency, target_date, monthly_contribution, expected_return, created_at")

  def createGoal(g: Goal): UIO[Goal] =
    Db.transact(xa) {
      val row = GoalRow.of(g)
      val _   = sql"INSERT INTO portfolio.goals ($GoalCols) VALUES ($row)".update.run()
      val _   = batchUpdate(g.funding)(f =>
        sql"INSERT INTO portfolio.goal_funding (goal_id, account_id, share_bps) VALUES (${g.id}, ${f.accountId}, ${f.shareBps})".update
      )
      g
    }

  def goals(owner: UserId): UIO[List[Goal]] =
    Db.transact(xa) {
      val gs      = sql"SELECT $GoalCols FROM portfolio.goals WHERE owner_id = $owner ORDER BY created_at".query[GoalRow].run()
      val funding = sql"""SELECT f.goal_id, f.account_id, f.share_bps FROM portfolio.goal_funding f
                          JOIN portfolio.goals g ON g.id = f.goal_id WHERE g.owner_id = $owner
                          ORDER BY f.account_id""".query[(GoalId, InvestmentAccountId, Bps)].run()
      val byGoal = funding.groupMap(_._1)((_, account, share) => GoalFunding(account, share))
      gs.map(g => g.toGoal(byGoal.getOrElse(g.id, Vector.empty).toList)).toList
    }

  def deleteGoal(owner: UserId, id: GoalId): UIO[Boolean] =
    Db.connect(xa)(sql"DELETE FROM portfolio.goals WHERE id = $id AND owner_id = $owner".update.run() > 0)
}

object Plans {
  val layer: URLayer[TransactorZIO, Plans] = ZLayer.derive[Plans]
}
