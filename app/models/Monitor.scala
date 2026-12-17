package models

import akka.actor.ActorSystem
import org.joda.time.DateTime
import org.stingray.contester.dbmodel.{Contest, Disqualified, DisqualifiedDisplay, NotRated, SlickModel, Team}
import slick.basic.DatabaseConfig
import slick.jdbc.{JdbcBackend, JdbcProfile}

import scala.concurrent.{ExecutionContext, Future}

/**
  * One team's result on one problem. `best`: the most points of the team's finished, compiled submits whose points
  * are set (None when there is none); `attempts`: all the team's submits for the problem, in flight ones included;
  * `full`: best is the problem's maximum, and that maximum is above 0.
  */
case class PointsCell(best: Option[Double], attempts: Int, full: Boolean, pending: Int = 0) {
  def finishedAttempts: Int = (attempts - pending).max(0)
}

object PointsCell {
  val empty: PointsCell = PointsCell(None, 0, full = false)
}

object PointsScorer {
  /**
    * The cell of one team's submits for one problem. A submit's points are those of its current testing: a rejudge
    * writes new points into the same submits row (old and new are never added), and while a testing is in flight
    * the points are NULL, so such a submit counts as an attempt but not for the best.
    */
  def cell(submits: Seq[Submit], maxPoints: Double): PointsCell = {
    val scored = submits.filter(s => s.finished && s.compiled).flatMap(_.points)
    val best = if (scored.isEmpty) None else Some(scored.max)
    val inFlight = submits.count(s => !s.finished || (s.compiled && s.points.isEmpty))
    PointsCell(best, submits.size, full = maxPoints > 0 && best.contains(maxPoints), pending = inFlight)
  }
}

/** A team and its cells, one per problem in the board's problem order. */
case class TeamRow(team: Team, cells: Seq[PointsCell])

/** A row of the board as shown: the place (None for an unrated team), the team, its cells and total. */
case class RankedRow(place: Option[Int], team: Team, cells: Seq[PointsCell], total: Double)

object Board {
  /** The sum of the cells' best (a cell without one counts 0), added exactly so that equal totals compare equal. */
  def total(cells: Seq[PointsCell]): Double =
    cells.flatMap(_.best).map(BigDecimal(_)).sum.toDouble

  /**
    * Ranked by total descending; equal totals share a place and the next place skips (1, 1, 3); equal totals are
    * ordered by team number. Not rated teams follow the ranked ones, ordered the same way, with no place and without
    * affecting anyone's place. Disqualified teams never get a place and are hidden, appended at the bottom, or placed
    * at their score position without shifting rated places according to `dqDisplay`.
    */
  def rank(rows: Seq[TeamRow], dqDisplay: DisqualifiedDisplay = DisqualifiedDisplay.Hidden): Seq[RankedRow] = {
    val withTotals = rows.map(r => RankedRow(None, r.team, r.cells, total(r.cells)))
    val rated = withTotals.filter(_.team.unrated.isEmpty).sortBy(r => (-r.total, r.team.number))
    val notRated = withTotals.filter(_.team.unrated.contains(NotRated)).sortBy(r => (-r.total, r.team.number))
    val disqualified = withTotals.filter(_.team.unrated.contains(Disqualified)).sortBy(r => (-r.total, r.team.number))
    val placed = rated.zipWithIndex.foldLeft(Vector.empty[RankedRow]) { case (acc, (r, i)) =>
      val place = acc.lastOption.filter(_.total == r.total).flatMap(_.place).getOrElse(i + 1)
      acc :+ r.copy(place = Some(place))
    }
    dqDisplay match {
      case DisqualifiedDisplay.Hidden => placed ++ notRated
      case DisqualifiedDisplay.Bottom => placed ++ notRated ++ disqualified
      case DisqualifiedDisplay.InPlace =>
        (placed ++ disqualified).sortBy(r => (-r.total, if (r.team.disqualified) 1 else 0, r.team.number)) ++ notRated
    }
  }
}

/** A problem column of the board. */
case class ProblemColumn(id: String, name: String, maxPoints: Double)

/** The points board of a round: its problems and its ranked rows. */
case class MonitorPoints(problems: Seq[ProblemColumn], rows: Seq[RankedRow])

object MonitorPoints {
  /** The board from the round's problems, participants and submits; submits of other teams are ignored. */
  def build(problems: Seq[ProblemColumn], teams: Seq[Team], submits: Seq[Submit],
            dqDisplay: DisqualifiedDisplay = DisqualifiedDisplay.Hidden): MonitorPoints = {
    val byTeamProblem = submits.groupBy(s => (s.submitId.teamId, s.submitId.problem.id))
    val rows = teams.map { t =>
      TeamRow(t, problems.map(p => PointsScorer.cell(byTeamProblem.getOrElse((t.participantId, p.id), Nil), p.maxPoints)))
    }
    MonitorPoints(problems, Board.rank(rows, dqDisplay))
  }

  /** What a participant sees before the round starts: active participants per `dqDisplay`, no problems or scores. */
  def teamsOnly(board: MonitorPoints, dqDisplay: DisqualifiedDisplay = DisqualifiedDisplay.Hidden): MonitorPoints =
    MonitorPoints(Nil, Board.rank(board.rows.map(r => TeamRow(r.team, Nil)), dqDisplay))

  /** Loads the board of a round from the database: three queries, problems ordered by id. */
  def load(db: JdbcBackend#DatabaseDef, roundId: Int,
           dqDisplay: DisqualifiedDisplay = DisqualifiedDisplay.Hidden)(implicit ec: ExecutionContext): Future[MonitorPoints] = {
    import org.stingray.contester.dbmodel.MyPostgresProfile.api._
    val problems = db.run(SlickModel.problems.filter(_.contestID === roundId).sortBy(_.id).result)
      .map(_.map(p => ProblemColumn(p.id, p.name, p.maxPoints)))
    val teams = Rounds.teamsOfRound(db, roundId)
    val submits = db.run(Submits.getContestSubmits(roundId)).map(_.map(Submits.upliftSub))
    for {
      p <- problems
      t <- teams
      s <- submits
    } yield build(p, t, s, dqDisplay)
  }
}

/** Who looks at a scoreboard. */
sealed trait Viewer
case object AdminViewer extends Viewer
case class TeamViewer(participantId: Int, roundId: Int) extends Viewer
case object Anonymous extends Viewer

object Visibility {
  /** A round has started once it is finished or its start has come (starts_at inclusive). */
  def isStarted(round: Contest, now: DateTime): Boolean = round.isFinished || !now.isBefore(round.startTime)

  /** A round is over once it is finished or its end has come (ends_at inclusive). */
  def isOver(round: Contest, now: DateTime): Boolean = round.isFinished || !now.isBefore(round.endTime)

  /** Admins always see the board; logged-in participants see their own round's board; public boards live in teacher-web. */
  def canSeeBoard(round: Contest, viewer: Viewer, now: DateTime): Boolean = viewer match {
    case AdminViewer => true
    case TeamViewer(_, roundId) => round.id == roundId
    case Anonymous => false
  }
}

/** Where the monitor pages read rounds and boards from; functions so that the controllers can be tested without a DB. */
case class BoardSource(round: Int => Future[Option[Contest]], board: (Int, DisqualifiedDisplay) => Future[MonitorPoints])

object BoardSource {
  /** Rounds as currently stored (so is_finished is never stale) and boards rendered on demand. */
  def fromDb(db: JdbcBackend#DatabaseDef)(implicit ec: ExecutionContext): BoardSource =
    BoardSource(id => Rounds.currentRound(db, id), (id, dq) => MonitorPoints.load(db, id, dq))
}

/** The boards of the monitor pages, rendered on demand from the database. */
class Monitor(dbConfig: DatabaseConfig[JdbcProfile], system: ActorSystem) {
  val source: BoardSource = BoardSource.fromDb(dbConfig.db)(system.dispatcher)
}
