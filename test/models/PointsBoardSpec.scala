package models

import org.joda.time.DateTime
import org.scalatest.funsuite.AnyFunSuite
import org.stingray.contester.dbmodel.{Disqualified, DisqualifiedDisplay, NotRated, Team}

/** The points cell of one team and problem, and the ranking of the board's rows. */
class PointsBoardSpec extends AnyFunSuite {
  private val t0 = new DateTime(2030, 1, 1, 12, 0)

  private def submit(id: Int, points: Option[Double], finished: Boolean = true, compiled: Boolean = true,
                     team: Int = 1, problem: String = "A", seconds: Int = 0): Submit =
    Submit(SubmitId(id, Arrived(t0.plusSeconds(seconds), seconds), team, 7, RatedProblem(problem, 30), "cpp"),
      finished, compiled, 0, 0, None, points, 20)

  test("an empty cell: no submits, no best, not full") {
    assert(PointsScorer.cell(Nil, 20) == PointsCell(None, 0, full = false))
  }

  test("best is the maximum over finished, compiled submits with points, not their sum") {
    val c = PointsScorer.cell(Seq(submit(1, Some(5)), submit(2, Some(12.5)), submit(3, Some(7))), 20)
    assert(c == PointsCell(Some(12.5), 3, full = false))
  }

  test("a rejudge replaces the same row's points: only the current value counts") {
    val before = submit(1, Some(18))
    val after = before.copy(points = Some(4)) // the same submits row after a new testing
    assert(PointsScorer.cell(Seq(before), 20).best == Some(18))
    assert(PointsScorer.cell(Seq(after), 20) == PointsCell(Some(4), 1, full = false))
  }

  test("a submit with NULL points (testing in flight or being retested) is ignored for best but counts as an attempt") {
    val inFlight = submit(2, None, finished = false)
    val finishedNull = submit(3, None) // finished and compiled, points not yet written
    val compileError = submit(4, None, finished = true, compiled = false)
    assert(PointsScorer.cell(Seq(submit(1, Some(6)), inFlight, finishedNull), 20) == PointsCell(Some(6), 3, full = false, pending = 2))
    assert(PointsScorer.cell(Seq(inFlight), 20) == PointsCell(None, 1, full = false, pending = 1))
    assert(PointsScorer.cell(Seq(compileError), 20) == PointsCell(None, 1, full = false, pending = 0))
    assert(PointsScorer.cell(Seq(compileError), 20).finishedAttempts == 1)
  }

  test("unfinished or not compiled submits never give the best, even if they carry points") {
    assert(PointsScorer.cell(Seq(submit(1, Some(9), finished = false)), 20).best.isEmpty)
    assert(PointsScorer.cell(Seq(submit(1, Some(9), compiled = false)), 20).best.isEmpty)
  }

  test("full exactly at max_points, never for a problem worth 0") {
    assert(PointsScorer.cell(Seq(submit(1, Some(20))), 20).full)
    assert(!PointsScorer.cell(Seq(submit(1, Some(19.99))), 20).full)
    assert(!PointsScorer.cell(Seq(submit(1, Some(0))), 0).full)
    assert(PointsScorer.cell(Seq(submit(1, Some(0))), 0).best == Some(0))
  }

  private def team(n: Int, unrated: Option[org.stingray.contester.dbmodel.Unrated] = None) =
    Team(100 + n, n, s"T$n", "School", "City", unrated)

  private def cell(p: Double) = PointsCell(Some(p), 1, full = false)
  private val none = PointsCell(None, 0, full = false)

  private def row(n: Int, cells: Seq[PointsCell], unrated: Option[org.stingray.contester.dbmodel.Unrated] = None) =
    TeamRow(team(n, unrated), cells)

  test("total is the sum of the cells' best; a cell without best counts 0") {
    assert(Board.total(Seq(cell(20), none, cell(12.5))) == 32.5)
    assert(Board.total(Seq(cell(0.1), cell(0.2))) == 0.3)
    assert(Board.total(Nil) == 0)
  }

  test("ranked by total descending; equal totals share a place and the next place skips") {
    val ranked = Board.rank(Seq(
      row(3, Seq(cell(30), none)),
      row(2, Seq(cell(25), cell(25))),
      row(1, Seq(cell(50), none))))
    assert(ranked.map(r => (r.place, r.team.number, r.total)) ==
      Seq((Some(1), 1, 50.0), (Some(1), 2, 50.0), (Some(3), 3, 30.0)))
    assert(ranked.head.cells == Seq(cell(50), none))
  }

  test("within equal totals the order is by team number ascending") {
    val ranked = Board.rank(Seq(row(9, Seq(cell(10))), row(4, Seq(cell(10))), row(6, Seq(cell(10))), row(1, Seq(cell(11)))))
    assert(ranked.map(r => (r.place, r.team.number)) == Seq((Some(1), 1), (Some(2), 4), (Some(2), 6), (Some(2), 9)))
  }

  test("NotRated rows come after the ranked ones without a place and do not move anyone's place") {
    val ranked = Board.rank(Seq(
      row(1, Seq(cell(10))),
      row(2, Seq(cell(99)), Some(NotRated)),
      row(3, Seq(cell(20))),
      row(4, Seq(cell(5)), Some(NotRated))))
    assert(ranked.map(r => (r.place, r.team.number)) == Seq((Some(1), 3), (Some(2), 1), (None, 2), (None, 4)))
  }

  test("Disqualified rows are dropped under Hidden") {
    val ranked = Board.rank(Seq(row(1, Seq(cell(10))), row(2, Seq(cell(99)), Some(Disqualified))))
    assert(ranked.map(_.team.number) == Seq(1))
    assert(ranked.head.place == Some(1))
  }

  test("DisqualifiedDisplay.Bottom puts disqualified after NotRated without places and without shifting rated places") {
    val rows = Seq(
      row(1, Seq(cell(10))),
      row(2, Seq(cell(20))),
      row(3, Seq(cell(20))),
      row(4, Seq(cell(50)), Some(NotRated)),
      row(5, Seq(cell(99)), Some(Disqualified)),
      row(6, Seq(cell(15)), Some(Disqualified)))
    val ranked = Board.rank(rows, DisqualifiedDisplay.Bottom)
    assert(ranked.map(r => (r.place, r.team.number, r.total)) == Seq(
      (Some(1), 2, 20.0),
      (Some(1), 3, 20.0),
      (Some(3), 1, 10.0),
      (None, 4, 50.0),
      (None, 5, 99.0),
      (None, 6, 15.0)))
  }

  test("DisqualifiedDisplay.InPlace puts disqualified at score position without a place or shifting places; rated win ties, NotRated stay last") {
    val rows = Seq(
      row(1, Seq(cell(10))),
      row(2, Seq(cell(20))),
      row(3, Seq(cell(20))),
      row(4, Seq(cell(50)), Some(NotRated)),
      row(5, Seq(cell(20)), Some(Disqualified)), // ties with rated teams 2 & 3 at 20 -> comes after them
      row(6, Seq(cell(99)), Some(Disqualified)), // highest score -> top row, place None, team 2 & 3 still place 1
      row(7, Seq(cell(15)), Some(Disqualified)))
    val ranked = Board.rank(rows, DisqualifiedDisplay.InPlace)
    assert(ranked.map(r => (r.place, r.team.number, r.total)) == Seq(
      (None, 6, 99.0),
      (Some(1), 2, 20.0),
      (Some(1), 3, 20.0),
      (None, 5, 20.0),
      (None, 7, 15.0),
      (Some(3), 1, 10.0),
      (None, 4, 50.0)))
  }

  test("an empty board ranks to nothing") {
    assert(Board.rank(Nil) == Nil)
  }

  test("all-zero totals share place 1") {
    val ranked = Board.rank(Seq(row(2, Seq(none)), row(1, Seq(cell(0))), row(3, Nil)))
    assert(ranked.map(r => (r.place, r.team.number, r.total)) == Seq((Some(1), 1, 0.0), (Some(1), 2, 0.0), (Some(1), 3, 0.0)))
  }

  test("MonitorPoints.build: cells per problem in order, unknown teams' submits ignored, ranked") {
    val problems = Seq(ProblemColumn("A", "Alpha", 20), ProblemColumn("B", "Beta", 25))
    val teams = Seq(team(1), team(2))
    val subs = Seq(
      submit(1, Some(20), team = 101, problem = "A"),
      submit(2, Some(10), team = 101, problem = "B"),
      submit(3, Some(5), team = 102, problem = "B"),
      submit(4, Some(25), team = 999, problem = "B"))
    val m = MonitorPoints.build(problems, teams, subs)
    assert(m.problems == problems)
    assert(m.rows.map(r => (r.place, r.team.number, r.total)) == Seq((Some(1), 1, 30.0), (Some(2), 2, 5.0)))
    assert(m.rows.head.cells == Seq(PointsCell(Some(20), 1, full = true), PointsCell(Some(10), 1, full = false)))
    assert(m.rows(1).cells == Seq(PointsCell(None, 0, full = false), PointsCell(Some(5), 1, full = false)))
  }

  test("MonitorPoints.build and teamsOnly respect DisqualifiedDisplay modes") {
    val problems = Seq(ProblemColumn("A", "Alpha", 20))
    val nr = team(2, Some(NotRated))
    val dq = team(3, Some(Disqualified))
    val r1 = team(1)
    val r4 = team(4)
    val allTeams = Seq(r1, nr, dq, r4)
    val subs = Seq(
      submit(1, Some(10), team = 101, problem = "A"),
      submit(2, Some(15), team = 103, problem = "A"),
      submit(3, Some(20), team = 104, problem = "A"))

    val hidden = MonitorPoints.build(problems, allTeams, subs, DisqualifiedDisplay.Hidden)
    assert(hidden.rows.map(r => (r.place, r.team.number)) == Seq((Some(1), 4), (Some(2), 1), (None, 2)))
    assert(MonitorPoints.teamsOnly(hidden, DisqualifiedDisplay.Hidden).rows.map(r => (r.place, r.team.number)) ==
      Seq((Some(1), 1), (Some(1), 4), (None, 2)))

    val bottom = MonitorPoints.build(problems, allTeams, subs, DisqualifiedDisplay.Bottom)
    assert(bottom.rows.map(r => (r.place, r.team.number)) == Seq((Some(1), 4), (Some(2), 1), (None, 2), (None, 3)))
    assert(MonitorPoints.teamsOnly(bottom, DisqualifiedDisplay.Bottom).rows.map(r => (r.place, r.team.number)) ==
      Seq((Some(1), 1), (Some(1), 4), (None, 2), (None, 3)))

    val inPlace = MonitorPoints.build(problems, allTeams, subs, DisqualifiedDisplay.InPlace)
    assert(inPlace.rows.map(r => (r.place, r.team.number)) == Seq((Some(1), 4), (None, 3), (Some(2), 1), (None, 2)))
    assert(MonitorPoints.teamsOnly(inPlace, DisqualifiedDisplay.InPlace).rows.map(r => (r.place, r.team.number)) ==
      Seq((Some(1), 1), (Some(1), 4), (None, 3), (None, 2)))
  }
}
