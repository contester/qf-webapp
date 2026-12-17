package views

import live.{LiveBoard, LiveCell, LiveJson}
import models.{LoggedInTeam, ProblemColumn}
import org.scalatest.funsuite.AnyFunSuite
import org.stingray.contester.dbmodel.{Contest, Disqualified, DisqualifiedDisplay, NotRated, Team}
import play.api.i18n.{DefaultMessagesApi, Lang, MessagesImpl}
import play.api.libs.json.Json
import play.api.libs.typedmap.TypedMap
import play.api.mvc.{AnyContentAsEmpty, Headers}
import play.api.mvc.request.{RemoteConnection, RequestFactory, RequestTarget}

import scala.io.Source

// The admin live table markup contract: livetable.scala.html (the page) and liveTableHtml in main.js (the stream)
// must both produce test/resources/live/livetable.html for the board in test/resources/live/livetable.json.
object LiveTableFixture {
  val problems = Seq(ProblemColumn("A", "Alpha's", 10), ProblemColumn("B", "B&B", 2.5))

  val teams = Seq(
    Team(1, 2, "<Alpha>", "Lyceum & Co", "City", None),
    Team(2, 5, "Beta's", "School 2", "City", Some(NotRated)),
    Team(3, 6, "Gamma", "School 3", "City", Some(Disqualified)))

  val board: LiveBoard = LiveBoard.build(problems, teams, Map(
    1 -> Map("A" -> LiveCell(Some(10), 1, full = true, 0, Some(1260)), "B" -> LiveCell(None, 2, full = false, 1, None)),
    2 -> Map("A" -> LiveCell(Some(4), 2, full = false, 1, None)),
    3 -> Map("A" -> LiveCell(Some(10), 1, full = true, 0, Some(1800)))),
    DisqualifiedDisplay.Bottom)

  private def resource(name: String): String = {
    val s = Source.fromResource(s"live/$name", getClass.getClassLoader)
    try s.mkString finally s.close()
  }

  def html: String = resource("livetable.html").trim
  def json: String = resource("livetable.json").trim
}

class LiveTableSpec extends AnyFunSuite {
  private implicit val messages: MessagesImpl = MessagesImpl(Lang("en"), new DefaultMessagesApi())

  test("livetable renders the exact contract markup: full, partial, no points, in flight, unranked, escaping") {
    val h = html.livetable(LiveTableFixture.board).body.trim
    assert(h == LiveTableFixture.html)
    assert(h.indexOf("label.total") < h.indexOf(">A<"))
    assert(h.indexOf("<strong>10</strong>") < h.indexOf("full-score"))
    assert(h.contains("""title="Alpha&#x27;s"""") && h.contains("10 баллов"))
    assert(h.contains("""title="B&amp;B"""") && h.contains("2.5 балла"))
    assert(!h.contains("—") && !h.contains("из 10") && !h.contains("text-muted"))
    assert(!h.contains("<th>№</th>"))

    val edgeBoard = LiveBoard.build(
      Seq(ProblemColumn("A", "A", 10), ProblemColumn("B", "B", 10), ProblemColumn("C", "C", 10)),
      LiveTableFixture.teams.take(1),
      Map(1 -> Map(
        "A" -> LiveCell(None, 1, full = false, 0, None),   // failed/CE attempt -> 0
        "B" -> LiveCell(None, 1, full = false, 1, None)))) // pending only -> ?1 (no 0), C empty
    val eh = html.livetable(edgeBoard).body
    assert(eh.contains("""<td class="text-center points-cell">0</td>"""))
    assert(eh.contains("""<td class="text-center points-cell"><span class="text-warning">?1</span></td>"""))
    assert(eh.contains("""<td class="text-center points-cell"></td>"""))
  }

  test("the JSON fixture used by the browser-side check is LiveJson.board of the same board") {
    assert(Json.parse(LiveTableFixture.json) == LiveJson.board(LiveTableFixture.board))
  }

  test("the admin page shell carries the table and the labels the script needs, and no freeze banner") {
    val shell = html.liveshell(Contest(1, "R", org.joda.time.DateTime.now.minusHours(1),
      org.joda.time.DateTime.now.plusHours(1), None, 1), LiveTableFixture.board).body
    assert(shell.contains(html.livetable(LiveTableFixture.board).body.trim))
    assert(shell.contains("data-label-total=\"label.total\""))
    assert(shell.contains("data-label-dq=\"label.disqualified.short\""))
    assert(shell.contains("data-label-dq-title=\"label.disqualified\""))
    assert(!shell.contains("contest-frozen") && !shell.contains("frozen"))
  }

  test("currentTeam adds class=\"info\" only to that team's row, keeps class=\"danger\" on DQ, and teamsOnly renders without problem columns") {
    val rendered = html.livetable(LiveTableFixture.board, currentTeam = 2).body.trim
    assert(rendered.contains("""<tr data-team="1">"""))
    assert(rendered.contains("""<tr data-team="2" class="info">"""))
    assert(rendered.contains("""<tr data-team="3" class="danger">"""))

    val renderedDq = html.livetable(LiveTableFixture.board, currentTeam = 3).body.trim
    assert(renderedDq.contains("""<tr data-team="3" class="danger">"""))
    assert(!renderedDq.contains("""<tr data-team="3" class="info">"""))

    val teamsOnly = LiveBoard.build(Nil, LiveTableFixture.teams, Map.empty, DisqualifiedDisplay.Bottom)
    val teamsRendered = html.livetable(teamsOnly, currentTeam = 1).body.trim
    assert(teamsRendered.contains("""<tr data-team="1" class="info">"""))
    assert(teamsRendered.contains("""<tr data-team="2">"""))
    assert(teamsRendered.contains("""<tr data-team="3" class="danger">"""))
    assert(!teamsRendered.contains("points-cell"))

    implicit val request = RequestFactory.plain.createRequest(RemoteConnection("127.0.0.1", secure = false, None), "GET",
      RequestTarget("/monitor", "/monitor", Map.empty), "HTTP/1.1", Headers(), TypedMap.empty, AnyContentAsEmpty)
    val contest = Contest(1, "R", org.joda.time.DateTime.now.minusHours(1), org.joda.time.DateTime.now.plusHours(1), None, 1)
    val loggedIn = LoggedInTeam("u2", contest, LiveTableFixture.teams(1), Nil)
    val page = html.livemonitor(contest, loggedIn, LiveTableFixture.board).body
    assert(page.contains("liveMonitor('/monitor/events', '#live-monitor', 2);"))
    assert(page.contains("""<tr data-team="2" class="info">"""))
    assert(page.contains("tr.info > td.full-score"))
    assert(page.contains("vertical-align: middle"))
  }

  test("contestteaminfo shows the participant display name without the number") {
    val contest = Contest(1, "R", org.joda.time.DateTime.now.minusHours(1),
      org.joda.time.DateTime.now.plusHours(1), None, 1)
    val team = LiveTableFixture.teams(1)
    val loggedIn = LoggedInTeam("u2", contest, team, Nil)
    val body = html.contestteaminfo(loggedIn).body
    assert(body.contains("Beta&#x27;s (School 2, City)"))
    assert(!body.contains("5. "))
    assert(!body.contains(team.teamFullName))
  }

  test("admin live monitor links participants by season_seq while contestant livemonitor omits links and numbers") {
    val adminTable = html.livetable(LiveTableFixture.board, teamSubmitsUrl = Some("/admin/submits/3")).body.trim
    assert(adminTable.contains("""<a href="/admin/submits/3?team=2">2. &lt;Alpha&gt;</a>"""))
    assert(adminTable.contains("""<a href="/admin/submits/3?team=5">5. Beta&#x27;s</a>"""))
    assert(adminTable.contains("""<a href="/admin/submits/3?team=6">6. Gamma</a>"""))

    val contest = Contest(3, "R", org.joda.time.DateTime.now.minusHours(1),
      org.joda.time.DateTime.now.plusHours(1), None, 1)
    val adminShell = html.liveshell(contest, LiveTableFixture.board, teamSubmitsUrl = Some("/admin/submits/3")).body
    assert(adminShell.contains("""data-team-submits-url="/admin/submits/3""""))
    assert(adminShell.contains("""<a href="/admin/submits/3?team=2">2. &lt;Alpha&gt;</a>"""))

    implicit val request = RequestFactory.plain.createRequest(RemoteConnection("127.0.0.1", secure = false, None), "GET",
      RequestTarget("/monitor", "/monitor", Map.empty), "HTTP/1.1", Headers(), TypedMap.empty, AnyContentAsEmpty)
    val loggedIn = LoggedInTeam("u2", contest, LiveTableFixture.teams(1), Nil)
    val contestantPage = html.livemonitor(contest, loggedIn, LiveTableFixture.board).body
    assert(!contestantPage.contains("data-team-submits-url"))
    assert(!contestantPage.contains("/admin/submits/"))
    assert(!contestantPage.contains("2. &lt;Alpha&gt;"))
  }
}
