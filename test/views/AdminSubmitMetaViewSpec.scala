package views

import java.nio.charset.StandardCharsets.UTF_8

import models._
import org.joda.time.DateTime
import org.scalatest.funsuite.AnyFunSuite
import org.stingray.contester.dbmodel._
import play.api.http.HttpConfiguration
import play.api.i18n.{DefaultLangs, DefaultMessagesApi, Lang, MessagesImpl}
import play.api.libs.typedmap.TypedMap
import play.api.mvc.request.{DefaultRequestFactory, RemoteConnection, RequestTarget}
import play.api.mvc.{Headers, RequestHeader}
import play.filters.csrf.CSRF

import scala.io.Source

class AdminSubmitMetaViewSpec extends AnyFunSuite {
  private def loadMessages(file: String): Map[String, String] = {
    val s = Source.fromFile(file, "UTF-8")
    try s.getLines().map(_.trim).filter(l => l.contains("=") && !l.startsWith("#"))
      .map { l => val i = l.indexOf('='); l.substring(0, i).trim -> l.substring(i + 1).trim }.toMap
    finally s.close()
  }

  private val ruMap = loadMessages("conf/messages.ru")
  private val enMap = loadMessages("conf/messages")

  private implicit val ruMessages: MessagesImpl =
    MessagesImpl(Lang("ru"), new DefaultMessagesApi(Map("ru" -> ruMap, "default" -> enMap), new DefaultLangs(Seq(Lang("ru")))))

  private implicit val request: RequestHeader = new DefaultRequestFactory(HttpConfiguration()).createRequestHeader(
    RemoteConnection(java.net.InetAddress.getLoopbackAddress, secure = false, None), "GET",
    RequestTarget("/", "/", Map.empty), "HTTP/1.1", new Headers(Seq.empty), TypedMap.empty)
    .addAttr(CSRF.Token.InfoAttr, CSRF.TokenInfo(CSRF.Token("csrfToken", "test-token")))

  private val now = new DateTime(2026, 11, 20, 12, 0)
  private val contest = Contest(3, "Round 3", now.minusHours(1), now.plusHours(2), Some("62042"), 1)
  private val selected = SelectedContest(contest, Seq(3 -> "Round 3"), canModify = true, isSuperAdmin = true)
  private val admin = Admin("admin@example.org", "hash")
  private val sub = Submit(SubmitId(10, Arrived(now, 120), 1, 3, RatedProblem("A", 10), "cpp"),
    finished = true, compiled = true, passed = 1, taken = 2, Some(100), Some(5), 10)
  private val fs = FullyDescribedSubmit(sub, 1, SubmitWaiting, SubmitStats(TimeMs(10), Memory(2048)),
    Seq(ResultEntry(100, 0, 2, TimeMs(0), Memory(0), 0, 1)))
  private val subDetails = SubmitDetails(fs, "int main(){}".getBytes(UTF_8))

  test("submitrow and showsubmit render Russian origin metadata and escape filenames safely") {
    val fileMeta = AdminSubmitMeta(
      remoteAddr = Some("192.0.2.10"),
      osBrowser = "Windows / Chrome",
      deviceShort = Some("abcd1234"),
      sessionShort = Some("ef567890"),
      submitMethod = Some("file"),
      uploadFilename = Some("<script>alert(1)</script>.cpp")
    )
    val inlineMeta = AdminSubmitMeta(
      remoteAddr = Some("2001:db8::1"),
      osBrowser = "Linux / Firefox",
      deviceShort = None,
      sessionShort = None,
      submitMethod = Some("inline"),
      uploadFilename = None
    )

    val rowHtml = views.html.admin.submitrow(AdminSubmitRow(sub, SubmitWaiting, SubmitStats(TimeMs(10), Memory(2048)), 1, Some(fileMeta)), Map.empty, showRejudge = true, linkTeam = true).body
    assert(rowHtml.contains("192.0.2.10"))
    assert(rowHtml.contains("файл: &lt;script&gt;alert(1)&lt;/script&gt;.cpp"))
    assert(!rowHtml.contains("<script>"))

    val inlineRowHtml = views.html.admin.submitrow(AdminSubmitRow(sub, SubmitWaiting, SubmitStats(TimeMs(10), Memory(2048)), 1, Some(inlineMeta)), Map.empty, showRejudge = false, linkTeam = true).body
    assert(inlineRowHtml.contains("2001:db8::1") && inlineRowHtml.contains("форма"))

    val pageHtml = views.html.admin.submits(AdminSubmitPage(Seq(AdminSubmitRow(sub, SubmitWaiting, SubmitStats(TimeMs(10), Memory(2048)), 1, Some(fileMeta))), None, None),
      Map.empty, selected, admin, None).body
    assert(pageHtml.contains("<th>Источник</th>"))

    val showHtml = views.html.admin.showsubmit(subDetails, selected, Map.empty, Nil, Some(100L), Nil, meta = Some(fileMeta)).body
    assert(showHtml.contains("Источник отправки"))
    assert(showHtml.contains("192.0.2.10"))
    assert(showHtml.contains("Windows / Chrome"))
    assert(showHtml.contains("#abcd1234") && showHtml.contains("#ef567890"))
    assert(showHtml.contains("файл: &lt;script&gt;alert(1)&lt;/script&gt;.cpp"))
    assert(!showHtml.contains("<script>alert(1)"))

    val showNoMeta = views.html.admin.showsubmit(subDetails, selected, Map.empty, Nil, Some(100L), Nil).body
    assert(!showNoMeta.contains("Источник отправки"))
  }

  test("AdminSubmitMeta.methodLabel message keys exist in both English and Russian message files") {
    for (k <- Seq("admin.submit.method.file", "admin.submit.method.fileNamed", "admin.submit.method.inline")) {
      assert(enMap.contains(k), s"conf/messages missing $k")
      assert(ruMap.contains(k), s"conf/messages.ru missing $k")
    }
  }

  test("showsubmit renders team link by season_seq when team is present and plain fallback otherwise") {
    val team = Team(1, 7, "Иван Иванов", "Школа 1", "Город", None)
    val withTeam = views.html.admin.showsubmit(subDetails, selected, Map.empty, Nil, Some(100L), Nil, team = Some(team)).body
    assert(withTeam.contains("""<a href="/admin/submits/3?team=7">7. Иван Иванов (Школа 1, Город)</a>"""))

    val withoutTeam = views.html.admin.showsubmit(subDetails, selected, Map.empty, Nil, Some(100L), Nil).body
    assert(withoutTeam.contains("Участник 1"))
    assert(!withoutTeam.contains("""href="/admin/submits/3?team="""))
  }

  test("showsubmit renders Russian net probe badges for reachable and blocked states") {
    val reachableMeta = AdminSubmitMeta(
      remoteAddr = Some("192.0.2.10"),
      osBrowser = "Linux / Chrome",
      deviceShort = None,
      sessionShort = None,
      submitMethod = Some("inline"),
      uploadFilename = None,
      netStatus = Some("reachable"),
      netReachableTargets = Seq("yandex", "google"),
      netProbeDeltaSec = Some(12L)
    )
    val reachableHtml = views.html.admin.showsubmit(subDetails, selected, Map.empty, Nil, Some(100L), Nil, meta = Some(reachableMeta)).body
    assert(reachableHtml.contains("label-danger"))
    assert(reachableHtml.contains("Доступ в интернет (yandex, google) +12 с"))
    assert(!reachableHtml.contains("Internet reachable"))

    val blockedMeta = AdminSubmitMeta(
      remoteAddr = None,
      osBrowser = "",
      deviceShort = None,
      sessionShort = None,
      submitMethod = None,
      uploadFilename = None,
      netStatus = Some("blocked"),
      netReachableTargets = Nil,
      netProbeDeltaSec = Some(-30L)
    )
    val blockedHtml = views.html.admin.showsubmit(subDetails, selected, Map.empty, Nil, Some(100L), Nil, meta = Some(blockedMeta)).body
    assert(blockedHtml.contains("label-success"))
    assert(blockedHtml.contains("Интернет недоступен -30 с"))
    assert(!blockedHtml.contains("Клиент:"))
    assert(!blockedHtml.contains("Internet blocked"))
  }
}
