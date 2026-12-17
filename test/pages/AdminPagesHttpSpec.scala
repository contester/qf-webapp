package pages

import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64

import com.sun.net.httpserver.{HttpExchange, HttpHandler, HttpServer}
import models.ContestFixture
import org.scalatest.BeforeAndAfterAll
import org.scalatest.funsuite.AnyFunSuite
import play.api.http.Writeable
import play.api.libs.json.Json
import play.api.mvc.Result
import play.api.test.FakeRequest
import play.api.test.Helpers._
import play.api.{Application, ApplicationLoader, Environment, Mode, Play}

import scala.concurrent.duration._
import scala.concurrent.{Await, ExecutionContext, Future}

/**
  * The admin pages through the real application (MyApplicationLoader, its routes, filters and Silhouette) on a
  * fixture round of its own, logged in as the seed's admin (admin@example.org / secret). Skipped unless QF_TEST_URL
  * is set (see SubmitInsertDbSpec). The fixture exists before the application starts, so the round is known.
  */
class AdminPagesHttpSpec extends AnyFunSuite with BeforeAndAfterAll {
  private implicit val ec: ExecutionContext = ExecutionContext.global
  private val fx = new ContestFixture("Admin pages spec")

  import org.stingray.contester.dbmodel.MyPostgresProfile.api._
  import fx.one

  private var app: Application = _

  private def buildApp(bridgeUrl: String, bridgeToken: String): Application = {
    val env = Environment.simple(mode = Mode.Test)
    val settings: Map[String, AnyRef] = Map(
      "play.application.loader" -> "MyApplicationLoader",
      "play.http.secret.key" -> "admin-pages-http-spec-secret-0123456789abcdef",
      "slick.dbs.default.profile" -> "org.stingray.contester.dbmodel.MyPostgresProfile$",
      "slick.dbs.default.db.driver" -> "org.postgresql.Driver",
      "slick.dbs.default.db.url" -> fx.url.get,
      "slick.dbs.default.db.user" -> fx.user,
      "slick.dbs.default.db.password" -> fx.password,
      "slick.dbs.default.db.numThreads" -> Integer.valueOf(4),
      "slick.dbs.default.db.maxConnections" -> Integer.valueOf(4),
      "bridge.url" -> bridgeUrl,
      "bridge.token" -> bridgeToken)
    val context = ApplicationLoader.Context.create(env, settings)
    val loaded = ApplicationLoader(context).load(context) // play.application.loader: MyApplicationLoader
    Play.start(loaded)
    loaded
  }

  override protected def beforeAll(): Unit = {
    super.beforeAll()
    if (fx.url.isDefined) {
      fx.create()
      // nothing listens there: asset fetches fail fast and the pages render with a warning alert
      app = buildApp("http://127.0.0.1:9", "spec-token")
    }
  }

  override protected def afterAll(): Unit = {
    try if (app != null) Play.stop(app)
    finally if (fx.url.isDefined) fx.cleanup()
    super.afterAll()
  }

  private def runOn[A](appInst: Application, req: FakeRequest[A])(implicit w: Writeable[A]): Future[Result] =
    route(appInst, req).getOrElse(fail(s"no route for ${req.method} ${req.uri}"))

  private def run[A](req: FakeRequest[A])(implicit w: Writeable[A]): Future[Result] = runOn(app, req)

  private def form(method: String, uri: String, fields: (String, String)*) =
    FakeRequest(method, uri).withFormUrlEncodedBody(fields: _*).withHeaders("Csrf-Token" -> "nocheck")

  private def loginAdmin(appInst: Application): Seq[(String, String)] = {
    val r = runOn(appInst, form(POST, "/admin/login", "username" -> "admin@example.org", "password" -> "secret"))
    assert(status(r) == SEE_OTHER, contentAsString(r))
    session(r).data.toSeq
  }

  private lazy val adminSession: Seq[(String, String)] = loginAdmin(app)

  private def asAdmin[A](req: FakeRequest[A]): FakeRequest[A] = req.withSession(adminSession: _*)

  private def get(uri: String) = run(asAdmin(FakeRequest(GET, uri)))

  private def post(uri: String, fields: (String, String)*) = run(asAdmin(form(POST, uri, fields: _*)))

  private def unrated(participant: Int): Option[String] =
    one(sql"select unrated::text from participants where id = $participant".as[Option[String]])

  private def ok(uri: String): String = {
    val r = get(uri)
    assert(status(r) == OK, s"$uri: ${status(r)} ${contentAsString(r).take(500)}")
    contentAsString(r)
  }

  private def streamedBytes(appInst: Application, r: Future[Result]): Array[Byte] =
    Await.result(Await.result(r, 5.seconds).body.consumeData(appInst.materializer), 5.seconds).toArray

  private def streamedUtf8(appInst: Application, r: Future[Result]): String =
    new String(streamedBytes(appInst, r), UTF_8)

  private def blobJson(body: String) = {
    val raw = body.getBytes(UTF_8)
    Json.obj(
      "data_base64" -> Base64.getEncoder.encodeToString(raw),
      "original_size" -> raw.length.toLong,
      "truncated" -> false
    )
  }

  test("participants page lists the round's participants with their state") {
    assume(fx.url.isDefined)
    val page = ok(s"/admin/${fx.round}/participants")
    assert(page.contains(fx.kidName) && page.contains(s"participant-${fx.kid}"))
    assert(page.contains(s"""href="/admin/submits/${fx.round}?team=96""""))
    assert(page.contains("""value="not_rated"""") && page.contains("""value="disqualified""""))
  }

  test("unrated toggle: each value is written; unknown value 400, unknown participant 404") {
    assume(fx.url.isDefined)
    val uri = s"/admin/${fx.round}/participants/${fx.kid}/unrated"
    for ((value, column) <- Seq("not_rated" -> Some("not_rated"), "disqualified" -> Some("disqualified"), "none" -> None)) {
      val r = post(uri, "value" -> value)
      assert(status(r) == SEE_OTHER && redirectLocation(r).contains(s"/admin/${fx.round}/participants"), value)
      val msg = flash(r).get("success").getOrElse(fail(s"missing success flash for $value"))
      assert(msg.contains("#96") && msg.contains(fx.kidName) && !msg.contains(s"Участник ${fx.kid}:"), msg)
      assert(unrated(fx.kid) == column, value)
    }
    assert(status(post(uri, "value" -> "bogus")) == BAD_REQUEST)
    assert(status(post(uri)) == BAD_REQUEST)
    assert(unrated(fx.kid).isEmpty)
    assert(status(post(s"/admin/${fx.round}/participants/${Int.MaxValue}/unrated", "value" -> "not_rated")) == NOT_FOUND)
  }

  test("non-admins cannot see the participants or toggle: no session, or a contestant's session") {
    assume(fx.url.isDefined)
    val page = run(FakeRequest(GET, s"/admin/${fx.round}/participants"))
    assert(status(page) == SEE_OTHER && redirectLocation(page).contains("/admin/login"))
    val uri = s"/admin/${fx.round}/participants/${fx.kid}/unrated"
    val anon = run(form(POST, uri, "value" -> "disqualified"))
    assert(status(anon) == SEE_OTHER && redirectLocation(anon).contains("/admin/login"))

    val login = one(sql"select login from round_credentials where participant_id = ${fx.kid}".as[String])
    val team = run(form(POST, "/login", "username" -> login, "password" -> "777000"))
    assert(status(team) == SEE_OTHER && !redirectLocation(team).exists(_.contains("login")), "the contestant logs in")
    val teamSession = session(team).data.toSeq
    val asTeam = run(form(POST, uri, "value" -> "disqualified").withSession(teamSession: _*))
    assert(status(asTeam) == SEE_OTHER && redirectLocation(asTeam).contains("/admin/login"))
    assert(status(run(FakeRequest(GET, "/admin/languages").withSession(teamSession: _*))) == SEE_OTHER)
    assert(status(run(FakeRequest(GET, "/admin/health"))) == SEE_OTHER)
    assert(status(run(FakeRequest(GET, "/admin/health").withSession(teamSession: _*))) == SEE_OTHER)
    assert(status(run(form(POST, "/admin/health/bridge-probe").withSession(teamSession: _*))) == SEE_OTHER)
    assert(unrated(fx.kid).isEmpty)
  }

  test("participant scoreboard: logged-in contestant gets live monitor, anonymous is redirected to /login") {
    assume(fx.url.isDefined)
    for (uri <- Seq("/monitor", "/monitor/", "/monitor/events")) {
      val anon = run(FakeRequest(GET, uri))
      assert(status(anon) == SEE_OTHER && redirectLocation(anon).exists(_.contains("/login")), uri)
    }

    val login = one(sql"select login from round_credentials where participant_id = ${fx.kid}".as[String])
    val auth = run(form(POST, "/login", "username" -> login, "password" -> "777000"))
    assert(status(auth) == SEE_OTHER && !redirectLocation(auth).exists(_.contains("login")))
    val teamSession = session(auth).data.toSeq

    val index = run(FakeRequest(GET, "/").withSession(teamSession: _*))
    assert(status(index) == OK && contentAsString(index).contains("""href="/monitor""""))

    val mon = run(FakeRequest(GET, "/monitor").withSession(teamSession: _*))
    assert(status(mon) == OK)
    assert(header(CACHE_CONTROL, mon).contains("no-store"))
    val body = contentAsString(mon)
    assert(body.contains("id=\"live-monitor\"") && body.contains("/monitor/events"))
    assert(body.contains(s"""<tr data-team="${fx.kid}" class="info">""") && body.contains(fx.kidName))
    assert(!body.contains("/admin/submits/") && !body.contains("data-team-submits-url") && !body.contains("96. "))
  }

  test("languages page lists the current season's languages; copying from the current season is refused") {
    assume(fx.url.isDefined)
    val page = ok("/admin/languages")
    assert(page.contains("css/topbar.css"), "languages page includes topbar.css")
    assert(page.contains("Участники") && page.contains("Выход") && page.contains("listenOnAdmin"), "languages page renders the full admin navbar in Russian")
    val withContest = ok(s"/admin/languages?contest=${fx.round}")
    assert(withContest.contains("css/topbar.css") && withContest.contains("Языки") && withContest.contains("Участники"))
    val current = one(sql"select id from seasons where is_current".as[Int])
    val names = fx.await(fx.db.run(sql"select name from season_languages where season_id = $current".as[String]))
    assert(names.nonEmpty && names.forall(n => page.contains(play.twirl.api.HtmlFormat.escape(n).body)))
    val before = names.size
    val r = post("/admin/languages/copy", "from" -> current.toString)
    assert(status(r) == SEE_OTHER && flash(r).get("error").exists(_.nonEmpty))
    assert(status(post("/admin/languages/copy", "from" -> "x")) == SEE_OTHER)
    assert(fx.await(fx.db.run(sql"select count(*) from season_languages where season_id = $current".as[Int].head)) == before)
  }

  test("clarifications: the Q&A page, a new clarification, and its edit form") {
    assume(fx.url.isDefined)
    ok(s"/admin/qanda/${fx.round}")
    ok(s"/admin/postNewClarification/${fx.round}")
    val r = post(s"/admin/postClarification/${fx.round}", "problem" -> "Z", "text" -> "Admin pages spec note", "isHidden" -> "false")
    assert(status(r) == SEE_OTHER && redirectLocation(r).contains(s"/admin/qanda/${fx.round}"))
    val rn = fx.round
    val id = one(sql"select id from clarifications where round_id = $rn and text = 'Admin pages spec note'".as[Long])
    assert(ok(s"/admin/qanda/${fx.round}").contains("Admin pages spec note"))
    ok(s"/admin/updateClarification/$id")
  }

  test("extra info: list, new, add") {
    assume(fx.url.isDefined)
    ok(s"/admin/${fx.round}/extrainfo")
    ok(s"/admin/${fx.round}/extrainfo/new")
    val r = post(s"/admin/${fx.round}/extrainfo", "num" -> "1", "heading" -> "Spec page", "data" -> "<p>x</p>")
    assert(status(r) == SEE_OTHER)
    assert(ok(s"/admin/${fx.round}/extrainfo").contains("Spec page"))
    ok(s"/admin/${fx.round}/extrainfo/1")
  }

  test("custom tests: list, show, rerun") {
    assume(fx.url.isDefined)
    val id = fx.insertCustomTest()
    assert(ok(s"/admin/customtests/${fx.round}").contains(s"/admin/customtest/${fx.round}/$id"))
    val ctFiltered = ok(s"/admin/customtests/${fx.round}?team=96")
    assert(ctFiltered.contains(fx.kidName) && ctFiltered.contains(s"/admin/customtest/${fx.round}/$id"))
    val ctMissing = ok(s"/admin/customtests/${fx.round}?team=999999")
    assert(ctMissing.contains("alert-warning") && ctMissing.contains("Участник №999999 не найден в этом сезоне:") && !ctMissing.contains(s"/admin/customtest/${fx.round}/$id"))
    ok(s"/admin/customtest/${fx.round}/$id")
    val r = post(s"/admin/customtest/${fx.round}/$id/rerun")
    assert(status(r) == SEE_OTHER)
    assert(redirectLocation(r).exists(l => l.startsWith(s"/admin/customtest/${fx.round}/") && !l.endsWith(s"/$id")))
  }

  test("submits, a submit, the rejudge page and a problem rejudge") {
    assume(fx.url.isDefined)
    val id = fx.insertSubmit()
    fx.finishSubmit(id, passed = 2)
    assert(ok(s"/admin/submits/${fx.round}").contains(s"result-row-$id"))
    val filtered = ok(s"/admin/submits/${fx.round}?team=96")
    assert(filtered.contains(s"result-row-$id") && filtered.contains(fx.kidName))
    val notFound = ok(s"/admin/submits/${fx.round}?team=999999")
    assert(notFound.contains("alert-warning") && notFound.contains("Участник №999999 не найден в этом сезоне:") && !notFound.contains("result-row-"))
    val shown = ok(s"/admin/showsubmit/${fx.round}/$id")
    assert(shown.contains("Задача Z") && shown.contains("(revision 1)"))
    assert(shown.contains("alert-warning"))
    assert(ok(s"/admin/rejudge/${fx.round}").contains("revision 1"))
    val r = post(s"/admin/rejudgeProblem/${fx.round}", "problem" -> "Z", "all" -> "true")
    assert(status(r) == SEE_OTHER && flash(r).get("success").exists(_.startsWith("1 ")))
    assert(one(sql"select testing_id is null from submits where id = $id".as[Boolean]))
  }

  test("the round list, live monitor, contester, and bridge health page") {
    assume(fx.url.isDefined)
    assert(ok(s"/admin/${fx.round}/contests/").contains(fx.roundName))
    val adminMonitor = ok(s"/admin/monitor/${fx.round}")
    assert(adminMonitor.contains(s"/admin/submits/${fx.round}?team=96"))
    val contesterPage = ok(s"/admin/contester/${fx.round}")
    assert(contesterPage.contains("bridge-health-panel") && !contesterPage.contains("spec-token"))
    val healthPage = ok("/admin/health")
    assert(healthPage.contains("bridge-health-panel") && !healthPage.contains("spec-token"))
    val probeRes = post(s"/admin/health/bridge-probe?contest=${fx.round}")
    assert(status(probeRes) == SEE_OTHER && redirectLocation(probeRes).contains(s"/admin/health?contest=${fx.round}"))
    assert(flash(probeRes).get("error").exists(m => m.nonEmpty && !m.contains("spec-token")))
  }

  test("CSRF: an admin POST carrying the session cookie but no token is refused; the AJAX bypass header passes") {
    assume(fx.url.isDefined)
    def bare(uri: String) = asAdmin(FakeRequest(POST, uri).withFormUrlEncodedBody("x" -> "1"))
    lazy val adminCookieHeader: String = {
      val r = run(form(POST, "/admin/login", "username" -> "admin@example.org", "password" -> "secret"))
      assert(status(r) == SEE_OTHER)
      new play.api.mvc.DefaultCookieHeaderEncoding().encodeCookieHeader(cookies(r).toSeq)
    }
    for (uri <- Seq("/admin/toggleClarification/999999999", s"/admin/deleteClarification/${fx.round}/999999999",
      "/admin/rejudgeSubmit/999999999")) {
      // the session travels in the Cookie header, as from a browser
      val req = FakeRequest(POST, uri).withFormUrlEncodedBody("x" -> "1").withHeaders("Cookie" -> adminCookieHeader)
      assert(status(run(req)) == FORBIDDEN, s"$uri without a token")
      assert(status(run(req.withHeaders("X-Requested-With" -> "XMLHttpRequest"))) != FORBIDDEN, s"$uri with the jQuery header")
    }
    // the clarification really is unknown: the request got past the filter
    assert(status(run(bare("/admin/toggleClarification/999999999").withHeaders("X-Requested-With" -> "XMLHttpRequest"))) == NOT_FOUND)
  }

  test("deleteClarification refuses a clarification of another round") {
    assume(fx.url.isDefined)
    val other = one(sql"select id from contest_rounds where id <> ${fx.round} and season_id = ${fx.season} order by id limit 1".as[Int])
    val clr = one(sql"insert into clarifications (season_id, round_id, problem, text) values (${fx.season}, $other, 'A', 'foreign') returning id".as[Long])
    try {
      val r = run(asAdmin(form(POST, s"/admin/deleteClarification/${fx.round}/$clr")))
      assert(status(r) == FORBIDDEN)
      assert(one(sql"select count(*) from clarifications where id = $clr".as[Int]) == 1)
      val own = one(sql"insert into clarifications (season_id, round_id, problem, text) values (${fx.season}, ${fx.round}, 'A', 'own') returning id".as[Long])
      assert(status(run(asAdmin(form(POST, s"/admin/deleteClarification/${fx.round}/$own")))) == OK)
    } finally fx.exec(sqlu"delete from clarifications where id = $clr")
  }

  test("showsubmit, artifact streaming, and archive download work end-to-end against a mock bridge") {
    assume(fx.url.isDefined)
    val subId = fx.insertSubmit()
    val t1 = fx.insertTesting(subId)
    fx.exec(sqlu"insert into results (testing_id, test_no, result_code, points, time_ms, memory_bytes) values ($t1, 0, 2, 0, 0, 0)")
    fx.exec(sqlu"update testings set finished_at = now(), problem_revision = 1 where id = $t1")
    val t2 = fx.finishSubmit(subId, passed = 2, revision = 2)

    val otherSub = fx.insertSubmit()
    val otherTesting = fx.finishSubmit(otherSub, passed = 1, revision = 1)

    val currentDb = one(sql"SELECT current_database()".as[String])
    @volatile var pingDbName = currentDb
    @volatile var pingRefreshCount = 0

    val server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
    def send(ex: HttpExchange, status: Int, ct: String, body: Array[Byte], extra: (String, String)*): Unit = {
      ex.getResponseHeaders.set("Content-Type", ct)
      extra.foreach { case (k, v) => ex.getResponseHeaders.set(k, v) }
      ex.sendResponseHeaders(status, body.length.toLong)
      val out = ex.getResponseBody
      try out.write(body)
      finally out.close()
    }
    server.createContext("/", new HttpHandler {
      override def handle(ex: HttpExchange): Unit = {
        val in = ex.getRequestBody
        try {
          while (in.read() != -1) ()
          if (!Option(ex.getRequestHeaders.getFirst("Authorization")).contains("Bearer mock-bridge-token")) {
            send(ex, 401, "application/json", """{"error":"authentication required"}""".getBytes(UTF_8))
          } else {
            val path = ex.getRequestURI.getPath
            val query = Option(ex.getRequestURI.getRawQuery).getOrElse("")
            if (path == "/api/v1/ping") {
              if (query.contains("refresh=1")) pingRefreshCount += 1
              val payload = Json.stringify(Json.obj(
                "ok" -> true,
                "frontend_id" -> "teacherweb",
                "database" -> pingDbName,
                "director_connected" -> true,
                "pg_listen_connected" -> true,
                "storage" -> Json.obj(
                  "ok" -> true,
                  "mode" -> "auth",
                  "checked_at" -> "2026-12-16T23:00:00Z",
                  "duration_ms" -> 1.1
                )
              ))
              send(ex, 200, "application/json", payload.getBytes(UTF_8))
            } else if (path == s"/api/v1/testings/$t1/tests") {
              val payload = Json.stringify(Json.obj(
                "testing_id" -> t1,
                "source" -> "local",
                "compile" -> Json.obj(
                  "stdout" -> blobJson("comp-out-t1"),
                  "stderr" -> blobJson("comp-err-t1")
                ),
                "tests" -> Json.arr()
              ))
              send(ex, 200, "application/json", payload.getBytes(UTF_8))
            } else if (path == s"/api/v1/testings/$t2/tests") {
              val payload = Json.stringify(Json.obj(
                "testing_id" -> t2,
                "source" -> "local",
                "tests" -> Json.arr(Json.obj(
                  "test_no" -> 1,
                  "input" -> blobJson("in-t2"),
                  "output" -> blobJson("out-t2"),
                  "answer" -> blobJson("ans-t2"),
                  "solution_stderr" -> blobJson("solerr-t2"),
                  "tester_output" -> blobJson("tout-t2"),
                  "tester_error" -> blobJson("terr-t2"),
                  "interactor_error" -> blobJson("interactor-t2")
                ))
              ))
              send(ex, 200, "application/json", payload.getBytes(UTF_8))
            } else if (path == s"/api/v1/testings/$t1/artifacts/compile_stderr" && query == "") {
              send(ex, 200, "text/plain; charset=utf-8", "warn: old compile".getBytes(UTF_8),
                "Content-Disposition" -> s"""inline; filename="testing-$t1-compile_stderr.txt"""")
            } else if (path == s"/api/v1/testings/$t2/tests/1/artifacts/interactor_err") {
              val dl = query == "download=1"
              val ct = if (dl) "application/octet-stream" else "text/plain; charset=utf-8"
              val disp = if (dl) s"""attachment; filename="testing-$t2-test-1-interactor_err.txt""""
              else s"""inline; filename="testing-$t2-test-1-interactor_err.txt""""
              send(ex, 200, ct, "interactor-log-t2".getBytes(UTF_8), "Content-Disposition" -> disp)
            } else if (path == s"/api/v1/testings/$t1/archive") {
              send(ex, 200, "application/zip", "PK\u0003\u0004mock-zip-t1".getBytes(UTF_8),
                "Content-Disposition" -> s"""attachment; filename="testing-$t1.zip"""")
            } else {
              send(ex, 404, "application/json", """{"error":"not found"}""".getBytes(UTF_8))
            }
          }
        } finally {
          in.close()
        }
      }
    })
    server.start()
    var mockApp: Application = null
    try {
      mockApp = buildApp(s"http://127.0.0.1:${server.getAddress.getPort}", "mock-bridge-token")
      val sess = loginAdmin(mockApp)
      def mGet(uri: String) = runOn(mockApp, FakeRequest(GET, uri).withSession(sess: _*))

      // Current testing (t2) page
      val currRes = mGet(s"/admin/showsubmit/${fx.round}/$subId")
      assert(status(currRes) == OK)
      val currHtml = contentAsString(currRes)
      assert(!currHtml.contains("alert-warning"))
      assert(currHtml.contains("interactor-t2") && currHtml.contains("Stderr интерактора"))
      assert(currHtml.contains(s"/admin/downloadSubmit/${fx.round}/$subId?testing=$t2"))
      assert(currHtml.contains(s"/admin/submitArtifact/${fx.round}/$subId/test/1/interactor_err?testing=$t2"))

      // Historical testing (t1) page with compile_stderr link
      val histRes = mGet(s"/admin/showsubmit/${fx.round}/$subId?testing=$t1")
      assert(status(histRes) == OK)
      val histHtml = contentAsString(histRes)
      assert(!histHtml.contains("alert-warning"))
      assert(histHtml.contains("comp-err-t1"))
      assert(histHtml.contains(s"/admin/downloadSubmit/${fx.round}/$subId?testing=$t1"))
      assert(histHtml.contains(s"/admin/submitArtifact/${fx.round}/$subId/task/compile_stderr?testing=$t1"))

      // Archive download for historical testing t1
      val archRes = mGet(s"/admin/downloadSubmit/${fx.round}/$subId?testing=$t1")
      assert(status(archRes) == OK)
      assert(contentType(archRes).contains("application/zip"))
      assert(header(CONTENT_DISPOSITION, archRes).exists(_.contains(s"testing-$t1.zip")))
      assert(header("X-Content-Type-Options", archRes).contains("nosniff"))
      assert(streamedUtf8(mockApp, archRes) == "PK\u0003\u0004mock-zip-t1")

      // Inline test artifact streaming for t2
      val inlineRes = mGet(s"/admin/submitArtifact/${fx.round}/$subId/test/1/interactor_err?testing=$t2")
      assert(status(inlineRes) == OK)
      assert(header(CONTENT_DISPOSITION, inlineRes).exists(_.startsWith("inline;")))
      assert(header("X-Content-Type-Options", inlineRes).contains("nosniff"))
      assert(header("Content-Security-Policy", inlineRes).contains("default-src 'none'"))
      assert(streamedUtf8(mockApp, inlineRes) == "interactor-log-t2")

      // Download test artifact streaming for t2
      val dlRes = mGet(s"/admin/submitArtifact/${fx.round}/$subId/test/1/interactor_err?testing=$t2&download=true")
      assert(status(dlRes) == OK)
      assert(header(CONTENT_DISPOSITION, dlRes).exists(_.startsWith("attachment;")))
      assert(streamedUtf8(mockApp, dlRes) == "interactor-log-t2")

      // Task artifact streaming for t1
      val taskRes = mGet(s"/admin/submitArtifact/${fx.round}/$subId/task/compile_stderr?testing=$t1")
      assert(status(taskRes) == OK)
      assert(streamedUtf8(mockApp, taskRes) == "warn: old compile")

      // Validation & ownership & auth checks
      assert(status(mGet(s"/admin/submitArtifact/${fx.round}/$subId/test/1/bogus")) == BAD_REQUEST)
      assert(status(mGet(s"/admin/submitArtifact/${fx.round}/$subId/task/bogus")) == BAD_REQUEST)
      assert(status(mGet(s"/admin/submitArtifact/${fx.round}/$subId/test/0/input")) == BAD_REQUEST)
      assert(status(mGet(s"/admin/downloadSubmit/${fx.round}/$subId?testing=$otherTesting")) == NOT_FOUND)
      assert(status(mGet(s"/admin/submitArtifact/${fx.round}/$subId/test/1/input?testing=$otherTesting")) == NOT_FOUND)
      val unauth = runOn(mockApp, FakeRequest(GET, s"/admin/downloadSubmit/${fx.round}/$subId"))
      assert(status(unauth) == SEE_OTHER && redirectLocation(unauth).exists(_.contains("/admin/login")))

      // Bridge health probe (match + returnTo=contester + DB mismatch)
      def mPost(uri: String) = runOn(mockApp, form(POST, uri).withSession(sess: _*))
      val probeOk = mPost(s"/admin/health/bridge-probe?contest=${fx.round}")
      assert(status(probeOk) == SEE_OTHER && redirectLocation(probeOk).contains(s"/admin/health?contest=${fx.round}"))
      assert(flash(probeOk).get("success").exists(_.nonEmpty))
      assert(pingRefreshCount >= 1)
      val healthOk = contentAsString(mGet(s"/admin/health?contest=${fx.round}"))
      assert(healthOk.contains("panel-success") && healthOk.contains(currentDb) && !healthOk.contains("mock-bridge-token"))

      val probeContester = mPost(s"/admin/health/bridge-probe?contest=${fx.round}&returnTo=contester")
      assert(status(probeContester) == SEE_OTHER && redirectLocation(probeContester).contains(s"/admin/contester/${fx.round}"))
      assert(flash(probeContester).get("success").exists(_.nonEmpty))

      pingDbName = "wrong_other_db"
      val probeMismatch = mPost(s"/admin/health/bridge-probe?contest=${fx.round}")
      assert(status(probeMismatch) == SEE_OTHER)
      assert(flash(probeMismatch).get("error").exists(_.nonEmpty))
      val healthMismatch = contentAsString(mGet(s"/admin/health?contest=${fx.round}"))
      assert(healthMismatch.contains("panel-danger") && healthMismatch.contains("bridge-db-mismatch-alert"))
      assert(!healthMismatch.contains("mock-bridge-token"))
    } finally {
      try if (mockApp != null) Play.stop(mockApp)
      finally server.stop(0)
    }
  }
}
