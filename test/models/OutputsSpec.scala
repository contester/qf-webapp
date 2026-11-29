package models

import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64
import java.util.concurrent.atomic.AtomicInteger

import akka.actor.ActorSystem
import akka.stream.Materializer
import com.sun.net.httpserver.{HttpExchange, HttpHandler, HttpServer}
import org.joda.time.DateTime
import org.scalatest.BeforeAndAfterAll
import org.scalatest.funsuite.AnyFunSuite
import org.stingray.contester.dbmodel.{Contest, Memory, Team, TimeMs}
import play.api.Configuration
import play.api.http.{HeaderNames, Status}
import play.api.i18n.{DefaultLangs, DefaultMessagesApi, Lang, MessagesImpl}
import play.api.libs.json.{JsError, JsNull, JsSuccess, Json}
import play.api.libs.ws.ahc.{AhcWSClient, AhcWSClientConfig}
import play.api.mvc.Result
import play.api.test.FakeRequest

import scala.concurrent.{Await, ExecutionContext}
import scala.concurrent.duration._
import scala.io.Source

class OutputsSpec extends AnyFunSuite with BeforeAndAfterAll {
  private val system = ActorSystem("OutputsSpec")
  private implicit val ec: ExecutionContext = system.dispatcher
  private implicit val mat: Materializer = Materializer(system)
  private val ws = AhcWSClient(AhcWSClientConfig(maxConnectionsPerHost = 2))

  override protected def afterAll(): Unit = {
    try ws.close()
    finally Await.result(system.terminate(), 10.seconds)
    super.afterAll()
  }

  private val ruMessages: MessagesImpl = {
    val s = Source.fromFile("conf/messages.ru", "UTF-8")
    val entries = try {
      s.getLines().map(_.trim).filter(l => l.contains("=") && !l.startsWith("#")).map { l =>
        val i = l.indexOf('=')
        l.substring(0, i).trim -> l.substring(i + 1).trim
      }.toMap
    } finally s.close()
    val api = new DefaultMessagesApi(Map("ru" -> entries), new DefaultLangs(Seq(Lang("ru"))))
    MessagesImpl(Lang("ru"), api)
  }

  private def blobJson(body: String, truncated: Boolean = false, origSize: Long = -1L) = {
    val raw = body.getBytes(UTF_8)
    val sz = if (origSize >= 0) origSize else raw.length.toLong
    Json.obj(
      "data_base64" -> Base64.getEncoder.encodeToString(raw),
      "original_size" -> sz,
      "truncated" -> truncated
    )
  }

  private def bodyBytes(r: Result): Array[Byte] =
    Await.result(r.body.consumeData, 5.seconds).toArray

  private def bodyUtf8(r: Result): String =
    new String(bodyBytes(r), UTF_8)

  private def withServer[T](handler: HttpExchange => Unit)(fn: String => T): T = {
    val server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
    server.createContext("/", new HttpHandler {
      override def handle(exchange: HttpExchange): Unit = {
        val in = exchange.getRequestBody
        try {
          while (in.read() != -1) ()
          handler(exchange)
        } finally {
          in.close()
        }
      }
    })
    server.start()
    try fn(s"http://127.0.0.1:${server.getAddress.getPort}")
    finally server.stop(0)
  }

  private def writeBytes(ex: HttpExchange, status: Int, contentType: String, bytes: Array[Byte], extraHeaders: (String, String)*): Unit = {
    ex.getResponseHeaders.set("Content-Type", contentType)
    extraHeaders.foreach { case (k, v) => ex.getResponseHeaders.set(k, v) }
    ex.sendResponseHeaders(status, bytes.length.toLong)
    val out = ex.getResponseBody
    try out.write(bytes)
    finally out.close()
  }

  private def writeUtf8(ex: HttpExchange, status: Int, contentType: String, body: String, extraHeaders: (String, String)*): Unit =
    writeBytes(ex, status, contentType, body.getBytes(UTF_8), extraHeaders: _*)

  test("BridgeConfig.fromConfig trims values, strips trailing slashes, and fails closed on incomplete config") {
    assert(BridgeConfig.fromConfig(Configuration.empty).isEmpty)
    assert(BridgeConfig.fromConfig(Configuration.from(Map("bridge.url" -> "http://127.0.0.1:8082"))).isEmpty)
    assert(BridgeConfig.fromConfig(Configuration.from(Map("bridge.token" -> "secret"))).isEmpty)
    assert(BridgeConfig.fromConfig(Configuration.from(Map("bridge.url" -> "   ", "bridge.token" -> "secret"))).isEmpty)
    assert(BridgeConfig.fromConfig(Configuration.from(Map("bridge.url" -> "http://127.0.0.1:8082", "bridge.token" -> "  "))).isEmpty)
    assert(BridgeConfig.fromConfig(Configuration.from(Map("fileserver.url" -> "http://127.0.0.1:8082/fs/"))).isEmpty)

    val parsed = BridgeConfig.fromConfig(Configuration.from(Map(
      "bridge.url" -> "  http://127.0.0.1:8082///  ",
      "bridge.token" -> "  tok-123  "
    )))
    assert(parsed.contains(BridgeConfig("http://127.0.0.1:8082", "tok-123")))
  }

  test("parseCompileAssets decodes compile stdout/stderr, truncation, null/empty, and rejects invalid JSON") {
    val json = Json.obj(
      "testing_id" -> 123,
      "source" -> "local",
      "stdout" -> blobJson("line1"),
      "stderr" -> blobJson("err1", truncated = true, origSize = 4096)
    )
    val parsed = Outputs.parseCompileAssets(json)
    assert(parsed.isSuccess)
    val co = parsed.get.get
    assert(co.combinedText == "line1\nerr1\n... [truncated, 4096 bytes total]")
    assert(co.combinedText(ruMessages) == "line1\nerr1\n... [обрезано, всего 4096 байт]")

    val emptyCompile = Outputs.parseCompileAssets(Json.obj("testing_id" -> 1, "source" -> "local", "stdout" -> JsNull))
    assert(emptyCompile == JsSuccess(None))

    val emptyBytes = Outputs.parseCompileAssets(Json.obj("testing_id" -> 1, "stdout" -> blobJson("")))
    assert(emptyBytes.isSuccess && emptyBytes.get.exists(_.combinedText.isEmpty))

    assert(Outputs.parseCompileAssets(Json.obj()).isError)
    assert(Outputs.parseCompileAssets(Json.obj("testing_id" -> 1, "stdout" -> Json.obj(
      "data_base64" -> "!!!not-base64!!!", "original_size" -> 1, "truncated" -> false
    ))).isError)
  }

  test("parseAllAssets decodes compile and per-test artifacts including interactor_error, truncation, and nulls") {
    val json = Json.obj(
      "testing_id" -> 55,
      "source" -> "local",
      "compile" -> Json.obj(
        "stdout" -> blobJson("comp-out"),
        "stderr" -> blobJson("comp-err", truncated = true, origSize = 200)
      ),
      "tests" -> Json.arr(
        Json.obj(
          "test_no" -> 1,
          "input" -> blobJson("1 2\n"),
          "output" -> blobJson("3\n"),
          "answer" -> blobJson("3\n"),
          "solution_stderr" -> blobJson("dbg", truncated = true, origSize = 9000),
          "tester_output" -> blobJson("ok"),
          "tester_error" -> blobJson("checker-warn"),
          "interactor_error" -> blobJson("interactor-oops", truncated = true, origSize = 512)
        ),
        Json.obj(
          "test_no" -> 2,
          "input" -> JsNull,
          "output" -> blobJson("")
        )
      )
    )

    val res = Outputs.parseAllAssets(json)
    assert(res.isSuccess)
    val ta = res.get
    assert(ta.compile.get.stdout.get.textUtf8 == "comp-out")
    assert(ta.compile.get.stderr.get.truncated)
    assert(ta.compile.get.stderr.get.originalSize == 200L)

    assert(ta.tests.keySet == Set(1, 2))
    val t1 = ta.tests(1)
    assert(t1.input.get.textUtf8 == "1 2\n")
    assert(t1.output.get.textUtf8 == "3\n")
    assert(t1.answer.get.textUtf8 == "3\n")
    assert(t1.solutionStderr.get.truncated)
    assert(t1.solutionStderr.get.originalSize == 9000L)
    assert(t1.testerOutput.get.textUtf8 == "ok")
    assert(t1.testerError.get.textUtf8 == "checker-warn")
    assert(t1.interactorError.get.textUtf8 == "interactor-oops")
    assert(t1.interactorError.get.truncated)
    assert(t1.interactorError.get.originalSize == 512L)

    val t2 = ta.tests(2)
    assert(t2.input.isEmpty)
    assert(t2.output.get.textUtf8 == "")
    assert(t2.interactorError.isEmpty)

    val nullTests = Outputs.parseAllAssets(Json.obj("testing_id" -> 55, "compile" -> JsNull, "tests" -> JsNull))
    assert(nullTests == JsSuccess(TestingAssets(None, Map.empty)))

    assert(Outputs.parseAllAssets(Json.obj("error" -> "bad")).isError)
    assert(Outputs.parseAllAssets(Json.arr()).isError)
    assert(Outputs.parseAllAssets(Json.obj("testing_id" -> 55, "tests" -> Json.arr(
      Json.obj("test_no" -> 1, "input" -> Json.obj("data_base64" -> "@@@", "original_size" -> 1, "truncated" -> false))
    ))).isInstanceOf[JsError])
  }

  test("BridgeOutputs sends Bearer auth, fetches JSON endpoints, and maps failures cleanly") {
    val unconfigured = new BridgeOutputs(None, ws)
    assert(Await.result(unconfigured.getCompileAssets(123), 5.seconds).isEmpty)
    assert(Await.result(unconfigured.getAllAssets(123), 5.seconds) == FetchUnconfigured)

    withServer { ex =>
      val auth = Option(ex.getRequestHeaders.getFirst("Authorization"))
      if (!auth.contains("Bearer test-token")) {
        writeUtf8(ex, 401, "application/json", """{"error":"authentication required"}""")
      } else {
        ex.getRequestURI.getPath match {
          case "/api/v1/testings/123/compile" =>
            writeUtf8(ex, 200, "application/json", Json.stringify(Json.obj(
              "testing_id" -> 123,
              "source" -> "local",
              "stdout" -> blobJson("ok"),
              "stderr" -> blobJson("warn")
            )))
          case "/api/v1/testings/123/tests" =>
            writeUtf8(ex, 200, "application/json", Json.stringify(Json.obj(
              "testing_id" -> 123,
              "source" -> "local",
              "compile" -> Json.obj("stderr" -> blobJson("comp-err")),
              "tests" -> Json.arr(Json.obj(
                "test_no" -> 1,
                "interactor_error" -> blobJson("pipe closed")
              ))
            )))
          case "/api/v1/testings/404/tests" =>
            writeUtf8(ex, 404, "application/json", """{"error":"testing 404 not found"}""")
          case "/api/v1/testings/502/tests" =>
            writeUtf8(ex, 502, "application/json", """{"error":"upstream failed"}""")
          case "/api/v1/testings/777/tests" =>
            writeUtf8(ex, 200, "text/plain", "not-json")
          case _ =>
            writeUtf8(ex, 404, "application/json", """{"error":"not found"}""")
        }
      }
    } { baseUrl =>
      val bridge = new BridgeOutputs(Some(BridgeConfig(baseUrl, "test-token")), ws)
      val comp = Await.result(bridge.getCompileAssets(123), 5.seconds)
      assert(comp.exists(_.combinedText == "ok\nwarn"))

      val all = Await.result(bridge.getAllAssets(123), 5.seconds)
      all match {
        case FetchOk(assets) =>
          assert(assets.compile.flatMap(_.stderr).exists(_.textUtf8 == "comp-err"))
          assert(assets.tests(1).interactorError.exists(_.textUtf8 == "pipe closed"))
        case other => fail(s"expected FetchOk, got $other")
      }

      assert(Await.result(bridge.getAllAssets(404), 5.seconds) == FetchFailed("HTTP 404: testing 404 not found"))
      assert(Await.result(bridge.getAllAssets(502), 5.seconds) == FetchFailed("HTTP 502: upstream failed"))
      assert(Await.result(bridge.getAllAssets(777), 5.seconds).isInstanceOf[FetchFailed])

      val wrongToken = new BridgeOutputs(Some(BridgeConfig(baseUrl, "wrong-token")), ws)
      assert(Await.result(wrongToken.getAllAssets(123), 5.seconds) == FetchFailed("HTTP 401: authentication required"))
      assert(Await.result(wrongToken.getCompileAssets(123), 5.seconds).isEmpty)
    }

    val unreachable = new BridgeOutputs(Some(BridgeConfig("http://127.0.0.1:9", "tok")), ws)
    assert(Await.result(unreachable.getAllAssets(123), 5.seconds).isInstanceOf[FetchFailed])
    assert(Await.result(unreachable.getCompileAssets(123), 5.seconds).isEmpty)
  }

  test("BridgeOutputs streams artifacts and zip archives, preserves headers, and drains non-200 bodies without leaking connections") {
    val unconfigured = new BridgeOutputs(None, ws)
    assert(Await.result(unconfigured.streamTaskArtifact(1, "source", download = false), 5.seconds).header.status == Status.SERVICE_UNAVAILABLE)
    assert(Await.result(unconfigured.streamTestArtifact(1, 1, "input", download = false), 5.seconds).header.status == Status.SERVICE_UNAVAILABLE)
    assert(Await.result(unconfigured.streamArchive(1), 5.seconds).header.status == Status.SERVICE_UNAVAILABLE)

    val hits = new AtomicInteger(0)
    val largeErrorBody = "x" * (64 * 1024)

    withServer { ex =>
      hits.incrementAndGet()
      if (!Option(ex.getRequestHeaders.getFirst("Authorization")).contains("Bearer stream-token")) {
        writeUtf8(ex, 401, "application/json", """{"error":"authentication required"}""")
      } else {
        val path = ex.getRequestURI.getPath
        val query = Option(ex.getRequestURI.getRawQuery).getOrElse("")
        (path, query) match {
          case ("/api/v1/testings/123/artifacts/compile_stderr", "") =>
            writeUtf8(
              ex, 200, "text/plain; charset=utf-8", "compiler warning\n",
              "Content-Disposition" -> """inline; filename="testing-123-compile_stderr.txt""""
            )
          case ("/api/v1/testings/123/artifacts/compiled", "download=1") =>
            writeBytes(
              ex, 200, "application/octet-stream", Array[Byte](1, 2, 3, 4),
              "Content-Disposition" -> """attachment; filename="testing-123-compiled.bin""""
            )
          case ("/api/v1/testings/123/tests/2/artifacts/interactor_err", "download=1") =>
            writeUtf8(
              ex, 200, "application/octet-stream", "interactor trace",
              "Content-Disposition" -> """attachment; filename="testing-123-test-2-interactor_err.txt""""
            )
          case ("/api/v1/testings/123/tests/2/artifacts/input", "") =>
            writeUtf8(ex, 200, "text/plain; charset=utf-8", "42\n")
          case ("/api/v1/testings/123/archive", "") =>
            writeBytes(
              ex, 200, "application/zip", "PK\u0003\u0004zipbody".getBytes(UTF_8),
              "Content-Disposition" -> """attachment; filename="testing-123.zip""""
            )
          case ("/api/v1/testings/400/artifacts/source", _) =>
            writeUtf8(ex, 400, "application/json", largeErrorBody)
          case ("/api/v1/testings/404/tests/1/artifacts/output", _) =>
            writeUtf8(ex, 404, "application/json", largeErrorBody)
          case ("/api/v1/testings/502/archive", _) =>
            writeUtf8(ex, 502, "application/json", largeErrorBody)
          case _ =>
            writeUtf8(ex, 404, "application/json", """{"error":"not found"}""")
        }
      }
    } { baseUrl =>
      val bridge = new BridgeOutputs(Some(BridgeConfig(baseUrl, "stream-token")), ws)

      // Local input validation
      assert(Await.result(bridge.streamTaskArtifact(123, "../bad", download = false), 5.seconds).header.status == Status.BAD_REQUEST)
      assert(Await.result(bridge.streamTestArtifact(123, 0, "input", download = false), 5.seconds).header.status == Status.BAD_REQUEST)
      assert(Await.result(bridge.streamTestArtifact(123, 1, "bad_kind", download = false), 5.seconds).header.status == Status.BAD_REQUEST)
      assert(Await.result(bridge.streamArchive(0), 5.seconds).header.status == Status.BAD_REQUEST)

      // Task artifact inline
      val rTaskInline = Await.result(bridge.streamTaskArtifact(123, "compile_stderr", download = false), 5.seconds)
      assert(rTaskInline.header.status == Status.OK)
      assert(rTaskInline.header.headers.get(HeaderNames.CONTENT_DISPOSITION).contains("""inline; filename="testing-123-compile_stderr.txt""""))
      assert(rTaskInline.header.headers.get("X-Content-Type-Options").contains("nosniff"))
      assert(rTaskInline.header.headers.get("Content-Security-Policy").contains("default-src 'none'"))
      assert(bodyUtf8(rTaskInline) == "compiler warning\n")

      // Task artifact download
      val rTaskDl = Await.result(bridge.streamTaskArtifact(123, "compiled", download = true), 5.seconds)
      assert(rTaskDl.header.status == Status.OK)
      assert(rTaskDl.header.headers.get(HeaderNames.CONTENT_DISPOSITION).contains("""attachment; filename="testing-123-compiled.bin""""))
      assert(bodyBytes(rTaskDl).toSeq == Seq[Byte](1, 2, 3, 4))

      // Test artifact download & fallback Content-Disposition inline
      val rTestDl = Await.result(bridge.streamTestArtifact(123, 2, "interactor_err", download = true), 5.seconds)
      assert(rTestDl.header.status == Status.OK)
      assert(rTestDl.header.headers.get(HeaderNames.CONTENT_DISPOSITION).contains("""attachment; filename="testing-123-test-2-interactor_err.txt""""))
      assert(rTestDl.header.headers.get("X-Content-Type-Options").contains("nosniff"))
      assert(rTestDl.header.headers.get("Content-Security-Policy").contains("default-src 'none'"))
      assert(bodyUtf8(rTestDl) == "interactor trace")

      val rTestFallback = Await.result(bridge.streamTestArtifact(123, 2, "input", download = false), 5.seconds)
      assert(rTestFallback.header.status == Status.OK)
      assert(rTestFallback.header.headers.get(HeaderNames.CONTENT_DISPOSITION).contains("""inline; filename="testing-123-test-2-input.txt""""))
      assert(bodyUtf8(rTestFallback) == "42\n")

      // Archive streaming
      val rArchive = Await.result(bridge.streamArchive(123), 5.seconds)
      assert(rArchive.header.status == Status.OK)
      assert(rArchive.body.contentType.contains("application/zip"))
      assert(rArchive.header.headers.get(HeaderNames.CONTENT_DISPOSITION).contains("""attachment; filename="testing-123.zip""""))
      assert(rArchive.header.headers.get("X-Content-Type-Options").contains("nosniff"))
      assert(bodyUtf8(rArchive) == "PK\u0003\u0004zipbody")

      // Non-200 error mapping & repeated draining against maxConnectionsPerHost=2
      for (_ <- 1 to 10) {
        val r400 = Await.result(bridge.streamTaskArtifact(400, "source", download = false), 5.seconds)
        assert(r400.header.status == Status.BAD_REQUEST)
        val r404 = Await.result(bridge.streamTestArtifact(404, 1, "output", download = false), 5.seconds)
        assert(r404.header.status == Status.NOT_FOUND)
        val r502 = Await.result(bridge.streamArchive(502), 5.seconds)
        assert(r502.header.status == Status.BAD_GATEWAY)
      }

      // Pool is still healthy after 30 drained error streams
      val rAfter = Await.result(bridge.streamTaskArtifact(123, "compile_stderr", download = false), 5.seconds)
      assert(rAfter.header.status == Status.OK)
      assert(bodyUtf8(rAfter) == "compiler warning\n")
    }
    assert(hits.get() >= 36)
  }

  test("admin and contestant showsubmit views render outputs, interactor_err, artifact links, and warning alert in Russian") {
    val now = new DateTime(2026, 11, 20, 12, 0)
    val contest = Contest(3, "Round 3", now.minusHours(1), now.plusHours(2), Some("62042"), 1)
    val selected = SelectedContest(contest, Seq(3 -> "Round 3"), canModify = true, isSuperAdmin = true)
    val team = Team(1, 7, "Иван Иванов", "Школа 1", "Город", None)
    val loggedIn = LoggedInTeam("u1", contest, team, Nil)
    val sub = Submit(SubmitId(10, Arrived(now, 120), 1, 3, RatedProblem("A", 10), "cpp"),
      finished = true, compiled = false, passed = 0, taken = 1, Some(100), Some(0), 10)
    val fs = FullyDescribedSubmit(sub, 1, SubmitWaiting, SubmitStats(TimeMs(10), Memory(2048)),
      Seq(
        ResultEntry(100, 0, 2, TimeMs(0), Memory(0), 0, 1),
        ResultEntry(100, 1, 13, TimeMs(10), Memory(1024), 0, 0)
      ))
    val subDetails = SubmitDetails(fs, "int main(){}".getBytes(UTF_8))
    val runs = Seq(RunSummary(100, now, Some(now), "revision 1", ruMessages("run.accepted"), success = true, SubmitStats(TimeMs(10), Memory(1024)), current = true))
    val testRows = TestRows.describe(Seq(ResultRow(1, 13, TimeMs(10), Memory(1024), None, 0)), Nil, ruMessages)

    val compErr = Asset("err-line".getBytes(UTF_8), 256, truncated = true)
    val outputs = Map(
      0 -> ResultAssets(0, None, None, None, Some(Asset("comp-out".getBytes(UTF_8), 8, truncated = false)), Some(compErr), None, None),
      1 -> ResultAssets(
        test = 1,
        input = Some(Asset("in-data".getBytes(UTF_8), 7, truncated = false)),
        output = Some(Asset("out-data".getBytes(UTF_8), 8, truncated = false)),
        answer = Some(Asset("ans-data".getBytes(UTF_8), 8, truncated = false)),
        testerOutput = Some(Asset("chk-out".getBytes(UTF_8), 7, truncated = false)),
        testerError = Some(Asset("chk-err".getBytes(UTF_8), 7, truncated = false)),
        solutionStderr = Some(Asset("sol-err".getBytes(UTF_8), 7, truncated = false)),
        interactorError = Some(Asset("int-err".getBytes(UTF_8), 7, truncated = false))
      )
    )

    implicit val req = FakeRequest()
    implicit val msgs = ruMessages

    val adminHtml = views.html.admin.showsubmit(
      subDetails, selected, outputs, runs, Some(99L), testRows, outputsError = Some("HTTP 502 Bad Gateway")
    ).body
    assert(adminHtml.contains("""<div class="alert alert-warning" role="alert">Не удалось загрузить файлы тестирования с моста: HTTP 502 Bad Gateway</div>"""))
    assert(adminHtml.contains("""href="/admin/downloadSubmit/3/10?testing=99""""))
    assert(adminHtml.contains("""href="/admin/submitArtifact/3/10/task/compile_stderr?testing=99""""))
    assert(adminHtml.contains("""href="/admin/submitArtifact/3/10/task/compile_stderr?testing=99&amp;download=true""""))
    assert(adminHtml.contains("""href="/admin/submitArtifact/3/10/test/1/interactor_err?testing=99""""))
    assert(adminHtml.contains("""href="/admin/submitArtifact/3/10/test/1/interactor_err?testing=99&amp;download=true""""))
    assert(adminHtml.contains("Stderr интерактора") && adminHtml.contains("int-err"))
    assert(adminHtml.contains("Открыть") && adminHtml.contains("Скачать"))
    assert(!adminHtml.contains("Download"))

    val teamHtml = views.html.showsubmit(
      loggedIn, Some(subDetails), testRows, Some(CompileOutput(None, Some(compErr)))
    ).body
    assert(teamHtml.contains("err-line") && teamHtml.contains("... [обрезано, всего 256 байт]"))
  }
}
