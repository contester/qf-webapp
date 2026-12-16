package models

import java.io.ByteArrayOutputStream
import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger

import akka.actor.ActorSystem
import akka.stream.Materializer
import com.sun.net.httpserver.{HttpExchange, HttpHandler, HttpServer}
import io.prometheus.metrics.expositionformats.PrometheusTextFormatWriter
import metrics.QfMetrics
import org.scalatest.BeforeAndAfterAll
import org.scalatest.funsuite.AnyFunSuite
import play.api.libs.json.{JsNull, Json}
import play.api.libs.ws.ahc.{AhcWSClient, AhcWSClientConfig}

import scala.concurrent.{Await, ExecutionContext, Future}
import scala.concurrent.duration._

class BridgeHealthMonitorSpec extends AnyFunSuite with BeforeAndAfterAll {
  private val system = ActorSystem("BridgeHealthMonitorSpec")
  private implicit val ec: ExecutionContext = system.dispatcher
  private implicit val mat: Materializer = Materializer(system)
  private val ws = AhcWSClient(AhcWSClientConfig(maxConnectionsPerHost = 4))

  override protected def afterAll(): Unit = {
    try ws.close()
    finally Await.result(system.terminate(), 10.seconds)
    super.afterAll()
  }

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

  private def writeUtf8(ex: HttpExchange, status: Int, contentType: String, body: String): Unit = {
    val bytes = body.getBytes(UTF_8)
    ex.getResponseHeaders.set("Content-Type", contentType)
    ex.sendResponseHeaders(status, bytes.length.toLong)
    val out = ex.getResponseBody
    try out.write(bytes)
    finally out.close()
  }

  private def renderMetrics(m: QfMetrics): String = {
    val out = new ByteArrayOutputStream()
    PrometheusTextFormatWriter.builder().build().write(out, m.registry.scrape())
    new String(out.toByteArray, UTF_8)
  }

  private def pingJson(
    ok: Boolean = true,
    frontendId: String = "teacherweb",
    database: String = "teacherweb",
    databaseServer: Option[String] = Some("192.0.2.10:5432"),
    directorConnected: Boolean = true,
    pgListenConnected: Boolean = true,
    storageOk: Boolean = true,
    storageMode: String = "auth",
    checkedAt: Option[String] = Some("2026-12-16T23:00:00Z"),
    durationMs: Option[Double] = Some(1.2),
    errorKind: Option[String] = None,
    error: Option[String] = None
  ): String = {
    var storage = Json.obj("ok" -> storageOk, "mode" -> storageMode)
    checkedAt.foreach(v => storage = storage + ("checked_at" -> Json.toJson(v)))
    durationMs.foreach(v => storage = storage + ("duration_ms" -> Json.toJson(v)))
    errorKind.foreach(v => storage = storage + ("error_kind" -> Json.toJson(v)))
    error.foreach(v => storage = storage + ("error" -> Json.toJson(v)))

    var root = Json.obj(
      "ok" -> ok,
      "frontend_id" -> frontendId,
      "database" -> database,
      "director_connected" -> directorConnected,
      "pg_listen_connected" -> pgListenConnected,
      "storage" -> storage
    )
    databaseServer.foreach(v => root = root + ("database_server" -> Json.toJson(v)))
    Json.stringify(root)
  }

  test("LocalDbIdentity.fromJdbcUrl parses host, port, database, user fallback, unix socket, and invalid URLs") {
    assert(LocalDbIdentity.fromJdbcUrl("jdbc:postgresql://192.0.2.10:5432/teacherweb", Some("u")) ==
      Some(LocalDbIdentity("teacherweb", Some("192.0.2.10:5432"), fromServer = false)))
    assert(LocalDbIdentity.fromJdbcUrl("jdbc:postgresql://127.0.0.1/teacherweb_test?sslmode=disable", None) ==
      Some(LocalDbIdentity("teacherweb_test", Some("127.0.0.1:5432"), fromServer = false)))
    assert(LocalDbIdentity.fromJdbcUrl("jdbc:postgresql:///teacherweb", None) ==
      Some(LocalDbIdentity("teacherweb", None, fromServer = false)))
    assert(LocalDbIdentity.fromJdbcUrl("jdbc:postgresql://127.0.0.1:5433/", Some("teacherweb")) ==
      Some(LocalDbIdentity("teacherweb", Some("127.0.0.1:5433"), fromServer = false)))
    assert(LocalDbIdentity.fromJdbcUrl("jdbc:postgresql://127.0.0.1:5433/", None).isEmpty)
    assert(LocalDbIdentity.fromJdbcUrl("jdbc:postgresql://h1:5432,h2:5433/teacherweb", None) ==
      Some(LocalDbIdentity("teacherweb", None, fromServer = false)))
    assert(LocalDbIdentity.fromJdbcUrl("jdbc:h2:mem:test", None).isEmpty)
    assert(LocalDbIdentity.fromJdbcUrl("   ", None).isEmpty)
    assert(LocalDbIdentity.fromJdbcUrl(null, None).isEmpty)
  }

  test("Outputs.parsePingResponse handles full, omitted, empty, and null optional fields") {
    val full = Outputs.parsePingResponse(Json.parse(pingJson(errorKind = Some(""), error = Some(""))))
    assert(full.isSuccess)
    val f = full.get
    assert(f.ok && f.frontendId == "teacherweb" && f.database == "teacherweb")
    assert(f.databaseServer.contains("192.0.2.10:5432"))
    assert(f.directorConnected && f.pgListenConnected)
    assert(f.storage == BridgeStoragePing(ok = true, mode = "auth", Some("2026-12-16T23:00:00Z"), Some(1.2), None, None))

    val minimal = Outputs.parsePingResponse(Json.obj(
      "ok" -> true,
      "frontend_id" -> "teacherweb",
      "database" -> "teacherweb",
      "database_server" -> JsNull,
      "director_connected" -> false,
      "pg_listen_connected" -> true,
      "storage" -> Json.obj(
        "ok" -> false,
        "mode" -> "auth",
        "checked_at" -> JsNull,
        "duration_ms" -> JsNull,
        "error_kind" -> "timeout",
        "error" -> "deadline exceeded"
      )
    ))
    assert(minimal.isSuccess)
    val m = minimal.get
    assert(m.databaseServer.isEmpty && !m.directorConnected && m.pgListenConnected)
    assert(m.storage == BridgeStoragePing(ok = false, mode = "auth", None, None, Some("timeout"), Some("deadline exceeded")))

    assert(Outputs.parsePingResponse(Json.obj("ok" -> true)).isError)
  }

  test("BridgeOutputs.ping sends Bearer auth, ?refresh=1 when requested, handles 200/401/404/parse_error/connect error and records metrics") {
    val metrics = QfMetrics.create(registerJvm = false, appVersion = "test")
    val unconfigured = new BridgeOutputs(None, ws, metrics)
    assert(Await.result(unconfigured.ping(), 5.seconds) == BridgePingUnconfigured)

    @volatile var seenQueries: Seq[String] = Nil
    @volatile var mode = "ok"

    withServer { ex =>
      val auth = Option(ex.getRequestHeaders.getFirst("Authorization"))
      if (!auth.contains("Bearer ping-secret")) {
        writeUtf8(ex, 401, "application/json", """{"error":"authentication required"}""")
      } else if (ex.getRequestURI.getPath != "/api/v1/ping") {
        writeUtf8(ex, 404, "application/json", """{"error":"not found"}""")
      } else {
        seenQueries = seenQueries :+ Option(ex.getRequestURI.getRawQuery).getOrElse("")
        mode match {
          case "ok" => writeUtf8(ex, 200, "application/json", pingJson())
          case "404" => writeUtf8(ex, 404, "application/json", """{"error":"not found"}""")
          case "badjson" => writeUtf8(ex, 200, "text/plain", "not-json")
        }
      }
    } { baseUrl =>
      val bridge = new BridgeOutputs(Some(BridgeConfig(baseUrl, "ping-secret")), ws, metrics)
      val r1 = Await.result(bridge.ping(refresh = false), 5.seconds)
      assert(r1.isInstanceOf[BridgePingOk])
      val r2 = Await.result(bridge.ping(refresh = true), 5.seconds)
      assert(r2.isInstanceOf[BridgePingOk])
      assert(seenQueries == Seq("", "refresh=1"))

      mode = "404"
      assert(Await.result(bridge.ping(), 5.seconds) match {
        case BridgePingHttpError(404, "not found", _) => true
        case other => fail(s"expected 404, got $other")
      })

      mode = "badjson"
      assert(Await.result(bridge.ping(), 5.seconds) match {
        case BridgePingHttpError(200, detail, _) => detail.contains("invalid JSON")
        case other => fail(s"expected 200 parse error, got $other")
      })

      val wrongToken = new BridgeOutputs(Some(BridgeConfig(baseUrl, "wrong")), ws, metrics)
      assert(Await.result(wrongToken.ping(), 5.seconds) match {
        case BridgePingHttpError(401, "authentication required", _) => true
        case other => fail(s"expected 401, got $other")
      })
    }

    val unreachable = new BridgeOutputs(Some(BridgeConfig("http://127.0.0.1:9", "tok")), ws, metrics)
    assert(Await.result(unreachable.ping(), 5.seconds) match {
      case BridgePingTransportError(msg, _) => msg.nonEmpty
      case other => fail(s"expected transport error, got $other")
    })

    val text = renderMetrics(metrics)
    assert(text.contains("""qf_webapp_bridge_requests_total{endpoint="ping",status="200"} 2.0"""), text)
    assert(text.contains("""qf_webapp_bridge_requests_total{endpoint="ping",status="404"} 1.0"""), text)
    assert(text.contains("""qf_webapp_bridge_requests_total{endpoint="ping",status="4xx"} 1.0"""), text)
    assert(text.contains("""qf_webapp_bridge_requests_total{endpoint="ping",status="parse_error"} 1.0"""), text)
    assert(text.contains("""qf_webapp_bridge_requests_total{endpoint="ping",status="error"} 1.0"""), text)
  }

  test("BridgeHealthMonitor and QfMetrics.registerBridgeHealth reflect match, DB mismatch, server mismatch, storage.ok=false, 401/404/connect error, and unconfigured") {
    // Unconfigured
    locally {
      val metrics = QfMetrics.create(registerJvm = false, appVersion = "test")
      val mon = new BridgeHealthMonitor(
        new BridgeOutputs(None, ws, metrics),
        () => Future.successful(Some(LocalDbIdentity("teacherweb", None, fromServer = true))),
        system.scheduler
      )
      metrics.registerBridgeHealth(() => mon.snapshot())

      val before = mon.snapshot()
      assert(!before.configured && before.ping.isEmpty && !before.up && before.dbMatch.isEmpty)

      val after = Await.result(mon.probeNow(), 5.seconds)
      assert(!after.configured && after.ping.contains(BridgePingUnconfigured) && !after.up && after.dbMatch.isEmpty)
      assert(after.storageUp.isEmpty && after.checkedAt.isEmpty && after.durationSeconds.isEmpty)

      val mText = renderMetrics(metrics)
      assert(mText.contains("qf_webapp_bridge_up 0.0"), mText)
      assert(mText.contains("qf_webapp_bridge_db_match 0.0"), mText)
      assert(mText.contains("qf_webapp_bridge_storage_up 0.0"), mText)
      assert(mText.contains("qf_webapp_bridge_probe_timestamp_seconds 0.0"), mText)
      assert(mText.contains("qf_webapp_bridge_probe_duration_seconds 0.0"), mText)
    }

    @volatile var responseMode = "ok"
    withServer { ex =>
      if (!Option(ex.getRequestHeaders.getFirst("Authorization")).contains("Bearer good-token")) {
        writeUtf8(ex, 401, "application/json", """{"error":"bad token"}""")
      } else responseMode match {
        case "ok" =>
          writeUtf8(ex, 200, "application/json", pingJson())
        case "no_server" =>
          writeUtf8(ex, 200, "application/json", pingJson(databaseServer = None))
        case "db_mismatch" =>
          writeUtf8(ex, 200, "application/json", pingJson(database = "teacherweb_prod", databaseServer = Some("192.0.2.10:5432")))
        case "server_mismatch" =>
          writeUtf8(ex, 200, "application/json", pingJson(database = "teacherweb", databaseServer = Some("192.0.2.99:5432")))
        case "storage_down" =>
          writeUtf8(ex, 200, "application/json", pingJson(
            ok = false,
            storageOk = false,
            errorKind = Some("auth"),
            error = Some("crabfiler rejected token")
          ))
        case "404" =>
          writeUtf8(ex, 404, "application/json", """{"error":"not found"}""")
      }
    } { baseUrl =>
      val metrics = QfMetrics.create(registerJvm = false, appVersion = "test")
      val local = LocalDbIdentity("teacherweb", Some("192.0.2.10:5432"), fromServer = true)
      val mon = new BridgeHealthMonitor(
        new BridgeOutputs(Some(BridgeConfig(baseUrl, "good-token")), ws, metrics),
        () => Future.successful(Some(local)),
        system.scheduler
      )
      metrics.registerBridgeHealth(() => mon.snapshot())

      // 1. 200 OK + DB & server match
      val okSnap = Await.result(mon.probeNow(), 5.seconds)
      assert(okSnap.up && okSnap.dbMatch.contains(true) && okSnap.storageUp.contains(true))
      assert(okSnap.directorConnected.contains(true) && okSnap.pgListenConnected.contains(true))
      assert(okSnap.checkedAt.isDefined && okSnap.durationSeconds.exists(_ >= 0.0))
      val okText = renderMetrics(metrics)
      assert(okText.contains("qf_webapp_bridge_up 1.0"), okText)
      assert(okText.contains("qf_webapp_bridge_db_match 1.0"), okText)
      assert(okText.contains("qf_webapp_bridge_storage_up 1.0"), okText)
      assert(!okText.contains("qf_webapp_bridge_probe_timestamp_seconds 0.0"), okText)

      // 2. 200 OK with omitted database_server still matches on database name
      responseMode = "no_server"
      val noSrv = Await.result(mon.probeNow(), 5.seconds)
      assert(noSrv.up && noSrv.dbMatch.contains(true))

      // 2b. JDBC URL fallback (fromServer = false, hostname) skips IP-vs-hostname serverAddr comparison
      val urlFallbackMatchMon = new BridgeHealthMonitor(
        new BridgeOutputs(Some(BridgeConfig(baseUrl, "good-token")), ws, metrics),
        () => Future.successful(Some(LocalDbIdentity("teacherweb", Some("lwcpgsql.sgu.ru:5432"), fromServer = false))),
        system.scheduler
      )
      responseMode = "ok"
      val urlFallbackOk = Await.result(urlFallbackMatchMon.probeNow(), 5.seconds)
      assert(urlFallbackOk.up && urlFallbackOk.dbMatch.contains(true))

      val urlFallbackMismatchMon = new BridgeHealthMonitor(
        new BridgeOutputs(Some(BridgeConfig(baseUrl, "good-token")), ws, metrics),
        () => Future.successful(Some(LocalDbIdentity("teacherweb_test", Some("lwcpgsql.sgu.ru:5432"), fromServer = false))),
        system.scheduler
      )
      val urlFallbackMismatch = Await.result(urlFallbackMismatchMon.probeNow(), 5.seconds)
      assert(!urlFallbackMismatch.up && urlFallbackMismatch.dbMatch.contains(false))

      // 3. DB name mismatch
      responseMode = "db_mismatch"
      val dbMismatch = Await.result(mon.probeNow(), 5.seconds)
      assert(!dbMismatch.up && dbMismatch.dbMatch.contains(false) && dbMismatch.storageUp.contains(true))
      val dbMismatchText = renderMetrics(metrics)
      assert(dbMismatchText.contains("qf_webapp_bridge_up 0.0"), dbMismatchText)
      assert(dbMismatchText.contains("qf_webapp_bridge_db_match 0.0"), dbMismatchText)
      assert(dbMismatchText.contains("qf_webapp_bridge_storage_up 1.0"), dbMismatchText)

      // 4. Server address mismatch
      responseMode = "server_mismatch"
      val srvMismatch = Await.result(mon.probeNow(), 5.seconds)
      assert(!srvMismatch.up && srvMismatch.dbMatch.contains(false))

      // 5. storage.ok = false while DB matches -> up=true, dbMatch=true, storageUp=false
      responseMode = "storage_down"
      val storageDown = Await.result(mon.probeNow(), 5.seconds)
      assert(storageDown.up && storageDown.dbMatch.contains(true) && storageDown.storageUp.contains(false))
      storageDown.ping match {
        case Some(BridgePingOk(r, _)) =>
          assert(r.storage.errorKind.contains("auth") && r.storage.error.contains("crabfiler rejected token"))
        case other => fail(s"expected BridgePingOk, got $other")
      }
      val storageDownText = renderMetrics(metrics)
      assert(storageDownText.contains("qf_webapp_bridge_up 1.0"), storageDownText)
      assert(storageDownText.contains("qf_webapp_bridge_db_match 1.0"), storageDownText)
      assert(storageDownText.contains("qf_webapp_bridge_storage_up 0.0"), storageDownText)

      // 6. 404 on old bridge
      responseMode = "404"
      val notFound = Await.result(mon.probeNow(), 5.seconds)
      assert(!notFound.up && notFound.dbMatch.isEmpty && notFound.storageUp.isEmpty)
      assert(notFound.ping match {
        case Some(BridgePingHttpError(404, _, _)) => true
        case _ => false
      })
      val nfText = renderMetrics(metrics)
      assert(nfText.contains("qf_webapp_bridge_up 0.0"), nfText)
      assert(nfText.contains("qf_webapp_bridge_db_match 0.0"), nfText)
      assert(nfText.contains("qf_webapp_bridge_storage_up 0.0"), nfText)

      // 7. Recovery from 404 back to 200 OK
      responseMode = "ok"
      val recovered = Await.result(mon.probeNow(), 5.seconds)
      assert(recovered.up && recovered.dbMatch.contains(true) && recovered.storageUp.contains(true))
      val recText = renderMetrics(metrics)
      assert(recText.contains("qf_webapp_bridge_up 1.0"), recText)
      assert(recText.contains("qf_webapp_bridge_db_match 1.0"), recText)
      assert(recText.contains("qf_webapp_bridge_storage_up 1.0"), recText)

      // 8. 401 unauthorized
      val badTokMon = new BridgeHealthMonitor(
        new BridgeOutputs(Some(BridgeConfig(baseUrl, "wrong-token")), ws, metrics),
        () => Future.successful(Some(local)),
        system.scheduler
      )
      val unauth = Await.result(badTokMon.probeNow(), 5.seconds)
      assert(!unauth.up && unauth.dbMatch.isEmpty)
      assert(unauth.ping match {
        case Some(BridgePingHttpError(401, _, _)) => true
        case _ => false
      })
    }

    // 9. Connection refused
    val deadMetrics = QfMetrics.create(registerJvm = false, appVersion = "test")
    val deadMon = new BridgeHealthMonitor(
      new BridgeOutputs(Some(BridgeConfig("http://127.0.0.1:9", "tok")), ws, deadMetrics),
      () => Future.successful(Some(LocalDbIdentity("teacherweb", None, fromServer = true))),
      system.scheduler
    )
    deadMetrics.registerBridgeHealth(() => deadMon.snapshot())
    val deadSnap = Await.result(deadMon.probeNow(), 5.seconds)
    assert(!deadSnap.up && deadSnap.dbMatch.isEmpty && deadSnap.ping.exists(_.isInstanceOf[BridgePingTransportError]))
    val deadText = renderMetrics(deadMetrics)
    assert(deadText.contains("qf_webapp_bridge_up 0.0"), deadText)
    assert(!deadText.contains("qf_webapp_bridge_probe_timestamp_seconds 0.0"), deadText)
  }

  test("BridgeHealthMonitor caches LocalDbIdentity once fromServer=true, deduplicates concurrent probes, and start/stop schedules cleanly") {
    val dbCalls = new AtomicInteger(0)
    val httpCalls = new AtomicInteger(0)
    val entered = new CountDownLatch(1)
    val release = new CountDownLatch(1)

    withServer { ex =>
      val n = httpCalls.incrementAndGet()
      if (n == 1) {
        entered.countDown()
        assert(release.await(5, TimeUnit.SECONDS))
      }
      writeUtf8(ex, 200, "application/json", pingJson(databaseServer = Some("127.0.0.1:5432")))
    } { baseUrl =>
      val resolver: () => Future[Option[LocalDbIdentity]] = () => {
        val c = dbCalls.incrementAndGet()
        if (c == 1) Future.successful(Some(LocalDbIdentity("teacherweb", None, fromServer = false)))
        else Future.successful(Some(LocalDbIdentity("teacherweb", Some("127.0.0.1:5432"), fromServer = true)))
      }

      val mon = new BridgeHealthMonitor(
        new BridgeOutputs(Some(BridgeConfig(baseUrl, "tok")), ws),
        resolver,
        system.scheduler,
        interval = 30.millis,
        initialDelay = 20.millis
      )

      try {
        // Concurrent probes share one HTTP request
        val f1 = mon.probeNow(refreshBridge = true)
        assert(entered.await(5, TimeUnit.SECONDS))
        val f2 = mon.probeNow(refreshBridge = true)
        release.countDown()

        val s1 = Await.result(f1, 5.seconds)
        val s2 = Await.result(f2, 5.seconds)
        assert(s1 == s2 && s1.up)
        assert(httpCalls.get() == 1)
        assert(dbCalls.get() == 1)
        assert(s1.localDb.contains(LocalDbIdentity("teacherweb", None, fromServer = false)))

        // Second probe picks up fromServer=true and caches it
        val s3 = Await.result(mon.probeNow(refreshBridge = false), 5.seconds)
        assert(s3.localDb.contains(LocalDbIdentity("teacherweb", Some("127.0.0.1:5432"), fromServer = true)))
        assert(dbCalls.get() == 2)

        // Third probe reuses cached server identity without querying DB again
        val s4 = Await.result(mon.probeNow(refreshBridge = false), 5.seconds)
        assert(s4.up && dbCalls.get() == 2 && httpCalls.get() == 3)

        // start() schedules periodic probes; stop() halts them cleanly
        mon.start()
        val deadline = System.nanoTime() + 2.seconds.toNanos
        while (httpCalls.get() < 5 && System.nanoTime() < deadline) Thread.sleep(15)
        assert(httpCalls.get() >= 5)

        mon.stop()
        Thread.sleep(60)
        val afterStop = httpCalls.get()
        Thread.sleep(120)
        assert(httpCalls.get() == afterStop)
      } finally {
        mon.stop()
      }
    }
  }
}
