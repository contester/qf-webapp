package utils

import akka.actor.ActorSystem
import akka.stream.Materializer
import com.typesafe.config.ConfigFactory
import controllers.Application
import org.scalatest.BeforeAndAfterAll
import org.scalatest.funsuite.AnyFunSuite
import play.api.Configuration
import play.api.libs.json.Json
import play.api.mvc.{EssentialAction, Results}
import play.api.test.FakeRequest
import play.api.test.Helpers.{defaultAwaitTimeout, status}

import scala.concurrent.Await
import scala.concurrent.duration._

class NetProbeConfigSpec extends AnyFunSuite with BeforeAndAfterAll {
  private val system = ActorSystem("NetProbeConfigSpec")
  private implicit val mat: Materializer = Materializer(system)

  override protected def afterAll(): Unit = {
    Await.result(system.terminate(), 5.seconds)
  }

  private def loadHocon(s: String): Configuration =
    Configuration(ConfigFactory.parseString(s))

  test("fromConfig returns None when missing or when no valid targets exist") {
    assert(NetProbeConfig.fromConfig(Configuration.empty).isEmpty)
    assert(NetProbeConfig.fromConfig(loadHocon("netprobe { targets = [] }")).isEmpty)
    assert(NetProbeConfig.fromConfig(loadHocon(
      """netprobe {
        |  targets = [
        |    { id = "bad id", kind = "img", url = "https://example.com/a.png" }
        |    { id = "UPPER", kind = "img", url = "https://example.com/a.png" }
        |    { id = "http_only", kind = "img", url = "http://example.com/a.png" }
        |    { id = "bad_kind", kind = "fetch", url = "https://example.com/a.json" }
        |    { id = "missing_url", kind = "img" }
        |  ]
        |}""".stripMargin)).isEmpty)
  }

  test("fromConfig validates, deduplicates keeping first, and clamps numeric settings") {
    val cfg = NetProbeConfig.fromConfig(loadHocon(
      """netprobe {
        |  timeoutMs = 50
        |  intervalSec = 99999
        |  heartbeatSec = 10
        |  submitStaleSec = 5
        |  targets = [
        |    { id = "yandex", kind = "IMG", url = "https://yandex.ru/favicon.ico", minWidth = 0, expectedWidth = 16 }
        |    { id = "yandex", kind = "cors", url = "https://duplicate.example/probe.json" }
        |    { id = "bad", kind = "img", url = "http://insecure.example/a.png" }
        |    { id = "canary_1", kind = "cors", url = "https://canary.example/probe.json", expectBody = "\"ok\":true", cacheBust = false }
        |  ]
        |}""".stripMargin)).getOrElse(fail("expected Some(NetProbeConfig)"))

    assert(cfg.timeoutMs == 500)
    assert(cfg.intervalSec == 3600)
    assert(cfg.heartbeatSec == 60)
    assert(cfg.submitStaleSec == 10)
    assert(cfg.allowedTargetIds == Set("yandex", "canary_1"))
    assert(cfg.targets.size == 2)

    val t0 = cfg.targets.head
    assert(t0 == NetProbeTarget("yandex", "img", "https://yandex.ru/favicon.ico", minWidth = 1, expectedWidth = Some(16), expectBody = None, cacheBust = true))

    val t1 = cfg.targets(1)
    assert(t1 == NetProbeTarget("canary_1", "cors", "https://canary.example/probe.json", minWidth = 1, expectedWidth = None, expectBody = Some("\"ok\":true"), cacheBust = false))

    val highCfg = NetProbeConfig.fromConfig(loadHocon(
      """netprobe {
        |  timeoutMs = 999999
        |  intervalSec = 1
        |  heartbeatSec = 999999
        |  submitStaleSec = 999999
        |  targets = [
        |    { id = "a", kind = "img", url = "https://example.org/f.ico", expectedWidth = 0 }
        |  ]
        |}""".stripMargin)).get
    assert(highCfg.timeoutMs == 15000)
    assert(highCfg.intervalSec == 30)
    assert(highCfg.heartbeatSec == 7200)
    assert(highCfg.submitStaleSec == 600)
    assert(highCfg.targets.head.expectedWidth.isEmpty)
  }

  test("toClientJson emits expected fields and optional properties") {
    val cfg = NetProbeConfig(
      targets = Seq(
        NetProbeTarget("yandex", "img", "https://yandex.ru/favicon.ico", minWidth = 16),
        NetProbeTarget("canary", "cors", "https://canary.example/p.json", expectBody = Some("\"ok\":true"), cacheBust = false)
      ),
      timeoutMs = 3500,
      intervalSec = 180,
      heartbeatSec = 600,
      submitStaleSec = 45
    )

    val json = cfg.toClientJson("/telemetry/net", Some(42L), isSubmitPage = true)
    assert((json \ "postUrl").as[String] == "/telemetry/net")
    assert((json \ "submitId").asOpt[Long].contains(42L))
    assert((json \ "isSubmitPage").as[Boolean])
    assert((json \ "timeoutMs").as[Int] == 3500)
    assert((json \ "intervalSec").as[Int] == 180)
    assert((json \ "heartbeatSec").as[Int] == 600)
    assert((json \ "submitStaleSec").as[Int] == 45)

    val targetJsons = (json \ "targets").as[Seq[play.api.libs.json.JsValue]]
    assert(targetJsons.size == 2)
    assert((targetJsons.head \ "id").as[String] == "yandex")
    assert((targetJsons.head \ "minWidth").as[Int] == 16)
    assert((targetJsons.head \ "cacheBust").as[Boolean])
    assert((targetJsons.head \ "expectedWidth").toOption.isEmpty)
    assert((targetJsons.head \ "expectBody").toOption.isEmpty)
    assert((targetJsons(1) \ "expectBody").as[String] == "\"ok\":true")
    assert(!(targetJsons(1) \ "cacheBust").as[Boolean])

    val jsonNoSubmit = cfg.toClientJson("/telemetry/net", None, isSubmitPage = false)
    assert((jsonNoSubmit \ "submitId").asOpt[Long].isEmpty)
    assert(!(jsonNoSubmit \ "isSubmitPage").as[Boolean])
  }

  test("NetProbeConfigFilter attaches AttrKey when configured and omits when None") {
    val cfg = NetProbeConfig(Seq(NetProbeTarget("yandex", "img", "https://yandex.ru/favicon.ico")))

    def runWith(opt: Option[NetProbeConfig]): Option[NetProbeConfig] = {
      var seen: Option[NetProbeConfig] = None
      val action = new NetProbeConfigFilter(opt).apply(EssentialAction { rh =>
        seen = NetProbeConfig.fromRequest(rh)
        play.api.libs.streams.Accumulator.done(Results.NoContent)
      })
      val res = action(FakeRequest()).run()
      assert(status(res) == 204)
      seen
    }

    assert(runWith(None).isEmpty)
    assert(runWith(Some(cfg)).contains(cfg))
  }

  test("Application.parseNetProbeJson validates triggers, filters unknown ids, dedupes, prefers reachable, and clamps duration") {
    val allowed = Set("yandex", "google", "wikipedia")

    val valid = Application.parseNetProbeJson(Json.obj(
      "trigger" -> "post_submit",
      "submitId" -> 123L,
      "reachable" -> Json.arr("yandex", "unknown", "yandex"),
      "blocked" -> Json.arr("google", "yandex", "evil"),
      "durationMs" -> 999999
    ), allowed).getOrElse(fail("expected valid parse"))
    assert(valid == Application.ParsedNetProbe("post_submit", Some(123L), List("yandex"), List("google"), 60000))

    val negDur = Application.parseNetProbeJson(Json.obj(
      "trigger" -> "init",
      "reachable" -> Json.arr(),
      "blocked" -> Json.arr("wikipedia"),
      "durationMs" -> -50
    ), allowed).get
    assert(negDur == Application.ParsedNetProbe("init", None, Nil, List("wikipedia"), 0))

    assert(Application.parseNetProbeJson(Json.obj(
      "trigger" -> "bad_trigger",
      "reachable" -> Json.arr("yandex"),
      "blocked" -> Json.arr()
    ), allowed).isEmpty)

    assert(Application.parseNetProbeJson(Json.obj(
      "trigger" -> "init",
      "reachable" -> Json.arr("only_unknown"),
      "blocked" -> Json.arr("also_unknown")
    ), allowed).isEmpty)

    assert(Application.parseNetProbeJson(Json.obj(
      "trigger" -> "post_submit",
      "submitId" -> -1,
      "reachable" -> Json.arr("yandex"),
      "blocked" -> Json.arr()
    ), allowed).isEmpty)
  }
}
