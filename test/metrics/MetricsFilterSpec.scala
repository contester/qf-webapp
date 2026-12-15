package metrics

import akka.actor.ActorSystem
import akka.stream.Materializer
import io.prometheus.metrics.expositionformats.PrometheusTextFormatWriter
import org.scalatest.BeforeAndAfterAll
import org.scalatest.funsuite.AnyFunSuite
import play.api.libs.streams.Accumulator
import play.api.mvc.{EssentialAction, Results}
import play.api.routing.{HandlerDef, Router}
import play.api.test.FakeRequest

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration._
import scala.concurrent.{Await, Future}

class MetricsFilterSpec extends AnyFunSuite with BeforeAndAfterAll {
  private val system = ActorSystem("MetricsFilterSpec")
  private implicit val mat: Materializer = Materializer(system)

  override protected def afterAll(): Unit = {
    Await.result(system.terminate(), 5.seconds)
    ()
  }

  private def render(m: QfMetrics): String = {
    val out = new ByteArrayOutputStream()
    PrometheusTextFormatWriter.builder().build().write(out, m.registry.scrape())
    new String(out.toByteArray, StandardCharsets.UTF_8)
  }

  private def handlerDef(path: String): HandlerDef =
    HandlerDef(
      classLoader = getClass.getClassLoader,
      routerPackage = "router",
      controller = "controllers.AdminApplication",
      method = "test",
      parameterTypes = Nil,
      verb = "GET",
      path = path
    )

  test("normalizes Play HandlerDef route patterns, methods, and unmatched fallback") {
    val m = QfMetrics.create(registerJvm = false, appVersion = "test")
    val filter = new MetricsFilter(m)

    val action = filter(EssentialAction { rh =>
      if (rh.path == "/boom-async") Accumulator.done(Future.failed(new RuntimeException("async boom")))
      else if (rh.path == "/boom-sync") throw new IllegalStateException("sync boom")
      else Accumulator.done(Results.Ok("ok"))
    })

    val r1 = FakeRequest("GET", "/admin/showsubmit/42/123")
      .addAttr(Router.Attrs.HandlerDef, handlerDef("/admin/showsubmit/$contestId<[^/]+>/$id<[^/]+>"))
    assert(Await.result(action(r1).run(), 5.seconds).header.status == 200)

    val r2 = FakeRequest("PROPFIND", "/wp-login.php")
    assert(Await.result(action(r2).run(), 5.seconds).header.status == 200)

    val r3 = FakeRequest("GET", "/feed/42/7")
      .addAttr(Router.Attrs.HandlerDef, handlerDef("/feed/$contestId<[^/]+>/$teamId<[^/]+>"))
    assert(Await.result(action(r3).run(), 5.seconds).header.status == 200)

    intercept[RuntimeException] {
      Await.result(action(FakeRequest("POST", "/boom-async")).run(), 5.seconds)
    }
    intercept[IllegalStateException] {
      action(FakeRequest("GET", "/boom-sync"))
    }

    val text = render(m)
    assert(text.contains("qf_webapp_http_requests_in_flight 0.0"), text)
    assert(text.contains("""qf_webapp_http_requests_total{method="GET",route="/admin/showsubmit/:contestId/:id",status="200"} 1.0"""), text)
    assert(text.contains("""qf_webapp_http_requests_total{method="OTHER",route="unmatched",status="200"} 1.0"""), text)
    assert(text.contains("""qf_webapp_http_requests_total{method="GET",route="/feed/:contestId/:teamId",status="200"} 1.0"""), text)
    assert(text.contains("""qf_webapp_http_requests_total{method="POST",route="unmatched",status="500"} 1.0"""), text)
    assert(text.contains("""qf_webapp_http_requests_total{method="GET",route="unmatched",status="500"} 1.0"""), text)
    assert(text.contains("""qf_webapp_http_request_duration_seconds_count{method="GET",route="/admin/showsubmit/:contestId/:id"} 1"""), text)
    assert(!text.contains("""qf_webapp_http_request_duration_seconds_count{method="GET",route="/feed/:contestId/:teamId"}"""), text)
  }
}
