package metrics

import play.api.libs.streams.Accumulator
import play.api.mvc.{EssentialAction, EssentialFilter}
import play.api.routing.Router

import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.ExecutionContext
import scala.util.{Failure, Success}

/**
  * Outermost Play HTTP filter recording in-flight requests, total request counts, and request
  * latencies grouped by normalized route pattern (excluding long-lived SSE routes from latency).
  */
class MetricsFilter(metrics: QfMetrics)(implicit ec: ExecutionContext) extends EssentialFilter {
  override def apply(next: EssentialAction): EssentialAction = EssentialAction { rh =>
    val route = rh.attrs.get(Router.Attrs.HandlerDef)
      .map(h => QfMetrics.normalizeRoute(h.path))
      .getOrElse("unmatched")
    val method = QfMetrics.normalizeMethod(rh.method)
    val startNs = System.nanoTime()
    val finished = new AtomicBoolean(false)

    metrics.incHttpInFlight()

    def finish(status: String): Unit =
      if (finished.compareAndSet(false, true)) {
        metrics.decHttpInFlight()
        val elapsedSec = math.max(0.0, (System.nanoTime() - startNs) / 1e9)
        metrics.recordHttpRequest(method, route, status, elapsedSec)
      }

    val acc = try {
      next(rh)
    } catch {
      case t: Throwable =>
        finish("500")
        throw t
    }

    Accumulator(acc.toSink.mapMaterializedValue(_.transform {
      case r @ Success(res) =>
        finish(res.header.status.toString)
        r
      case f @ Failure(_) =>
        finish("500")
        f
    }(ec)))
  }
}
