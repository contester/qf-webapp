package metrics

import io.prometheus.metrics.core.metrics.{Counter, Gauge, GaugeWithCallback, Histogram}
import io.prometheus.metrics.instrumentation.jvm.JvmMetrics
import io.prometheus.metrics.model.registry.PrometheusRegistry
import slick.jdbc.JdbcBackend

import java.lang.reflect.Field
import java.util.Locale
import java.util.concurrent.ThreadPoolExecutor
import scala.util.Try

/**
  * Per-instance Prometheus metrics registry and typed recording helpers for `qf-webapp`.
  *
  * Uses an isolated `PrometheusRegistry` (never `PrometheusRegistry.defaultRegistry`) so tests
  * that instantiate multiple Play applications concurrently never collide.
  */
final class QfMetrics private (registerJvm: Boolean, appVersion: String) {
  val registry: PrometheusRegistry = new PrometheusRegistry()

  if (registerJvm) {
    JvmMetrics.builder().register(registry)
  }

  private def counter(name: String, help: String, labels: String*): Counter = {
    val b = Counter.builder().name(name).help(help)
    if (labels.nonEmpty) b.labelNames(labels: _*)
    val m = b.build()
    registry.register(m)
    m
  }

  private def gauge(name: String, help: String, labels: String*): Gauge = {
    val b = Gauge.builder().name(name).help(help)
    if (labels.nonEmpty) b.labelNames(labels: _*)
    val m = b.build()
    registry.register(m)
    m
  }

  private def histogram(name: String, help: String, bounds: Array[Double], labels: String*): Histogram = {
    val b = Histogram.builder()
      .name(name)
      .help(help)
      .classicOnly()
      .classicUpperBounds(bounds: _*)
    if (labels.nonEmpty) b.labelNames(labels: _*)
    val m = b.build()
    registry.register(m)
    m
  }

  private def callbackGauge(name: String, help: String, labels: String*)(fn: GaugeWithCallback.Callback => Unit): Unit = {
    val b = GaugeWithCallback.builder()
      .name(name)
      .help(help)
      .callback(new java.util.function.Consumer[GaugeWithCallback.Callback] {
        override def accept(cb: GaugeWithCallback.Callback): Unit = fn(cb)
      })
    if (labels.nonEmpty) b.labelNames(labels: _*)
    registry.register(b.build())
  }

  // Build metadata
  private val buildInfo = gauge(
    "qf_webapp_build_info",
    "Static build and runtime metadata for qf-webapp (constant 1).",
    "version", "scala_version", "java_version"
  )
  buildInfo
    .labelValues(appVersion, scala.util.Properties.versionNumberString, System.getProperty("java.version", "unknown"))
    .set(1.0)

  // HTTP RED
  private val httpInFlight = gauge(
    "qf_webapp_http_requests_in_flight",
    "HTTP requests currently executing inside Play filters."
  )
  private val httpRequestsTotal = counter(
    "qf_webapp_http_requests_total",
    "Total completed HTTP requests.",
    "method", "route", "status"
  )
  private val httpDurationSeconds = histogram(
    "qf_webapp_http_request_duration_seconds",
    "HTTP request duration in seconds (excludes long-lived SSE routes).",
    Array(0.005, 0.01, 0.025, 0.05, 0.1, 0.25, 0.5, 1.0, 2.5, 5.0, 10.0),
    "method", "route"
  )

  def incHttpInFlight(): Unit = httpInFlight.inc()
  def decHttpInFlight(): Unit = httpInFlight.dec()

  def recordHttpRequest(method: String, route: String, status: String, durationSeconds: Double): Unit = {
    httpRequestsTotal.labelValues(method, route, status).inc()
    if (!QfMetrics.SseRoutes.contains(route)) {
      httpDurationSeconds.labelValues(method, route).observe(durationSeconds)
    }
  }

  // PostgreSQL LISTEN (NotifyListener)
  private val pgListenConnected = gauge(
    "qf_webapp_pg_listen_connected",
    "1 when NotifyListener holds an active PostgreSQL LISTEN connection, else 0."
  )
  pgListenConnected.set(0.0)

  private val pgListenConnectsTotal = counter(
    "qf_webapp_pg_listen_connects_total",
    "Total successful NotifyListener PostgreSQL LISTEN connections."
  )
  private val pgListenReconnectsTotal = counter(
    "qf_webapp_pg_listen_reconnects_total",
    "Total NotifyListener connection losses triggering reconnect backoff."
  )
  private val pgListenLastNotifyTs = gauge(
    "qf_webapp_pg_listen_last_notify_timestamp_seconds",
    "Unix epoch seconds of the most recent PostgreSQL NOTIFY received by NotifyListener (0 if none)."
  )
  pgListenLastNotifyTs.set(0.0)

  private val pgNotificationsTotal = counter(
    "qf_webapp_pg_notifications_total",
    "Total PostgreSQL notifications processed by NotifyListener.",
    "channel", "outcome"
  )
  private val pgListenCatchupsTotal = counter(
    "qf_webapp_pg_listen_catchups_total",
    "Total NotifyListener post-connect catch-up runs.",
    "result"
  )
  private val pgListenCatchupDurationSeconds = histogram(
    "qf_webapp_pg_listen_catchup_duration_seconds",
    "Duration of NotifyListener post-connect catch-up in seconds.",
    Array(0.005, 0.01, 0.025, 0.05, 0.1, 0.25, 0.5, 1.0, 2.5, 5.0, 10.0, 30.0)
  )

  def recordPgListenConnected(): Unit = {
    pgListenConnected.set(1.0)
    pgListenConnectsTotal.inc()
  }

  def recordPgListenDisconnected(wasConnected: Boolean): Unit = {
    pgListenConnected.set(0.0)
    if (wasConnected) pgListenReconnectsTotal.inc()
  }

  def recordPgNotifyReceived(unixSeconds: Double): Unit =
    pgListenLastNotifyTs.set(unixSeconds)

  def recordPgNotification(channel: String, outcome: String): Unit =
    pgNotificationsTotal.labelValues(channel, outcome).inc()

  def recordPgCatchup(result: String, durationSeconds: Double): Unit = {
    pgListenCatchupsTotal.labelValues(result).inc()
    pgListenCatchupDurationSeconds.observe(durationSeconds)
  }

  // SSE & Live Actors
  private val sseConnectionsTotal = counter(
    "qf_webapp_sse_connections_total",
    "Total SSE streams opened by kind.",
    "kind"
  )
  private val sseSlowDisconnectsTotal = counter(
    "qf_webapp_sse_slow_disconnects_total",
    "Total SSE streams closed due to BoundedSourceQueue backpressure drop.",
    "kind"
  )
  private val liveMonitorContests = gauge(
    "qf_webapp_live_monitor_contests",
    "Number of active rounds currently held in LiveMonitorActor."
  )
  private val liveMonitorRejudgingInFlight = gauge(
    "qf_webapp_live_monitor_rejudging_in_flight",
    "Number of submissions currently marked as rejudging in LiveMonitorActor."
  )
  private val liveMonitorReloadsTotal = counter(
    "qf_webapp_live_monitor_reloads_total",
    "Total LiveMonitorActor contest database reloads.",
    "reason", "result"
  )
  private val liveMonitorReloadDurationSeconds = histogram(
    "qf_webapp_live_monitor_reload_duration_seconds",
    "Duration of LiveMonitorActor contest reloads in seconds.",
    Array(0.005, 0.01, 0.025, 0.05, 0.1, 0.25, 0.5, 1.0, 2.5, 5.0, 10.0, 30.0)
  )
  private val liveMonitorRebuildDiffsTotal = counter(
    "qf_webapp_live_monitor_rebuild_diffs_total",
    "Total LiveMonitorActor reloads that found state differences against incremental state."
  )
  private val liveMonitorStatusRowErrorsTotal = counter(
    "qf_webapp_live_monitor_status_row_errors_total",
    "Total failures rendering admin status rows in LiveMonitorActor."
  )
  private val monitorRendersTotal = counter(
    "qf_webapp_monitor_renders_total",
    "Total scoreboard page renders by viewer role and backing source.",
    "role", "source"
  )
  private val statusContests = gauge(
    "qf_webapp_status_contests",
    "Number of active rounds currently held in StatusActor."
  )
  private val statusUnackedMessages = gauge(
    "qf_webapp_status_unacked_messages",
    "Total unacknowledged persistent team messages currently cached in StatusActor."
  )
  private val statusPendingClarificationRequests = gauge(
    "qf_webapp_status_pending_clarification_requests",
    "Total unanswered clarification requests currently tracked in StatusActor."
  )
  private val roundClockEdgesTotal = counter(
    "qf_webapp_round_clock_edges_total",
    "Total RoundClockActor schedule edges delivered to StatusActor.",
    "edge"
  )

  def recordSseOpen(kind: String): Unit = sseConnectionsTotal.labelValues(kind).inc()
  def recordSseSlowDisconnect(kind: String): Unit = sseSlowDisconnectsTotal.labelValues(kind).inc()

  def setLiveMonitorContests(count: Int): Unit = liveMonitorContests.set(count.toDouble)
  def setLiveMonitorRejudgingInFlight(count: Int): Unit = liveMonitorRejudgingInFlight.set(count.toDouble)

  def recordLiveMonitorReload(reason: String, result: String, durationSeconds: Double): Unit = {
    liveMonitorReloadsTotal.labelValues(reason, result).inc()
    liveMonitorReloadDurationSeconds.observe(durationSeconds)
  }

  def recordLiveMonitorRebuildDiff(): Unit = liveMonitorRebuildDiffsTotal.inc()
  def recordLiveMonitorStatusRowError(): Unit = liveMonitorStatusRowErrorsTotal.inc()
  def recordMonitorRender(role: String, source: String): Unit = monitorRendersTotal.labelValues(role, source).inc()

  def setStatusContests(count: Int): Unit = statusContests.set(count.toDouble)
  def setStatusUnackedMessages(count: Int): Unit = statusUnackedMessages.set(count.toDouble)
  def setStatusPendingClarificationRequests(count: Int): Unit = statusPendingClarificationRequests.set(count.toDouble)
  def recordRoundClockEdge(edge: String): Unit = roundClockEdgesTotal.labelValues(edge).inc()

  // Outbound HTTP (BridgeOutputs & HttpPalevoSink)
  private val bridgeRequestsTotal = counter(
    "qf_webapp_bridge_requests_total",
    "Total outbound requests from BridgeOutputs to bridge-teacherweb.",
    "endpoint", "status"
  )
  private val bridgeRequestDurationSeconds = histogram(
    "qf_webapp_bridge_request_duration_seconds",
    "Duration of outbound BridgeOutputs HTTP requests in seconds.",
    Array(0.005, 0.01, 0.025, 0.05, 0.1, 0.25, 0.5, 1.0, 2.5, 5.0, 10.0, 30.0),
    "endpoint"
  )
  private val palevoBacklogSize = gauge(
    "qf_webapp_palevo_backlog_size",
    "Current queued event count inside HttpPalevoSink."
  )
  private val palevoEventsTotal = counter(
    "qf_webapp_palevo_events_total",
    "Total Palevo webhook events by event type and final outcome.",
    "event_type", "outcome"
  )
  private val palevoRetriesTotal = counter(
    "qf_webapp_palevo_retries_total",
    "Total retry attempts scheduled by HttpPalevoSink."
  )
  private val palevoRequestDurationSeconds = histogram(
    "qf_webapp_palevo_request_duration_seconds",
    "Duration of individual HttpPalevoSink HTTP POST attempts in seconds.",
    Array(0.005, 0.01, 0.025, 0.05, 0.1, 0.25, 0.5, 1.0, 2.5, 5.0)
  )

  def recordBridgeRequest(endpoint: String, status: String, durationSeconds: Double): Unit = {
    bridgeRequestsTotal.labelValues(endpoint, status).inc()
    bridgeRequestDurationSeconds.labelValues(endpoint).observe(durationSeconds)
  }

  def setPalevoBacklogSize(size: Int): Unit = palevoBacklogSize.set(size.toDouble)
  def recordPalevoEvent(eventType: String, outcome: String): Unit = palevoEventsTotal.labelValues(eventType, outcome).inc()
  def recordPalevoRetry(): Unit = palevoRetriesTotal.inc()
  def recordPalevoRequestDuration(durationSeconds: Double): Unit = palevoRequestDurationSeconds.observe(durationSeconds)

  // ActivityTracker
  private val activityEvictionsTotal = counter(
    "qf_webapp_activity_cache_evictions_total",
    "Total entries evicted from ActivityTracker session cache.",
    "reason"
  )
  private val activityWritesFailedTotal = counter(
    "qf_webapp_activity_writes_failed_total",
    "Total fail-open PostgreSQL telemetry write failures in ActivityTracker."
  )
  private val activityAnomaliesTotal = counter(
    "qf_webapp_activity_anomalies_total",
    "Total participant session anomaly events detected by ActivityTracker.",
    "kind"
  )
  private val netProbesTotal = counter(
    "qf_webapp_net_probes_total",
    "Total participant wide-internet reachability probe reports recorded.",
    "outcome"
  )

  def recordActivityEviction(reason: String, count: Int): Unit =
    if (count > 0) activityEvictionsTotal.labelValues(reason).inc(count.toDouble)

  def recordActivityWriteFailure(): Unit = activityWritesFailedTotal.inc()
  def recordActivityAnomaly(kind: String): Unit = activityAnomaliesTotal.labelValues(kind).inc()
  def recordNetProbe(reachable: Boolean): Unit =
    netProbesTotal.labelValues(if (reachable) "reachable" else "blocked").inc()

  // Contest domain counters
  private val authLoginsTotal = counter(
    "qf_webapp_auth_logins_total",
    "Total login attempts by role and outcome.",
    "role", "outcome"
  )
  private val authLogoutsTotal = counter(
    "qf_webapp_auth_logouts_total",
    "Total explicit logouts by role.",
    "role"
  )
  private val submitsTotal = counter(
    "qf_webapp_submits_total",
    "Total contestant solution submission attempts by outcome and submission method.",
    "outcome", "method"
  )
  private val submitSizeBytes = histogram(
    "qf_webapp_submit_size_bytes",
    "Size in bytes of accepted contestant solution submissions.",
    Array(64.0, 256.0, 1024.0, 4096.0, 16384.0, 65536.0, 262144.0, 1048576.0)
  )
  private val customTestsTotal = counter(
    "qf_webapp_custom_tests_total",
    "Total contestant custom test submission attempts by outcome.",
    "outcome"
  )
  private val adminCustomTestRerunsTotal = counter(
    "qf_webapp_admin_custom_test_reruns_total",
    "Total admin custom test reruns triggered."
  )
  private val adminRejudgesTotal = counter(
    "qf_webapp_admin_rejudges_total",
    "Total admin rejudge actions triggered by scope.",
    "scope"
  )
  private val adminRejudgeSubmitsTotal = counter(
    "qf_webapp_admin_rejudge_submits_total",
    "Total individual submissions reset for rejudge by admin actions."
  )
  private val clarificationRequestsTotal = counter(
    "qf_webapp_clarification_requests_total",
    "Total contestant clarification questions submitted."
  )
  private val clarificationAnswersTotal = counter(
    "qf_webapp_clarification_answers_total",
    "Total admin clarification answers posted."
  )
  private val clarificationsTotal = counter(
    "qf_webapp_clarifications_total",
    "Total admin broadcast clarification actions.",
    "action"
  )
  private val adminUnratedChangesTotal = counter(
    "qf_webapp_admin_unrated_changes_total",
    "Total admin participant unrated status updates by new value.",
    "value"
  )

  def recordLogin(role: String, outcome: String): Unit = authLoginsTotal.labelValues(role, outcome).inc()
  def recordLogout(role: String): Unit = authLogoutsTotal.labelValues(role).inc()

  def recordSubmit(outcome: String, method: String, sizeBytes: Int = -1): Unit = {
    submitsTotal.labelValues(outcome, method).inc()
    if (sizeBytes >= 0) submitSizeBytes.observe(sizeBytes.toDouble)
  }

  def recordCustomTest(outcome: String): Unit = customTestsTotal.labelValues(outcome).inc()
  def recordAdminCustomTestRerun(): Unit = adminCustomTestRerunsTotal.inc()

  def recordAdminRejudge(scope: String, submitCount: Int): Unit = {
    adminRejudgesTotal.labelValues(scope).inc()
    if (submitCount > 0) adminRejudgeSubmitsTotal.inc(submitCount.toDouble)
  }

  def recordClarificationRequest(): Unit = clarificationRequestsTotal.inc()
  def recordClarificationAnswer(): Unit = clarificationAnswersTotal.inc()
  def recordClarificationAction(action: String): Unit = clarificationsTotal.labelValues(action).inc()
  def recordAdminUnratedChange(value: String): Unit = adminUnratedChangesTotal.labelValues(value).inc()

  // Scrape-time collector registrations (zero DB queries on scrape)
  def registerDbCollectors(db: JdbcBackend#DatabaseDef): Unit = {
    db.source match {
      case h: slick.jdbc.hikaricp.HikariCPJdbcDataSource =>
        val ds = h.ds
        callbackGauge("qf_webapp_db_pool_active_conns", "Currently active HikariCP database connections.") { cb =>
          Option(ds.getHikariPoolMXBean).foreach(p => cb.call(p.getActiveConnections.toDouble))
        }
        callbackGauge("qf_webapp_db_pool_idle_conns", "Currently idle HikariCP database connections.") { cb =>
          Option(ds.getHikariPoolMXBean).foreach(p => cb.call(p.getIdleConnections.toDouble))
        }
        callbackGauge("qf_webapp_db_pool_total_conns", "Total HikariCP database connections currently in pool.") { cb =>
          Option(ds.getHikariPoolMXBean).foreach(p => cb.call(p.getTotalConnections.toDouble))
        }
        callbackGauge("qf_webapp_db_pool_max_conns", "Configured maximum HikariCP pool connections.") { cb =>
          Try(ds.getMaximumPoolSize).foreach(max => cb.call(max.toDouble))
        }
        callbackGauge("qf_webapp_db_pool_threads_awaiting_conns", "Threads currently waiting for a HikariCP database connection.") { cb =>
          Option(ds.getHikariPoolMXBean).foreach(p => cb.call(p.getThreadsAwaitingConnection.toDouble))
        }
      case _ => ()
    }

    val exec = db.executor
    val execCls = exec.getClass
    val tpeFieldOpt: Option[Field] = Try(
      execCls.getFields.find(f => classOf[ThreadPoolExecutor].isAssignableFrom(f.getType))
    ).toOption.flatten

    tpeFieldOpt.foreach { tpeField =>
      val queueSizeVal: Option[Double] = Try(execCls.getField("queueSize$1").getInt(exec).toDouble).toOption
      val maxThreadsVal: Option[Double] = Try(execCls.getField("maxThreads$1").getInt(exec).toDouble).toOption
      def currentTpe: Option[ThreadPoolExecutor] =
        Try(Option(tpeField.get(exec).asInstanceOf[ThreadPoolExecutor])).toOption.flatten

      callbackGauge("qf_webapp_db_executor_active_threads", "Active worker threads in Slick AsyncExecutor.") { cb =>
        cb.call(currentTpe.map(_.getActiveCount.toDouble).getOrElse(0.0))
      }
      callbackGauge("qf_webapp_db_executor_pool_threads", "Current pool threads in Slick AsyncExecutor.") { cb =>
        cb.call(currentTpe.map(_.getPoolSize.toDouble).getOrElse(0.0))
      }
      callbackGauge("qf_webapp_db_executor_max_threads", "Maximum worker threads configured for Slick AsyncExecutor.") { cb =>
        currentTpe.map(_.getMaximumPoolSize.toDouble).orElse(maxThreadsVal).foreach(cb.call(_))
      }
      callbackGauge("qf_webapp_db_executor_queue_size", "Tasks currently queued in Slick AsyncExecutor.") { cb =>
        cb.call(currentTpe.map(_.getQueue.size.toDouble).getOrElse(0.0))
      }
      callbackGauge("qf_webapp_db_executor_max_queue_size", "Configured queue capacity of Slick AsyncExecutor.") { cb =>
        queueSizeVal.foreach(cb.call(_))
      }
    }
  }

  def registerConnectionStats(stats: live.ConnectionStats): Unit = {
    callbackGauge("qf_webapp_sse_connections_active", "Active SSE connections by feed kind.", "kind") { cb =>
      val snap = stats.snapshot
      live.FeedKind.all.foreach { k =>
        val total = snap.values.map(_.getOrElse(k, 0)).sum
        cb.call(total.toDouble, k.id)
      }
      cb.call(stats.contesterListenerCount.toDouble, "contesterEvents")
    }
    callbackGauge("qf_webapp_sse_rounds_active", "Number of rounds with at least one active SSE subscriber.") { cb =>
      val activeRounds = stats.snapshot.values.count(_.values.sum > 0)
      cb.call(activeRounds.toDouble)
    }
  }

  def registerActivityTracker(tracker: models.ActivityTracker): Unit = {
    callbackGauge("qf_webapp_activity_cache_entries", "Current cached session entries in ActivityTracker.") { cb =>
      cb.call(tracker.currentCacheSize.toDouble)
    }
    callbackGauge("qf_webapp_activity_session_chains", "Active serialized per-session DB write chains in ActivityTracker.") { cb =>
      cb.call(tracker.sessionChainCount.toDouble)
    }
  }

  def registerBridgeHealth(snapshotFn: () => models.BridgeHealthSnapshot): Unit = {
    callbackGauge("qf_webapp_bridge_up", "1 when bridge-teacherweb /api/v1/ping succeeded and matches the local database, else 0.") { cb =>
      cb.call(if (snapshotFn().up) 1.0 else 0.0)
    }
    callbackGauge("qf_webapp_bridge_db_match", "1 when bridge-teacherweb database identity matches the local database, else 0.") { cb =>
      cb.call(if (snapshotFn().dbMatch.contains(true)) 1.0 else 0.0)
    }
    callbackGauge("qf_webapp_bridge_storage_up", "1 when bridge-teacherweb reports crabfiler storage ok, else 0.") { cb =>
      cb.call(if (snapshotFn().storageUp.contains(true)) 1.0 else 0.0)
    }
    callbackGauge("qf_webapp_bridge_probe_timestamp_seconds", "Unix epoch seconds of the most recent bridge-teacherweb health probe (0 if none).") { cb =>
      cb.call(snapshotFn().checkedAt.map(t => t.toEpochMilli / 1000.0).getOrElse(0.0))
    }
    callbackGauge("qf_webapp_bridge_probe_duration_seconds", "Duration of the most recent bridge-teacherweb health probe in seconds (0 if none).") { cb =>
      cb.call(snapshotFn().durationSeconds.getOrElse(0.0))
    }
  }
}

object QfMetrics {
  private val DynamicSegmentRegex = """\$(\w+)<[^>]+>""".r

  private val AllowedHttpMethods: Set[String] = Set(
    "GET", "HEAD", "POST", "PUT", "PATCH", "DELETE", "OPTIONS"
  )

  val SseRoutes: Set[String] = Set(
    "/monitor/events",
    "/feed/:contestId/:teamId",
    "/admin/submits/:contestId/events",
    "/admin/contester/events",
    "/admin/monitor/:contestId/events",
    "/admin/feed/:contestId"
  )

  lazy val noop: QfMetrics = new QfMetrics(registerJvm = false, appVersion = "noop")

  def live(appVersion: String = resolveVersion()): QfMetrics =
    new QfMetrics(registerJvm = true, appVersion = appVersion)

  def create(registerJvm: Boolean = false, appVersion: String = "dev"): QfMetrics =
    new QfMetrics(registerJvm = registerJvm, appVersion = appVersion)

  def resolveVersion(): String =
    Option(classOf[QfMetrics].getPackage.getImplementationVersion)
      .map(_.trim)
      .filter(_.nonEmpty)
      .getOrElse("dev")

  def normalizeMethod(method: String): String =
    if (method == null) "OTHER"
    else {
      val upper = method.toUpperCase(Locale.ROOT)
      if (AllowedHttpMethods.contains(upper)) upper else "OTHER"
    }

  def normalizeRoute(handlerPath: String): String =
    if (handlerPath == null || handlerPath.isEmpty) "/"
    else DynamicSegmentRegex.replaceAllIn(handlerPath, m => ":" + m.group(1))
}
