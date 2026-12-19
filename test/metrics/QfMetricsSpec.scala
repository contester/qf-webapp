package metrics

import io.prometheus.metrics.expositionformats.PrometheusTextFormatWriter
import live.{ConnectionStats, FeedKind}
import org.scalatest.funsuite.AnyFunSuite

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets

class QfMetricsSpec extends AnyFunSuite {
  private def render(m: QfMetrics): String = {
    val out = new ByteArrayOutputStream()
    PrometheusTextFormatWriter.builder().build().write(out, m.registry.scrape())
    new String(out.toByteArray, StandardCharsets.UTF_8)
  }

  test("two concurrent live QfMetrics instances use isolated registries without colliding") {
    val a = QfMetrics.live("2025.1-a")
    val b = QfMetrics.live("2025.1-b")

    a.recordSubmit("accepted", "inline", 128)
    b.recordLogin("admin", "ok")

    val textA = render(a)
    val textB = render(b)

    assert(textA.contains("qf_webapp_build_info{"))
    assert(textA.contains("version=\"2025.1-a\""))
    assert(textA.contains("qf_webapp_submits_total{method=\"inline\",outcome=\"accepted\"} 1.0"))
    assert(!textA.contains("qf_webapp_auth_logins_total{outcome=\"ok\",role=\"admin\"}"))

    assert(textB.contains("version=\"2025.1-b\""))
    assert(textB.contains("qf_webapp_auth_logins_total{outcome=\"ok\",role=\"admin\"} 1.0"))
    assert(!textB.contains("qf_webapp_submits_total{method=\"inline\",outcome=\"accepted\"}"))

    // Verify JvmMetrics exports standard Prometheus JVM/process metrics
    assert(textA.contains("jvm_memory_used_bytes{"))
    assert(textA.contains("jvm_gc_collection_seconds"))
    assert(textA.contains("jvm_threads_current"))
    assert(textA.contains("process_cpu_seconds_total"))
    assert(textA.contains("process_resident_memory_bytes"))
    assert(textA.contains("process_open_fds"))
  }

  test("all recorded metric names render cleanly with expected Prometheus names") {
    val m = QfMetrics.create(registerJvm = false, appVersion = "test")
    val stats = new ConnectionStats(m)
    stats.opened(FeedKind.TeamFeed, 42)
    m.registerConnectionStats(stats)

    m.recordPgListenConnected()
    m.recordPgNotifyReceived(1700000000.0)
    m.recordPgNotification("testing_finished", "ok")
    m.recordPgCatchup("ok", 0.25)
    m.recordSseSlowDisconnect("teamMonitor")
    m.setLiveMonitorContests(3)
    m.setLiveMonitorRejudgingInFlight(1)
    m.recordLiveMonitorReload("reload", "ok", 0.1)
    m.recordLiveMonitorRebuildDiff()
    m.recordLiveMonitorStatusRowError()
    m.recordMonitorRender("team", "live")
    m.setStatusContests(2)
    m.setStatusUnackedMessages(5)
    m.setStatusPendingClarificationRequests(1)
    m.recordRoundClockEdge("started")
    m.recordBridgeRequest("compile", "200", 0.05)
    m.registerBridgeHealth(() => models.BridgeHealthSnapshot(
      configured = true,
      bridgeUrl = Some("http://127.0.0.1:8082"),
      checkedAt = Some(java.time.Instant.ofEpochSecond(1700000100L)),
      durationSeconds = Some(0.015),
      localDb = Some(models.LocalDbIdentity("teacherweb", None, fromServer = true)),
      ping = Some(models.BridgePingOk(models.BridgePingResponse(
        ok = true,
        frontendId = "teacherweb",
        database = "teacherweb",
        databaseServer = None,
        directorConnected = true,
        pgListenConnected = true,
        storage = models.BridgeStoragePing(ok = true, mode = "auth", None, None, None, None)
      ), 15.0))
    ))
    m.setPalevoBacklogSize(4)
    m.recordPalevoEvent("contest_starting", "delivered")
    m.recordPalevoRetry()
    m.recordPalevoRequestDuration(0.02)
    m.recordActivityEviction("ttl", 2)
    m.recordActivityWriteFailure()
    m.recordActivityAnomaly("ip_change")
    m.recordNetProbe(reachable = true)
    m.recordNetProbe(reachable = false)
    m.recordLogin("team", "ok")
    m.recordLogout("team")
    m.recordSubmit("accepted", "file", 512)
    m.recordCustomTest("accepted")
    m.recordAdminCustomTestRerun()
    m.recordAdminRejudge("problem_all", 10)
    m.recordClarificationRequest()
    m.recordClarificationAnswer()
    m.recordClarificationAction("create")
    m.recordAdminUnratedChange("not_rated")

    val text = render(m)
    val expected = Seq(
      "qf_webapp_build_info{",
      "qf_webapp_http_requests_in_flight 0.0",
      "qf_webapp_pg_listen_connected 1.0",
      "qf_webapp_pg_listen_connects_total 1.0",
      "qf_webapp_pg_listen_last_notify_timestamp_seconds 1.7E9",
      "qf_webapp_pg_notifications_total{channel=\"testing_finished\",outcome=\"ok\"} 1.0",
      "qf_webapp_pg_listen_catchups_total{result=\"ok\"} 1.0",
      "qf_webapp_pg_listen_catchup_duration_seconds_bucket{",
      "qf_webapp_sse_connections_active{kind=\"teamFeed\"} 1.0",
      "qf_webapp_sse_connections_active{kind=\"contesterEvents\"} 0.0",
      "qf_webapp_sse_rounds_active 1.0",
      "qf_webapp_sse_connections_total{kind=\"teamFeed\"} 1.0",
      "qf_webapp_sse_slow_disconnects_total{kind=\"teamMonitor\"} 1.0",
      "qf_webapp_live_monitor_contests 3.0",
      "qf_webapp_live_monitor_rejudging_in_flight 1.0",
      "qf_webapp_live_monitor_reloads_total{reason=\"reload\",result=\"ok\"} 1.0",
      "qf_webapp_live_monitor_reload_duration_seconds_bucket{",
      "qf_webapp_live_monitor_rebuild_diffs_total 1.0",
      "qf_webapp_live_monitor_status_row_errors_total 1.0",
      "qf_webapp_monitor_renders_total{role=\"team\",source=\"live\"} 1.0",
      "qf_webapp_status_contests 2.0",
      "qf_webapp_status_unacked_messages 5.0",
      "qf_webapp_status_pending_clarification_requests 1.0",
      "qf_webapp_round_clock_edges_total{edge=\"started\"} 1.0",
      "qf_webapp_bridge_requests_total{endpoint=\"compile\",status=\"200\"} 1.0",
      "qf_webapp_bridge_request_duration_seconds_bucket{",
      "qf_webapp_bridge_up 1.0",
      "qf_webapp_bridge_db_match 1.0",
      "qf_webapp_bridge_storage_up 1.0",
      "qf_webapp_bridge_probe_timestamp_seconds 1.7000001E9",
      "qf_webapp_bridge_probe_duration_seconds 0.015",
      "qf_webapp_palevo_backlog_size 4.0",
      "qf_webapp_palevo_events_total{event_type=\"contest_starting\",outcome=\"delivered\"} 1.0",
      "qf_webapp_palevo_retries_total 1.0",
      "qf_webapp_palevo_request_duration_seconds_bucket{",
      "qf_webapp_activity_cache_evictions_total{reason=\"ttl\"} 2.0",
      "qf_webapp_activity_writes_failed_total 1.0",
      "qf_webapp_activity_anomalies_total{kind=\"ip_change\"} 1.0",
      "qf_webapp_net_probes_total{outcome=\"reachable\"} 1.0",
      "qf_webapp_net_probes_total{outcome=\"blocked\"} 1.0",
      "qf_webapp_auth_logins_total{outcome=\"ok\",role=\"team\"} 1.0",
      "qf_webapp_auth_logouts_total{role=\"team\"} 1.0",
      "qf_webapp_submits_total{method=\"file\",outcome=\"accepted\"} 1.0",
      "qf_webapp_submit_size_bytes_bucket{",
      "qf_webapp_custom_tests_total{outcome=\"accepted\"} 1.0",
      "qf_webapp_admin_custom_test_reruns_total 1.0",
      "qf_webapp_admin_rejudges_total{scope=\"problem_all\"} 1.0",
      "qf_webapp_admin_rejudge_submits_total 10.0",
      "qf_webapp_clarification_requests_total 1.0",
      "qf_webapp_clarification_answers_total 1.0",
      "qf_webapp_clarifications_total{action=\"create\"} 1.0",
      "qf_webapp_admin_unrated_changes_total{value=\"not_rated\"} 1.0"
    )
    expected.foreach { snippet =>
      assert(text.contains(snippet), s"missing expected metric snippet '$snippet' in:\n$text")
    }
    assert(!text.contains("_total_total"), s"unexpected double _total suffix in:\n$text")
  }
}
