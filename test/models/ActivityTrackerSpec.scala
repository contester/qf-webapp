package models

import java.util.UUID
import java.util.concurrent.atomic.AtomicLong

import akka.actor.ActorSystem
import akka.testkit.TestKit
import com.mohiva.play.silhouette.api.{AuthenticatedEvent, EventBus}
import com.typesafe.config.ConfigFactory
import org.joda.time.DateTime
import org.scalatest.BeforeAndAfterAll
import org.scalatest.funsuite.AnyFunSuiteLike
import org.stingray.contester.dbmodel.{Contest, Team}
import play.api.http.HttpConfiguration
import play.api.mvc.request.{DefaultRequestFactory, RemoteConnection, RequestTarget}
import play.api.mvc.{Headers, RequestHeader}
import play.api.libs.typedmap.TypedMap
import slick.basic.DatabaseConfig
import slick.jdbc.JdbcProfile
import utils.DeviceId

import scala.concurrent.duration._
import scala.concurrent.{Await, ExecutionContext, Future}

class ActivityTrackerSpec extends TestKit(ActorSystem("ActivityTrackerSpec", ConfigFactory.parseString(
  """
    |akka.loglevel = WARNING
    |akka.stdout-loglevel = OFF
    |""".stripMargin))) with AnyFunSuiteLike with BeforeAndAfterAll {

  override def afterAll(): Unit = TestKit.shutdownActorSystem(system)

  private implicit val ec: ExecutionContext = ExecutionContext.global
  private def await[T](f: Future[T]): T = Await.result(f, 30.seconds)

  private val baseTime = new DateTime(2030, 1, 1, 12, 30)

  private def makeReq(
    path: String = "/",
    remoteAddr: String = "192.0.2.10",
    did: Option[UUID] = None,
    ua: String = "Mozilla/5.0 (Windows NT 10.0) Chrome/120.0.0.0"
  ): RequestHeader = {
    val hdrs = new Headers(Seq("User-Agent" -> ua) ++ did.map(id => "Cookie" -> s"${DeviceId.CookieName}=$id").toSeq)
    val base = new DefaultRequestFactory(HttpConfiguration()).createRequestHeader(
      RemoteConnection(remoteAddr, secure = false, None),
      "GET",
      RequestTarget(path, path, Map.empty),
      "HTTP/1.1",
      hdrs,
      TypedMap.empty
    )
    did.fold(base)(id => base.addAttr(DeviceId.AttrKey, id))
  }

  private def brokenDbConfig: DatabaseConfig[JdbcProfile] = DatabaseConfig.forConfig[JdbcProfile]("", ConfigFactory.parseString(
    """profile = "org.stingray.contester.dbmodel.MyPostgresProfile$"
      |db { url = "jdbc:postgresql://127.0.0.1:1/nonexistent?connectTimeout=1&socketTimeout=1",
      |     user = "postgres", password = "x", driver = "org.postgresql.Driver",
      |     connectionPool = disabled }""".stripMargin))

  private class TestTracker(
    dbConfig: DatabaseConfig[JdbcProfile],
    val clock: AtomicLong = new AtomicLong(1000000L),
    cap: Int = 50000,
    evictMs: Long = 24L * 3600L * 1000L,
    throttle: Long = 60000L
  ) extends ActivityTracker(dbConfig, system) {
    override protected def currentTimeMillis(): Long = clock.get()
    override protected def maxCacheSize: Int = cap
    override protected def evictAfterMs: Long = evictMs
    override protected def throttleMs: Long = throttle
  }

  test("RequestSnapshot captures IP, deviceId, truncated UA, and SSE route paths") {
    val did = UUID.randomUUID()
    val longUa = "X" * 700
    val r1 = makeReq("/monitor/events", "2001:db8::1", Some(did), longUa)
    val s1 = RequestSnapshot.from(r1)
    assert(s1.ip.map(_.value).contains("2001:db8::1"))
    assert(s1.deviceId.contains(did))
    assert(s1.userAgent.length == RequestSnapshot.MaxUaLength)
    assert(s1.isSse)

    assert(RequestSnapshot.from(makeReq("/feed/3/10")).isSse)
    assert(!RequestSnapshot.from(makeReq("/")).isSse)
    assert(!RequestSnapshot.from(makeReq("/submit")).isSse)
  }

  test("bounded cache evicts entries older than 24h and respects capacity cap") {
    val clk = new AtomicLong(1000L)
    val tracker = new TestTracker(brokenDbConfig, clk, cap = 3, evictMs = 1000L)
    val c = Contest(1, "R", baseTime.minusHours(1), baseTime.plusHours(1), None, 1)
    val t = Team(1, 1, "Kid", "School", "City", None)

    val s1 = UUID.randomUUID()
    val s2 = UUID.randomUUID()
    val s3 = UUID.randomUUID()
    val s4 = UUID.randomUUID()

    await(tracker.recordLoginOk(LoggedInTeam("u", c, t, Nil, Some(s1)))(makeReq()))
    clk.set(1200L)
    await(tracker.recordLoginOk(LoggedInTeam("u", c, t, Nil, Some(s2)))(makeReq()))
    clk.set(1400L)
    await(tracker.recordLoginOk(LoggedInTeam("u", c, t, Nil, Some(s3)))(makeReq()))
    assert(tracker.cacheSize == 3)

    // Exceeding capacity cap=3 drops oldest entry (s1)
    clk.set(1500L)
    await(tracker.recordLoginOk(LoggedInTeam("u", c, t, Nil, Some(s4)))(makeReq()))
    assert(tracker.cacheSize == 3)
    assert(tracker.getCached(s1).isEmpty && tracker.getCached(s4).isDefined)

    // Advancing past evictMs=1000 evicts s2 (1200) and s3 (1400) while keeping s4 (1500)
    clk.set(2450L)
    val removed = tracker.evictExpired()
    assert(removed == 2)
    assert(tracker.cacheSize == 1 && tracker.getCached(s4).isDefined)
  }

  test("fail-open: unreachable DB recovers cleanly without failing futures across all methods") {
    val tracker = new TestTracker(brokenDbConfig)
    val sid = UUID.randomUUID()
    val did = UUID.randomUUID()
    val c = Contest(1, "R", baseTime.minusHours(1), baseTime.plusHours(1), None, 1)
    val team = LoggedInTeam("u", c, Team(1, 1, "Kid", "S", "C", None), Nil, Some(sid))
    implicit val req: RequestHeader = makeReq("/", "192.0.2.10", Some(did))

    await(tracker.recordLoginOk(team))
    await(tracker.recordLoginFailed("unknown_user"))
    await(tracker.trackAuthenticated(team, RequestSnapshot.from(makeReq("/", "192.0.2.11", Some(did)))))
    await(tracker.recordSubmit(team, 999L, "file", "a.cpp"))
    await(tracker.recordCustomTest(team, 888L))
    await(tracker.recordClarification(team, 777L))
    await(tracker.recordNetProbe(team, "init", None, List("yandex"), List("google"), 120))
    await(tracker.recordNetProbe(team.copy(sessionId = None), "post_submit", Some(12L), Nil, List("yandex"), 200))
    await(tracker.recordLogout(team))
  }

  test("recordNetProbe rate-limits unchanged duplicates and allows priority post_submit or transitions after 2s") {
    val clk = new AtomicLong(10000L)
    val tracker = new TestTracker(brokenDbConfig, clk)
    val sid = UUID.randomUUID()
    val c = Contest(1, "R", baseTime.minusHours(1), baseTime.plusHours(1), None, 1)
    val team = LoggedInTeam("u", c, Team(1, 1, "Kid", "S", "C", None), Nil, Some(sid))
    implicit val req: RequestHeader = makeReq("/telemetry/net", "192.0.2.20", Some(UUID.randomUUID()))

    await(tracker.recordNetProbe(team, "init", None, List("yandex"), List("google"), 100))
    assert(tracker.getCached(sid).get.lastNetReachable.contains(List("yandex")))
    assert(tracker.getCached(sid).get.lastNetProbeMs == 10000L)

    // Unchanged periodic within 30s -> throttled (lastNetProbeMs stays 10000L)
    clk.set(25000L)
    await(tracker.recordNetProbe(team, "periodic", None, List("yandex"), List("google"), 100))
    assert(tracker.getCached(sid).get.lastNetProbeMs == 10000L)

    // State transition within 2s -> throttled
    clk.set(11000L)
    await(tracker.recordNetProbe(team, "periodic", None, Nil, List("google", "yandex"), 100))
    assert(tracker.getCached(sid).get.lastNetReachable.contains(List("yandex")))

    // State transition after 2s -> allowed
    clk.set(12500L)
    await(tracker.recordNetProbe(team, "periodic", None, Nil, List("google", "yandex"), 100))
    assert(tracker.getCached(sid).get.lastNetReachable.contains(Nil))
    assert(tracker.getCached(sid).get.lastNetProbeMs == 12500L)

    // Unchanged post_submit after 2s -> allowed
    clk.set(15000L)
    await(tracker.recordNetProbe(team, "post_submit", Some(5L), Nil, List("google", "yandex"), 100))
    assert(tracker.getCached(sid).get.lastNetProbeMs == 15000L)

    // Unchanged periodic after 30s -> allowed
    clk.set(45000L)
    await(tracker.recordNetProbe(team, "periodic", None, Nil, List("google", "yandex"), 100))
    assert(tracker.getCached(sid).get.lastNetProbeMs == 45000L)
  }

  test("ActivityTrackerActor subscribed to EventBus handles LoggedInTeam and ignores Admin") {
    val tracker = new TestTracker(brokenDbConfig)
    val bus = new EventBus
    bus.subscribe(tracker.actor, classOf[AuthenticatedEvent[_]])

    val req = makeReq("/submit", "192.0.2.5", Some(UUID.randomUUID()))
    bus.publish(AuthenticatedEvent(Admin("admin@example.org", "hash"), req))
    Thread.sleep(50)
    assert(tracker.cacheSize == 0)

    val sid = UUID.randomUUID()
    val c = Contest(1, "R", baseTime.minusHours(1), baseTime.plusHours(1), None, 1)
    val team = LoggedInTeam("u", c, Team(1, 1, "Kid", "S", "C", None), Nil, Some(sid))
    bus.publish(AuthenticatedEvent(team, req))
    awaitCond(tracker.getCached(sid).isDefined, 3.seconds)
  }

  test("recordSubmit from a new IP/device preserves cached initial IP/device so trackAuthenticated detects change") {
    val clk = new AtomicLong(10000L)
    val tracker = new TestTracker(brokenDbConfig, clk)
    val sid = UUID.randomUUID()
    val did1 = UUID.randomUUID()
    val did2 = UUID.randomUUID()
    val c = Contest(1, "R", baseTime.minusHours(1), baseTime.plusHours(1), None, 1)
    val team = LoggedInTeam("u", c, Team(1, 1, "Kid", "S", "C", None), Nil, Some(sid))

    await(tracker.recordLoginOk(team)(makeReq("/", "198.51.100.1", Some(did1))))
    val initial = tracker.getCached(sid).getOrElse(fail("missing cached state after recordLoginOk"))
    assert(initial.lastIp.contains("198.51.100.1"))
    assert(initial.lastDeviceId.contains(did1))

    clk.addAndGet(1000L)
    val submitReq = makeReq("/submit", "203.0.113.9", Some(did2))
    await(tracker.recordSubmit(team, 42L, "inline", "")(submitReq))

    val afterSubmit = tracker.getCached(sid).getOrElse(fail("missing cached state after recordSubmit"))
    assert(afterSubmit.lastIp.contains("198.51.100.1"))
    assert(afterSubmit.lastDeviceId.contains(did1))

    await(tracker.trackAuthenticated(team, RequestSnapshot.from(submitReq)))
    val afterAuth = tracker.getCached(sid).getOrElse(fail("missing cached state after trackAuthenticated"))
    assert(afterAuth.lastIp.contains("203.0.113.9"))
    assert(afterAuth.lastDeviceId.contains(did2))
  }

  test("ActivityTrackerActor ignores AuthenticatedEvent for /logout after recordLogout or without prior caching") {
    val tracker = new TestTracker(brokenDbConfig)
    val bus = new EventBus
    bus.subscribe(tracker.actor, classOf[AuthenticatedEvent[_]])

    val c = Contest(1, "R", baseTime.minusHours(1), baseTime.plusHours(1), None, 1)
    val sidLoggedOut = UUID.randomUUID()
    val sidUncached = UUID.randomUUID()
    val sidSentinel = UUID.randomUUID()
    val teamLoggedOut = LoggedInTeam("u1", c, Team(1, 1, "Kid1", "S", "C", None), Nil, Some(sidLoggedOut))
    val teamUncached = LoggedInTeam("u2", c, Team(2, 1, "Kid2", "S", "C", None), Nil, Some(sidUncached))
    val teamSentinel = LoggedInTeam("u3", c, Team(3, 1, "Kid3", "S", "C", None), Nil, Some(sidSentinel))

    val logoutReq = makeReq("/logout", "192.0.2.5", Some(UUID.randomUUID()))
    await(tracker.recordLoginOk(teamLoggedOut)(makeReq("/", "192.0.2.5")))
    assert(tracker.getCached(sidLoggedOut).isDefined)
    await(tracker.recordLogout(teamLoggedOut)(logoutReq))
    assert(tracker.getCached(sidLoggedOut).isEmpty)

    bus.publish(AuthenticatedEvent(teamLoggedOut, logoutReq))
    bus.publish(AuthenticatedEvent(teamUncached, logoutReq))
    bus.publish(AuthenticatedEvent(teamSentinel, makeReq("/submit", "192.0.2.6")))

    awaitCond(tracker.getCached(sidSentinel).isDefined, 3.seconds)
    assert(tracker.getCached(sidLoggedOut).isEmpty)
    assert(tracker.getCached(sidUncached).isEmpty)
  }

  // ---- DB integration tests (guarded by QF_TEST_URL) ----

  private val fx = new ContestFixture("Activity tracker spec")

  import org.stingray.contester.dbmodel.MyPostgresProfile.api._
  import fx.{exec, one}

  test("db: login_ok, authenticated IP/device change, SSE throttle, restart cache miss, and logout") {
    assume(fx.url.isDefined)
    fx.withFixture {
      val clk = new AtomicLong(100000L)
      val tracker = new TestTracker(fx.dbConfig, clk)
      val contest = await(Rounds.currentRound(fx.db, fx.round)).get
      val sid = UUID.randomUUID()
      val did1 = UUID.randomUUID()
      val did2 = UUID.randomUUID()
      val team = LoggedInTeam("activity_kid", contest, Team(fx.kid, 96, fx.kidName, "S", "C", None), Nil, Some(sid))

      val req1 = makeReq("/", "198.51.100.1", Some(did1), "Mozilla/5.0 (Windows NT 10.0) Chrome/120.0.0.0")
      await(tracker.recordLoginOk(team)(req1))

      // Duplicate login_ok on same session_id is idempotent (ON CONFLICT DO NOTHING)
      await(tracker.recordLoginOk(team)(req1))

      val sess0 = one(sql"""select season_id, round_id, participant_id, device_id::text, last_device_id::text,
                                   host(initial_remote_addr), host(last_remote_addr), ip_change_count, device_change_count,
                                   ended_at is null
                              from participant_sessions where session_id = ${sid.toString}::uuid"""
        .as[(Int, Int, Int, String, String, String, String, Int, Int, Boolean)])
      assert(sess0 == ((fx.season, fx.round, fx.kid, did1.toString, did1.toString, "198.51.100.1", "198.51.100.1", 0, 0, true)))

      // Same IP/device within 60s -> no new event
      clk.addAndGet(10000L)
      await(tracker.trackAuthenticated(team, RequestSnapshot.from(req1)))

      // IP change + device change in a subsequent request
      clk.addAndGet(5000L)
      val req2 = makeReq("/", "203.0.113.9", Some(did2), "Mozilla/5.0 (X11; Linux x86_64) Firefox/122.0")
      await(tracker.trackAuthenticated(team, RequestSnapshot.from(req2)))

      val sess1 = one(sql"""select host(initial_remote_addr), host(last_remote_addr),
                                   device_id::text, last_device_id::text,
                                   ip_change_count, device_change_count
                              from participant_sessions where session_id = ${sid.toString}::uuid"""
        .as[(String, String, String, String, Int, Int)])
      assert(sess1 == (("198.51.100.1", "203.0.113.9", did1.toString, did2.toString, 1, 1)))

      // SSE connect + 60s throttle
      val sseReq = makeReq("/monitor/events", "203.0.113.9", Some(did2))
      await(tracker.trackAuthenticated(team, RequestSnapshot.from(sseReq)))
      clk.addAndGet(10000L)
      await(tracker.trackAuthenticated(team, RequestSnapshot.from(sseReq))) // throttled
      clk.addAndGet(65000L)
      await(tracker.trackAuthenticated(team, RequestSnapshot.from(makeReq(s"/feed/${fx.round}/${fx.kid}", "203.0.113.9", Some(did2))))) // logged

      // Cache miss (fresh tracker simulating restart) does not emit spurious change events
      val restarted = new TestTracker(fx.dbConfig, clk)
      await(restarted.trackAuthenticated(team, RequestSnapshot.from(req2)))

      // Logout updates ended_at and emits logout event
      await(tracker.recordLogout(team)(req2))
      assert(tracker.getCached(sid).isEmpty)
      val ended = one(sql"select ended_at is not null from participant_sessions where session_id = ${sid.toString}::uuid".as[Boolean])
      assert(ended)

      val eventTypes = await(fx.db.run(
        sql"select event_type from participant_events where session_id = ${sid.toString}::uuid order by id".as[String]))
      assert(eventTypes == Vector("login_ok", "login_ok", "session_ip_change", "session_device_change", "sse_connect", "sse_connect", "logout"))
    }
  }

  test("db: login_failed attribution for unknown, unique, inactive, and ambiguous credentials") {
    assume(fx.url.isDefined)
    fx.withFixture {
      val tracker = new TestTracker(fx.dbConfig)
      val tagLogin = "activitytrackerspec_kid"
      val extraLogin = "activity_ambiguous_login"
      implicit val req: RequestHeader = makeReq("/login", "198.51.100.77", Some(UUID.randomUUID()))

      try {
        // 1. Unknown login -> NULL round/participant
        await(tracker.recordLoginFailed("  no_such_user_xyz  "))
        val unk = one(sql"""select season_id, round_id, participant_id, login_input, host(remote_addr)
                              from participant_events
                             where event_type = 'login_failed' and login_input = 'no_such_user_xyz'
                             order by id desc limit 1"""
          .as[(Int, Option[Int], Option[Int], String, Option[String])])
        assert(unk == ((fx.season, None, None, "no_such_user_xyz", Some("198.51.100.77"))))

        // 2. Unique active login in current season (case/whitespace insensitive) -> linked
        await(tracker.recordLoginFailed(s"  ${tagLogin.toUpperCase} "))
        val linked = one(sql"""select round_id, participant_id, login_input
                                 from participant_events
                                where event_type = 'login_failed' and round_id = ${fx.round}
                                order by id desc limit 1"""
          .as[(Option[Int], Option[Int], String)])
        assert(linked == ((Some(fx.round), Some(fx.kid), tagLogin.toUpperCase)))

        // 3. Ambiguous login shared across 2 rounds -> NULL round/participant
        val p2 = fx.addParticipant(1)
        exec(sqlu"update round_credentials set login = $extraLogin where round_id = ${fx.round} and participant_id = ${fx.kid}")
        exec(sqlu"""insert into round_credentials (round_id, contest_id, participant_id, login, password)
                    select ${fx.nullRound}, contest_id, $p2, $extraLogin, '777000'
                      from contest_rounds where id = ${fx.nullRound}""")
        await(tracker.recordLoginFailed(extraLogin))
        val ambig = one(sql"""select round_id, participant_id
                                from participant_events
                               where event_type = 'login_failed' and login_input = $extraLogin
                               order by id desc limit 1"""
          .as[(Option[Int], Option[Int])])
        assert(ambig == ((None, None)))
      } finally {
        exec(sqlu"delete from round_credentials where round_id = ${fx.nullRound}")
        exec(sqlu"delete from participant_events where event_type = 'login_failed' and login_input in ('no_such_user_xyz', $extraLogin)")
      }
    }
  }

  test("db: submit_telemetry, custom_test, clarification, and AdminSubmits.metaById / describe") {
    assume(fx.url.isDefined)
    fx.withFixture {
      val tracker = new TestTracker(fx.dbConfig)
      val contest = await(Rounds.currentRound(fx.db, fx.round)).get
      val sid = UUID.randomUUID()
      val did = UUID.randomUUID()
      val team = LoggedInTeam("activity_kid", contest, Team(fx.kid, 96, fx.kidName, "S", "C", None), Nil, Some(sid))
      implicit val req: RequestHeader = makeReq("/submit", "192.0.2.42", Some(did),
        "Mozilla/5.0 (X11; Linux x86_64) Firefox/122.0")

      await(tracker.recordLoginOk(team))

      val subFile = await(Submits.insert(fx.db, team, "Z", fx.language, "int main(){}".getBytes("UTF-8"), Some("192.0.2.42"), baseTime)).right.get
      await(tracker.recordSubmit(team, subFile, "file", """C:\Users\kid\sol.cpp"""))

      val subInline = await(Submits.insert(fx.db, team, "Z", fx.language, "int main(){}".getBytes("UTF-8"), Some("192.0.2.42"), baseTime)).right.get
      await(tracker.recordSubmit(team, subInline, "inline", "ignored.cpp"))

      val legacySub = fx.insertSubmit()

      val evalId = fx.insertCustomTest()
      await(tracker.recordCustomTest(team, evalId))

      val clrId = one(sql"""insert into clarification_requests (season_id, round_id, participant_id, problem, request)
                            values (${fx.season}, ${fx.round}, ${fx.kid}, 'Z', 'help?') returning id""".as[Long])
      await(tracker.recordClarification(team, clrId))

      // Verify AdminSubmits.metaById
      val metaFile = await(AdminSubmits.metaById(fx.db, subFile)).getOrElse(fail("missing meta for file submit"))
      assert(metaFile.remoteAddr.contains("192.0.2.42"))
      assert(metaFile.osBrowser == "Linux / Firefox")
      assert(metaFile.deviceShort.contains(did.toString.take(8)))
      assert(metaFile.sessionShort.contains(sid.toString.take(8)))
      assert(metaFile.submitMethod.contains("file"))
      assert(metaFile.uploadFilename.contains("sol.cpp"))

      val metaInline = await(AdminSubmits.metaById(fx.db, subInline)).getOrElse(fail("missing meta for inline submit"))
      assert(metaInline.submitMethod.contains("inline"))
      assert(metaInline.uploadFilename.isEmpty)

      assert(await(AdminSubmits.metaById(fx.db, legacySub)).isEmpty)

      // Verify AdminSubmits.page populates meta in batch
      val page = await(AdminSubmits.page(fx.db, fx.round, None, None, None))
      val byId = page.rows.map(r => r.submit.submitId.id.toLong -> r.meta).toMap
      assert(byId(subFile) == Some(metaFile))
      assert(byId(subInline) == Some(metaInline))
      assert(byId(legacySub).isEmpty)

      // Verify participant_events refs
      val refs = await(fx.db.run(
        sql"""select event_type, ref_id from participant_events
               where session_id = ${sid.toString}::uuid and event_type in ('submit', 'custom_test', 'clarification')
               order by id"""
          .as[(String, Option[Long])]))
      assert(refs == Vector(
        ("submit", Some(subFile)),
        ("submit", Some(subInline)),
        ("custom_test", Some(evalId)),
        ("clarification", Some(clrId))
      ))
    }
  }

  test("db: recordSubmit from new IP/device preserves change detection for subsequent trackAuthenticated") {
    assume(fx.url.isDefined)
    fx.withFixture {
      val clk = new AtomicLong(100000L)
      val tracker = new TestTracker(fx.dbConfig, clk)
      val contest = await(Rounds.currentRound(fx.db, fx.round)).get
      val sid = UUID.randomUUID()
      val did1 = UUID.randomUUID()
      val did2 = UUID.randomUUID()
      val team = LoggedInTeam("activity_kid", contest, Team(fx.kid, 96, fx.kidName, "S", "C", None), Nil, Some(sid))

      await(tracker.recordLoginOk(team)(makeReq("/", "198.51.100.1", Some(did1))))

      val submitId = await(Submits.insert(fx.db, team, "Z", fx.language, "int main(){}".getBytes("UTF-8"), Some("203.0.113.9"), baseTime)).right.get
      val submitReq = makeReq("/submit", "203.0.113.9", Some(did2))
      clk.addAndGet(1000L)
      await(tracker.recordSubmit(team, submitId, "inline", "")(submitReq))

      val cachedAfterSubmit = tracker.getCached(sid).getOrElse(fail("missing cache after recordSubmit"))
      assert(cachedAfterSubmit.lastIp.contains("198.51.100.1"))
      assert(cachedAfterSubmit.lastDeviceId.contains(did1))

      clk.addAndGet(500L)
      await(tracker.trackAuthenticated(team, RequestSnapshot.from(submitReq)))

      val sess = one(sql"""select host(initial_remote_addr), host(last_remote_addr),
                                  device_id::text, last_device_id::text,
                                  ip_change_count, device_change_count
                             from participant_sessions where session_id = ${sid.toString}::uuid"""
        .as[(String, String, String, String, Int, Int)])
      assert(sess == (("198.51.100.1", "203.0.113.9", did1.toString, did2.toString, 1, 1)))

      val eventTypes = await(fx.db.run(
        sql"select event_type from participant_events where session_id = ${sid.toString}::uuid order by id".as[String]))
      assert(eventTypes == Vector("login_ok", "submit", "session_ip_change", "session_device_change"))
    }
  }

  test("db: recordLoginOk and recordSubmit accept None deviceId and None ip cleanly") {
    assume(fx.url.isDefined)
    fx.withFixture {
      val tracker = new TestTracker(fx.dbConfig)
      val contest = await(Rounds.currentRound(fx.db, fx.round)).get
      val sid1 = UUID.randomUUID()
      val sid2 = UUID.randomUUID()
      val team1 = LoggedInTeam("activity_kid", contest, Team(fx.kid, 96, fx.kidName, "S", "C", None), Nil, Some(sid1))
      val team2 = LoggedInTeam("activity_kid", contest, Team(fx.kid, 96, fx.kidName, "S", "C", None), Nil, Some(sid2))

      val emptyIpReq = makeReq("/", remoteAddr = "", did = None)
      val badIpReq = makeReq("/submit", remoteAddr = "not-an-ip", did = None)
      assert(RequestSnapshot.from(emptyIpReq).ip.isEmpty)
      assert(RequestSnapshot.from(emptyIpReq).deviceId.isEmpty)
      assert(RequestSnapshot.from(badIpReq).ip.isEmpty)
      assert(RequestSnapshot.from(badIpReq).deviceId.isEmpty)

      await(tracker.recordLoginOk(team1)(emptyIpReq))
      val submitId1 = await(Submits.insert(fx.db, team1, "Z", fx.language, "int main(){}".getBytes("UTF-8"), None, baseTime)).right.get
      await(tracker.recordSubmit(team1, submitId1, "inline", "")(badIpReq))

      // Also cover cache-miss insertSessionSql(..., onConflictUpdateTouch = true) with NULL casts
      val submitId2 = await(Submits.insert(fx.db, team2, "Z", fx.language, "int main(){}".getBytes("UTF-8"), None, baseTime)).right.get
      await(tracker.recordSubmit(team2, submitId2, "inline", "")(badIpReq))

      for (sid <- Seq(sid1, sid2)) {
        val sess = one(sql"""select device_id::text, last_device_id::text,
                                    host(initial_remote_addr), host(last_remote_addr)
                               from participant_sessions where session_id = ${sid.toString}::uuid"""
          .as[(Option[String], Option[String], Option[String], Option[String])])
        assert(sess == ((None, None, None, None)))
      }

      val tel1 = one(sql"""select device_id::text, session_id::text, submit_method
                             from submit_telemetry where submit_id = $submitId1"""
        .as[(Option[String], Option[String], String)])
      assert(tel1 == ((None, Some(sid1.toString), "inline")))

      val evs1 = await(fx.db.run(
        sql"""select event_type, host(remote_addr), device_id::text, ref_id
                from participant_events
               where session_id = ${sid1.toString}::uuid
               order by id"""
          .as[(String, Option[String], Option[String], Option[Long])]))
      assert(evs1 == Vector(
        ("login_ok", None, None, None),
        ("submit", None, None, Some(submitId1))
      ))
    }
  }

  test("db: recordNetProbe verifies refSubmitId ownership and AdminSubmits.metaById correlates probes") {
    assume(fx.url.isDefined)
    fx.withFixture {
      val clk = new AtomicLong(100000L)
      val tracker = new TestTracker(fx.dbConfig, clk)
      val contest = await(Rounds.currentRound(fx.db, fx.round)).get
      val p2 = fx.addParticipant(1)
      val sid1 = UUID.randomUUID()
      val did1 = UUID.randomUUID()
      val team1 = LoggedInTeam("activity_kid", contest, Team(fx.kid, 96, fx.kidName, "S", "C", None), Nil, Some(sid1))
      implicit val req: RequestHeader = makeReq("/telemetry/net", "192.0.2.50", Some(did1))

      val ownSubmit = await(Submits.insert(fx.db, team1, "Z", fx.language, "int main(){}".getBytes("UTF-8"), Some("192.0.2.50"), baseTime)).right.get
      await(tracker.recordSubmit(team1, ownSubmit, "inline", ""))

      val foreignSubmit = fx.insertSubmitBy(p2)
      // Foreign refSubmitId must be stored as NULL rather than linking across participants
      await(tracker.recordNetProbe(team1, "post_submit", Some(foreignSubmit), Nil, List("yandex"), 110))
      clk.addAndGet(3000L)
      await(tracker.recordNetProbe(team1, "post_submit", Some(ownSubmit), List("google", "yandex"), List("wikipedia"), 140))

      val storedRefs = await(fx.db.run(
        sql"""select ref_submit_id, trigger, coalesce(array_to_string(reachable_targets, ','), '')
                from participant_net_probes
               where round_id = ${fx.round} and participant_id = ${fx.kid}
               order by id"""
          .as[(Option[Long], String, String)]))
      assert(storedRefs == Vector(
        (None, "post_submit", ""),
        (Some(ownSubmit), "post_submit", "google,yandex")
      ))

      val metaOwn = await(AdminSubmits.metaById(fx.db, ownSubmit)).getOrElse(fail("missing meta for ownSubmit"))
      assert(metaOwn.netStatus.contains("reachable"))
      assert(metaOwn.netReachableTargets == Seq("google", "yandex"))
      assert(metaOwn.netProbeDeltaSec.isDefined)

      // Exact ref_submit_id wins over a reachable probe within the time window, and submit without submit_telemetry still gets badge
      val blockedSub = fx.insertSubmitBy(p2)
      exec(sqlu"""insert into participant_net_probes
                    (season_id, round_id, participant_id, trigger, ref_submit_id, reachable_targets, blocked_targets, duration_ms, created_at)
                  select season_id, round_id, participant_id, 'post_submit', id, '{}', array['yandex'], 90, submitted_at + interval '10 seconds'
                    from submits where id = $blockedSub""")
      exec(sqlu"""insert into participant_net_probes
                    (season_id, round_id, participant_id, trigger, ref_submit_id, reachable_targets, blocked_targets, duration_ms, created_at)
                  select season_id, round_id, participant_id, 'periodic', null, array['yandex'], '{}', 90, submitted_at + interval '5 seconds'
                    from submits where id = $blockedSub""")
      val metaBlocked = await(AdminSubmits.metaById(fx.db, blockedSub)).getOrElse(fail("missing meta for blockedSub"))
      assert(metaBlocked.netStatus.contains("blocked"))
      assert(metaBlocked.netReachableTargets.isEmpty)
      assert(metaBlocked.netProbeDeltaSec.contains(10L))
    }
  }
}
