package live

import java.util.concurrent.atomic.AtomicInteger

import actors.LiveMonitorActor
import actors.LiveMonitorActor._
import akka.NotUsed
import akka.actor.{ActorRef, ActorSystem}
import akka.stream.scaladsl.Source
import akka.testkit.{EventFilter, TestEvent, TestKit, TestProbe}
import com.typesafe.config.ConfigFactory
import org.joda.time.DateTime
import org.scalatest.BeforeAndAfterAll
import org.scalatest.funsuite.AnyFunSuiteLike
import org.stingray.contester.dbmodel.{Contest, Disqualified, DisqualifiedDisplay, NotRated}
import actors.{RoundClock, RoundClockActor}
import palevo.{ContestEnding, ContestRescheduled, ContestStarting, FinalStandings, FirstSolveContest, JuryAudience, PalevoEvent, PalevoSink, PublicAudience}
import play.api.libs.EventSource.Event
import play.api.libs.json.{JsObject, JsValue}

import scala.collection.JavaConverters._
import scala.concurrent.duration._
import scala.concurrent.{ExecutionContext, Future, Promise}

class LiveMonitorActorSpec extends TestKit(ActorSystem("LiveMonitorActorSpec", ConfigFactory.parseString(
  """
    |akka.loggers = ["akka.testkit.TestEventListener"]
    |akka.loglevel = WARNING
    |akka.stdout-loglevel = OFF
    |akka.use-slf4j = off
    |""".stripMargin))) with AnyFunSuiteLike with BeforeAndAfterAll with LiveActorFixtures {

  override def afterAll(): Unit = TestKit.shutdownActorSystem(system)

  // Streams of a stopped actor still report their end to it.
  system.eventStream.publish(TestEvent.Mute(EventFilter.warning(pattern = "received dead letter.*Unregister")))

  private class CollectingSink extends PalevoSink {
    val events = new java.util.concurrent.ConcurrentLinkedQueue[PalevoEvent]()
    override def send(e: PalevoEvent): Unit = events.add(e)
  }

  private class ThrowOnceSink extends PalevoSink {
    val calls = new AtomicInteger
    override def send(e: PalevoEvent): Unit =
      if (calls.incrementAndGet() == 1) throw new IllegalStateException("injected palevo failure")
  }

  test("startup loads the board before handling messages sent during the load") {
    val gate = Promise[Unit]()
    val f = new Fixture(running, gate = gate.future)
    val probe = TestProbe()
    probe.send(f.actor, JoinAdmin(1))
    val r = rec(10, 2, "A", running)
    f.actor ! Arrived(1, r)
    probe.expectNoMessage(200.millis)
    gate.success(())
    val src = probe.expectMsgType[Source[Event, NotUsed]](5.seconds)
    val p = TestProbe()
    src.runForeach(e => p.ref ! e)
    val expected = new LiveContest(contest(), problems, teams, Nil)
    expected.onArrived(r)
    assert(next(p, "board") == LiveJson.board(expected.board))
    f.stop()
  }

  test("the admin stream starts with the real points board, before the start, while running and after the end") {
    val subs = Seq(rec(1, 1, "A", t0.plusMinutes(30), ok), rec(2, 2, "B", t0.plusHours(4).plusMinutes(5), pts(4)))
    for (now <- Seq(t0.minusMinutes(5), running, late, t0.plusHours(6))) {
      val f = new Fixture(now, subs = Map(1 -> subs))
      val b = next(f.subscribe(JoinAdmin(1)), "board")
      assert(b == LiveJson.board(boardOf(contest(), subs)), s"at $now")
      assert((b \ "problems").as[Seq[JsValue]].map(p => (p \ "id").as[String]) == problemIds)
      assert(best(cellJs(b, 1, "A")).contains("10") && best(cellJs(b, 2, "B")).contains("4"))
      f.stop()
    }
  }

  test("an unknown contest is refused for the board and for the snapshot") {
    val f = new Fixture(running)
    val probe = TestProbe()
    probe.send(f.actor, JoinAdmin(42))
    probe.expectMsgType[akka.actor.Status.Failure](5.seconds)
    probe.send(f.actor, Snapshot(JoinAdmin(42)))
    probe.expectMsgType[akka.actor.Status.Failure](5.seconds)
    probe.send(f.actor, Snapshot(JoinAdmin(1)))
    assert(probe.expectMsgType[LiveBoard](5.seconds) == boardOf(contest(), Nil))
    f.stop()
  }

  // Restored (deleted in Task 10): an arrival and then its finish each give the admin stream a row event.
  test("Arrived then Finished produce row events on the admin stream: in flight, then the points and the new place") {
    val f = new Fixture(running, subs = Map(1 -> Seq(rec(1, 1, "A", t0.plusMinutes(10), pts(5)))))
    val adm = f.subscribe(JoinAdmin(1))
    next(adm, "board")

    f.actor ! Arrived(1, rec(21, 2, "B", running))
    val arrived = next(adm, "row")
    assert((arrived \ "team").as[Int] == 2)
    assert(pending(rowCellJs(arrived, "B")) == 1 && best(rowCellJs(arrived, "B")).isEmpty)
    assert((arrived \ "row" \ "total").as[String] == "0")

    f.actor ! Finished(1, 21, compiled = true, Some(7.0))
    val done = next(adm, "row")
    assert((done \ "team").as[Int] == 2 && (done \ "pos").as[Int] == 0)
    assert(best(rowCellJs(done, "B")).contains("7") && pending(rowCellJs(done, "B")) == 0)
    assert((done \ "row" \ "place").as[Int] == 1 && (done \ "row" \ "total").as[String] == "7")
    // team 2 passed team 1: places 1 and 2 from position 0
    assert((done \ "rankFrom").as[Int] == 0 && (done \ "ranks").as[Seq[Int]].take(2) == Seq(1, 2))
    adm.expectNoMessage(200.millis)
    f.stop()
  }

  test("an exception while applying an event does not kill the actor and rebuilds the contest") {
    val sink = new ThrowOnceSink
    val f = new Fixture(running, palevoSink = sink)
    f.barrier()
    assert(f.loads.get == 1)
    EventFilter[IllegalStateException](occurrences = 1).intercept {
      f.actor ! Arrived(1, rec(31, 1, "A", running, ok))
    }
    awaitCond(f.loads.get == 2, 5.seconds)
    f.barrier()
    f.stop()
  }

  test("a submit with a rejudge in flight is excluded from a reload's comparison") {
    val solved = rec(51, 1, "A", t0.plusMinutes(30), ok)
    val f = new Fixture(running, subs = Map(1 -> Seq(solved)))
    val real = f.subscribe(JoinAdmin(1))
    next(real, "board")
    f.actor ! RejudgeRequested(51)
    val rejudged = next(real, "row")
    assert(pending(rowCellJs(rejudged, "A")) == 1 && best(rowCellJs(rejudged, "A")).isEmpty)
    // A finish for an id the contest does not know makes it reload from the database.
    f.actor ! Finished(1, 999, compiled = true, Some(1.0))
    awaitCond(f.loads.get == 2, 5.seconds)
    real.expectNoMessage(500.millis)
    assert(pending(cellJs(next(f.subscribe(JoinAdmin(1)), "board"), 1, "A")) == 1)
    f.actor ! Finished(1, 51, compiled = true, Some(6.0))
    val after = next(real, "row")
    assert(best(rowCellJs(after, "A")).contains("6") && pending(rowCellJs(after, "A")) == 0)
    f.stop()
  }

  test("palevo hears the first solve") {
    val sink = new CollectingSink
    val f = new Fixture(running, palevoSink = sink)
    f.barrier()
    assert(sink.events.isEmpty)
    f.actor ! Arrived(1, rec(71, 2, "B", running))
    f.actor ! Finished(1, 71, compiled = true, Some(10.0))
    awaitCond(sink.events.asScala.exists(_.isInstanceOf[FirstSolveContest]), 5.seconds)
    // While the round runs only the jury hears standings (the public learns nothing of the board before the end).
    assert(sink.events.asScala.collect { case e: FirstSolveContest => e.audience }.forall(_ == JuryAudience))
    f.stop()
  }

  test("a partial score is not a solve for palevo") {
    val sink = new CollectingSink
    val f = new Fixture(running, palevoSink = sink)
    f.barrier()
    f.actor ! Arrived(1, rec(72, 2, "B", running))
    f.actor ! Finished(1, 72, compiled = true, Some(9.0))
    f.barrier()
    assert(!sink.events.asScala.exists(_.isInstanceOf[FirstSolveContest]))
    f.stop()
  }

  private def finalsOf(sink: CollectingSink): Seq[FinalStandings] =
    sink.events.asScala.toSeq.collect { case e: FinalStandings => e }

  test("the end edge of the round clock, on the event stream, makes palevo hear the public final standings once") {
    val sink = new CollectingSink
    val f = new Fixture(running, subs = Map(1 -> Seq(rec(81, 2, "A", running, ok))), palevoSink = sink)
    f.barrier()
    assert(sink.events.isEmpty)
    f.clock.at = t0.plusHours(5)
    system.eventStream.publish(RoundClockActor.Fired(RoundClock.Ended(1), contest()))
    awaitCond(finalsOf(sink).nonEmpty, 5.seconds)
    val fin = finalsOf(sink).head
    assert(fin.audience == PublicAudience && !fin.updated)
    assert(fin.rows.map(r => (r.place, r.team.id, r.points)) == Seq((1, 2, 10.0)))
    system.eventStream.publish(RoundClockActor.Fired(RoundClock.Ended(1), contest()))
    f.barrier()
    assert(finalsOf(sink).size == 1)
    // a submit judged after the end changes the top places: the standings are sent again, as an update
    f.actor ! Arrived(1, rec(82, 1, "B", t0.plusHours(5).minusMillis(1)))
    f.actor ! Finished(1, 82, compiled = true, Some(10.0))
    awaitCond(finalsOf(sink).size == 2, 5.seconds)
    assert(finalsOf(sink).last.updated)
    assert(!sink.events.asScala.exists(e => e.audience == PublicAudience && !e.isInstanceOf[FinalStandings]))
    f.stop()
  }

  test("before the end the board reaches palevo for the jury only; an early is_finished edge ends it") {
    val sink = new CollectingSink
    val f = new Fixture(running, palevoSink = sink)
    f.barrier()
    f.actor ! Arrived(1, rec(83, 3, "C", running))
    f.actor ! Finished(1, 83, compiled = true, Some(10.0))
    awaitCond(sink.events.asScala.exists(_.isInstanceOf[FirstSolveContest]), 5.seconds)
    assert(sink.events.asScala.forall(_.audience == JuryAudience))
    // The clock's row says finished; the monitor has not heard the ContestChanged yet.
    f.actor ! RoundClockActor.Fired(RoundClock.Ended(1), contest().copy(isFinished = true))
    awaitCond(finalsOf(sink).size == 1, 5.seconds)
    f.stop()
  }

  test("the monitor has no time events and no deadline timer of its own") {
    val sink = new CollectingSink
    val f = new Fixture(t0.minusMinutes(61), palevoSink = sink)
    f.barrier()
    f.clock.at = t0.plusHours(6)
    f.actor ! ContestChanged(contest().copy(startTime = t0.plusHours(1)))
    f.barrier()
    assert(!sink.events.asScala.exists(e => e.isInstanceOf[ContestStarting] || e.isInstanceOf[ContestEnding] ||
      e.isInstanceOf[ContestRescheduled]))
    f.stop()
  }

  test("an unknown submit id reloads the contest once and is then applied; still unknown is ignored") {
    val f = new Fixture(running)
    val p = f.subscribe(JoinAdmin(1))
    next(p, "board")
    f.data = Map(1 -> ContestData(problems, teams, Seq(rec(91, 2, "C", running))))
    f.actor ! Finished(1, 91, compiled = true, Some(3.0))
    assert(pending(cellJs(next(p, "board"), 2, "C")) == 1)
    assert(best(rowCellJs(next(p, "row"), "C")).contains("3"))
    assert(f.loads.get == 2)

    EventFilter.warning(pattern = "unknown submit 99", occurrences = 1).intercept {
      f.actor ! Finished(1, 99, compiled = true, Some(3.0))
      awaitCond(f.loads.get == 3, 5.seconds)
    }
    f.actor ! Finished(1, 99, compiled = true, Some(3.0))
    f.barrier()
    Thread.sleep(200)
    assert(f.loads.get == 3)
    f.stop()
  }

  // Constructor throws: a team that is null.
  private val badData = ContestData(problems, Seq(null), Nil)

  test("a contest whose data cannot be built is skipped and retried; the others keep working") {
    var f: Fixture = null
    EventFilter[NullPointerException](occurrences = 1).intercept {
      f = new Fixture(running, rows = Seq(contest(), contest(2)), overrideData = Map(2 -> badData))
      f.barrier()
    }
    next(f.subscribe(JoinAdmin(1)), "board")
    val probe = TestProbe()
    probe.send(f.actor, JoinAdmin(2))
    probe.expectMsgType[akka.actor.Status.Failure](5.seconds)

    f.data = f.data + (2 -> ContestData(problems, teams, Nil))
    // No contest poll any more: the next change of that round retries it.
    f.actor ! ContestChanged(contest(2))
    awaitCond({
      probe.send(f.actor, JoinAdmin(2))
      probe.expectMsgType[AnyRef](5.seconds).isInstanceOf[Source[_, _]]
    }, 5.seconds)
    f.stop()
  }

  test("a failed reload is retried and its unknown id is then applied") {
    val f = new Fixture(running)
    val p = f.subscribe(JoinAdmin(1))
    next(p, "board")
    f.data = Map(1 -> ContestData(problems, teams, Seq(rec(95, 2, "C", running))))
    f.failLoads.set(1)
    EventFilter.warning(pattern = "load failed", occurrences = 1).intercept {
      f.actor ! Finished(1, 95, compiled = true, Some(3.0))
    }
    next(p, "board")
    assert(best(rowCellJs(next(p, "row"), "C")).contains("3"))
    assert(f.loads.get == 3)
    // Not ignored: a rejudge of it is applied.
    f.actor ! RejudgeRequested(95)
    assert(pending(rowCellJs(next(p, "row"), "C")) == 1)
    f.stop()
  }

  test("a failed rebuild is retried and does not ignore the waiting id") {
    val f = new Fixture(running, timings = defaultTimings.copy(reloadGap = 1.second))
    val p = f.subscribe(JoinAdmin(1))
    next(p, "board")
    f.data = Map(1 -> badData)
    EventFilter[NullPointerException](occurrences = 1).intercept {
      f.actor ! Finished(1, 96, compiled = true, Some(3.0))
    }
    f.data = Map(1 -> ContestData(problems, teams, Seq(rec(96, 3, "B", running))))
    next(p, "board")
    assert(best(rowCellJs(next(p, "row"), "B")).contains("3"))
    f.stop()
  }

  test("a rejudge of a submit no contest knows reloads only the contest the database names") {
    val f = new Fixture(running, rows = Seq(contest(), contest(2)))
    val p = f.subscribe(JoinAdmin(1))
    next(p, "board")
    val solved = rec(61, 1, "A", t0.plusMinutes(30), ok)
    f.data = f.data + (1 -> ContestData(problems, teams, Seq(solved)))
    f.owners = Map(61 -> 1)
    val loadsBefore = f.loads.get
    f.actor ! RejudgeRequested(61)
    next(p, "board")
    assert(pending(rowCellJs(next(p, "row"), "A")) == 1)
    assert(f.loads.get == loadsBefore + 1)
    assert(f.lookups.get == 1)
    f.stop()
  }

  test("a rejudge of a submit that is not in the database is ignored without reloading") {
    val f = new Fixture(running)
    f.barrier()
    val loadsBefore = f.loads.get
    EventFilter.warning(pattern = "not in the database", occurrences = 1).intercept {
      f.actor ! RejudgeRequested(62)
      awaitCond(f.lookups.get == 1, 5.seconds)
    }
    f.actor ! RejudgeRequested(62)
    f.barrier()
    assert(f.loads.get == loadsBefore)
    assert(f.lookups.get == 1)
    f.stop()
  }

  test("when the lookup fails a rejudge falls back to reloading every contest") {
    val f = new Fixture(running, rows = Seq(contest(), contest(2)))
    f.barrier()
    f.lookupFails = true
    val loadsBefore = f.loads.get
    EventFilter.warning(pattern = "cannot find the contest of submit 63", occurrences = 1).intercept {
      f.actor ! RejudgeRequested(63)
      awaitCond(f.loads.get == loadsBefore + 2, 5.seconds)
    }
    f.stop()
  }

  test("a rejudge whose finish is lost heals at the first reload after the age limit") {
    val solved = rec(97, 1, "A", t0.plusMinutes(30), ok)
    val f = new Fixture(running, subs = Map(1 -> Seq(solved)), timings = defaultTimings.copy(rejudgeMaxAge = 10.seconds))
    val real = f.subscribe(JoinAdmin(1))
    next(real, "board")
    f.actor ! RejudgeRequested(97)
    assert(pending(rowCellJs(next(real, "row"), "A")) == 1)

    // Reloads are caused by finishes of ids the contest does not know.
    f.clock.ms = 5000
    f.actor ! Finished(1, 998, compiled = true, Some(1.0))
    awaitCond(f.loads.get == 2, 5.seconds)
    real.expectNoMessage(500.millis)
    assert(pending(cellJs(next(f.subscribe(JoinAdmin(1)), "board"), 1, "A")) == 1)

    f.clock.ms = 10000
    f.actor ! Finished(1, 999, compiled = true, Some(1.0))
    assert(best(cellJs(next(real, "board"), 1, "A")).contains("10"))
    f.stop()
  }

  test("a round_changed with an unchanged row (its problems changed) reloads the contest; the new problem appears") {
    val f = new Fixture(running)
    val p = f.subscribe(JoinAdmin(1))
    def ids(b: JsValue) = (b \ "problems").as[Seq[JsValue]].map(p => (p \ "id").as[String])
    assert(ids(next(p, "board")) == problemIds)
    f.data = Map(1 -> ContestData(problems :+ models.ProblemColumn("D", "Problem D", 25), teams, Nil))
    f.actor ! ContestChanged(contest())
    assert(ids(next(p, "board")) == problemIds :+ "D")
    assert(f.loads.get == 2)
    f.stop()
  }

  test("a burst of unchanged-row round_changed during a load coalesces into one more load") {
    val f = new Fixture(running)
    f.barrier()
    val gate = Promise[Unit]()
    f.loadGate = gate.future
    (1 to 10).foreach(_ => f.actor ! ContestChanged(contest()))
    f.barrier()
    assert(f.loads.get == 2)
    gate.success(())
    awaitCond(f.loads.get == 3, 5.seconds)
    f.barrier()
    Thread.sleep(300) // a window in which an extra load would show up
    assert(f.loads.get == 3, "the burst may cause at most two loads")
    f.stop()
  }

  test("ReloadAll (the listener reconnected) reloads every contest once; a loading one once more after its load") {
    val f = new Fixture(running, rows = Seq(contest(), contest(2)))
    f.barrier()
    assert(f.loads.get == 2)
    f.actor ! ReloadAll
    f.barrier()
    awaitCond(f.loads.get == 4, 5.seconds)
    val gate = Promise[Unit]()
    f.loadGate = gate.future
    f.actor ! ReloadAll
    f.actor ! ReloadAll
    f.barrier()
    assert(f.loads.get == 6)
    gate.success(())
    awaitCond(f.loads.get == 8, 5.seconds)
    Thread.sleep(300)
    assert(f.loads.get == 8, "a burst during a load causes one more load per contest")
    f.stop()
  }

  test("a removed round is dropped: its streams end, joins fail, and later events for it are ignored") {
    val f = new Fixture(running, rows = Seq(contest(), contest(2)))
    val p = TestProbe()
    val done = f.join(JoinAdmin(2)).runForeach(e => p.ref ! e)
    next(p, "board")
    f.actor ! ContestRemoved(2)
    scala.concurrent.Await.result(done, 5.seconds)
    val probe = TestProbe()
    probe.send(f.actor, JoinAdmin(2))
    probe.expectMsgType[akka.actor.Status.Failure](5.seconds)
    f.actor ! Arrived(2, rec(81, 1, "A", running))
    next(f.subscribe(JoinAdmin(1)), "board") // contest 1 keeps working
    f.stop()
  }

  test("hooks send fire-and-forget messages") {
    val probe = TestProbe()
    val hooks = new ActorLiveHooks(probe.ref)
    val r = rec(1, 1, "A", running)
    hooks.submitArrived(1, r)
    hooks.finished(1, 1, compiled = true, Some(2.5))
    hooks.rejudged(1)
    hooks.teamsChanged(5)
    hooks.contestRemoved(4)
    probe.expectMsg(Arrived(1, r))
    probe.expectMsg(Finished(1, 1, compiled = true, Some(2.5)))
    probe.expectMsg(RejudgeRequested(1))
    probe.expectMsg(TeamsChanged(5))
    probe.expectMsg(ContestRemoved(4))
    NoopLiveHooks.rejudged(1)
  }

  test("before the start JoinTeam and Snapshot(JoinTeam) get teamsOnly while JoinAdmin still sees the real board") {
    val ts = teams :+ team(4).copy(unrated = Some(NotRated)) :+ team(5).copy(unrated = Some(Disqualified))
    val subs = Seq(rec(1, 1, "A", running, ok))
    val f = new Fixture(t0.minusMinutes(5), overrideData = Map(1 -> ContestData(problems, ts, subs)))

    val tb = next(f.subscribe(JoinTeam(1)), "board")
    assert((tb \ "problems").as[Seq[JsValue]].isEmpty)
    val rows = (tb \ "rows").as[Seq[JsValue]]
    assert(rows.map(r => ((r \ "team").as[Int], (r \ "place").asOpt[Int], (r \ "total").as[String])) ==
      Seq((1, Some(1), "0"), (2, Some(1), "0"), (3, Some(1), "0"), (4, None, "0")))
    assert(rows.forall(r => (r \ "cells").as[JsObject].value.isEmpty))

    val probe = TestProbe()
    probe.send(f.actor, Snapshot(JoinTeam(1)))
    val snap = probe.expectMsgType[LiveBoard](5.seconds)
    assert(snap == LiveBoard.build(Nil, ts, Map.empty, DisqualifiedDisplay.Hidden))

    val ab = next(f.subscribe(JoinAdmin(1)), "board")
    assert((ab \ "problems").as[Seq[JsValue]].map(p => (p \ "id").as[String]) == problemIds)
    assert(best(cellJs(ab, 1, "A")).contains("10"))
    val aRows = (ab \ "rows").as[Seq[JsValue]]
    assert(aRows.map(r => ((r \ "team").as[Int], (r \ "place").asOpt[Int], (r \ "disqualified").asOpt[Boolean])) ==
      Seq((1, Some(1), None), (2, Some(2), None), (3, Some(2), None), (4, None, None), (5, None, Some(true))))
    f.stop()
  }

  test("before the start submit events never reach JoinTeam while TeamsChanged updates teamsOnly") {
    val f = new Fixture(t0.minusMinutes(5))
    val adm = f.subscribe(JoinAdmin(1))
    val tm = f.subscribe(JoinTeam(1))
    next(adm, "board")
    next(tm, "board")

    f.actor ! Arrived(1, rec(21, 2, "B", t0.minusMinutes(2)))
    next(adm, "row")
    f.actor ! Finished(1, 21, compiled = true, Some(7.0))
    next(adm, "row")
    f.actor ! RejudgeRequested(21)
    next(adm, "row")
    tm.expectNoMessage(250.millis)

    f.teamLists = Map(1 -> (teams :+ team(4)))
    f.actor ! TeamsChanged(1)
    assert((next(adm, "board") \ "rows").as[Seq[JsValue]].size == 4)
    val tb = next(tm, "board")
    assert((tb \ "problems").as[Seq[JsValue]].isEmpty)
    assert((tb \ "rows").as[Seq[JsValue]].map(r => (r \ "team").as[Int]) == Seq(1, 2, 3, 4))
    assert((tb \ "rows").as[Seq[JsValue]].forall(r => (r \ "total").as[String] == "0"))
    f.stop()
  }

  test("at RoundClock.Started JoinTeam gets the live board and streams every submit with no freeze") {
    val f = new Fixture(t0.minusMinutes(1), subs = Map(1 -> Seq(rec(1, 1, "A", running, ok))))
    val tm = f.subscribe(JoinTeam(1))
    assert((next(tm, "board") \ "problems").as[Seq[JsValue]].isEmpty)

    f.clock.at = t0
    system.eventStream.publish(RoundClockActor.Fired(RoundClock.Started(1), contest()))
    val started = next(tm, "board")
    assert((started \ "problems").as[Seq[JsValue]].map(p => (p \ "id").as[String]) == problemIds)
    assert(best(cellJs(started, 1, "A")).contains("10"))

    // During the last hour (no freeze) and after the end, JoinTeam streams row events identically to JoinAdmin.
    f.clock.at = late
    f.actor ! Arrived(1, rec(22, 2, "B", late))
    assert(pending(rowCellJs(next(tm, "row"), "B")) == 1)
    f.actor ! Finished(1, 22, compiled = true, Some(8.0))
    val done = next(tm, "row")
    assert(best(rowCellJs(done, "B")).contains("8") && (done \ "row" \ "total").as[String] == "8")
    f.actor ! RejudgeRequested(22)
    assert(pending(rowCellJs(next(tm, "row"), "B")) == 1)

    f.clock.at = t0.plusHours(6)
    f.actor ! Finished(1, 22, compiled = true, Some(9.0))
    assert(best(rowCellJs(next(tm, "row"), "B")).contains("9"))
    f.stop()
  }

  test("an early is_finished clock edge before startTime pushes the full board to JoinTeam") {
    val f = new Fixture(t0.minusMinutes(1), subs = Map(1 -> Seq(rec(1, 1, "A", running, ok))))
    val tm = f.subscribe(JoinTeam(1))
    assert((next(tm, "board") \ "problems").as[Seq[JsValue]].isEmpty)

    f.actor ! RoundClockActor.Fired(RoundClock.Ended(1), contest().copy(isFinished = true))
    val fin = next(tm, "board")
    assert((fin \ "problems").as[Seq[JsValue]].map(p => (p \ "id").as[String]) == problemIds)
    assert(best(cellJs(fin, 1, "A")).contains("10"))
    f.stop()
  }

  test("ContestChanged moving startTime across now switches open JoinTeam streams between teamsOnly and full board") {
    val f = new Fixture(t0.minusMinutes(5), subs = Map(1 -> Seq(rec(1, 1, "A", running, ok))))
    val tm = f.subscribe(JoinTeam(1))
    assert((next(tm, "board") \ "problems").as[Seq[JsValue]].isEmpty)

    f.actor ! ContestChanged(contest().copy(startTime = t0.minusMinutes(10)))
    assert((next(tm, "board") \ "problems").as[Seq[JsValue]].map(p => (p \ "id").as[String]) == problemIds)

    f.actor ! ContestChanged(contest().copy(startTime = t0.plusMinutes(10)))
    assert((next(tm, "board") \ "problems").as[Seq[JsValue]].isEmpty)
    f.stop()
  }

  test("an unknown contest is refused for JoinTeam and Snapshot(JoinTeam)") {
    val f = new Fixture(running)
    val probe = TestProbe()
    probe.send(f.actor, JoinTeam(42))
    probe.expectMsgType[akka.actor.Status.Failure](5.seconds)
    probe.send(f.actor, Snapshot(JoinTeam(42)))
    probe.expectMsgType[akka.actor.Status.Failure](5.seconds)
    f.stop()
  }

  test("before the start teamsOnly respects Bottom and InPlace for JoinTeam and Snapshot(JoinTeam)") {
    val ts = teams :+ team(4).copy(unrated = Some(NotRated)) :+ team(5).copy(unrated = Some(Disqualified))
    for (mode <- Seq(DisqualifiedDisplay.Bottom, DisqualifiedDisplay.InPlace)) {
      val c = contest().copy(disqualifiedDisplay = mode)
      val f = new Fixture(t0.minusMinutes(5), rows = Seq(c), overrideData = Map(1 -> ContestData(problems, ts, Nil)))
      val tb = next(f.subscribe(JoinTeam(1)), "board")
      assert((tb \ "problems").as[Seq[JsValue]].isEmpty)
      val tbRows = (tb \ "rows").as[Seq[JsValue]]
      val expectedOrder = mode match {
        case DisqualifiedDisplay.Bottom => Seq((1, Some(1), None), (2, Some(1), None), (3, Some(1), None), (4, None, None), (5, None, Some(true)))
        case _ => Seq((1, Some(1), None), (2, Some(1), None), (3, Some(1), None), (5, None, Some(true)), (4, None, None))
      }
      assert(tbRows.map(r => ((r \ "team").as[Int], (r \ "place").asOpt[Int], (r \ "disqualified").asOpt[Boolean])) == expectedOrder)

      val probe = TestProbe()
      probe.send(f.actor, Snapshot(JoinTeam(1)))
      assert(probe.expectMsgType[LiveBoard](5.seconds) == LiveBoard.build(Nil, ts, Map.empty, mode))
      f.stop()
    }
  }

  test("JoinAdmin vs JoinTeam snapshots and streams across Hidden, Bottom, and InPlace while running") {
    val ts = teams :+ team(4).copy(unrated = Some(Disqualified))
    val subs = Seq(rec(1, 1, "A", running, pts(5)), rec(2, 4, "A", running, ok))

    for (mode <- Seq(DisqualifiedDisplay.Hidden, DisqualifiedDisplay.Bottom, DisqualifiedDisplay.InPlace)) {
      val c = contest().copy(disqualifiedDisplay = mode)
      val f = new Fixture(running, rows = Seq(c), overrideData = Map(1 -> ContestData(problems, ts, subs)))
      val adm = f.subscribe(JoinAdmin(1))
      val tm = f.subscribe(JoinTeam(1))
      val ab = next(adm, "board")
      val tb = next(tm, "board")

      val probe = TestProbe()
      probe.send(f.actor, Snapshot(JoinAdmin(1)))
      assert(LiveJson.board(probe.expectMsgType[LiveBoard](5.seconds)) == ab)
      probe.send(f.actor, Snapshot(JoinTeam(1)))
      assert(LiveJson.board(probe.expectMsgType[LiveBoard](5.seconds)) == tb)

      def rowOrder(b: JsValue) = (b \ "rows").as[Seq[JsValue]].map(r => ((r \ "team").as[Int], (r \ "place").asOpt[Int], (r \ "disqualified").asOpt[Boolean]))

      mode match {
        case DisqualifiedDisplay.Hidden =>
          assert(rowOrder(ab) == Seq((1, Some(1), None), (2, Some(2), None), (3, Some(2), None), (4, None, Some(true))))
          assert(rowOrder(tb) == Seq((1, Some(1), None), (2, Some(2), None), (3, Some(2), None)))
        case DisqualifiedDisplay.Bottom =>
          assert(rowOrder(ab) == Seq((1, Some(1), None), (2, Some(2), None), (3, Some(2), None), (4, None, Some(true))))
          assert(tb == ab)
        case DisqualifiedDisplay.InPlace =>
          assert(rowOrder(ab) == Seq((4, None, Some(true)), (1, Some(1), None), (2, Some(2), None), (3, Some(2), None)))
          assert(tb == ab)
      }

      // DQ team submits: admin always gets a row event; team gets it under Bottom/InPlace, never under Hidden.
      f.actor ! Arrived(1, rec(10, 4, "B", running))
      assert((next(adm, "row") \ "team").as[Int] == 4)
      mode match {
        case DisqualifiedDisplay.Hidden => tm.expectNoMessage(200.millis)
        case _ => assert((next(tm, "row") \ "team").as[Int] == 4)
      }
      f.stop()
    }
  }

  test("ContestChanged changing disqualifiedDisplay pushes updated boards without DB reload, pre-start and running") {
    val ts = teams :+ team(4).copy(unrated = Some(Disqualified))
    val subs = Seq(rec(1, 1, "A", running, pts(5)), rec(2, 4, "A", running, ok))

    // Running round: Hidden -> Bottom -> InPlace -> Hidden
    val fRun = new Fixture(running, overrideData = Map(1 -> ContestData(problems, ts, subs)))
    val adm = fRun.subscribe(JoinAdmin(1))
    val tm = fRun.subscribe(JoinTeam(1))
    next(adm, "board")
    next(tm, "board")

    fRun.actor ! ContestChanged(contest().copy(disqualifiedDisplay = DisqualifiedDisplay.Bottom))
    val tmBottom = next(tm, "board")
    assert((tmBottom \ "rows").as[Seq[JsValue]].map(r => (r \ "team").as[Int]) == Seq(1, 2, 3, 4))
    adm.expectNoMessage(200.millis)

    fRun.actor ! ContestChanged(contest().copy(disqualifiedDisplay = DisqualifiedDisplay.InPlace))
    val admInPlace = next(adm, "board")
    val tmInPlace = next(tm, "board")
    assert((admInPlace \ "rows").as[Seq[JsValue]].map(r => ((r \ "team").as[Int], (r \ "place").asOpt[Int])) ==
      Seq((4, None), (1, Some(1)), (2, Some(2)), (3, Some(2))))
    assert(tmInPlace == admInPlace)

    fRun.actor ! ContestChanged(contest().copy(disqualifiedDisplay = DisqualifiedDisplay.Hidden))
    val admBack = next(adm, "board")
    val tmBack = next(tm, "board")
    assert((admBack \ "rows").as[Seq[JsValue]].map(r => (r \ "team").as[Int]) == Seq(1, 2, 3, 4))
    assert((tmBack \ "rows").as[Seq[JsValue]].map(r => (r \ "team").as[Int]) == Seq(1, 2, 3))
    assert(fRun.loads.get == 1)
    fRun.stop()

    // Pre-start round: Hidden -> Bottom pushes teamsOnly (no problem columns) to JoinTeam, nothing to JoinAdmin
    val fPre = new Fixture(t0.minusMinutes(5), overrideData = Map(1 -> ContestData(problems, ts, subs)))
    val preAdm = fPre.subscribe(JoinAdmin(1))
    val preTm = fPre.subscribe(JoinTeam(1))
    next(preAdm, "board")
    assert((next(preTm, "board") \ "rows").as[Seq[JsValue]].map(r => (r \ "team").as[Int]) == Seq(1, 2, 3))

    fPre.actor ! ContestChanged(contest().copy(disqualifiedDisplay = DisqualifiedDisplay.Bottom))
    val preTmUp = next(preTm, "board")
    assert((preTmUp \ "problems").as[Seq[JsValue]].isEmpty)
    assert((preTmUp \ "rows").as[Seq[JsValue]].map(r => (r \ "team").as[Int]) == Seq(1, 2, 3, 4))
    preAdm.expectNoMessage(200.millis)

    // Simultaneous start + mode change pushes one full board with the new mode to JoinTeam
    fPre.actor ! ContestChanged(contest().copy(startTime = t0.minusMinutes(10), disqualifiedDisplay = DisqualifiedDisplay.InPlace))
    val startedInPlace = next(preTm, "board")
    assert((startedInPlace \ "problems").as[Seq[JsValue]].map(p => (p \ "id").as[String]) == problemIds)
    assert((startedInPlace \ "rows").as[Seq[JsValue]].map(r => (r \ "team").as[Int]) == Seq(4, 1, 2, 3))
    val admStartedInPlace = next(preAdm, "board")
    assert(admStartedInPlace == startedInPlace)
    preTm.expectNoMessage(200.millis)
    assert(fPre.loads.get == 1)
    fPre.stop()
  }
}
