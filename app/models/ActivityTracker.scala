package models

import java.util.concurrent.ConcurrentHashMap
import java.util.{Locale, UUID}

import akka.actor.{Actor, ActorLogging, ActorRef, ActorSystem, Props, Timers}
import com.github.tminglei.slickpg.InetString
import com.mohiva.play.silhouette.api.AuthenticatedEvent
import org.stingray.contester.dbmodel.MyPostgresProfile.api._
import org.stingray.contester.dbmodel.SlickModel
import play.api.Logging
import play.api.mvc.RequestHeader
import slick.basic.DatabaseConfig
import slick.jdbc.JdbcProfile

import scala.collection.JavaConverters._
import scala.concurrent.duration._
import scala.concurrent.{ExecutionContext, Future}
import scala.util.Try
import scala.util.control.NonFatal

/** Immutable snapshot of telemetry fields extracted synchronously on the request thread. */
case class RequestSnapshot(
  ip: Option[InetString],
  deviceId: Option[UUID],
  userAgent: String,
  isSse: Boolean
)

object RequestSnapshot {
  val MaxUaLength = 512

  def truncateUa(raw: String): String =
    if (raw == null) "" else raw.trim.take(MaxUaLength)

  def from(req: RequestHeader): RequestSnapshot = RequestSnapshot(
    ip = utils.ClientAddr.parseInet(req.remoteAddress),
    deviceId = utils.DeviceId.fromRequest(req),
    userAgent = truncateUa(req.headers.get("User-Agent").getOrElse("")),
    isSse = req.path == "/monitor/events" || req.path.startsWith("/feed/")
  )
}

private[models] case class TrackState(
  lastIp: Option[String],
  lastDeviceId: Option[UUID],
  lastTouchMs: Long,
  lastSseLogMs: Long,
  lastNetProbeMs: Long = 0L,
  lastNetReachable: Option[List[String]] = None
)

object ActivityTrackerActor {
  private[models] case object EvictExpired

  def props(tracker: ActivityTracker): Props = Props(new ActivityTrackerActor(tracker))
}

/** Single-threaded listener on Silhouette's EventBus for authenticated contestant requests. */
class ActivityTrackerActor(tracker: ActivityTracker) extends Actor with Timers with ActorLogging {
  import ActivityTrackerActor._

  override def preStart(): Unit = {
    super.preStart()
    timers.startTimerWithFixedDelay(EvictExpired, EvictExpired, 15.minutes)
  }

  override def receive: Receive = {
    case AuthenticatedEvent(team: LoggedInTeam, req) if req.path != "/logout" =>
      val snap = RequestSnapshot.from(req)
      tracker.trackAuthenticated(team, snap)
    case _: AuthenticatedEvent[_] =>
      ()
    case EvictExpired =>
      tracker.evictExpired()
  }
}

/**
 * Fail-open async telemetry writer for `participant_sessions`, `participant_events`, and `submit_telemetry`.
 * Every DB write runs asynchronously and recovers all NonFatal failures so user requests are never blocked or failed.
 */
class ActivityTracker(dbConfig: DatabaseConfig[JdbcProfile], system: ActorSystem, qfMetrics: metrics.QfMetrics = metrics.QfMetrics.noop)(implicit ec: ExecutionContext) extends Logging {
  private val db = dbConfig.db

  private val cache = new ConcurrentHashMap[UUID, TrackState]()
  private val cacheLock = new AnyRef
  private val sessionChains = new ConcurrentHashMap[UUID, Future[Unit]]()

  protected def currentTimeMillis(): Long = System.currentTimeMillis()
  protected def maxCacheSize: Int = 50000
  protected def evictAfterMs: Long = 24L * 3600L * 1000L
  protected def throttleMs: Long = 60000L

  lazy val actor: ActorRef = system.actorOf(ActivityTrackerActor.props(this))

  def currentCacheSize: Int = cache.size()

  def sessionChainCount: Int = sessionChains.size()

  private[models] def cacheSize: Int = cache.size()

  private[models] def getCached(sid: UUID): Option[TrackState] = Option(cache.get(sid))

  private[models] def evictExpired(nowMs: Long = currentTimeMillis()): Int = cacheLock.synchronized {
    evictExpiredLocked(nowMs)
  }

  private def evictExpiredLocked(nowMs: Long): Int = {
    var removed = 0
    val it = cache.entrySet().iterator()
    while (it.hasNext) {
      val entry = it.next()
      if (nowMs - entry.getValue.lastTouchMs > evictAfterMs) {
        it.remove()
        removed += 1
      }
    }
    if (removed > 0) qfMetrics.recordActivityEviction("ttl", removed)
    removed
  }

  private def ensureCapacityLocked(sid: UUID, nowMs: Long): Unit = {
    if (!cache.containsKey(sid) && cache.size() >= maxCacheSize) {
      evictExpiredLocked(nowMs)
      if (cache.size() >= maxCacheSize) {
        val dropCount = math.max(1, (cache.size() - maxCacheSize) + math.max(1, maxCacheSize / 10))
        val oldest = cache.entrySet().asScala.toVector
          .sortBy(_.getValue.lastTouchMs)
          .take(dropCount)
        oldest.foreach(e => cache.remove(e.getKey))
        qfMetrics.recordActivityEviction("capacity", oldest.size)
      }
    }
  }

  private def runSafe(f: => Future[Unit]): Future[Unit] =
    Future.fromTry(Try(f)).flatten.recover {
      case NonFatal(e) =>
        qfMetrics.recordActivityWriteFailure()
        logger.warn("telemetry write failed", e)
    }

  private def chainSession(sid: UUID)(op: => Future[Unit]): Future[Unit] = {
    val next = sessionChains.synchronized {
      val prev = Option(sessionChains.get(sid)).getOrElse(Future.successful(()))
      val cur = prev.flatMap(_ => runSafe(op))
      sessionChains.put(sid, cur)
      cur
    }
    next.onComplete { _ =>
      sessionChains.synchronized {
        if (sessionChains.get(sid) eq next) sessionChains.remove(sid)
      }
    }
    next
  }

  private def runForSession(sidOpt: Option[UUID])(op: => Future[Unit]): Future[Unit] =
    sidOpt match {
      case Some(sid) => chainSession(sid)(op)
      case None => runSafe(op)
    }

  private def insertSessionSql(sid: UUID, team: LoggedInTeam, snap: RequestSnapshot, onConflictUpdateTouch: Boolean): DBIO[Int] = {
    val sidStr = sid.toString
    val didStr = snap.deviceId.map(_.toString)
    val ipStr = snap.ip.map(_.value)
    val seasonId = team.contest.seasonId
    val roundId = team.contest.id
    val participantId = team.team.id
    if (onConflictUpdateTouch) {
      sqlu"""insert into participant_sessions
               (session_id, season_id, round_id, participant_id, device_id, last_device_id, initial_remote_addr, last_remote_addr, user_agent)
             values ($sidStr::uuid, $seasonId, $roundId, $participantId, $didStr::uuid, $didStr::uuid, $ipStr::inet, $ipStr::inet, ${snap.userAgent})
             on conflict (session_id) do update set last_seen_at = now()"""
    } else {
      sqlu"""insert into participant_sessions
               (session_id, season_id, round_id, participant_id, device_id, last_device_id, initial_remote_addr, last_remote_addr, user_agent)
             values ($sidStr::uuid, $seasonId, $roundId, $participantId, $didStr::uuid, $didStr::uuid, $ipStr::inet, $ipStr::inet, ${snap.userAgent})
             on conflict (session_id) do nothing"""
    }
  }

  private def touchSessionSql(sid: UUID): DBIO[Int] = {
    val sidStr = sid.toString
    sqlu"update participant_sessions set last_seen_at = now() where session_id = $sidStr::uuid"
  }

  private def insertEvent(
    seasonId: Int,
    roundId: Option[Int],
    participantId: Option[Int],
    loginInput: String,
    eventType: String,
    snap: RequestSnapshot,
    sessionId: Option[UUID],
    refId: Option[Long]
  ): DBIO[Int] =
    SlickModel.participantEvents.map(e => (
      e.seasonId, e.roundId, e.participantId, e.loginInput, e.eventType,
      e.remoteAddr, e.deviceId, e.sessionId, e.userAgent, e.refId
    )) += ((
      seasonId, roundId, participantId, loginInput, eventType,
      snap.ip, snap.deviceId, sessionId, snap.userAgent, refId
    ))

  private def teamEvent(team: LoggedInTeam, eventType: String, snap: RequestSnapshot, refId: Option[Long] = None): DBIO[Int] =
    insertEvent(team.contest.seasonId, Some(team.contest.id), Some(team.team.id), "", eventType, snap, team.sessionId, refId)

  private[models] def trackAuthenticated(team: LoggedInTeam, snap: RequestSnapshot): Future[Unit] =
    team.sessionId match {
      case None => Future.successful(())
      case Some(sid) =>
        val nowMs = currentTimeMillis()
        val ipStr = snap.ip.map(_.value)

        val dbActionOpt: Option[DBIO[Unit]] = cacheLock.synchronized {
          Option(cache.get(sid)) match {
            case None =>
              ensureCapacityLocked(sid, nowMs)
              val sseMs = if (snap.isSse) nowMs else 0L
              cache.put(sid, TrackState(ipStr, snap.deviceId, nowMs, sseMs))
              val actions = Vector.newBuilder[DBIO[Any]]
              actions += insertSessionSql(sid, team, snap, onConflictUpdateTouch = true)
              if (snap.isSse) actions += teamEvent(team, "sse_connect", snap)
              Some(DBIO.seq(actions.result(): _*))

            case Some(state) =>
              val ipChanged = ipStr.exists(cur => state.lastIp.exists(_ != cur))
              val didChanged = snap.deviceId.exists(cur => state.lastDeviceId.exists(_ != cur))
              val sseDue = snap.isSse && (nowMs - state.lastSseLogMs >= throttleMs)
              val touchDue = nowMs - state.lastTouchMs >= throttleMs

              val nextIp = ipStr.orElse(state.lastIp)
              val nextDid = snap.deviceId.orElse(state.lastDeviceId)

              if (!ipChanged && !didChanged && !sseDue && !touchDue) {
                if (nextIp != state.lastIp || nextDid != state.lastDeviceId) {
                  cache.put(sid, state.copy(lastIp = nextIp, lastDeviceId = nextDid))
                }
                None
              } else {
                val nextSseMs = if (sseDue) nowMs else state.lastSseLogMs
                cache.put(sid, state.copy(lastIp = nextIp, lastDeviceId = nextDid, lastTouchMs = nowMs, lastSseLogMs = nextSseMs))

                val actions = Vector.newBuilder[DBIO[Any]]
                val sidStr = sid.toString
                if (ipChanged) {
                  qfMetrics.recordActivityAnomaly("ip_change")
                  val newIp = ipStr
                  actions += sqlu"""update participant_sessions
                                      set last_remote_addr = $newIp::inet,
                                          ip_change_count = ip_change_count + 1,
                                          last_seen_at = now()
                                    where session_id = $sidStr::uuid"""
                  actions += teamEvent(team, "session_ip_change", snap)
                }
                if (didChanged) {
                  qfMetrics.recordActivityAnomaly("device_change")
                  val newDid = snap.deviceId.map(_.toString)
                  actions += sqlu"""update participant_sessions
                                      set last_device_id = $newDid::uuid,
                                          device_change_count = device_change_count + 1,
                                          last_seen_at = now()
                                    where session_id = $sidStr::uuid"""
                  actions += teamEvent(team, "session_device_change", snap)
                }
                if (sseDue) {
                  actions += teamEvent(team, "sse_connect", snap)
                  if (!ipChanged && !didChanged) actions += touchSessionSql(sid)
                } else if (!ipChanged && !didChanged && touchDue) {
                  actions += touchSessionSql(sid)
                }
                Some(DBIO.seq(actions.result(): _*))
              }
          }
        }

        dbActionOpt match {
          case None => Future.successful(())
          case Some(action) => chainSession(sid)(db.run(action))
        }
    }

  private def prepareTouchForAction(team: LoggedInTeam, snap: RequestSnapshot): Option[DBIO[Int]] =
    team.sessionId.map { sid =>
      val nowMs = currentTimeMillis()
      val ipStr = snap.ip.map(_.value)
      cacheLock.synchronized {
        Option(cache.get(sid)) match {
          case None =>
            ensureCapacityLocked(sid, nowMs)
            cache.put(sid, TrackState(ipStr, snap.deviceId, nowMs, 0L))
            insertSessionSql(sid, team, snap, onConflictUpdateTouch = true)
          case Some(state) =>
            cache.put(sid, state.copy(
              lastIp = state.lastIp.orElse(ipStr),
              lastDeviceId = state.lastDeviceId.orElse(snap.deviceId),
              lastTouchMs = nowMs
            ))
            touchSessionSql(sid)
        }
      }
    }

  def recordLoginOk(team: LoggedInTeam)(implicit req: RequestHeader): Future[Unit] = {
    val snap = RequestSnapshot.from(req)
    val nowMs = currentTimeMillis()
    val sessionInsert = team.sessionId.map { sid =>
      cacheLock.synchronized {
        ensureCapacityLocked(sid, nowMs)
        cache.put(sid, TrackState(snap.ip.map(_.value), snap.deviceId, nowMs, 0L))
      }
      insertSessionSql(sid, team, snap, onConflictUpdateTouch = false)
    }
    val action = sessionInsert match {
      case Some(ins) => DBIO.seq(ins, teamEvent(team, "login_ok", snap))
      case None => teamEvent(team, "login_ok", snap).map(_ => ())
    }
    runForSession(team.sessionId)(db.run(action))
  }

  def recordLoginFailed(rawLogin: String)(implicit req: RequestHeader): Future[Unit] = {
    val snap = RequestSnapshot.from(req)
    val raw = if (rawLogin == null) "" else rawLogin.trim
    val loginInput = raw.take(64)
    val normalized = raw.toLowerCase(Locale.ROOT)
    val action: DBIO[Unit] =
      SlickModel.seasons.filter(_.isCurrent).map(_.id).take(1).result.headOption.flatMap {
        case None => DBIO.successful(())
        case Some(seasonId) =>
          val credMatch: DBIO[(Option[Int], Option[Int])] =
            if (normalized.isEmpty) DBIO.successful((None, None))
            else {
              val q = for {
                rc <- SlickModel.roundCredentials if rc.isActive && rc.login.trim.toLowerCase === normalized
                p <- SlickModel.participants if p.id === rc.participantId && !p.isDeleted
                r <- SlickModel.contestRounds if r.id === rc.roundId && r.seasonId === seasonId
              } yield (rc.roundId, rc.participantId)
              q.take(2).result.map {
                case Seq((rid, pid)) => (Some(rid), Some(pid))
                case _ => (None, None)
              }
            }
          credMatch.flatMap { case (roundOpt, participantOpt) =>
            insertEvent(seasonId, roundOpt, participantOpt, loginInput, "login_failed", snap, None, None).map(_ => ())
          }
      }
    runSafe(db.run(action))
  }

  def recordLogout(team: LoggedInTeam)(implicit req: RequestHeader): Future[Unit] = {
    val snap = RequestSnapshot.from(req)
    val endSession = team.sessionId.map { sid =>
      cacheLock.synchronized {
        cache.remove(sid)
      }
      val sidStr = sid.toString
      sqlu"update participant_sessions set ended_at = now(), last_seen_at = now() where session_id = $sidStr::uuid"
    }
    val action = endSession match {
      case Some(upd) => DBIO.seq(upd, teamEvent(team, "logout", snap))
      case None => teamEvent(team, "logout", snap).map(_ => ())
    }
    runForSession(team.sessionId)(db.run(action))
  }

  def recordSubmit(team: LoggedInTeam, submitId: Long, submitMethod: String, uploadFilename: String)(implicit req: RequestHeader): Future[Unit] = {
    val snap = RequestSnapshot.from(req)
    val method = if (submitMethod == "file") "file" else "inline"
    val filename = if (method == "file") utils.UserAgentSummary.sanitizeFilename(uploadFilename) else ""
    val telInsert = SlickModel.submitTelemetry.map(t => (
      t.submitId, t.deviceId, t.sessionId, t.userAgent, t.submitMethod, t.uploadFilename
    )) += ((submitId, snap.deviceId, team.sessionId, snap.userAgent, method, filename))
    val evInsert = teamEvent(team, "submit", snap, Some(submitId))
    val touchOpt = prepareTouchForAction(team, snap)
    val actions = Seq(telInsert, evInsert) ++ touchOpt.toSeq
    runForSession(team.sessionId)(db.run(DBIO.seq(actions: _*)))
  }

  def recordCustomTest(team: LoggedInTeam, evalId: Long)(implicit req: RequestHeader): Future[Unit] = {
    val snap = RequestSnapshot.from(req)
    val evInsert = teamEvent(team, "custom_test", snap, Some(evalId))
    val touchOpt = prepareTouchForAction(team, snap)
    val actions = Seq(evInsert) ++ touchOpt.toSeq
    runForSession(team.sessionId)(db.run(DBIO.seq(actions: _*)))
  }

  def recordClarification(team: LoggedInTeam, clrId: Long)(implicit req: RequestHeader): Future[Unit] = {
    val snap = RequestSnapshot.from(req)
    val evInsert = teamEvent(team, "clarification", snap, Some(clrId))
    val touchOpt = prepareTouchForAction(team, snap)
    val actions = Seq(evInsert) ++ touchOpt.toSeq
    runForSession(team.sessionId)(db.run(DBIO.seq(actions: _*)))
  }

  def recordNetProbe(
    team: LoggedInTeam,
    trigger: String,
    refSubmitId: Option[Long],
    reachable: List[String],
    blocked: List[String],
    durationMs: Int
  )(implicit req: RequestHeader): Future[Unit] = {
    val snap = RequestSnapshot.from(req)
    val nowMs = currentTimeMillis()
    val ipStr = snap.ip.map(_.value)
    val (allowed, sessionInsertOpt) = team.sessionId match {
      case None => (true, None)
      case Some(sid) =>
        cacheLock.synchronized {
          Option(cache.get(sid)) match {
            case None =>
              ensureCapacityLocked(sid, nowMs)
              cache.put(sid, TrackState(ipStr, snap.deviceId, nowMs, 0L, nowMs, Some(reachable)))
              (true, Some(insertSessionSql(sid, team, snap, onConflictUpdateTouch = true)))
            case Some(state) =>
              val isPriority = trigger == "post_submit" || state.lastNetReachable != Some(reachable)
              val minGap = if (isPriority) 2000L else 30000L
              if (state.lastNetReachable.isDefined && nowMs - state.lastNetProbeMs < minGap) {
                (false, None)
              } else {
                cache.put(sid, state.copy(
                  lastIp = state.lastIp.orElse(ipStr),
                  lastDeviceId = state.lastDeviceId.orElse(snap.deviceId),
                  lastTouchMs = nowMs,
                  lastNetProbeMs = nowMs,
                  lastNetReachable = Some(reachable)
                ))
                (true, None)
              }
          }
        }
    }
    if (!allowed) {
      Future.successful(())
    } else {
      runForSession(team.sessionId) {
        val verifiedRefAction: DBIO[Option[Long]] = refSubmitId match {
          case None => DBIO.successful(None)
          case Some(sid) =>
            SlickModel.submits
              .filter(s => s.id === sid && s.contest === team.contest.id && s.team === team.team.id)
              .map(_.id)
              .take(1)
              .result
              .headOption
        }
        val probeInsertAction: DBIO[Int] = verifiedRefAction.flatMap { verifiedRef =>
          SlickModel.participantNetProbes.map(p => (
            p.seasonId, p.roundId, p.participantId, p.sessionId, p.deviceId, p.remoteAddr,
            p.trigger, p.refSubmitId, p.reachableTargets, p.blockedTargets, p.durationMs
          )) += ((
            team.contest.seasonId, team.contest.id, team.team.id, team.sessionId, snap.deviceId, snap.ip,
            trigger, verifiedRef, reachable, blocked, durationMs
          ))
        }
        val action: DBIO[Unit] = sessionInsertOpt match {
          case Some(ins) => DBIO.seq(ins, probeInsertAction)
          case None => probeInsertAction.map(_ => ())
        }
        db.run(action).map { _ =>
          qfMetrics.recordNetProbe(reachable.nonEmpty)
        }
      }
    }
  }
}
