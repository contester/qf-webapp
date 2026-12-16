package models

import java.time.{Instant, ZoneId}
import java.time.format.DateTimeFormatter
import java.util.Properties
import java.util.concurrent.atomic.AtomicReference

import akka.actor.{Cancellable, Scheduler}
import org.postgresql.PGProperty
import play.api.Logging
import slick.jdbc.JdbcBackend

import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.concurrent.duration._
import scala.util.Try
import scala.util.control.NonFatal

case class LocalDbIdentity(database: String, serverAddr: Option[String], fromServer: Boolean)

object LocalDbIdentity {
  import org.stingray.contester.dbmodel.MyPostgresProfile.api._

  def fromJdbcUrl(url: String, user: Option[String]): Option[LocalDbIdentity] = {
    if (url == null || url.trim.isEmpty) None
    else {
      val defaults = new Properties()
      user.map(_.trim).filter(_.nonEmpty).foreach(u => defaults.setProperty("user", u))
      Try(Option(org.postgresql.Driver.parseURL(url.trim, defaults))).toOption.flatten.flatMap { props =>
        Option(PGProperty.PG_DBNAME.getOrDefault(props)).map(_.trim).filter(_.nonEmpty).map { dbName =>
          val hostOpt = Option(PGProperty.PG_HOST.getOrDefault(props)).map(_.trim).filter(h => h.nonEmpty && !h.contains(','))
          val portOpt = Option(PGProperty.PG_PORT.getOrDefault(props)).map(_.trim).flatMap(p => Try(p.toInt).toOption).filter(_ > 0)
          val addr = for {
            h <- hostOpt
            p <- portOpt
          } yield s"$h:$p"
          LocalDbIdentity(dbName, addr, fromServer = false)
        }
      }
    }
  }

  def query(db: JdbcBackend#DatabaseDef)(implicit ec: ExecutionContext): Future[LocalDbIdentity] =
    db.run(sql"SELECT current_database(), COALESCE(host(inet_server_addr()), ''), COALESCE(inet_server_port(), 0)".as[(String, String, Int)].head)
      .map { case (dbName, host, port) =>
        val cleanHost = Option(host).map(_.trim).getOrElse("")
        val addr = if (cleanHost.nonEmpty && port > 0) Some(s"$cleanHost:$port") else None
        LocalDbIdentity(dbName, addr, fromServer = true)
      }
}

case class BridgeHealthSnapshot(
  configured: Boolean,
  bridgeUrl: Option[String],
  checkedAt: Option[Instant],
  durationSeconds: Option[Double],
  localDb: Option[LocalDbIdentity],
  ping: Option[BridgePingResult]
) {
  def dbMatch: Option[Boolean] = (ping, localDb) match {
    case (Some(BridgePingOk(r, _)), Some(ldb)) =>
      val dbSame = r.database == ldb.database
      val serverSame =
        if (!ldb.fromServer) true
        else (r.databaseServer.map(_.trim).filter(_.nonEmpty), ldb.serverAddr.map(_.trim).filter(_.nonEmpty)) match {
          case (Some(rs), Some(ls)) => rs == ls
          case _ => true
        }
      Some(dbSame && serverSame)
    case _ => None
  }

  def up: Boolean = ping match {
    case Some(_: BridgePingOk) => dbMatch.contains(true)
    case _ => false
  }

  def storageUp: Option[Boolean] = ping.collect {
    case BridgePingOk(r, _) => r.storage.ok
  }

  def directorConnected: Option[Boolean] = ping.collect {
    case BridgePingOk(r, _) => r.directorConnected
  }

  def pgListenConnected: Option[Boolean] = ping.collect {
    case BridgePingOk(r, _) => r.pgListenConnected
  }
}

object BridgeHealthMonitor {
  private val TimestampFormatter: DateTimeFormatter =
    DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss").withZone(ZoneId.systemDefault())

  def formatTimestamp(ts: Instant): String = TimestampFormatter.format(ts)

  def formatLocalDb(ldb: LocalDbIdentity): String =
    ldb.serverAddr match {
      case Some(addr) if addr.nonEmpty => s"${ldb.database} ($addr)"
      case _ => ldb.database
    }

  def formatBridgeDb(resp: BridgePingResponse): String =
    resp.databaseServer.map(_.trim).filter(_.nonEmpty) match {
      case Some(addr) => s"${resp.database} ($addr)"
      case None => resp.database
    }
}

class BridgeHealthMonitor(
  outputs: BridgeOutputs,
  resolveLocalDb: () => Future[Option[LocalDbIdentity]],
  scheduler: Scheduler,
  interval: FiniteDuration = 60.seconds,
  initialDelay: FiniteDuration = 1.second
)(implicit ec: ExecutionContext) extends Logging {

  private val current = new AtomicReference[BridgeHealthSnapshot](
    BridgeHealthSnapshot(
      configured = outputs.config.isDefined,
      bridgeUrl = outputs.config.map(_.baseUrl),
      checkedAt = None,
      durationSeconds = None,
      localDb = None,
      ping = None
    )
  )

  private val lock = new AnyRef
  private var inFlight: Option[Future[BridgeHealthSnapshot]] = None
  private var scheduled: Option[Cancellable] = None
  @volatile private var stopped = false
  @volatile private var cachedServerLocalDb: Option[LocalDbIdentity] = None

  def snapshot(): BridgeHealthSnapshot = current.get()

  def start(): Unit = lock.synchronized {
    if (!stopped && scheduled.isEmpty) {
      scheduled = Some(scheduler.scheduleWithFixedDelay(initialDelay, interval)(new Runnable {
        override def run(): Unit = {
          if (!stopped) {
            val _ = probeNow(refreshBridge = false)
          }
        }
      }))
    }
  }

  def stop(): Unit = lock.synchronized {
    stopped = true
    scheduled.foreach(_.cancel())
    scheduled = None
  }

  def probeNow(refreshBridge: Boolean = true): Future[BridgeHealthSnapshot] = {
    val (promiseOpt, shared) = lock.synchronized {
      inFlight match {
        case Some(f) => (None, f)
        case None =>
          val p = Promise[BridgeHealthSnapshot]()
          inFlight = Some(p.future)
          (Some(p), p.future)
      }
    }
    promiseOpt.foreach { p =>
      val runF = try executeProbe(refreshBridge) catch {
        case NonFatal(e) => Future.failed(e)
      }
      runF.onComplete { res =>
        lock.synchronized {
          inFlight = None
        }
        p.complete(res)
      }
    }
    shared
  }

  private def resolveCachedLocalDb(): Future[Option[LocalDbIdentity]] =
    cachedServerLocalDb match {
      case some @ Some(_) => Future.successful(some)
      case None =>
        Future.fromTry(Try(resolveLocalDb())).flatten.map { res =>
          res.filter(_.fromServer).foreach(id => cachedServerLocalDb = Some(id))
          res
        }.recover { case NonFatal(e) =>
          logger.warn("failed to resolve local DB identity", e)
          None
        }
    }

  private def executeProbe(refreshBridge: Boolean): Future[BridgeHealthSnapshot] = {
    val pingF: Future[BridgePingResult] =
      Future.fromTry(Try(outputs.ping(refreshBridge))).flatten.recover {
        case NonFatal(e) =>
          val msg = Option(e.getMessage).map(_.trim).filter(_.nonEmpty).getOrElse(e.getClass.getSimpleName)
          BridgePingTransportError(msg, 0.0)
      }
    val localDbF = resolveCachedLocalDb()
    pingF.zip(localDbF).map { case (pingRes, localDb) =>
      val (checkedAt, durationSeconds) = pingRes match {
        case BridgePingUnconfigured => (None, None)
        case BridgePingOk(_, ms) => (Some(Instant.now()), Some(ms / 1000.0))
        case BridgePingHttpError(_, _, ms) => (Some(Instant.now()), Some(ms / 1000.0))
        case BridgePingTransportError(_, ms) => (Some(Instant.now()), Some(ms / 1000.0))
      }
      val next = BridgeHealthSnapshot(
        configured = outputs.config.isDefined,
        bridgeUrl = outputs.config.map(_.baseUrl),
        checkedAt = checkedAt,
        durationSeconds = durationSeconds,
        localDb = localDb,
        ping = Some(pingRes)
      )
      val prev = lock.synchronized {
        val old = current.getAndSet(next)
        logTransition(old, next)
        old
      }
      val _ = prev
      next
    }
  }

  private def stateKey(s: BridgeHealthSnapshot): Option[(Boolean, String)] =
    if (!s.configured) None
    else s.ping match {
      case None | Some(BridgePingUnconfigured) => None
      case Some(BridgePingHttpError(status, _, _)) => Some((false, s"http:$status"))
      case Some(_: BridgePingTransportError) => Some((false, "transport"))
      case Some(BridgePingOk(r, _)) =>
        if (s.dbMatch.contains(false)) {
          Some((false, s"db_mismatch:${r.database}:${r.databaseServer.getOrElse("")}"))
        } else if (s.dbMatch.isEmpty) {
          Some((false, "local_db_unknown"))
        } else if (!r.ok || !r.storage.ok) {
          Some((false, s"degraded:${r.ok}:${r.storage.ok}:${r.storage.errorKind.getOrElse("")}"))
        } else {
          Some((true, "ok"))
        }
    }

  private def logTransition(prev: BridgeHealthSnapshot, next: BridgeHealthSnapshot): Unit = {
    val prevKey = stateKey(prev)
    val nextKey = stateKey(next)
    if (nextKey != prevKey) {
      val url = next.bridgeUrl.getOrElse("<unconfigured>")
      (prevKey, nextKey) match {
        case (_, None) => ()
        case (Some((false, _)), Some((true, _))) =>
          next.ping.collect { case BridgePingOk(r, _) =>
            logger.info(s"bridge health check recovered: url=$url frontend=${r.frontendId} db=${BridgeHealthMonitor.formatBridgeDb(r)}")
          }
        case (None, Some((true, _))) =>
          next.ping.collect { case BridgePingOk(r, _) =>
            logger.info(s"bridge health check ok: url=$url frontend=${r.frontendId} db=${BridgeHealthMonitor.formatBridgeDb(r)}")
          }
        case (_, Some((false, _))) =>
          next.ping match {
            case Some(BridgePingHttpError(status, detail, _)) =>
              logger.warn(s"bridge health check failed: url=$url status=$status detail=$detail")
            case Some(BridgePingTransportError(msg, _)) =>
              logger.warn(s"bridge health check failed: url=$url error=$msg")
            case Some(BridgePingOk(r, _)) if next.dbMatch.contains(false) =>
              val localDesc = next.localDb.map(BridgeHealthMonitor.formatLocalDb).getOrElse("<unknown>")
              logger.warn(s"bridge database mismatch detected: url=$url localDb=$localDesc bridgeDb=${BridgeHealthMonitor.formatBridgeDb(r)}")
            case Some(BridgePingOk(r, _)) if next.dbMatch.isEmpty =>
              logger.warn(s"bridge health check could not verify database match (local DB unknown): url=$url bridgeDb=${BridgeHealthMonitor.formatBridgeDb(r)}")
            case Some(BridgePingOk(r, _)) =>
              logger.warn(s"bridge health check degraded: url=$url ok=${r.ok} storageOk=${r.storage.ok} errorKind=${r.storage.errorKind.getOrElse("")} error=${r.storage.error.getOrElse("")}")
            case _ => ()
          }
        case _ => ()
      }
    }
  }
}
