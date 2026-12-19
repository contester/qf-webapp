package models

import org.joda.time.DateTime
import org.stingray.contester.dbmodel.{Memory, SlickModel, TimeMs}
import slick.jdbc.JdbcBackend

import scala.concurrent.{ExecutionContext, Future}

/** Lightweight origin & telemetry metadata for a submit (from `submits.remote_addr` + `submit_telemetry`). */
case class AdminSubmitMeta(
  remoteAddr: Option[String],
  osBrowser: String,
  deviceShort: Option[String],
  sessionShort: Option[String],
  submitMethod: Option[String],
  uploadFilename: Option[String],
  netStatus: Option[String] = None,
  netReachableTargets: Seq[String] = Nil,
  netProbeDeltaSec: Option[Long] = None
) {
  def methodLabel(implicit messages: play.api.i18n.Messages): Option[String] =
    submitMethod.map {
      case "file" => uploadFilename.filter(_.nonEmpty).map(fn => messages("admin.submit.method.fileNamed", fn)).getOrElse(messages("admin.submit.method.file"))
      case "inline" => messages("admin.submit.method.inline")
      case other => other
    }
}

/** One row of the admin status page. No per-test details: those are only needed on the submit page. */
case class AdminSubmitRow(submit: Submit, result: SubmitResult, stats: SubmitStats, runs: Int,
                          meta: Option[AdminSubmitMeta] = None)

/**
 * A page of the admin status page, newest first. `older`/`newer` are the id cursors to pass as
 * `before`/`after` to get the neighbouring pages (None when there is no such page).
 */
case class AdminSubmitPage(rows: Seq[AdminSubmitRow], older: Option[Long], newer: Option[Long])

/** What the results of one testing add up to, computed in the database without reading the blobs. */
case class RunAggregate(testingId: Long, lastTest: Int, lastCode: Int, allOk: Boolean, stats: SubmitStats)

/** One testing of a submit, for the run history on the submit page. */
case class RunSummary(testingId: Long, started: DateTime, finished: Option[DateTime], problemURL: String,
                      verdict: String, success: Boolean, stats: SubmitStats, current: Boolean)

/**
 * What rejudging a problem to a given problem URL (with revision) would do.
 * @param outdated finished submits whose last testing used another URL, with that URL
 * @param inProgress submits that would qualify but are still being tested (left alone)
 * @param current submits whose last testing already used the URL
 */
case class RejudgePlan(outdated: Seq[(Long, String)], inProgress: Int, current: Int)

/**
 * How a problem's submits stand against what the contest definition says the problem is now.
 * @param latestURL the problem's URL in the contest definition with the newest cached revision;
 *                  None while the director has no revision of it cached
 * @param atLatest submits whose last testing used exactly that URL (same problem, same revision)
 * @param outdated finished submits tested against anything else: an older revision, or another problem
 * @param inProgress submits at anything else that are being tested right now
 * @param others what the outdated and in-progress submits were tested against, with counts
 * @param total all submits of the problem, tested or not
 */
case class ProblemRevisionStatus(problem: String, latestURL: Option[String], atLatest: Int, outdated: Int, inProgress: Int,
                                 others: Seq[(String, Int)], total: Int)

object AdminSubmits {
  import org.stingray.contester.dbmodel.MyPostgresProfile.api._
  import org.stingray.contester.dbmodel.SlickModel.UpliftedSubmit

  val PageSize = 100

  /** The same join as SlickModel.submits0, but unsorted so that callers choose the order. */
  private def submitsQuery = SlickModel.submitsUnsorted

  /**
   * Per-testing aggregates over `results` without touching tester_output/tester_error.
   * Stats ignore test 0 (compilation), like Submits.getTestingStats.
   */
  def aggregates(testingIds: Seq[Long])(implicit ec: ExecutionContext): DBIO[Map[Long, RunAggregate]] =
    if (testingIds.isEmpty) DBIO.successful(Map.empty)
    else {
      val ids = testingIds.distinct.mkString(",") // Longs, nothing to escape
      sql"""select testing_id, max(test_no)::int, (array_agg(result_code order by test_no desc))[1]::int,
                   bool_and(case when test_no = 0 then result_code = 1 else result_code = 10 end),
                   coalesce(max(time_ms) filter (where test_no <> 0), 0),
                   coalesce(max(memory_bytes) filter (where test_no <> 0), 0),
                   coalesce(bool_or(result_code = 11) filter (where test_no <> 0), false)
              from results where testing_id in (#$ids) group by testing_id"""
        .as[(Long, Int, Int, Boolean, Long, Long, Boolean)]
        .map(_.map { case (tid, lastTest, lastCode, allOk, time, mem, tle) =>
          tid -> RunAggregate(tid, lastTest, lastCode, allOk, SubmitStats(TimeMs(time), Memory(mem), tle))
        }.toMap)
    }

  private def runCounts(submitIds: Seq[Long])(implicit ec: ExecutionContext): DBIO[Map[Long, Int]] =
    if (submitIds.isEmpty) DBIO.successful(Map.empty)
    else {
      val ids = submitIds.mkString(",")
      sql"select submit_id, count(*)::int from testings where submit_id in (#$ids) group by submit_id"
        .as[(Long, Int)].map(_.toMap)
    }

  private def shortTag(uuid: Option[String]): Option[String] =
    uuid.map(_.trim).filter(_.nonEmpty).map(_.take(8))

  private[models] def toSubmitMeta(
    remoteAddr: Option[String],
    userAgent: String,
    deviceId: Option[String],
    sessionId: Option[String],
    submitMethod: Option[String],
    uploadFilename: Option[String]
  ): Option[AdminSubmitMeta] = {
    val ip = remoteAddr.map(_.trim).filter(_.nonEmpty)
    val ua = Option(userAgent).getOrElse("").trim
    val dev = shortTag(deviceId)
    val sess = shortTag(sessionId)
    val method = submitMethod.map(_.trim).filter(_.nonEmpty)
    val filename = uploadFilename.map(_.trim).filter(_.nonEmpty)
    if (ip.isEmpty && ua.isEmpty && dev.isEmpty && sess.isEmpty && method.isEmpty && filename.isEmpty) None
    else Some(AdminSubmitMeta(ip, utils.UserAgentSummary.summarize(ua), dev, sess, method, filename))
  }

  private def metas(submitIds: Seq[Long])(implicit ec: ExecutionContext): DBIO[Map[Long, AdminSubmitMeta]] =
    if (submitIds.isEmpty) DBIO.successful(Map.empty)
    else {
      val ids = submitIds.distinct.mkString(",") // Longs, nothing to escape
      sql"""select s.id, host(s.remote_addr)::text, coalesce(st.user_agent, ''), st.device_id::text,
                   st.session_id::text, st.submit_method, st.upload_filename
              from submits s
              left join submit_telemetry st on st.submit_id = s.id
             where s.id in (#$ids)"""
        .as[(Long, Option[String], String, Option[String], Option[String], Option[String], Option[String])]
        .map(_.flatMap { case (id, ip, ua, did, sid, method, fn) =>
          toSubmitMeta(ip, ua, did, sid, method, fn).map(id -> _)
        }.toMap)
    }

  private def netProbeForSubmit(submitId: Long)(implicit ec: ExecutionContext): DBIO[Option[(String, Seq[String], Long)]] =
    sql"""select
            case when cardinality(p.reachable_targets) > 0 then 'reachable' else 'blocked' end,
            coalesce(array_to_string(p.reachable_targets, ','), ''),
            round(extract(epoch from (p.created_at - s.submitted_at)))::bigint
          from submits s
          left join submit_telemetry st on st.submit_id = s.id
          join participant_net_probes p
            on p.round_id = s.round_id
           and p.participant_id = s.participant_id
           and (
             p.ref_submit_id = s.id
             or (p.created_at >= s.submitted_at - interval '5 minutes'
                 and p.created_at <= s.submitted_at + interval '2 minutes')
           )
          where s.id = $submitId
          order by
            coalesce(p.ref_submit_id = s.id, false) desc,
            (cardinality(p.reachable_targets) > 0) desc,
            coalesce(st.session_id is not null and p.session_id = st.session_id, false) desc,
            coalesce(st.device_id is not null and p.device_id = st.device_id, false) desc,
            abs(extract(epoch from (p.created_at - s.submitted_at))) asc,
            p.id desc
          limit 1"""
      .as[(String, String, Long)]
      .headOption
      .map(_.map { case (status, csv, deltaSec) =>
        val targets = if (csv.isEmpty) Nil else csv.split(',').toSeq.filter(_.nonEmpty)
        (status, targets, deltaSec)
      })

  /** Origin, telemetry, and correlated network-probe metadata for a single submit, if any was recorded. */
  def metaById(db: JdbcBackend#DatabaseDef, submitId: Long)(implicit ec: ExecutionContext): Future[Option[AdminSubmitMeta]] =
    db.run(metas(Seq(submitId)).zip(netProbeForSubmit(submitId))).map { case (metaMap, probeOpt) =>
      val baseOpt = metaMap.get(submitId)
      probeOpt match {
        case None => baseOpt
        case Some((status, targets, deltaSec)) =>
          Some(baseOpt.getOrElse(AdminSubmitMeta(None, "", None, None, None, None)).copy(
            netStatus = Some(status),
            netReachableTargets = targets,
            netProbeDeltaSec = Some(deltaSec)
          ))
      }
    }

  /** The rows for the submits `shown` (newest first): their verdicts, stats, run counts and origin metadata. */
  private def describe(db: JdbcBackend#DatabaseDef, shown: Seq[Submit])(
    implicit ec: ExecutionContext): Future[Seq[AdminSubmitRow]] = {
    val testingIds = shown.flatMap(_.testingId.map(_.toLong))
    val submitIds = shown.map(_.submitId.id.toLong)

    db.run(aggregates(testingIds).zip(runCounts(submitIds)).zip(metas(submitIds))).map { case ((aggs, counts), metaMap) =>
      shown.map { s =>
        val sid = s.submitId.id.toLong
        val agg = s.testingId.flatMap(t => aggs.get(t.toLong))
        AdminSubmitRow(s,
          SubmitResult.fromSubmit(s),
          agg.map(_.stats).getOrElse(SubmitStats(TimeMs(0), Memory(0))),
          counts.getOrElse(sid, 0),
          metaMap.get(sid))
      }
    }
  }

  /** One submit as the status page shows it, in whatever contest it is. None: no such submit. */
  def row(db: JdbcBackend#DatabaseDef, id: Int)(implicit ec: ExecutionContext): Future[Option[AdminSubmitRow]] =
    db.run(submitsQuery.filter(_.id === id.toLong).result.headOption).flatMap {
      case None => Future.successful(None)
      case Some(found) =>
        val s = Submits.upliftSub(found)
        describe(db, Seq(s)).map(_.headOption)
    }

  /**
   * One page of a contest's submits, newest first.
   * @param team only this team's submits
   * @param before only submits with a smaller id (the next, older page)
   * @param after only submits with a bigger id (the previous, newer page)
   */
  def page(db: JdbcBackend#DatabaseDef, contest: Int, team: Option[Int], before: Option[Long], after: Option[Long],
           size: Int = PageSize)(implicit ec: ExecutionContext): Future[AdminSubmitPage] = {
    val base = submitsQuery.filter(_.contestID === contest).filterOpt(team)(_.teamID === _)

    val fetch = after match {
      case Some(a) => base.filter(_.id > a).sortBy(_.id.asc).take(size + 1)
      case None => base.filterOpt(before)(_.id < _).sortBy(_.id.desc).take(size + 1)
    }

    db.run(fetch.result).flatMap { fetched =>
      val hasMore = fetched.size > size
      // `after` fetches from the cursor upwards; flip to newest first.
      val shown = (if (after.isDefined) fetched.take(size).reverse else fetched.take(size)).map(Submits.upliftSub)
      if (shown.isEmpty) Future.successful(AdminSubmitPage(Nil, None, None))
      else {
        val maxId = shown.head.submitId.id.toLong
        val minId = shown.last.submitId.id.toLong
        describe(db, shown).map { rows =>
          val (older, newer) = after match {
            case Some(_) => (Some(minId), if (hasMore) Some(maxId) else None)
            case None => (if (hasMore) Some(minId) else None, before.map(_ => maxId))
          }
          AdminSubmitPage(rows, older, newer)
        }
      }
    }
  }

  private def verdict(finished: Boolean, a: Option[RunAggregate], messages: Option[play.api.i18n.Messages]): (String, Boolean) = {
    def tr(key: String, fallback: => String, args: Any*): String =
      messages.filter(_.isDefinedAt(key)).fold(fallback)(m => m(key, args: _*))

    a match {
      case None => if (finished) (tr("run.noResults", "no results"), false) else (tr("status.running", "Running..."), false)
      case Some(x) if x.lastTest == 0 && x.lastCode != 1 => (tr("status.2", "Compilation error"), false)
      case Some(x) if !finished => (tr("status.running", "Running..."), false)
      case Some(x) if x.allOk && x.lastTest > 0 => (tr("run.accepted", "ACCEPTED"), true)
      case Some(x) if x.lastTest == 0 => (tr("run.compiledNoTests", "Compiled, no tests run"), false)
      case Some(x) =>
        val codeText = messages.fold(SubmitResult.message.getOrElse(x.lastCode, "unknown"))(implicit m => SubmitResult.statusMessage(x.lastCode))
        (tr("run.failedOnTest", s"$codeText on test ${x.lastTest}", codeText, x.lastTest.toString), false)
    }
  }

  /** Every testing of the submit, newest first. */
  def runHistory(db: JdbcBackend#DatabaseDef, submitId: Long, currentTesting: Option[Long],
                 messages: Option[play.api.i18n.Messages] = None)(implicit ec: ExecutionContext): Future[Seq[RunSummary]] =
    db.run(SlickModel.testings.filter(_.submit === submitId).sortBy(_.id.desc).result.flatMap { ts =>
      aggregates(ts.map(_._1)).map { aggs =>
        ts.map { case (id, _, start, revision, finish) =>
          val agg = aggs.get(id)
          val (text, ok) = verdict(finish.isDefined, agg, messages)
          RunSummary(id, start, finish, revisionKey(revision), text, ok, agg.map(_.stats).getOrElse(SubmitStats(TimeMs(0), Memory(0))),
            currentTesting.contains(id))
        }
      }
    })

  /** How a testing's Polygon problem revision is shown and compared: "revision N", or "" when it is not known. */
  def revisionKey(revision: Option[Int]): String = revision.fold("")(r => s"revision $r")

  /** Submits of the problem in the round, split by whether their last testing used the revision `problemURL`. */
  def rejudgePlan(db: JdbcBackend#DatabaseDef, contest: Int, problem: String, problemURL: String)(implicit ec: ExecutionContext): Future[RejudgePlan] =
    db.run((for {
      s <- SlickModel.submits if s.contest === contest && s.problem === problem
      t <- SlickModel.testings if t.id === s.testingID
    } yield (s.id, t.problemRevision, t.finishTime.isDefined)).sortBy(_._1).result).map { rows0 =>
      val rows = rows0.map(r => (r._1, revisionKey(r._2), r._3))
      val (current, other) = rows.partition(_._2 == problemURL)
      val (done, running) = other.partition(_._3)
      RejudgePlan(done.map(r => (r._1, r._2)), running.size, current.size)
    }

  /**
   * Every problem of the round against the newest Polygon revision any of its testings used (the "latest URL" is
   * that revision, see [[revisionKey]]), with where the round's submits were actually tested.
   * Rolling back inside a transaction is possible because this is a plain DBIO.
   */
  def revisionStatusAction(contest: Int)(implicit ec: ExecutionContext): DBIO[Seq[ProblemRevisionStatus]] = {
    val defined = sql"""select upper(problem_id) from problems where round_id = $contest order by 1""".as[String]
    val counts = sql"""select upper(s.problem_id), t.problem_revision, t.finished_at is not null, count(*)::int
              from submits s join testings t on t.id = s.testing_id
             where s.round_id = $contest group by 1, 2, 3""".as[(String, Option[Int], Boolean, Int)]
    val totals = sql"select upper(problem_id), count(*)::int from submits where round_id = $contest group by 1".as[(String, Int)]
    defined.zip(counts).zip(totals).map { case ((problems, countRows0), totalRows) =>
      val countRows = countRows0.map(r => (r._1, revisionKey(r._2), r._2, r._3, r._4))
      val totalMap = totalRows.toMap
      problems.map { problem =>
        val mine = countRows.filter(_._1 == problem)
        val url = mine.flatMap(_._3).reduceOption(_ max _).map(r => revisionKey(Some(r)))
        val (cur, other) = mine.partition(r => url.contains(r._2))
        ProblemRevisionStatus(problem, url, cur.map(_._5).sum,
          other.filter(_._4).map(_._5).sum, other.filterNot(_._4).map(_._5).sum,
          other.groupBy(_._2).map { case (u, rs) => u -> rs.map(_._5).sum }.toSeq.sortBy(_._1),
          totalMap.getOrElse(problem, 0))
      }
    }
  }

  def revisionStatus(db: JdbcBackend#DatabaseDef, contest: Int)(implicit ec: ExecutionContext): Future[Seq[ProblemRevisionStatus]] =
    db.run(revisionStatusAction(contest))

  /**
   * Admin rejudge: puts the submits back to untested in one statement. Their old testings and results stay; the
   * teacher-web trigger (00008) notifies `submit_new` for each submit whose testing_id was set, and the bridge then
   * allocates a fresh testing. A submit that has no testing yet is still waiting for one and is left to it.
   * A legacy submit with tested = true but testing_id NULL gets no submit_new either (the trigger needs testing_id
   * to go from a value to NULL); only the bridge's start-time recovery picks it up.
   */
  def resetForRejudge(db: JdbcBackend#DatabaseDef, ids: Seq[Long])(implicit ec: ExecutionContext): Future[Int] =
    if (ids.isEmpty) Future.successful(0)
    else db.run(sqlu"""update submits set testing_id = null, tested = false, compiled = false, passed = 0, taken = 0, points = null
                        where id in (#${ids.mkString(",")})""")

  /** Every submit of the problem in the contest, tested or not. */
  def allSubmitIds(db: JdbcBackend#DatabaseDef, contest: Int, problem: String)(implicit ec: ExecutionContext): Future[Seq[Long]] =
    db.run(SlickModel.submits.filter(s => s.contest === contest && s.problem === problem).map(_.id).sorted.result)
}
