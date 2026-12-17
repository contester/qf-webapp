package models

import org.postgresql.PGConnection
import org.scalatest.funsuite.AnyFunSuite
import org.stingray.contester.dbmodel.{Disqualified, NotRated}

import java.sql.{Connection, DriverManager}
import scala.concurrent.ExecutionContext

/**
  * The admin participants list and the unrated toggle on a fixture round of its own: participants.unrated is written and
  * teacher-web's trigger announces `participant_changed` "<participant>". Skipped unless QF_TEST_URL is set.
  */
class RoundParticipantsDbSpec extends AnyFunSuite {
  private implicit val ec: ExecutionContext = ExecutionContext.global
  private val fx = new ContestFixture("Round participants spec")

  import org.stingray.contester.dbmodel.MyPostgresProfile.api._
  import fx.{await, exec, one}

  private def listening[T](channel: String)(body: Connection => T): T = {
    val conn = DriverManager.getConnection(fx.url.get, fx.user, fx.password)
    try {
      conn.createStatement().execute(s"LISTEN $channel")
      body(conn)
    } finally conn.close()
  }

  private def notifications(conn: Connection, waitMs: Int): Seq[String] = {
    val pg = conn.unwrap(classOf[PGConnection])
    val first = Option(pg.getNotifications(waitMs)).map(_.toSeq).getOrElse(Nil)
    val rest = Option(pg.getNotifications(300)).map(_.toSeq).getOrElse(Nil)
    (first ++ rest).map(_.getParameter)
  }

  private def column(participant: Int): Option[String] =
    one(sql"select unrated::text from participants where id = $participant".as[Option[String]])

  test("every credential of the round is listed, inactive ones too, with its unrated state") {
    assume(fx.url.isDefined)
    fx.withFixture {
      val other = fx.addParticipant(1)
      val r = fx.round
      exec(sqlu"update round_credentials set is_active = false where round_id = $r and participant_id = $other")
      exec(sqlu"update participants set unrated = 'not_rated' where id = $other")
      val ps = await(RoundParticipants.list(fx.db, fx.round))
      assert(ps.map(p => (p.participantId, p.isActive, p.unrated)) == Seq((fx.kid, true, None), (other, false, Some(NotRated))))
      assert(ps.head.name == fx.kidName && ps.head.number == 96 && ps.head.login.endsWith("_kid") && ps.head.school.nonEmpty)
    }
  }

  test("the toggle writes each value and the trigger announces <participant> each time") {
    assume(fx.url.isDefined)
    fx.withFixture {
      val expected = fx.kid.toString
      for ((value, db) <- Seq(Some(NotRated) -> Some("not_rated"), Some(Disqualified) -> Some("disqualified"), None -> None)) {
        listening("participant_changed") { conn =>
          assert(await(RoundParticipants.setUnrated(fx.db, fx.round, fx.kid, value)) == 1)
          assert(notifications(conn, 2000) == Seq(expected), s"after $value")
        }
        assert(column(fx.kid) == db)
      }
    }
  }

  test("a participant without a credential for the round, or another round, writes nothing") {
    assume(fx.url.isDefined)
    fx.withFixture {
      assert(await(RoundParticipants.setUnrated(fx.db, fx.round, Int.MaxValue, Some(NotRated))) == 0)
      assert(await(RoundParticipants.setUnrated(fx.db, fx.nullRound, fx.kid, Some(NotRated))) == 0)
      assert(column(fx.kid).isEmpty)
    }
  }

  test("resolveBySeasonSeq resolves active, inactive, and soft-deleted participants in the round's season") {
    assume(fx.url.isDefined)
    fx.withFixture {
      val other = fx.addParticipant(1)
      val r = fx.round
      val t1 = await(RoundParticipants.resolveBySeasonSeq(fx.db, r, 96)).get
      assert(t1.id == fx.kid && t1.number == 96 && t1.name == fx.kidName && t1.school.nonEmpty)

      exec(sqlu"update round_credentials set is_active = false where round_id = $r and participant_id = $other")
      val t2 = await(RoundParticipants.resolveBySeasonSeq(fx.db, r, 961)).get
      assert(t2.id == other && t2.number == 961)

      exec(sqlu"update participants set is_deleted = true where id = $other")
      val t3 = await(RoundParticipants.resolveBySeasonSeq(fx.db, r, 961)).get
      assert(t3.id == other && t3.number == 961)

      assert(await(RoundParticipants.resolveBySeasonSeq(fx.db, r, 999999)).isEmpty)
      assert(await(RoundParticipants.resolveBySeasonSeq(fx.db, Int.MaxValue, 96)).isEmpty)
    }
  }

  test("teamsByIds loads participants by id including inactive and soft-deleted ones") {
    assume(fx.url.isDefined)
    fx.withFixture {
      assert(await(RoundParticipants.teamsByIds(fx.db, Set.empty)) == Map.empty)
      val other = fx.addParticipant(1)
      val r = fx.round
      exec(sqlu"update round_credentials set is_active = false where round_id = $r and participant_id = $other")
      exec(sqlu"update participants set is_deleted = true where id = $other")

      val found = await(RoundParticipants.teamsByIds(fx.db, Set(fx.kid, other, Int.MaxValue)))
      assert(found.keySet == Set(fx.kid, other))
      assert(found(fx.kid).number == 96 && found(fx.kid).name == fx.kidName)
      assert(found(other).number == 961 && found(other).name == fx.kidName)
    }
  }
}
