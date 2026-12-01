package models

import java.util.UUID

import org.joda.time.DateTime
import org.scalatest.funsuite.AnyFunSuite
import org.stingray.contester.dbmodel.{Contest, Team}

class LoggedInTeamKeySpec extends AnyFunSuite {
  private val sid = UUID.fromString("550e8400-e29b-41d4-a716-446655440000")

  test("parses both 2-part and 3-part session keys") {
    assert(LoggedInTeam.key(3, 42) == "3:42")
    assert(LoggedInTeam.key(3, 42, sid) == s"3:42:$sid")
    assert(LoggedInTeam.parseKey("3:42") == Some((3, 42, None)))
    assert(LoggedInTeam.parseKey(s"3:42:$sid") == Some((3, 42, Some(sid))))
  }

  test("rejects malformed 2-part and 3-part session keys") {
    val bad = Seq(
      null,
      "",
      "team1_1",
      "3",
      "3:",
      ":42",
      "3:42:",
      "3:42:not-a-uuid",
      "3:42:1-2-3-4-5",
      s"3:42:$sid:extra",
      "x:42",
      "3:y"
    )
    for (k <- bad) {
      assert(LoggedInTeam.parseKey(k).isEmpty, s"expected None for '$k'")
    }
  }

  test("LoggedInTeam preserves default sessionId = None and formats sessionKey accordingly") {
    val now = new DateTime(2026, 11, 20, 12, 0)
    val c = Contest(3, "R3", now.minusHours(1), now.plusHours(1), None, 1)
    val t = Team(42, 1, "Alice", "School", "City", None)
    val withoutSid = LoggedInTeam("u", c, t, Nil)
    assert(withoutSid.sessionId.isEmpty)
    assert(withoutSid.sessionKey == "3:42")
    val withSid = LoggedInTeam("u", c, t, Nil, Some(sid))
    assert(withSid.sessionKey == s"3:42:$sid")
  }
}
