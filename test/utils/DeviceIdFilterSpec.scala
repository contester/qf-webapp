package utils

import java.util.UUID

import akka.actor.ActorSystem
import akka.stream.Materializer
import org.scalatest.BeforeAndAfterAll
import org.scalatest.funsuite.AnyFunSuite
import play.api.libs.streams.Accumulator
import play.api.mvc.{Cookie, EssentialAction, RequestHeader, Results}
import play.api.test.FakeRequest

import scala.concurrent.Await
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration._

class DeviceIdFilterSpec extends AnyFunSuite with BeforeAndAfterAll {
  private val system = ActorSystem("DeviceIdFilterSpec")
  private implicit val mat: Materializer = Materializer(system)

  override protected def afterAll(): Unit = {
    Await.result(system.terminate(), 5.seconds)
  }

  private def runFilter(req: RequestHeader): (Option[UUID], play.api.mvc.Result) = {
    var seenInAction: Option[UUID] = None
    val action = new DeviceIdFilter().apply(EssentialAction { rh =>
      seenInAction = rh.attrs.get(DeviceId.AttrKey)
      Accumulator.done(Results.Ok(DeviceId.fromRequest(rh).map(_.toString).getOrElse("")))
    })
    val res = Await.result(action(req).run(), 5.seconds)
    (seenInAction, res)
  }

  test("mints a new UUID when cookie is missing, attaches AttrKey before next, and sets HttpOnly Lax cookie") {
    val req = FakeRequest()
    val (seen, res) = runFilter(req)
    assert(res.header.status == 200)
    val minted = seen.getOrElse(fail("AttrKey was not attached before next"))
    assert(res.body.toString.nonEmpty)
    val c = res.newCookies.find(_.name == DeviceId.CookieName).getOrElse(fail("qf_did cookie not set"))
    assert(c.value == minted.toString)
    assert(c.maxAge.contains(365 * 24 * 3600))
    assert(c.path == "/")
    assert(c.httpOnly)
    assert(!c.secure)
    assert(c.sameSite.contains(Cookie.SameSite.Lax))
  }

  test("sets secure flag on minted cookie when request is HTTPS") {
    val req = FakeRequest("GET", "/", play.api.mvc.Headers(), play.api.mvc.AnyContentAsEmpty, secure = true)
    val (_, res) = runFilter(req)
    val c = res.newCookies.find(_.name == DeviceId.CookieName).getOrElse(fail("qf_did cookie not set"))
    assert(c.secure)
  }

  test("preserves valid cookie UUID in AttrKey without re-setting cookie") {
    val id = UUID.randomUUID()
    val req = FakeRequest().withCookies(Cookie(DeviceId.CookieName, id.toString))
    val (seen, res) = runFilter(req)
    assert(seen.contains(id))
    assert(res.newCookies.find(_.name == DeviceId.CookieName).isEmpty)
  }

  test("replaces invalid or non-canonical cookie values with a fresh UUID") {
    for (bad <- Seq("not-a-uuid", "1-2-3-4-5", "", "   ")) {
      val req = FakeRequest().withCookies(Cookie(DeviceId.CookieName, bad))
      val (seen, res) = runFilter(req)
      val minted = seen.getOrElse(fail(s"AttrKey missing for bad cookie '$bad'"))
      val c = res.newCookies.find(_.name == DeviceId.CookieName).getOrElse(fail(s"cookie not refreshed for '$bad'"))
      assert(c.value == minted.toString)
    }
  }

  test("DeviceId.fromRequest falls back to cookie if AttrKey is absent and prefers AttrKey over cookie") {
    val id1 = UUID.randomUUID()
    val id2 = UUID.randomUUID()
    val fromCookie = FakeRequest().withCookies(Cookie(DeviceId.CookieName, id1.toString))
    assert(DeviceId.fromRequest(fromCookie).contains(id1))
    val fromAttr = fromCookie.addAttr(DeviceId.AttrKey, id2)
    assert(DeviceId.fromRequest(fromAttr).contains(id2))
  }
}
