package views

import akka.actor.ActorSystem
import akka.stream.Materializer
import controllers.AuthData
import models.LoggedInTeam
import org.joda.time.DateTime
import org.scalatest.BeforeAndAfterAll
import org.scalatest.funsuite.AnyFunSuite
import org.stingray.contester.dbmodel.{Contest, Team}
import play.api.Configuration
import play.api.data.Form
import play.api.data.Forms._
import play.api.i18n.{DefaultLangs, DefaultMessagesApi, Lang, MessagesImpl}
import play.api.mvc.{EssentialAction, Flash, RequestHeader, Results}
import play.api.test.FakeRequest
import play.api.test.Helpers.{contentAsString, defaultAwaitTimeout, status}
import play.filters.csrf.CSRF
import play.twirl.api.Html
import utils.{EnvBanner, EnvBannerFilter}

import scala.concurrent.Await
import scala.concurrent.duration._

class EnvBannerSpec extends AnyFunSuite with BeforeAndAfterAll {
  private val system = ActorSystem("EnvBannerSpec")
  private implicit val mat: Materializer = Materializer(system)

  override protected def afterAll(): Unit = {
    Await.result(system.terminate(), 5.seconds)
  }

  private implicit val messages: MessagesImpl =
    MessagesImpl(Lang("ru"), new DefaultMessagesApi(Map("ru" -> Map.empty[String, String]), new DefaultLangs(Seq(Lang("ru")))))

  private implicit val flash: Flash = Flash()

  private val csrfInfo = CSRF.TokenInfo(CSRF.Token("csrfToken", "test-token"))

  private val authForm = Form(mapping("username" -> text, "password" -> text)(AuthData.apply)(AuthData.unapply))
  private val now = new DateTime(2026, 11, 20, 12, 0)
  private val contest = Contest(1, "Round 1", now.minusHours(1), now.plusHours(1), None, 1)
  private val team = Team(1, 1, "Team 1", "School 1", "City", None)
  private val loggedIn = LoggedInTeam("u1", contest, team, Nil)

  test("EnvBanner.fromConfig handles missing, blank, and trimmed non-empty values") {
    assert(EnvBanner.fromConfig(Configuration.empty).isEmpty)
    assert(EnvBanner.fromConfig(Configuration.from(Map("banner" -> ""))).isEmpty)
    assert(EnvBanner.fromConfig(Configuration.from(Map("banner" -> "   \t  "))).isEmpty)
    assert(EnvBanner.fromConfig(Configuration.from(Map("banner" -> "  ТЕСТОВАЯ СРЕДА  "))).contains("ТЕСТОВАЯ СРЕДА"))
  }

  test("EnvBannerFilter attaches EnvBanner.AttrKey when configured and omits it when empty") {
    def runWith(banner: Option[String]): Option[String] = {
      var seen: Option[String] = None
      val action = new EnvBannerFilter(banner).apply(EssentialAction { rh =>
        seen = EnvBanner.fromRequest(rh)
        play.api.libs.streams.Accumulator.done(Results.Ok(seen.getOrElse("")))
      })
      val res = action(FakeRequest()).run()
      assert(status(res) == 200)
      assert(contentAsString(res) == banner.getOrElse(""))
      seen
    }

    assert(runWith(None).isEmpty)
    assert(runWith(Some("TEST ENV")).contains("TEST ENV"))
  }

  test("views omit banner when request lacks EnvBanner.AttrKey and render escaped banner when present") {
    val rawBanner = """ТЕСТОВАЯ <СРЕДА> & "НЕ ПРОД""""
    val escapedBanner = """ТЕСТОВАЯ &lt;СРЕДА&gt; &amp; &quot;НЕ ПРОД&quot;"""

    val plainReq = FakeRequest()
    val plainWithCsrf = plainReq.addAttr(CSRF.Token.InfoAttr, csrfInfo)

    val bannerReq = FakeRequest().addAttr(EnvBanner.AttrKey, rawBanner)
    val bannerWithCsrf = bannerReq.addAttr(CSRF.Token.InfoAttr, csrfInfo)

    def renderPages(req: RequestHeader, reqCsrf: RequestHeader): Seq[(String, String)] = {
      val pMain = views.html.main(loggedIn)(Html("<p>body</p>"))(req, messages).body
      val pNoRounds = views.html.admin.norounds()(req, messages).body
      val pLogin = views.html.login(authForm)(flash, messages, reqCsrf).body
      val pAdminLogin = views.html.admin.login(authForm)(flash, messages, reqCsrf).body
      Seq(
        "main" -> pMain,
        "admin.norounds" -> pNoRounds,
        "login" -> pLogin,
        "admin.login" -> pAdminLogin
      )
    }

    for ((name, html) <- renderPages(plainReq, plainWithCsrf)) {
      assert(!html.contains("qf-env-banner"), s"$name unexpectedly contained qf-env-banner")
      assert(!html.contains("has-env-banner"), s"$name unexpectedly contained has-env-banner")
    }

    for ((name, html) <- renderPages(bannerReq, bannerWithCsrf)) {
      assert(html.contains("""<body class="has-env-banner">"""), s"$name missing has-env-banner body class")
      assert(html.contains("""<div class="qf-env-banner" role="alert">"""), s"$name missing banner div")
      assert(html.contains(escapedBanner), s"$name missing escaped banner text")
      assert(!html.contains(rawBanner), s"$name rendered unescaped banner text")
    }
  }
}
