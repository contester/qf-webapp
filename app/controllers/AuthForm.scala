package controllers

import com.mohiva.play.silhouette.api._
import com.mohiva.play.silhouette.api.actions.SecuredErrorHandler
import com.mohiva.play.silhouette.api.util.Credentials
import models._
import play.api.data.Form
import play.api.data.Forms._
import play.api.i18n.I18nSupport
import play.api.mvc._
import play.twirl.api.HtmlFormat
import utils.auth.{AdminEnv, BaseEnv, TeamsEnv}
import views.html
import views.html.login

import scala.concurrent.{ExecutionContext, Future}

class CustomSecuredErrorHandler extends MySecuredErrorHandler {
  override val loginForm: () => Call = routes.AuthForms.login _
}

class AdminSecuredErrorHandler extends MySecuredErrorHandler {
  override val loginForm: () => Call = routes.AdminAuthForms.login _
}

trait MySecuredErrorHandler extends SecuredErrorHandler {
  def loginForm: () => Call

  import play.api.mvc.Results._
  override def onNotAuthenticated(implicit request: RequestHeader): Future[Result] =
    Future.successful(Redirect(loginForm()))

  override def onNotAuthorized(implicit request: RequestHeader): Future[Result] =
    Future.successful(Unauthorized)
}


case class AuthData(username: String, password: String)

object AuthData {
  val form = Form {
    mapping("username" -> text, "password" -> text)(AuthData.apply)(AuthData.unapply)
  }
}

trait CommonAuthForms[E <: BaseEnv, P <: OneUserProvider] {
  this: AbstractController with I18nSupport =>

  def silhouette: Silhouette[E]
  def credentialsProvider: P

  private def authenticatorService = silhouette.env.authenticatorService
  private def eventBus = silhouette.env.eventBus
  private def teamsService = silhouette.env.identityService

  def loginForm(f: Form[AuthData])(implicit request: RequestHeader): HtmlFormat.Appendable
  def loginRoute: Call
  def indexRoute: Call
  implicit def ec: ExecutionContext

  protected def prepareLoginInfo(info: LoginInfo, req: RequestHeader): LoginInfo = info
  protected def onLoginSuccess(identity: E#I, loginInfo: LoginInfo, req: RequestHeader): Unit = ()
  protected def onLoginFailed(username: String, req: RequestHeader): Unit = ()
  protected def onLoginInvalid(req: RequestHeader): Unit = ()
  protected def onLogout(identity: E#I, req: RequestHeader): Unit = ()

  def login = silhouette.UnsecuredAction { implicit request =>
    Ok(loginForm(AuthData.form))
  }

  def logout = silhouette.SecuredAction.async { implicit request =>
    onLogout(request.identity, request)
    eventBus.publish(LogoutEvent(request.identity, request))
    authenticatorService.discard(request.authenticator, Redirect(loginRoute))
  }

  def authenticate = silhouette.UnsecuredAction.async { implicit request =>
    AuthData.form.bindFromRequest.fold(
      formWithErrors => {
        onLoginInvalid(request)
        Future.successful(BadRequest(loginForm(formWithErrors)))
      },
      user => credentialsProvider.authenticate(Credentials(user.username.toLowerCase, user.password)).flatMap {
        case Some(rawInfo) =>
          val loginInfo = prepareLoginInfo(rawInfo, request)
          teamsService.retrieve(loginInfo).flatMap {
            case Some(vuser) => authenticatorService.create(loginInfo).flatMap {
              authenticator => {
                onLoginSuccess(vuser, loginInfo, request)
                eventBus.publish(LoginEvent(vuser, request))
                authenticatorService.init(authenticator).flatMap { v =>
                  authenticatorService.embed(v, Redirect(indexRoute)).map(Some(_))
                }
              }
            }
            case None => Future.successful(None)
          }
        case None => Future.successful(None)
      }.map {
        case Some(v) => v
        case None =>
          onLoginFailed(user.username, request)
          BadRequest(loginForm(AuthData.form.fill(AuthData(user.username, ""))
            .withGlobalError("error.invalidCredentials")))
      }
    )
  }

}

// TODO: fix this copy&paste
class AuthForms (cc: ControllerComponents,
                 val silhouette: Silhouette[TeamsEnv],
                 val credentialsProvider: TeamsProvider,
                 activityTracker: ActivityTracker,
                 metrics: _root_.metrics.QfMetrics = _root_.metrics.QfMetrics.noop)(implicit val ec: ExecutionContext) extends AbstractController(cc) with I18nSupport with CommonAuthForms[TeamsEnv, TeamsProvider] {
  override def loginForm(f: Form[AuthData])(implicit request: RequestHeader): HtmlFormat.Appendable = html.login(f)

  override def loginRoute: Call = routes.AuthForms.login

  override def indexRoute: Call = routes.Application.index

  override protected def prepareLoginInfo(info: LoginInfo, req: RequestHeader): LoginInfo =
    LoginInfo(info.providerID, s"${info.providerKey}:${java.util.UUID.randomUUID()}")

  override protected def onLoginSuccess(identity: LoggedInTeam, loginInfo: LoginInfo, req: RequestHeader): Unit = {
    metrics.recordLogin("team", "ok")
    activityTracker.recordLoginOk(identity)(req)
  }

  override protected def onLoginFailed(username: String, req: RequestHeader): Unit = {
    metrics.recordLogin("team", "failed")
    activityTracker.recordLoginFailed(username)(req)
  }

  override protected def onLoginInvalid(req: RequestHeader): Unit =
    metrics.recordLogin("team", "invalid")

  override protected def onLogout(identity: LoggedInTeam, req: RequestHeader): Unit = {
    metrics.recordLogout("team")
    activityTracker.recordLogout(identity)(req)
  }
}

class AdminAuthForms (cc: ControllerComponents,
                      val silhouette: Silhouette[AdminEnv],
                      val credentialsProvider: AdminsProvider,
                      metrics: _root_.metrics.QfMetrics = _root_.metrics.QfMetrics.noop)(implicit val ec: ExecutionContext) extends AbstractController(cc) with I18nSupport with CommonAuthForms[AdminEnv, AdminsProvider] {


  override def loginForm(f: Form[AuthData])(implicit request: RequestHeader): HtmlFormat.Appendable = html.admin.login(f)

  override def loginRoute: Call = routes.AdminAuthForms.login

  override def indexRoute: Call = routes.AdminApplication.index

  override protected def onLoginSuccess(identity: Admin, loginInfo: LoginInfo, req: RequestHeader): Unit =
    metrics.recordLogin("admin", "ok")

  override protected def onLoginFailed(username: String, req: RequestHeader): Unit =
    metrics.recordLogin("admin", "failed")

  override protected def onLoginInvalid(req: RequestHeader): Unit =
    metrics.recordLogin("admin", "invalid")

  override protected def onLogout(identity: Admin, req: RequestHeader): Unit =
    metrics.recordLogout("admin")
}