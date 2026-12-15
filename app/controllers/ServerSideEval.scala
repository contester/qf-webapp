package controllers

import java.nio.charset.StandardCharsets
import javax.inject.Inject
import akka.actor.{ActorSystem, Props}
import com.mohiva.play.silhouette.api.{Authorization, Silhouette}
import com.mohiva.play.silhouette.impl.authenticators.SessionAuthenticator
import models._
import org.apache.commons.io.FileUtils
import play.api.Logging
import play.api.data.Form
import play.api.data.Forms._
import play.api.db.slick.DatabaseConfigProvider
import play.api.i18n.{I18nSupport, MessagesApi}
import play.api.libs.json.Json
import play.api.mvc._
import slick.basic.DatabaseConfig
import slick.jdbc.JdbcProfile
import slick.jdbc.GetResult
import utils.FormUtil
import utils.auth.{AdminEnv, TeamsEnv}
import views.html

import scala.concurrent.{ExecutionContext, Future}

package serversideeval {

case class ServerSideData(compiler: Int, inlinesolution: String, inlinedata: String)
}

import com.github.nscala_time.time.Imports.DateTime

class ServerSideEval (cc: ControllerComponents,
                      silhouette: Silhouette[TeamsEnv],
                      dbConfig: DatabaseConfig[JdbcProfile],
                      activityTracker: ActivityTracker,
                      metrics: _root_.metrics.QfMetrics = _root_.metrics.QfMetrics.noop
                      ) extends AbstractController(cc) with I18nSupport with Logging {
  private[this] val db = dbConfig.db
  import org.stingray.contester.dbmodel.MyPostgresProfile.api._
  import org.stingray.contester.dbmodel._
  import controllers.serversideeval.ServerSideData

  private[this] val serverSideForm = Form {
    mapping("compiler" -> number, "inlinesolution" -> text, "inlinedata" -> text)(ServerSideData.apply)(ServerSideData.unapply)
  }

  private[this] def getEvalForm(loggedInTeam: LoggedInTeam, compilers:Seq[Compiler],
                          form: Form[ServerSideData])(implicit request: RequestHeader, ec: ExecutionContext) =
    db.run(SlickModel.customTestWithLang.filter(x => (x.contest === loggedInTeam.contest.id && x.team === loggedInTeam.team.id)).result).map { evals =>
      html.sendwithinput(loggedInTeam, form, Compilers.forForm(compilers), evals)
    }

  private[this] case class canSeeEval(id: Long)(implicit ec: ExecutionContext) extends Authorization[LoggedInTeam, SessionAuthenticator] {
    override def isAuthorized[B](identity: LoggedInTeam, authenticator: SessionAuthenticator)(implicit request: Request[B]): Future[Boolean] = {
      db.run(SlickModel.customTests.filter(x => (x.id === id && x.contest === identity.contest.id && x.team === identity.team.id)).exists.result)
    }
  }

  private[this] implicit val ec = defaultExecutionContext

  private[this] def getCompilers(contest: Contest) = SlickModel.compilersOfSeason(contest.seasonId)

  def index = silhouette.SecuredAction.async { implicit request =>
    db.run(getCompilers(request.identity.contest).result).flatMap { compilers =>
      getEvalForm(request.identity, compilers, serverSideForm).map(Ok(_))
    }
  }

  private[this] val singleCustomTest = Compiled((id: Rep[Long]) => SlickModel.customTestWithLang.filter(_.id === id).take(1))

  def details(id: Long) = silhouette.SecuredAction(canSeeEval(id)).async { implicit request =>
    db.run(singleCustomTest(id).result.headOption).map { opt =>
      opt.map { ev =>
        Ok(html.evaldetails(request.identity, ev))
      }.getOrElse(Redirect(routes.ServerSideEval.index))
    }
  }

  def post = silhouette.SecuredAction(parse.multipartFormData).async { implicit request =>
    db.run(getCompilers(request.identity.contest).result).flatMap { compilers =>
        val parsed = serverSideForm.bindFromRequest

        parsed.fold(
          formWithErrors => {
            metrics.recordCustomTest("invalid")
            getEvalForm(request.identity, compilers, formWithErrors).map(BadRequest(_))
          },
          submitData => {
            val solutionBytes = FormUtil.inlineOrFile(submitData.inlinesolution, request.body.file("file")).getOrElse(FormUtil.emptyBytes)
            val dataBytes = FormUtil.inlineOrFile(submitData.inlinedata, request.body.file("inputfile")).getOrElse(FormUtil.emptyBytes)
            // The row (finished_at NULL) is the request: its insert trigger notifies the bridge (eval_new),
            // and the list shows it as running until the result is written.
            // Same checks as a submit (the round runs now, the language is the round season's, the credential is
            // active); a refusal is a form error, not a 500.
            Submits.insertCustomTest(db, request.identity, submitData.compiler, solutionBytes, dataBytes, DateTime.now).flatMap {
              case Right(evalId) =>
                metrics.recordCustomTest("accepted")
                activityTracker.recordCustomTest(request.identity, evalId)(request)
                Future.successful(Redirect(routes.ServerSideEval.index))
              case Left(e) =>
                val outcome = e match {
                  case RoundNotRunning => "rejected_round_not_running"
                  case UnknownLanguage => "rejected_unknown_language"
                  case NotAdmitted => "rejected_not_admitted"
                  case UnknownProblem => "rejected_unknown_problem"
                }
                metrics.recordCustomTest(outcome)
                getEvalForm(request.identity, compilers, SubmitErrors.withError(serverSideForm.fill(submitData), e)).map(BadRequest(_))
            }
          }
        )
    }
  }
}