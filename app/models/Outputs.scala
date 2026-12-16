package models

import java.nio.charset.StandardCharsets
import java.util.Base64

import akka.stream.Materializer
import akka.stream.scaladsl.Sink
import play.api.{Configuration, Logging}
import play.api.http.{HeaderNames, HttpEntity, Status}
import play.api.libs.json._
import play.api.libs.ws.{WSClient, WSRequest, WSResponse}
import play.api.mvc.{ResponseHeader, Result, Results}

import scala.concurrent.{ExecutionContext, Future}
import scala.concurrent.duration._
import scala.util.{Failure, Success, Try}
import scala.util.control.NonFatal

case class BridgeConfig(baseUrl: String, token: String)

object BridgeConfig extends Logging {
  def fromConfig(cfg: Configuration): Option[BridgeConfig] = {
    val urlOpt = cfg.getOptional[String]("bridge.url").map(_.trim.replaceAll("/+$", "")).filter(_.nonEmpty)
    val tokenOpt = cfg.getOptional[String]("bridge.token").map(_.trim).filter(_.nonEmpty)
    (urlOpt, tokenOpt) match {
      case (Some(url), Some(token)) =>
        Some(BridgeConfig(url, token))
      case (Some(_), None) =>
        logger.warn("bridge.url is configured without bridge.token; bridge artifact access is disabled")
        None
      case (None, Some(_)) =>
        logger.warn("bridge.token is configured without bridge.url; bridge artifact access is disabled")
        None
      case (None, None) =>
        if (cfg.getOptional[String]("fileserver.url").exists(_.trim.nonEmpty)) {
          logger.warn("legacy configuration key 'fileserver.url' is deprecated and ignored; configure 'bridge.url' and 'bridge.token' instead")
        }
        None
    }
  }
}

case class Asset(data: Array[Byte], originalSize: Long, truncated: Boolean) {
  def textUtf8: String = new String(data, StandardCharsets.UTF_8)
}

object Asset {
  implicit val assetReads: Reads[Asset] = Reads { json =>
    for {
      b64 <- (json \ "data_base64").validate[String]
      bytes <- Try(Base64.getDecoder.decode(b64)) match {
        case Success(b) => JsSuccess(b)
        case Failure(e) => JsError(s"invalid base64 in data_base64: ${e.getMessage}")
      }
      origSize <- (json \ "original_size").validate[Long]
      truncated <- (json \ "truncated").validate[Boolean]
    } yield Asset(bytes, origSize, truncated)
  }
}

case class CompileOutput(stdout: Option[Asset], stderr: Option[Asset]) {
  private def renderAsset(a: Asset, messages: Option[play.api.i18n.Messages]): Option[String] = {
    val body = a.textUtf8
    if (body.isEmpty && !a.truncated) None
    else if (a.truncated) {
      val note = messages.filter(_.isDefinedAt("output.truncated"))
        .fold(s"... [truncated, ${a.originalSize} bytes total]")(m => m("output.truncated", a.originalSize.toString))
      Some(s"$body\n$note")
    } else Some(body)
  }

  def combinedText: String =
    Seq(stdout.flatMap(renderAsset(_, None)), stderr.flatMap(renderAsset(_, None))).flatten.mkString("\n")

  def combinedText(messages: play.api.i18n.Messages): String =
    Seq(stdout.flatMap(renderAsset(_, Some(messages))), stderr.flatMap(renderAsset(_, Some(messages)))).flatten.mkString("\n")
}

case class ResultAssets(test: Int,
                        input: Option[Asset],
                        output: Option[Asset],
                        answer: Option[Asset],
                        testerOutput: Option[Asset],
                        testerError: Option[Asset],
                        solutionStderr: Option[Asset],
                        interactorError: Option[Asset])

case class TestingAssets(compile: Option[CompileOutput], tests: Map[Int, ResultAssets])

sealed trait ArtifactFetch[+T]
case class FetchOk[+T](value: T) extends ArtifactFetch[T]
case object FetchUnconfigured extends ArtifactFetch[Nothing]
case class FetchFailed(reason: String) extends ArtifactFetch[Nothing]

case class BridgeStoragePing(
  ok: Boolean,
  mode: String,
  checkedAt: Option[String],
  durationMs: Option[Double],
  errorKind: Option[String],
  error: Option[String]
)

case class BridgePingResponse(
  ok: Boolean,
  frontendId: String,
  database: String,
  databaseServer: Option[String],
  directorConnected: Boolean,
  pgListenConnected: Boolean,
  storage: BridgeStoragePing
)

sealed trait BridgePingResult
case object BridgePingUnconfigured extends BridgePingResult
case class BridgePingOk(response: BridgePingResponse, durationMs: Double) extends BridgePingResult
case class BridgePingHttpError(status: Int, detail: String, durationMs: Double) extends BridgePingResult
case class BridgePingTransportError(message: String, durationMs: Double) extends BridgePingResult

object Outputs extends Logging {
  val TaskArtifactKinds: Set[String] = Set("source", "compiled", "compile_stdout", "compile_stderr")
  val TestArtifactKinds: Set[String] = Set("input", "answer", "output", "stderr", "interactor_err", "tester_out", "tester_err")

  private def readOpt[A: Reads](obj: JsObject, field: String): JsResult[Option[A]] =
    (obj \ field).toOption match {
      case None | Some(JsNull) => JsSuccess(None)
      case Some(v) => v.validate[A].map(Some(_))
    }

  private def readCompileFields(o: JsObject): JsResult[Option[CompileOutput]] =
    for {
      stdout <- readOpt[Asset](o, "stdout")
      stderr <- readOpt[Asset](o, "stderr")
    } yield if (stdout.isDefined || stderr.isDefined) Some(CompileOutput(stdout, stderr)) else None

  private implicit val resultAssetsReads: Reads[ResultAssets] = Reads {
    case o: JsObject =>
      for {
        testNo <- (o \ "test_no").validate[Int]
        input <- readOpt[Asset](o, "input")
        output <- readOpt[Asset](o, "output")
        answer <- readOpt[Asset](o, "answer")
        testerOutput <- readOpt[Asset](o, "tester_output")
        testerError <- readOpt[Asset](o, "tester_error")
        solutionStderr <- readOpt[Asset](o, "solution_stderr")
        interactorError <- readOpt[Asset](o, "interactor_error")
      } yield ResultAssets(testNo, input, output, answer, testerOutput, testerError, solutionStderr, interactorError)
    case _ => JsError("expected JSON object for test entry")
  }

  private[models] def parseCompileAssets(json: JsValue): JsResult[Option[CompileOutput]] = json match {
    case o: JsObject =>
      val hasShape = o.value.contains("testing_id") || o.value.contains("stdout") || o.value.contains("stderr")
      if (!hasShape) JsError("unexpected compile JSON payload")
      else readCompileFields(o)
    case _ => JsError("expected JSON object")
  }

  private[models] def parseAllAssets(json: JsValue): JsResult[TestingAssets] = json match {
    case o: JsObject =>
      val hasShape = o.value.contains("testing_id") || o.value.contains("tests")
      if (!hasShape) JsError("unexpected tests JSON payload")
      else {
        val compileRes: JsResult[Option[CompileOutput]] = o.value.get("compile") match {
          case None | Some(JsNull) => JsSuccess(None)
          case Some(co: JsObject) => readCompileFields(co)
          case Some(_) => JsError("expected JSON object for compile")
        }
        for {
          compile <- compileRes
          tests <- readOpt[Seq[ResultAssets]](o, "tests").map(_.getOrElse(Nil))
        } yield TestingAssets(compile, tests.map(r => r.test -> r).toMap)
      }
    case _ => JsError("expected JSON object")
  }

  private implicit val bridgeStoragePingReads: Reads[BridgeStoragePing] = Reads {
    case o: JsObject =>
      for {
        ok <- (o \ "ok").validate[Boolean]
        mode <- readOpt[String](o, "mode").map(_.getOrElse(""))
        checkedAt <- readOpt[String](o, "checked_at").map(_.map(_.trim).filter(_.nonEmpty))
        durationMs <- readOpt[Double](o, "duration_ms")
        errorKind <- readOpt[String](o, "error_kind").map(_.map(_.trim).filter(_.nonEmpty))
        error <- readOpt[String](o, "error").map(_.map(_.trim).filter(_.nonEmpty))
      } yield BridgeStoragePing(ok, mode, checkedAt, durationMs, errorKind, error)
    case _ => JsError("expected JSON object for storage ping")
  }

  private implicit val bridgePingResponseReads: Reads[BridgePingResponse] = Reads {
    case o: JsObject =>
      for {
        ok <- (o \ "ok").validate[Boolean]
        frontendId <- (o \ "frontend_id").validate[String]
        database <- (o \ "database").validate[String]
        databaseServer <- readOpt[String](o, "database_server").map(_.map(_.trim).filter(_.nonEmpty))
        directorConnected <- (o \ "director_connected").validate[Boolean]
        pgListenConnected <- (o \ "pg_listen_connected").validate[Boolean]
        storage <- (o \ "storage").validate[BridgeStoragePing]
      } yield BridgePingResponse(ok, frontendId, database, databaseServer, directorConnected, pgListenConnected, storage)
    case _ => JsError("expected JSON object for bridge ping response")
  }

  private[models] def parsePingResponse(json: JsValue): JsResult[BridgePingResponse] =
    json.validate[BridgePingResponse]
}

class BridgeOutputs(val config: Option[BridgeConfig], ws: WSClient,
                    metrics: _root_.metrics.QfMetrics = _root_.metrics.QfMetrics.noop)
                   (implicit ec: ExecutionContext, mat: Materializer) extends Logging {

  private def elapsedSec(startNs: Long): Double = math.max(0.0, (System.nanoTime() - startNs) / 1e9)

  private def statusLabel(code: Int): String = code match {
    case 200 => "200"
    case 400 => "400"
    case 404 => "404"
    case s if s >= 400 && s < 500 => "4xx"
    case _ => "5xx"
  }

  private def authRequest(cfg: BridgeConfig, path: String, timeout: FiniteDuration, query: Seq[(String, String)] = Nil): WSRequest = {
    val req = ws.url(s"${cfg.baseUrl}$path")
      .withRequestTimeout(timeout)
      .addHttpHeaders(HeaderNames.AUTHORIZATION -> s"Bearer ${cfg.token}")
    if (query.nonEmpty) req.withQueryStringParameters(query: _*) else req
  }

  def ping(refresh: Boolean = false): Future[BridgePingResult] =
    config match {
      case None => Future.successful(BridgePingUnconfigured)
      case Some(cfg) =>
        val t0 = System.nanoTime()
        val query = if (refresh) Seq("refresh" -> "1") else Nil
        authRequest(cfg, "/api/v1/ping", 5.seconds, query)
          .get()
          .map { resp =>
            val durSec = elapsedSec(t0)
            val durMs = durSec * 1000.0
            resp.status match {
              case 200 =>
                Try(Json.parse(resp.bodyAsBytes.toArray)) match {
                  case Success(json) =>
                    Outputs.parsePingResponse(json) match {
                      case JsSuccess(parsed, _) =>
                        metrics.recordBridgeRequest("ping", "200", durSec)
                        BridgePingOk(parsed, durMs)
                      case JsError(errs) =>
                        metrics.recordBridgeRequest("ping", "parse_error", durSec)
                        val msg = s"invalid bridge ping JSON: ${JsError.toJson(errs)}"
                        logger.warn(s"bridge ping failed: $msg")
                        BridgePingHttpError(200, msg, durMs)
                    }
                  case Failure(e) =>
                    metrics.recordBridgeRequest("ping", "parse_error", durSec)
                    val msg = s"invalid JSON from bridge ping: ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}"
                    logger.warn(s"bridge ping failed: $msg")
                    BridgePingHttpError(200, msg, durMs)
                }
              case status =>
                metrics.recordBridgeRequest("ping", statusLabel(status), durSec)
                val bodyDetail = Try((Json.parse(resp.bodyAsBytes.toArray) \ "error").asOpt[String]).toOption.flatten
                  .map(_.trim).filter(_.nonEmpty)
                val detail = bodyDetail.orElse(Option(resp.statusText).map(_.trim).filter(_.nonEmpty)).getOrElse(s"HTTP $status")
                logger.warn(s"bridge ping returned HTTP $status: $detail")
                BridgePingHttpError(status, detail, durMs)
            }
          }
          .recover { case NonFatal(e) =>
            val durSec = elapsedSec(t0)
            val durMs = durSec * 1000.0
            metrics.recordBridgeRequest("ping", "error", durSec)
            val msg = Option(e.getMessage).map(_.trim).filter(_.nonEmpty).getOrElse(e.getClass.getSimpleName)
            logger.warn(s"bridge ping failed: $msg", e)
            BridgePingTransportError(msg, durMs)
          }
    }

  def getCompileAssets(testingId: Long): Future[Option[CompileOutput]] =
    config match {
      case Some(cfg) if testingId > 0 =>
        val t0 = System.nanoTime()
        authRequest(cfg, s"/api/v1/testings/$testingId/compile", 15.seconds, Seq("limit" -> "65536"))
          .get()
          .map { resp =>
            resp.status match {
              case 200 =>
                Try(Json.parse(resp.bodyAsBytes.toArray)) match {
                  case Success(json) =>
                    Outputs.parseCompileAssets(json) match {
                      case JsSuccess(out, _) =>
                        metrics.recordBridgeRequest("compile", "200", elapsedSec(t0))
                        out
                      case JsError(errs) =>
                        metrics.recordBridgeRequest("compile", "parse_error", elapsedSec(t0))
                        logger.warn(s"getCompileAssets($testingId): invalid JSON schema: ${JsError.toJson(errs)}")
                        None
                    }
                  case Failure(e) =>
                    metrics.recordBridgeRequest("compile", "parse_error", elapsedSec(t0))
                    logger.warn(s"getCompileAssets($testingId): invalid JSON body", e)
                    None
                }
              case 404 =>
                metrics.recordBridgeRequest("compile", "404", elapsedSec(t0))
                logger.info(s"getCompileAssets($testingId): 404 ${resp.statusText}")
                None
              case status =>
                metrics.recordBridgeRequest("compile", statusLabel(status), elapsedSec(t0))
                logger.warn(s"getCompileAssets($testingId): HTTP $status ${resp.statusText}")
                None
            }
          }
          .recover { case NonFatal(e) =>
            metrics.recordBridgeRequest("compile", "error", elapsedSec(t0))
            logger.warn(s"getCompileAssets($testingId) failed", e)
            None
          }
      case _ => Future.successful(None)
    }

  def getAllAssets(testingId: Long): Future[ArtifactFetch[TestingAssets]] =
    config match {
      case None => Future.successful(FetchUnconfigured)
      case Some(_) if testingId <= 0 => Future.successful(FetchFailed(s"invalid testing id: $testingId"))
      case Some(cfg) =>
        val t0 = System.nanoTime()
        authRequest(cfg, s"/api/v1/testings/$testingId/tests", 30.seconds, Seq("limit" -> "1024"))
          .get()
          .map { resp =>
            resp.status match {
              case 200 =>
                Try(Json.parse(resp.bodyAsBytes.toArray)) match {
                  case Success(json) =>
                    Outputs.parseAllAssets(json) match {
                      case JsSuccess(assets, _) =>
                        metrics.recordBridgeRequest("tests", "200", elapsedSec(t0))
                        FetchOk(assets)
                      case JsError(errs) =>
                        metrics.recordBridgeRequest("tests", "parse_error", elapsedSec(t0))
                        val msg = s"invalid bridge JSON: ${JsError.toJson(errs)}"
                        logger.warn(s"getAllAssets($testingId): $msg")
                        FetchFailed(msg)
                    }
                  case Failure(e) =>
                    metrics.recordBridgeRequest("tests", "parse_error", elapsedSec(t0))
                    val msg = s"invalid JSON from bridge: ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}"
                    logger.warn(s"getAllAssets($testingId): $msg")
                    FetchFailed(msg)
                }
              case status =>
                metrics.recordBridgeRequest("tests", statusLabel(status), elapsedSec(t0))
                val detail = Try((Json.parse(resp.bodyAsBytes.toArray) \ "error").asOpt[String]).toOption.flatten
                  .filter(_.nonEmpty)
                val msg = detail.fold(s"HTTP $status ${resp.statusText}".trim)(d => s"HTTP $status: $d")
                logger.warn(s"getAllAssets($testingId): $msg")
                FetchFailed(msg)
            }
          }
          .recover { case NonFatal(e) =>
            metrics.recordBridgeRequest("tests", "error", elapsedSec(t0))
            val msg = Option(e.getMessage).filter(_.nonEmpty).getOrElse(e.getClass.getSimpleName)
            logger.warn(s"getAllAssets($testingId) failed: $msg", e)
            FetchFailed(msg)
          }
    }

  private def streamFromBridge(endpoint: String, path: String, timeout: FiniteDuration, query: Seq[(String, String)] = Nil)
                              (onOk: WSResponse => Result): Future[Result] =
    config match {
      case None => Future.successful(Results.ServiceUnavailable("bridge unconfigured"))
      case Some(cfg) =>
        val t0 = System.nanoTime()
        authRequest(cfg, path, timeout, query).withMethod("GET").stream().flatMap { resp =>
          if (resp.status == 200) {
            metrics.recordBridgeRequest(endpoint, "200", elapsedSec(t0))
            Future.successful(onOk(resp))
          } else {
            metrics.recordBridgeRequest(endpoint, statusLabel(resp.status), elapsedSec(t0))
            val mapped = resp.status match {
              case 404 =>
                logger.info(s"bridge stream $path returned 404")
                Results.NotFound
              case 400 =>
                logger.warn(s"bridge stream $path returned 400")
                Results.BadRequest
              case status =>
                logger.warn(s"bridge stream $path returned HTTP $status ${resp.statusText}")
                Results.BadGateway
            }
            resp.bodyAsSource.runWith(Sink.ignore).map(_ => mapped).recover { case NonFatal(_) => mapped }
          }
        }.recover { case NonFatal(e) =>
          metrics.recordBridgeRequest(endpoint, "error", elapsedSec(t0))
          logger.warn(s"bridge stream $path failed", e)
          Results.BadGateway
        }
    }

  private def artifactResult(resp: WSResponse, defaultFilename: String, defaultContentType: String, defaultDispositionType: String): Result = {
    val contentLength = resp.header(HeaderNames.CONTENT_LENGTH).flatMap(s => Try(s.trim.toLong).toOption).filter(_ >= 0)
    val contentType = resp.header(HeaderNames.CONTENT_TYPE).map(_.trim).filter(_.nonEmpty).orElse(Some(defaultContentType))
    val disposition = resp.header(HeaderNames.CONTENT_DISPOSITION).map(_.trim).filter(_.nonEmpty)
      .getOrElse(s"""$defaultDispositionType; filename="$defaultFilename"""")
    val headers = Map(
      HeaderNames.CONTENT_DISPOSITION -> disposition,
      "X-Content-Type-Options" -> "nosniff",
      "Content-Security-Policy" -> "default-src 'none'"
    )
    Result(ResponseHeader(Status.OK, headers), HttpEntity.Streamed(resp.bodyAsSource, contentLength, contentType))
  }

  def streamTaskArtifact(testingId: Long, kind: String, download: Boolean): Future[Result] =
    if (config.isEmpty) Future.successful(Results.ServiceUnavailable("bridge unconfigured"))
    else if (testingId <= 0 || !Outputs.TaskArtifactKinds.contains(kind)) Future.successful(Results.BadRequest)
    else {
      val query = if (download) Seq("download" -> "1") else Nil
      val forceDownload = download || kind == "compiled"
      val defaultName = if (kind == "compiled") s"testing-$testingId-compiled.bin" else s"testing-$testingId-$kind.txt"
      val defaultCT = if (forceDownload) "application/octet-stream" else "text/plain; charset=utf-8"
      val defaultDisp = if (forceDownload) "attachment" else "inline"
      streamFromBridge("task_artifact", s"/api/v1/testings/$testingId/artifacts/$kind", 60.seconds, query) { resp =>
        artifactResult(resp, defaultName, defaultCT, defaultDisp)
      }
    }

  def streamTestArtifact(testingId: Long, testNo: Int, kind: String, download: Boolean): Future[Result] =
    if (config.isEmpty) Future.successful(Results.ServiceUnavailable("bridge unconfigured"))
    else if (testingId <= 0 || testNo <= 0 || !Outputs.TestArtifactKinds.contains(kind)) Future.successful(Results.BadRequest)
    else {
      val query = if (download) Seq("download" -> "1") else Nil
      val defaultName = s"testing-$testingId-test-$testNo-$kind.txt"
      val defaultCT = if (download) "application/octet-stream" else "text/plain; charset=utf-8"
      val defaultDisp = if (download) "attachment" else "inline"
      streamFromBridge("test_artifact", s"/api/v1/testings/$testingId/tests/$testNo/artifacts/$kind", 60.seconds, query) { resp =>
        artifactResult(resp, defaultName, defaultCT, defaultDisp)
      }
    }

  def streamArchive(testingId: Long): Future[Result] =
    if (config.isEmpty) Future.successful(Results.ServiceUnavailable("bridge unconfigured"))
    else if (testingId <= 0) Future.successful(Results.BadRequest)
    else {
      streamFromBridge("archive", s"/api/v1/testings/$testingId/archive", 120.seconds) { resp =>
        val contentLength = resp.header(HeaderNames.CONTENT_LENGTH).flatMap(s => Try(s.trim.toLong).toOption).filter(_ >= 0)
        val headers = Map(
          HeaderNames.CONTENT_DISPOSITION -> s"""attachment; filename="testing-$testingId.zip"""",
          "X-Content-Type-Options" -> "nosniff",
          "Content-Security-Policy" -> "default-src 'none'"
        )
        Result(ResponseHeader(Status.OK, headers), HttpEntity.Streamed(resp.bodyAsSource, contentLength, Some("application/zip")))
      }
    }
}

object BridgeOutputs {
  def fromConfig(cfg: Configuration, ws: WSClient, metrics: _root_.metrics.QfMetrics = _root_.metrics.QfMetrics.noop)(implicit ec: ExecutionContext, mat: Materializer): BridgeOutputs =
    new BridgeOutputs(BridgeConfig.fromConfig(cfg), ws, metrics)
}
