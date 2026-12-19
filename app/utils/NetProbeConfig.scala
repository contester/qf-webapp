package utils

import java.util.Locale
import java.util.regex.Pattern

import play.api.libs.json.{JsValue, Json}
import play.api.libs.typedmap.TypedKey
import play.api.mvc.{EssentialAction, EssentialFilter, RequestHeader}
import play.api.{Configuration, Logging}

/** One browser-side wide-internet reachability probe target. */
case class NetProbeTarget(
  id: String,
  kind: String,
  url: String,
  minWidth: Int = 1,
  expectedWidth: Option[Int] = None,
  expectBody: Option[String] = None,
  cacheBust: Boolean = true
)

/** Optional wide-internet reachability telemetry config loaded from `netprobe`. */
case class NetProbeConfig(
  targets: Seq[NetProbeTarget],
  timeoutMs: Int = 4000,
  intervalSec: Int = 240,
  heartbeatSec: Int = 900,
  submitStaleSec: Int = 60
) {
  val allowedTargetIds: Set[String] = targets.map(_.id).toSet

  def toClientJson(postUrl: String, submitIdOpt: Option[Long], isSubmitPage: Boolean): JsValue =
    Json.obj(
      "postUrl" -> postUrl,
      "submitId" -> submitIdOpt,
      "isSubmitPage" -> isSubmitPage,
      "timeoutMs" -> timeoutMs,
      "intervalSec" -> intervalSec,
      "heartbeatSec" -> heartbeatSec,
      "submitStaleSec" -> submitStaleSec,
      "targets" -> targets.map { t =>
        Json.obj(
          "id" -> t.id,
          "kind" -> t.kind,
          "url" -> t.url,
          "minWidth" -> t.minWidth,
          "cacheBust" -> t.cacheBust
        ) ++ t.expectedWidth.fold(Json.obj())(w => Json.obj("expectedWidth" -> w)) ++
          t.expectBody.fold(Json.obj())(b => Json.obj("expectBody" -> b))
      }
    )
}

object NetProbeConfig extends Logging {
  val AttrKey: TypedKey[NetProbeConfig] = TypedKey[NetProbeConfig]("netProbeConfig")

  private val TargetIdPattern: Pattern = Pattern.compile("^[a-z0-9_-]{1,32}$")
  private val AllowedKinds: Set[String] = Set("img", "cors")

  private def clamp(value: Int, minVal: Int, maxVal: Int): Int =
    math.max(minVal, math.min(maxVal, value))

  private def parseTarget(raw: Configuration, index: Int): Option[NetProbeTarget] = {
    val idOpt = raw.getOptional[String]("id").map(_.trim).filter(id => TargetIdPattern.matcher(id).matches())
    val kindOpt = raw.getOptional[String]("kind").map(_.trim.toLowerCase(Locale.ROOT)).filter(AllowedKinds.contains)
    val urlOpt = raw.getOptional[String]("url").map(_.trim).filter(_.startsWith("https://"))

    (idOpt, kindOpt, urlOpt) match {
      case (Some(id), Some(kind), Some(url)) =>
        val minWidth = math.max(1, raw.getOptional[Int]("minWidth").getOrElse(1))
        val expectedWidth = raw.getOptional[Int]("expectedWidth").filter { w =>
          if (w >= 1) true
          else {
            logger.warn(s"netprobe.targets[$index] ($id): ignoring non-positive expectedWidth=$w")
            false
          }
        }
        val expectBody = raw.getOptional[String]("expectBody").filter(_.nonEmpty)
        val cacheBust = raw.getOptional[Boolean]("cacheBust").getOrElse(true)
        Some(NetProbeTarget(id, kind, url, minWidth, expectedWidth, expectBody, cacheBust))
      case _ =>
        logger.warn(
          s"netprobe.targets[$index]: skipping invalid target " +
            s"(id=${raw.getOptional[String]("id")}, kind=${raw.getOptional[String]("kind")}, url=${raw.getOptional[String]("url")})"
        )
        None
    }
  }

  def fromConfig(cfg: Configuration): Option[NetProbeConfig] =
    cfg.getOptional[Configuration]("netprobe").flatMap { np =>
      val rawTargets = np.getOptional[Seq[Configuration]]("targets").getOrElse(Nil)
      val seen = scala.collection.mutable.HashSet.empty[String]
      val targets = rawTargets.zipWithIndex.flatMap { case (entry, idx) =>
        parseTarget(entry, idx).flatMap { t =>
          if (seen.add(t.id)) Some(t)
          else {
            logger.warn(s"netprobe.targets[$idx]: skipping duplicate target id '${t.id}'")
            None
          }
        }
      }
      if (targets.isEmpty) None
      else Some(NetProbeConfig(
        targets = targets,
        timeoutMs = clamp(np.getOptional[Int]("timeoutMs").getOrElse(4000), 500, 15000),
        intervalSec = clamp(np.getOptional[Int]("intervalSec").getOrElse(240), 30, 3600),
        heartbeatSec = clamp(np.getOptional[Int]("heartbeatSec").getOrElse(900), 60, 7200),
        submitStaleSec = clamp(np.getOptional[Int]("submitStaleSec").getOrElse(60), 10, 600)
      ))
    }

  def fromRequest(implicit req: RequestHeader): Option[NetProbeConfig] =
    req.attrs.get(AttrKey)
}

/** Attaches the configured browser network-probe settings to each incoming request. */
class NetProbeConfigFilter(cfg: Option[NetProbeConfig]) extends EssentialFilter {
  override def apply(next: EssentialAction): EssentialAction = EssentialAction { rh =>
    next(cfg.fold(rh)(c => rh.addAttr(NetProbeConfig.AttrKey, c)))
  }
}
