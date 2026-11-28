package utils

import play.api.Configuration
import play.api.libs.typedmap.TypedKey
import play.api.mvc.{EssentialAction, EssentialFilter, RequestHeader}

/** Optional environment banner (e.g., staging/test indicator) configured via `banner`. */
object EnvBanner {
  val AttrKey: TypedKey[String] = TypedKey[String]("envBanner")

  def fromConfig(cfg: Configuration): Option[String] =
    cfg.getOptional[String]("banner").map(_.trim).filter(_.nonEmpty)

  def fromRequest(implicit req: RequestHeader): Option[String] =
    req.attrs.get(AttrKey).map(_.trim).filter(_.nonEmpty)
}

/** Attaches the configured environment banner text to each incoming request. */
class EnvBannerFilter(banner: Option[String]) extends EssentialFilter {
  override def apply(next: EssentialAction): EssentialAction = EssentialAction { rh =>
    next(banner.fold(rh)(b => rh.addAttr(EnvBanner.AttrKey, b)))
  }
}
