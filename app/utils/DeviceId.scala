package utils

import java.util.UUID

import play.api.libs.typedmap.TypedKey
import play.api.mvc.{Cookie, EssentialAction, EssentialFilter, RequestHeader}

import scala.concurrent.ExecutionContext
import scala.util.Try

/** First-party long-lived device identifier cookie (`qf_did`) attached to every incoming request. */
object DeviceId {
  val CookieName: String = "qf_did"
  val AttrKey: TypedKey[UUID] = TypedKey[UUID]("deviceId")
  val MaxAgeSeconds: Int = 365 * 24 * 3600

  def fromRequest(implicit req: RequestHeader): Option[UUID] =
    req.attrs.get(AttrKey).orElse(req.cookies.get(CookieName).flatMap(c => parseUuid(c.value)))

  def parseUuid(raw: String): Option[UUID] =
    if (raw == null) None
    else {
      val s = raw.trim
      if (s.length != 36) None
      else Try(UUID.fromString(s)).toOption.filter(_.toString.equalsIgnoreCase(s))
    }
}

/** Ensures every request carries a valid `DeviceId.AttrKey`, minting and setting `qf_did` when missing or invalid. */
class DeviceIdFilter(implicit ec: ExecutionContext) extends EssentialFilter {
  override def apply(next: EssentialAction): EssentialAction = EssentialAction { rh =>
    rh.cookies.get(DeviceId.CookieName).flatMap(c => DeviceId.parseUuid(c.value)) match {
      case Some(existing) =>
        next(rh.addAttr(DeviceId.AttrKey, existing))
      case None =>
        val id = UUID.randomUUID()
        val cookie = Cookie(
          name = DeviceId.CookieName,
          value = id.toString,
          maxAge = Some(DeviceId.MaxAgeSeconds),
          path = "/",
          httpOnly = true,
          secure = rh.secure,
          sameSite = Some(Cookie.SameSite.Lax)
        )
        next(rh.addAttr(DeviceId.AttrKey, id)).map(_.withCookies(cookie))
    }
  }
}
