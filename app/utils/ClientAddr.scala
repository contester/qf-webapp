package utils

import java.net.InetAddress

import com.github.tminglei.slickpg.InetString
import com.google.common.net.InetAddresses

import scala.util.control.NonFatal

/** Strict, DNS-free parser for client IP addresses stored in PostgreSQL INET columns. */
object ClientAddr {
  def parseInet(raw: String): Option[InetString] = {
    if (raw == null) None
    else {
      val trimmed = raw.trim
      val unbracketed =
        if (trimmed.startsWith("[")) {
          if (trimmed.endsWith("]") && trimmed.length >= 2) {
            val inner = trimmed.substring(1, trimmed.length - 1).trim
            if (inner.contains(':')) inner else ""
          } else ""
        } else trimmed

      val host = {
        val pct = unbracketed.indexOf('%')
        if (pct >= 0) {
          if (unbracketed.contains(':') && pct < unbracketed.length - 1) unbracketed.substring(0, pct)
          else ""
        } else unbracketed
      }

      if (host.isEmpty || !InetAddresses.isInetAddress(host)) None
      else try {
        val addr = InetAddress.getByName(host)
        Some(InetString(InetAddresses.toAddrString(addr)))
      } catch {
        case NonFatal(_) => None
      }
    }
  }
}
