package utils

import java.util.Locale

/** Concise User-Agent summarization (matching teacher-web's anticheat.ParseUA) and upload filename sanitization. */
object UserAgentSummary {
  private case class Rule(needle: String, label: String)

  private val scriptRules = Seq(
    Rule("curl/", "Скрипт / curl"),
    Rule("python-requests", "Скрипт / python"),
    Rule("python-urllib", "Скрипт / python"),
    Rule("python-httpx", "Скрипт / python"),
    Rule("httpx", "Скрипт / httpx"),
    Rule("go-http-client", "Скрипт / go"),
    Rule("wget/", "Скрипт / wget"),
    Rule("postmanruntime", "Скрипт / Postman")
  )

  // Order matters: Android contains "Linux", iOS contains "Mac OS X", CrOS often includes "X11".
  private val osRules = Seq(
    Rule("windows", "Windows"),
    Rule("android", "Android"),
    Rule("iphone", "iOS"),
    Rule("ipad", "iOS"),
    Rule("ipod", "iOS"),
    Rule("cros", "ChromeOS"),
    Rule("macintosh", "macOS"),
    Rule("mac os x", "macOS"),
    Rule("macos", "macOS"),
    Rule("linux", "Linux"),
    Rule("x11", "Linux")
  )

  // Order matters: Edge/Yandex/Opera/Firefox often also carry Chrome/ or Safari/ tokens.
  private val browserRules = Seq(
    Rule("yabrowser", "Yandex"),
    Rule("yandex", "Yandex"),
    Rule("edg/", "Edge"),
    Rule("edga/", "Edge"),
    Rule("edgios/", "Edge"),
    Rule("edge/", "Edge"),
    Rule("opr/", "Opera"),
    Rule("opera", "Opera"),
    Rule("firefox/", "Firefox"),
    Rule("fxios/", "Firefox"),
    Rule("chrome/", "Chrome"),
    Rule("crios/", "Chrome"),
    Rule("safari/", "Safari")
  )

  private def matchRule(low: String, rules: Seq[Rule], fallback: String): String =
    rules.find(r => low.contains(r.needle)).map(_.label).getOrElse(fallback)

  def summarize(ua: String): String = {
    val trimmed = if (ua == null) "" else ua.trim
    if (trimmed.isEmpty) "Неизвестно"
    else {
      val low = trimmed.toLowerCase(Locale.ROOT)
      scriptRules.find(r => low.contains(r.needle)).map(_.label).getOrElse {
        if (low == "curl") "Скрипт / curl"
        else if (low == "wget") "Скрипт / wget"
        else s"${matchRule(low, osRules, "Другая ОС")} / ${matchRule(low, browserRules, "Другой браузер")}"
      }
    }
  }

  def sanitizeFilename(raw: String): String = {
    if (raw == null) ""
    else {
      val lastSep = math.max(raw.lastIndexOf('/'), raw.lastIndexOf('\\'))
      val base = if (lastSep >= 0) raw.substring(lastSep + 1) else raw
      base.filter(c => c >= 0x20 && c != 0x7f).trim.take(128)
    }
  }
}
