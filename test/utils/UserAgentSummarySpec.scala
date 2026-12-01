package utils

import org.scalatest.funsuite.AnyFunSuite

class UserAgentSummarySpec extends AnyFunSuite {
  test("summarize classifies scripts, desktop and mobile OS/browser combinations matching teacher-web") {
    val cases = Seq(
      "" -> "Неизвестно",
      "   " -> "Неизвестно",
      (null: String) -> "Неизвестно",
      "curl/8.5.0" -> "Скрипт / curl",
      "curl" -> "Скрипт / curl",
      "python-requests/2.31.0" -> "Скрипт / python",
      "Python-urllib/3.12" -> "Скрипт / python",
      "python-httpx/0.27.0" -> "Скрипт / python",
      "Go-http-client/1.1" -> "Скрипт / go",
      "Wget/1.21.4" -> "Скрипт / wget",
      "wget" -> "Скрипт / wget",
      "PostmanRuntime/7.36.1" -> "Скрипт / Postman",
      "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 Chrome/120.0.0.0 Safari/537.36" -> "Windows / Chrome",
      "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 Chrome/120.0.0.0 YaBrowser/24.1.0.0 Safari/537.36" -> "Windows / Yandex",
      "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 Chrome/120.0.0.0 Safari/537.36 Edg/120.0.0.0" -> "Windows / Edge",
      "Mozilla/5.0 (X11; Linux x86_64; rv:122.0) Gecko/20100101 Firefox/122.0" -> "Linux / Firefox",
      "Mozilla/5.0 (Macintosh; Intel Mac OS X 14_2) AppleWebKit/605.1.15 Version/17.2 Safari/605.1.15" -> "macOS / Safari",
      "Mozilla/5.0 (Linux; Android 14; Pixel 8) AppleWebKit/537.36 Chrome/120.0.0.0 Mobile Safari/537.36" -> "Android / Chrome",
      "Mozilla/5.0 (iPhone; CPU iPhone OS 17_2 like Mac OS X) AppleWebKit/605.1.15 Version/17.2 Mobile/15E148 Safari/604.1" -> "iOS / Safari",
      "CustomClient/1.0" -> "Другая ОС / Другой браузер"
    )
    for ((ua, expected) <- cases) {
      assert(UserAgentSummary.summarize(ua) == expected, s"UA='$ua'")
    }
  }

  test("sanitizeFilename extracts basename across UNIX and Windows separators, strips controls, trims, and caps at 128 chars") {
    assert(UserAgentSummary.sanitizeFilename(null) == "")
    assert(UserAgentSummary.sanitizeFilename("") == "")
    assert(UserAgentSummary.sanitizeFilename("/home/user/src/solution.cpp") == "solution.cpp")
    assert(UserAgentSummary.sanitizeFilename("C:\\Users\\Alice\\Desktop\\main.py") == "main.py")
    assert(UserAgentSummary.sanitizeFilename("dir/sub\\file\u0000name\r\n\u007f.txt  ") == "filename.txt")
    assert(UserAgentSummary.sanitizeFilename("dir/") == "")
    assert(UserAgentSummary.sanitizeFilename("dir\\") == "")
    val longName = "a" * 150 + ".cpp"
    val sanitized = UserAgentSummary.sanitizeFilename("/tmp/" + longName)
    assert(sanitized.length == 128 && sanitized == "a" * 128)
  }
}
