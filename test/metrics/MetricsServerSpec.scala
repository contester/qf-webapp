package metrics

import org.scalatest.funsuite.AnyFunSuite
import play.api.Configuration

import java.io.ByteArrayOutputStream
import java.net.StandardProtocolFamily
import java.net.UnixDomainSocketAddress
import java.nio.ByteBuffer
import java.nio.channels.SocketChannel
import java.nio.charset.StandardCharsets
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}
import scala.util.Try

class MetricsServerSpec extends AnyFunSuite {
  private def sendRawHttp(sockPath: Path, rawReq: String): (String, String) = {
    val ch = SocketChannel.open(StandardProtocolFamily.UNIX)
    try {
      ch.connect(UnixDomainSocketAddress.of(sockPath))
      val writeBuf = ByteBuffer.wrap(rawReq.getBytes(StandardCharsets.US_ASCII))
      while (writeBuf.hasRemaining) ch.write(writeBuf)

      val out = new ByteArrayOutputStream()
      val readBuf = ByteBuffer.allocate(4096)
      var n = ch.read(readBuf)
      while (n != -1) {
        if (n > 0) out.write(readBuf.array(), 0, n)
        readBuf.clear()
        n = ch.read(readBuf)
      }
      val full = new String(out.toByteArray, StandardCharsets.UTF_8)
      val sep = full.indexOf("\r\n\r\n")
      if (sep >= 0) (full.substring(0, sep), full.substring(sep + 4)) else (full, "")
    } finally {
      Try(ch.close())
    }
  }

  test("serves /metrics over Unix socket with 0666 mode and handles HEAD, 405, 404, and cleanup") {
    val dir = Files.createTempDirectory("qfm")
    val sockPath = dir.resolve("m.sock")
    val m = QfMetrics.live("test-uds")
    m.recordSubmit("accepted", "inline", 200)

    val srv = MetricsServer.start(s"unix:$sockPath", m.registry)
    try {
      assert(Files.exists(sockPath))
      val perms = Files.getPosixFilePermissions(sockPath)
      assert(PosixFilePermissions.toString(perms) == "rw-rw-rw-")

      val (getHeaders, getBody) = sendRawHttp(sockPath, "GET /metrics?foo=1 HTTP/1.1\r\nHost: localhost\r\n\r\n")
      assert(getHeaders.startsWith("HTTP/1.1 200 OK"), getHeaders)
      assert(getHeaders.contains("Cache-Control: no-store"), getHeaders)
      assert(getBody.contains("qf_webapp_build_info{"), getBody)
      assert(getBody.contains("qf_webapp_submits_total{method=\"inline\",outcome=\"accepted\"} 1.0"), getBody)

      val (headHeaders, headBody) = sendRawHttp(sockPath, "HEAD /metrics HTTP/1.1\r\nHost: localhost\r\n\r\n")
      assert(headHeaders.startsWith("HTTP/1.1 200 OK"), headHeaders)
      assert(headHeaders.contains("Content-Length:"), headHeaders)
      assert(headBody.isEmpty, headBody)

      val (postHeaders, _) = sendRawHttp(sockPath, "POST /metrics HTTP/1.1\r\nHost: localhost\r\n\r\n")
      assert(postHeaders.startsWith("HTTP/1.1 405 Method Not Allowed"), postHeaders)
      assert(postHeaders.contains("Allow: GET, HEAD"), postHeaders)

      val (otherHeaders, _) = sendRawHttp(sockPath, "GET /healthz HTTP/1.1\r\nHost: localhost\r\n\r\n")
      assert(otherHeaders.startsWith("HTTP/1.1 404 Not Found"), otherHeaders)
    } finally {
      srv.close()
      Try(Files.deleteIfExists(sockPath))
      Try(Files.deleteIfExists(dir))
    }
    assert(Files.notExists(sockPath))
  }

  test("explicit config metrics.listen=off disables listener") {
    assert(MetricsServer.normalizeListen("") .isEmpty)
    assert(MetricsServer.normalizeListen("off").isEmpty)
    assert(MetricsServer.normalizeListen("DISABLED").isEmpty)
    assert(MetricsServer.normalizeListen("unix:/run/qf-webapp/metrics.sock").contains("unix:/run/qf-webapp/metrics.sock"))
    assert(MetricsServer.resolveListen(Configuration("metrics.listen" -> "off")).isEmpty)
    assert(MetricsServer.resolveListen(Configuration("metrics.listen" -> "127.0.0.1:0")).contains("127.0.0.1:0"))
  }
}
