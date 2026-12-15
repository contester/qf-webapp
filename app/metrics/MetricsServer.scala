package metrics

import io.prometheus.metrics.expositionformats.PrometheusTextFormatWriter
import io.prometheus.metrics.model.registry.PrometheusRegistry
import play.api.{Configuration, Logging}

import java.io.ByteArrayOutputStream
import java.net.{InetSocketAddress, StandardProtocolFamily, UnixDomainSocketAddress}
import java.nio.ByteBuffer
import java.nio.channels.{SelectionKey, Selector, ServerSocketChannel, SocketChannel}
import java.nio.charset.StandardCharsets
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.{ArrayBlockingQueue, ThreadFactory, ThreadPoolExecutor, TimeUnit}
import scala.util.Try
import scala.util.control.NonFatal

/**
  * Lightweight hardened HTTP/1.1 `/metrics` server supporting Unix domain sockets (`unix:/path` or `/path`)
  * and TCP (`host:port` or `:port`), using an isolated `PrometheusRegistry`.
  */
final class MetricsServer private (
  channel: ServerSocketChannel,
  unixSocketPath: Option[Path],
  registry: PrometheusRegistry
) extends AutoCloseable with Logging {

  private val writer = PrometheusTextFormatWriter.builder().build()
  @volatile private var running = true

  def localAddress: java.net.SocketAddress = channel.getLocalAddress

  private val workers = new ThreadPoolExecutor(
    2,
    4,
    30L,
    TimeUnit.SECONDS,
    new ArrayBlockingQueue[Runnable](32),
    new ThreadFactory {
      private val n = new java.util.concurrent.atomic.AtomicInteger(1)
      override def newThread(r: Runnable): Thread = {
        val t = new Thread(r, s"qf-metrics-worker-${n.getAndIncrement()}")
        t.setDaemon(true)
        t
      }
    },
    new ThreadPoolExecutor.AbortPolicy()
  )

  private val acceptThread = new Thread(() => acceptLoop(), "qf-metrics-accept")
  acceptThread.setDaemon(true)
  acceptThread.start()

  private def acceptLoop(): Unit = {
    while (running) {
      var client: SocketChannel = null
      try {
        client = channel.accept()
        if (client != null) {
          val accepted = client
          try {
            workers.execute(() => handleClient(accepted))
          } catch {
            case NonFatal(_) =>
              Try(accepted.close())
          }
        }
      } catch {
        case _: java.nio.channels.AsynchronousCloseException | _: java.nio.channels.ClosedChannelException =>
          running = false
        case NonFatal(e) =>
          if (running) logger.warn("metrics accept error", e)
          Try(if (client != null) client.close())
      }
    }
  }

  private def handleClient(client: SocketChannel): Unit = {
    try {
      readRequestHead(client) match {
        case None =>
          writeSimpleResponse(client, "400 Bad Request", "bad request\n", Nil, sendBody = true)
        case Some((method, target)) =>
          val path = target.indexOf('?') match {
            case -1 => target
            case idx => target.substring(0, idx)
          }
          if (path != "/metrics") {
            writeSimpleResponse(client, "404 Not Found", "not found\n", Nil, sendBody = method != "HEAD")
          } else if (method != "GET" && method != "HEAD") {
            writeSimpleResponse(
              client,
              "405 Method Not Allowed",
              "method not allowed\n",
              Seq("Allow" -> "GET, HEAD"),
              sendBody = true
            )
          } else {
            val baos = new ByteArrayOutputStream(8192)
            writer.write(baos, registry.scrape())
            val body = baos.toByteArray
            val head =
              s"HTTP/1.1 200 OK\r\n" +
              s"Content-Type: ${PrometheusTextFormatWriter.CONTENT_TYPE}\r\n" +
              s"Content-Length: ${body.length}\r\n" +
              s"Cache-Control: no-store\r\n" +
              s"Connection: close\r\n\r\n"
            writeAll(client, head.getBytes(StandardCharsets.US_ASCII))
            if (method == "GET" && body.nonEmpty) {
              writeAll(client, body)
            }
          }
      }
    } catch {
      case NonFatal(e) =>
        logger.debug("metrics request handling failed", e)
    } finally {
      Try(client.close())
    }
  }

  private def readRequestHead(client: SocketChannel): Option[(String, String)] = {
    client.configureBlocking(false)
    val selector = Selector.open()
    try {
      client.register(selector, SelectionKey.OP_READ)
      val buf = new ByteArrayOutputStream(512)
      val tmp = ByteBuffer.allocate(2048)
      val deadline = System.currentTimeMillis() + MetricsServer.ReadTimeoutMs
      var done = false

      while (!done && buf.size() < MetricsServer.MaxRequestBytes) {
        val rem = deadline - System.currentTimeMillis()
        if (rem <= 0) return None
        if (selector.select(rem) == 0) return None
        selector.selectedKeys().clear()
        tmp.clear()
        val n = client.read(tmp)
        if (n < 0) return None
        if (n > 0) {
          buf.write(tmp.array(), 0, n)
          val text = new String(buf.toByteArray, StandardCharsets.ISO_8859_1)
          if (text.contains("\r\n\r\n") || text.contains("\n\n")) {
            done = true
          }
        }
      }
      if (!done) return None
      val raw = new String(buf.toByteArray, StandardCharsets.ISO_8859_1)
      val lineEnd = raw.indexOf('\n')
      val firstLine = (if (lineEnd >= 0) raw.substring(0, lineEnd) else raw).trim
      val parts = firstLine.split("\\s+")
      if (parts.length >= 2) Some((parts(0).toUpperCase(java.util.Locale.ROOT), parts(1))) else None
    } finally {
      Try(selector.close())
    }
  }

  private def writeSimpleResponse(
    client: SocketChannel,
    status: String,
    bodyText: String,
    extraHeaders: Seq[(String, String)],
    sendBody: Boolean
  ): Unit = {
    val body = bodyText.getBytes(StandardCharsets.UTF_8)
    val extra = extraHeaders.map { case (k, v) => s"$k: $v\r\n" }.mkString
    val head =
      s"HTTP/1.1 $status\r\n" +
      s"Content-Type: text/plain; charset=utf-8\r\n" +
      s"Content-Length: ${body.length}\r\n" +
      s"Cache-Control: no-store\r\n" +
      extra +
      s"Connection: close\r\n\r\n"
    writeAll(client, head.getBytes(StandardCharsets.US_ASCII))
    if (sendBody && body.nonEmpty) {
      writeAll(client, body)
    }
  }

  private def writeAll(client: SocketChannel, data: Array[Byte]): Unit = {
    val buf = ByteBuffer.wrap(data)
    val selector = Selector.open()
    try {
      client.register(selector, SelectionKey.OP_WRITE)
      val deadline = System.currentTimeMillis() + MetricsServer.WriteTimeoutMs
      while (buf.hasRemaining) {
        val rem = deadline - System.currentTimeMillis()
        if (rem <= 0) throw new java.net.SocketTimeoutException("metrics write timed out")
        if (selector.select(rem) == 0) throw new java.net.SocketTimeoutException("metrics write timed out")
        selector.selectedKeys().clear()
        client.write(buf)
      }
    } finally {
      Try(selector.close())
    }
  }

  override def close(): Unit = {
    running = false
    Try(channel.close())
    workers.shutdownNow()
    Try(acceptThread.join(1000L))
    unixSocketPath.foreach(p => Try(Files.deleteIfExists(p)))
  }
}

object MetricsServer {
  private val ReadTimeoutMs = 5000L
  private val WriteTimeoutMs = 5000L
  private val MaxRequestBytes = 16 * 1024

  def resolveListen(cfg: Configuration): Option[String] =
    cfg.getOptional[String]("metrics.listen") match {
      case Some(raw) => normalizeListen(raw)
      case None => sys.env.get("QF_METRICS_LISTEN").flatMap(normalizeListen)
    }

  private[metrics] def normalizeListen(raw: String): Option[String] = {
    if (raw == null) None
    else {
      val trimmed = raw.trim
      if (trimmed.isEmpty || trimmed.equalsIgnoreCase("off") || trimmed.equalsIgnoreCase("disabled")) None
      else Some(trimmed)
    }
  }

  def start(listen: String, registry: PrometheusRegistry): MetricsServer = {
    val trimmed = listen.trim
    if (trimmed.startsWith("unix:") || trimmed.startsWith("/")) {
      val rawPath = if (trimmed.startsWith("unix:")) trimmed.stripPrefix("unix:") else trimmed
      val sockPath = Paths.get(rawPath)
      Option(sockPath.getParent).foreach(p => Files.createDirectories(p))
      Files.deleteIfExists(sockPath)
      val ch = ServerSocketChannel.open(StandardProtocolFamily.UNIX)
      try {
        ch.bind(UnixDomainSocketAddress.of(sockPath))
        Try(Files.setPosixFilePermissions(sockPath, PosixFilePermissions.fromString("rw-rw-rw-")))
        new MetricsServer(ch, Some(sockPath), registry)
      } catch {
        case NonFatal(e) =>
          Try(ch.close())
          Try(Files.deleteIfExists(sockPath))
          throw e
      }
    } else {
      val idx = trimmed.lastIndexOf(':')
      if (idx < 0) throw new IllegalArgumentException(s"invalid metrics.listen address '$trimmed' (expected unix:/path or host:port)")
      val host = trimmed.substring(0, idx)
      val port = trimmed.substring(idx + 1).toInt
      val addr = if (host.isEmpty) new InetSocketAddress(port) else new InetSocketAddress(host, port)
      val ch = ServerSocketChannel.open()
      try {
        ch.bind(addr)
        new MetricsServer(ch, None, registry)
      } catch {
        case NonFatal(e) =>
          Try(ch.close())
          throw e
      }
    }
  }
}
