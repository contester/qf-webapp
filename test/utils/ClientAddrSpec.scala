package utils

import com.github.tminglei.slickpg.InetString
import org.scalatest.funsuite.AnyFunSuite

class ClientAddrSpec extends AnyFunSuite {
  test("parses and normalizes valid IPv4 addresses") {
    assert(ClientAddr.parseInet("192.0.2.10") == Some(InetString("192.0.2.10")))
    assert(ClientAddr.parseInet("  127.0.0.1 \t") == Some(InetString("127.0.0.1")))
    assert(ClientAddr.parseInet("0.0.0.0") == Some(InetString("0.0.0.0")))
  }

  test("parses IPv6 addresses, strips brackets and zone IDs, and unmaps IPv4-mapped IPv6") {
    assert(ClientAddr.parseInet("::1") == Some(InetString("::1")))
    assert(ClientAddr.parseInet("[::1]") == Some(InetString("::1")))
    assert(ClientAddr.parseInet("  [2001:DB8::1]  ") == Some(InetString("2001:db8::1")))
    assert(ClientAddr.parseInet("fe80::1%eth0") == Some(InetString("fe80::1")))
    assert(ClientAddr.parseInet("[fe80::1%eth0]") == Some(InetString("fe80::1")))
    assert(ClientAddr.parseInet("::ffff:192.0.2.10") == Some(InetString("192.0.2.10")))
  }

  test("rejects malformed, hostname, CIDR, port, or non-canonical inputs without throwing") {
    val bad = Seq(
      null,
      "",
      "   ",
      "localhost",
      "example.com",
      "127.1",
      "010.0.0.1",
      "256.1.1.1",
      "192.0.2.1/24",
      "192.0.2.1:8080",
      "[127.0.0.1]",
      "127.0.0.1%eth0",
      "fe80::1%",
      "[::1",
      "::1]",
      ":::",
      "2001:db8::1/64"
    )
    for (raw <- bad) {
      assert(ClientAddr.parseInet(raw).isEmpty, s"expected None for '$raw'")
    }
  }
}
