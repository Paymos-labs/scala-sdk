package io.paymos.sdk

import munit.FunSuite

final class PaymosSecuritySuite extends FunSuite:

  test("validateBaseUrl accepts canonical https origins and conditional localhost http") {
    assertEquals(PaymosSecurity.validateBaseUrl("https://api.paymos.io"), "https://api.paymos.io")
    assertEquals(PaymosSecurity.validateBaseUrl("https://api.paymos.io/"), "https://api.paymos.io")
    assertEquals(
      PaymosSecurity.validateBaseUrl("http://127.0.0.1:8080/", allowInsecureLocalhost = true),
      "http://127.0.0.1:8080"
    )
    assertEquals(
      PaymosSecurity.validateBaseUrl("http://localhost:9000", allowInsecureLocalhost = true),
      "http://localhost:9000"
    )
  }

  test("validateBaseUrl rejects insecure origins, userinfo, paths, queries, fragments, and whitespace") {
    val rejectedDefault = Seq(
      "",
      "http://api.paymos.io",
      "http://127.0.0.1:8080",
      "http://localhost:8080",
      "ftp://api.paymos.io",
      "https://user:pass@api.paymos.io",
      "https://api.paymos.io/v1",
      "https://api.paymos.io//",
      "https://api.paymos.io?x=1",
      "https://api.paymos.io#frag",
      " https://api.paymos.io",
      "https://api.paymos.io ",
      "https://api.paymos.io\r\n",
      "https://api.paymos.io\\bad"
    )
    rejectedDefault.foreach { url =>
      intercept[IllegalArgumentException](PaymosSecurity.validateBaseUrl(url))
    }

    // Even with allowInsecureLocalhost = true, remote HTTP hosts are rejected
    intercept[IllegalArgumentException](
      PaymosSecurity.validateBaseUrl("http://api.paymos.io", allowInsecureLocalhost = true)
    )
    intercept[IllegalArgumentException](
      PaymosSecurity.validateBaseUrl("http://127.0.0.2:8080", allowInsecureLocalhost = true)
    )
  }

  test("validatePathId accepts clean resource IDs and rejects traversal or control characters") {
    assertEquals(
      PaymosSecurity.validatePathId("inv_74BPZFhr9qy9Uz2fbRkdJX", "invoiceId"),
      "inv_74BPZFhr9qy9Uz2fbRkdJX"
    )
    assertEquals(PaymosSecurity.validatePathId("a" * 128), "a" * 128)

    val rejected = Seq(
      "",
      "   ",
      "a" * 129,
      "inv/1",
      "inv\\1",
      "..",
      ".",
      "inv..1",
      "inv%2f1",
      "inv?x=1",
      "inv#frag",
      "inv 1",
      "inv\n1",
      "inv\u00001",
      "\uD800"
    )
    rejected.foreach { id =>
      intercept[IllegalArgumentException](PaymosSecurity.validatePathId(id, "invoiceId"))
    }
  }

  test("validateCheckoutUrl allows canonical paymos checkout origins and rejects attacks") {
    val allowed = Seq(
      "https://checkout.paymos.io/invoice/inv_123",
      "https://pay.paymos.io/i/inv_123",
      "https://paymos.io",
      "https://paymos.io/docs/overview",
      "https://checkout.paymos.io/invoice/inv_123?lang=en"
    )
    allowed.foreach { url =>
      assertEquals(PaymosSecurity.validateCheckoutUrl(url), url)
    }

    val rejected = Seq(
      "",
      "http://checkout.paymos.io/invoice/inv_123",
      "https://checkout.paymos.io:443/invoice/inv_123",
      "https://checkout.paymos.io:8443/invoice/inv_123",
      "https://checkout.paymos.io:/invoice/inv_123",
      "https://user@checkout.paymos.io/invoice/inv_123",
      "https://evil.example/invoice/inv_123",
      "https://evilpaymos.io/invoice/inv_123",
      "https://paymos.io.evil.example/invoice/inv_123",
      "https://checkout.paymos.io./invoice/inv_123",
      "https://-bad.paymos.io/invoice/inv_123",
      "https://checkout.paymos.io/invoice/../admin",
      "https://checkout.paymos.io/invoice/%2e%2e/admin",
      "https://checkout.paymos.io/invoice/%2E/admin",
      "https://checkout.paymos.io/invoice/a%2fb",
      "https://checkout.paymos.io/invoice/a%5cb",
      "https://checkout.paymos.io/invoice/%252e%252e/admin",
      "https://checkout.paymos.io//invoice/inv_123",
      "https://checkout.paymos.io/invoice/inv_123\r\n",
      " https://checkout.paymos.io/invoice/inv_123",
      // M-04: non-ASCII, NBSP, BOM, C1 controls, malformed % escapes, and %00-%1F/%7F anywhere in URL
      "https://checkout.paymos.io/invoice/inv_\u00a0",
      "\uFEFFhttps://checkout.paymos.io/invoice/inv_123",
      "https://checkout.paymos.io/invoice/inv_\u0085",
      "https://checkout.paymos.io/invoice/caf\u00e9",
      "https://checkout.paymos.io/invoice/inv%2",
      "https://checkout.paymos.io/invoice/inv%ZZ",
      "https://checkout.paymos.io/invoice/inv?x=%",
      "https://checkout.paymos.io/invoice/inv?x=%00",
      "https://checkout.paymos.io/invoice/inv?x=%0A",
      "https://checkout.paymos.io/invoice/inv?x=%0d",
      "https://checkout.paymos.io/invoice/inv?x=%1f",
      "https://checkout.paymos.io/invoice/inv#frag%7F",
      "https://checkout.paymos.io/invoice/inv%00"
    )
    rejected.foreach { url =>
      intercept[IllegalArgumentException](PaymosSecurity.validateCheckoutUrl(url))
    }

    // M-04: validateBaseUrl rejects C1 control and NBSP
    intercept[IllegalArgumentException](PaymosSecurity.validateBaseUrl("https://api.paymos.io\u00a0"))
    intercept[IllegalArgumentException](PaymosSecurity.validateBaseUrl("https://api.paymos.io\u0085"))
  }
