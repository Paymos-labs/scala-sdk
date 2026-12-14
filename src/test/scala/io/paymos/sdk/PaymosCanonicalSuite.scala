package io.paymos.sdk

import java.nio.charset.StandardCharsets
import munit.FunSuite

final class PaymosCanonicalSuite extends FunSuite:

  test("conformance vector: post_signing") {
    val body = """{"amount":"10.00"}"""
    val bodyBytes = body.getBytes(StandardCharsets.UTF_8)

    assertEquals(
      PaymosCanonical.sha256Hex(bodyBytes),
      "e9eb495accbce2a0e95bbe079b9f9e42ccae20371c1516e3ed3036d2a787cf53"
    )

    val signed = PaymosCanonical.signRequest(
      apiKey = "pk_test_key",
      apiSecret = "sk_test_secret",
      method = "POST",
      path = "/v1/invoices",
      query = "",
      bodyBytes = bodyBytes,
      timestamp = "1700000000"
    )

    assertEquals(signed.signature, "AS+pbf8GlSGee9Oh5XhpasBpXB488AGEoqjDMx+dwak=")
    assertEquals(
      signed.authorization,
      "HMAC-SHA256 pk_test_key:AS+pbf8GlSGee9Oh5XhpasBpXB488AGEoqjDMx+dwak="
    )
    assertEquals(signed.timestamp, "1700000000")
    assertEquals(
      signed.toHeaderMap,
      Map(
        "Authorization" -> "HMAC-SHA256 pk_test_key:AS+pbf8GlSGee9Oh5XhpasBpXB488AGEoqjDMx+dwak=",
        "X-Request-Timestamp" -> "1700000000"
      )
    )
  }

  test("conformance vector: post_empty_body_signing uses empty string body hash (never sha256 empty)") {
    val signed = PaymosCanonical.signRequest(
      apiKey = "pk_test_key",
      apiSecret = "sk_test_secret",
      method = "post",
      path = "/v1/invoices/inv_74BPZFhr9qy9Uz2fbRkdJX/cancel",
      query = "",
      bodyBytes = Array.emptyByteArray,
      timestamp = "1700000000"
    )

    assertEquals(signed.signature, "3vOr/bIyVDPQWapX33E1H5tdzAseP+orHIX0q/HNuR8=")
    assertEquals(
      signed.authorization,
      "HMAC-SHA256 pk_test_key:3vOr/bIyVDPQWapX33E1H5tdzAseP+orHIX0q/HNuR8="
    )
  }

  test("conformance vector: get_query_signing and canonicalQuery sorting") {
    val query = PaymosCanonical.canonicalQuery(
      Seq(
        "status" -> "paid_over",
        "project_id" -> "prj/a",
        "limit" -> "50",
        "status" -> "paid"
      )
    )
    assertEquals(query, "?limit=50&project_id=prj%2Fa&status=paid&status=paid_over")

    val signed = PaymosCanonical.signRequest(
      apiKey = "pk_test_key",
      apiSecret = "sk_test_secret",
      method = "GET",
      path = "/v1/invoices",
      query = query,
      bodyBytes = Array.emptyByteArray,
      timestampEpochSeconds = 1700000000L
    )

    assertEquals(signed.signature, "O8M5GGSzzJAgj5w1jDViIWS4njJvohvnZi7+twuG+e0=")
    assertEquals(
      signed.authorization,
      "HMAC-SHA256 pk_test_key:O8M5GGSzzJAgj5w1jDViIWS4njJvohvnZi7+twuG+e0="
    )
  }

  test("encodeRfc3986 preserves unreserved characters and percent-encodes UTF-8 uppercase") {
    assertEquals(
      PaymosCanonical.encodeRfc3986("AZaz09-._~"),
      "AZaz09-._~"
    )
    assertEquals(PaymosCanonical.encodeRfc3986("a b/*~+"), "a%20b%2F%2A~%2B")
    assertEquals(PaymosCanonical.encodeRfc3986("café"), "caf%C3%A9")
    assertEquals(PaymosCanonical.canonicalQuery(Seq.empty), "")
  }

  test("signRequest rejects malformed credentials, control chars, colons, bad paths and timestamps") {
    val emptyBody = Array.emptyByteArray

    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("", "secret", "GET", "/v1/time", "", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk:colon", "secret", "GET", "/v1/time", "", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk\nkey", "secret", "GET", "/v1/time", "", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk key", "secret", "GET", "/v1/time", "", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test", "", "GET", "/v1/time", "", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test", "sec\r\nret", "GET", "/v1/time", "", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test", "sec\u0000ret", "GET", "/v1/time", "", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test", "secret", "GET", "v1/time", "", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test", "secret", "GET", "/v1/time?a=1", "", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test", "secret", "GET", "/v1/time", "a=1", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test", "secret", "G3T", "/v1/time", "", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test", "secret", "GET", "/v1/time", "", emptyBody, "01700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test", "secret", "GET", "/v1/time", "", emptyBody, -1L)
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.encodeRfc3986("\uD800")
    )
    // M-04: non-ASCII, C1 control chars, backslash in path, and non-ASCII in query
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test_\u00e9", "secret", "GET", "/v1/time", "", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test_\u00a0", "secret", "GET", "/v1/time", "", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test", "sec\u0085ret", "GET", "/v1/time", "", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test", "sec\uD800ret", "GET", "/v1/time", "", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test", "secret", "GET", "/v1\\time", "", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test", "secret", "GET", "/v1/caf\u00e9", "", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test", "secret", "GET", "/v1/time", "?a=\u00e9", emptyBody, "1700000000")
    )
    intercept[IllegalArgumentException](
      PaymosCanonical.signRequest("pk_test", "secret", "GET", "/v1/time", "?a=\u00a0", emptyBody, "1700000000")
    )
    // L-02: null tuple inside canonicalQuery
    intercept[IllegalArgumentException](
      PaymosCanonical.canonicalQuery(Seq[(String, String)](null))
    )
  }
