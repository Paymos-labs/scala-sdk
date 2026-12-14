package io.paymos.sdk

import com.sun.net.httpserver.HttpExchange
import com.sun.net.httpserver.HttpServer
import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets
import java.time.Clock
import java.time.Duration
import java.time.Instant
import java.time.ZoneOffset
import java.time.format.DateTimeFormatter
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.Executors
import java.util.concurrent.atomic.AtomicInteger
import munit.FunSuite
import scala.jdk.CollectionConverters.*

final class PaymosClientSuite extends FunSuite:

  private val TestApiKey = "pk_test_key"
  private val TestApiSecret = "sk_test_secret_never_leak"
  private val FixedClock = Clock.fixed(Instant.ofEpochSecond(1700000000L), ZoneOffset.UTC)

  private def withServer(handler: HttpExchange => Unit)(body: String => Unit): Unit =
    val server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
    val pool = Executors.newCachedThreadPool()
    server.setExecutor(pool)
    server.createContext(
      "/",
      (exchange: HttpExchange) => handler(exchange)
    )
    server.start()
    val baseUrl = s"http://127.0.0.1:${server.getAddress.getPort}"
    try body(baseUrl)
    finally
      server.stop(0)
      pool.shutdownNow()

  private def sendJson(
      exchange: HttpExchange,
      status: Int,
      json: String,
      extraHeaders: Seq[(String, String)] = Seq.empty
  ): Unit =
    val bytes = json.getBytes(StandardCharsets.UTF_8)
    exchange.getResponseHeaders.set("Content-Type", "application/json; charset=utf-8")
    extraHeaders.foreach { case (k, v) => exchange.getResponseHeaders.add(k, v) }
    exchange.sendResponseHeaders(status, bytes.length.toLong)
    val out = exchange.getResponseBody
    out.write(bytes)
    out.close()

  private def verifyWireHmac(exchange: HttpExchange, bodyBytes: Array[Byte]): Unit =
    val auth = exchange.getRequestHeaders.getFirst("Authorization")
    val ts = exchange.getRequestHeaders.getFirst("X-Request-Timestamp")
    val ua = exchange.getRequestHeaders.getFirst("User-Agent")
    assert(ua != null && ua.startsWith("paymos-scala/"), s"Unexpected User-Agent: $ua")
    val rawUri = exchange.getRequestURI
    val path = rawUri.getRawPath
    val rawQuery = Option(rawUri.getRawQuery).filter(_.nonEmpty).map(q => s"?$q").getOrElse("")
    val expected = PaymosCanonical.signRequest(
      apiKey = TestApiKey,
      apiSecret = TestApiSecret,
      method = exchange.getRequestMethod,
      path = path,
      query = rawQuery,
      bodyBytes = bodyBytes,
      timestamp = ts
    )
    assertEquals(auth, expected.authorization, s"Wire HMAC mismatch for ${exchange.getRequestMethod} $path$rawQuery")

  private def newTestClient(
      baseUrl: String,
      maxRetries: Int = 2,
      baseDelayMs: Long = 10L,
      requestTimeout: Duration = Duration.ofSeconds(5),
      maxResponseBytes: Int = PaymosConfig.DefaultMaxResponseBytes
  ): PaymosClient =
    new PaymosClient(
      PaymosConfig(
        apiKey = TestApiKey,
        apiSecret = TestApiSecret,
        baseUrl = baseUrl,
        requestTimeout = requestTimeout,
        maxRetries = maxRetries,
        baseDelayMs = baseDelayMs,
        maxResponseBytes = maxResponseBytes,
        allowInsecureLocalhost = true,
        clock = FixedClock
      )
    )

  test("all 25 canonical operations verify wire HMAC, empty POST hashes, and product line items") {
    val recorded = new ConcurrentLinkedQueue[(String, String, String)]()

    withServer { ex =>
      val bodyBytes = ex.getRequestBody.readAllBytes()
      verifyWireHmac(ex, bodyBytes)
      val path = ex.getRequestURI.getRawPath
      val query = Option(ex.getRequestURI.getRawQuery).filter(_.nonEmpty).map("?" + _).getOrElse("")
      val bodyStr = new String(bodyBytes, StandardCharsets.UTF_8)
      recorded.add((ex.getRequestMethod, path + query, bodyStr))

      if path == "/v1/balances" then
        sendJson(ex, 200, """[{"currency":"USDT","available":"125.50"}]""")
      else if path.endsWith("/invoices") && ex.getRequestMethod == "GET" then
        sendJson(ex, 200, """{"items":[{"invoice_id":"inv_1"}],"next_cursor":null}""")
      else if path.endsWith("/withdrawals") && ex.getRequestMethod == "GET" then
        sendJson(ex, 200, """{"items":[{"withdrawal_id":"wdr_1"}],"next_cursor":null}""")
      else if path.endsWith("/refunds") && ex.getRequestMethod == "GET" then
        sendJson(ex, 200, """{"items":[{"withdrawal_id":"wdr_2"}],"next_cursor":null}""")
      else if path.endsWith("/payment-channels") && ex.getRequestMethod == "GET" then
        sendJson(ex, 200, """{"items":[{"id":"pch_1"}],"next_cursor":null}""")
      else if path.endsWith("/payment-channel-deposits") && ex.getRequestMethod == "GET" then
        sendJson(ex, 200, """{"items":[{"id":"pcd_1"}],"next_cursor":"cur_next"}""")
      else
        sendJson(ex, 200, """{"ok":true,"id":"res_1"}""")
    } { baseUrl =>
      val client = newTestClient(baseUrl)
      try
        // 1. system.time
        assertEquals(client.system.time().getBoolean("ok"), Some(true))

        // 2-7. invoices (create single+multi product, legacy, get, list, cancel empty body, confirmPayment, simulatePayment)
        client.invoices.create(
          CreateInvoiceRequest(
            projectId = "prj_1",
            amount = "59.00",
            currency = "USD",
            externalOrderId = "order-multi",
            products = Some(
              Seq(
                InvoiceProduct("Studio Pro", 2, "24.50", Some("One-month access")),
                InvoiceProduct("Priority Support", 1, "12.00")
              )
            )
          )
        )
        client.invoices.create(
          CreateInvoiceRequest(
            projectId = "prj_1",
            amount = "30.00",
            currency = "USD",
            externalOrderId = "order-legacy"
          )
        )
        client.invoices.get("inv_1")
        client.invoices.list(
          InvoiceListOptions(
            limit = Some(50),
            projectId = Some("prj/a"),
            statuses = Seq("paid_over", "paid")
          )
        )
        client.invoices.cancel("inv_74BPZFhr9qy9Uz2fbRkdJX", "customer requested")
        client.invoices.confirmPayment("inv_1", "USDT", "TRC20")
        client.invoices.simulatePayment("inv_1", "paid_late")

        // 8-12. withdrawals
        client.withdrawals.create(
          CreateWithdrawalRequest("TAddr1", "TRC20", "USDT", "10.00", "wdr-ord-1")
        )
        client.withdrawals.get("wdr_1")
        client.withdrawals.list(WithdrawalListOptions(limit = Some(25)))
        client.withdrawals.cancel("wdr_1", "operator cancelled")
        client.withdrawals.simulateCompletion("wdr_1")

        // 13-16. refunds
        client.refunds.create("inv_74BPZFhr9qy9Uz2fbRkdJX", "full", "refund-order-1")
        client.refunds.list(
          RefundListOptions(
            invoiceId = Some("inv_1"),
            createdFrom = Some("2026-01-01T00:00:00Z"),
            createdTo = Some("2026-02-01T00:00:00Z")
          )
        )
        client.refunds.get("wdr_2")
        client.refunds.simulate("wdr_2", "completed")

        // 17. balances
        val balances = client.balances.get()
        assertEquals(balances.length, 1)
        assertEquals(balances.head.path("currency"), Some(JsonValue.JStr("USDT")))

        // 18-23. paymentChannels
        client.paymentChannels.create(CreatePaymentChannelRequest("prj_1", "customer_42"))
        client.paymentChannels.get("pch_1")
        client.paymentChannels.list(PaymentChannelListOptions(externalId = Some("customer_42")))
        client.paymentChannels.block("pch_1")
        client.paymentChannels.unblock("pch_1")
        client.paymentChannels.simulateDeposit(
          "pch_1",
          SimulateDepositRequest("10.50", "USDT", "TON", Some("confirmed"))
        )

        // 24-25. paymentChannelDeposits
        val feedPage = client.paymentChannelDeposits.list(
          PaymentChannelDepositListOptions(limit = Some(50), paymentChannelId = Some("pch_1"))
        )
        assertEquals(feedPage.nextCursor, Some("cur_next"))
        client.paymentChannelDeposits.get("pcd_1")
      finally client.close()
    }

    val calls = recorded.asScala.toVector
    // Verify exact routes and key bodies
    assert(calls.exists(_._2 == "/v1/time"))
    assert(calls.exists { case (m, p, b) =>
      m == "POST" && p == "/v1/invoices" && b.contains("\"Priority Support\"") && !b.contains("\"description\":null")
    })
    assert(calls.exists { case (m, p, b) =>
      m == "GET" && p == "/v1/invoices?limit=50&project_id=prj%2Fa&status=paid&status=paid_over" && b.isEmpty
    })
    assert(calls.exists { case (m, p, b) =>
      m == "POST" && p == "/v1/invoices/inv_74BPZFhr9qy9Uz2fbRkdJX/cancel" &&
      b == """{"reason":"customer requested"}"""
    })
    assert(calls.exists { case (m, p, b) =>
      m == "POST" && p == "/v1/withdrawals/wdr_1/cancel" &&
      b == """{"reason":"operator cancelled"}"""
    })
    assert(calls.exists { case (m, p, b) =>
      m == "POST" && p == "/v1/sandbox/withdrawals/wdr_1/simulate-completion" && b.isEmpty
    })
    assert(calls.exists { case (m, p, b) =>
      m == "POST" && p == "/v1/payment-channels/pch_1/block" && b.isEmpty
    })
    assert(calls.exists { case (m, p, b) =>
      m == "POST" && p == "/v1/payment-channels/pch_1/unblock" && b.isEmpty
    })
    assert(calls.exists { case (m, p, _) => m == "POST" && p == "/v1/sandbox/refunds/wdr_2/simulate" })
    assert(calls.exists { case (m, p, _) => m == "POST" && p == "/v1/sandbox/payment-channels/pch_1/simulate-deposit" })
    assert(calls.exists { case (m, p, _) => m == "GET" && p == "/v1/payment-channel-deposits/pcd_1" })
  }

  test("retry semantics: GET 503 retries, POST 503 does NOT retry, POST 429 retries with Retry-After") {
    val get503Count = new AtomicInteger(0)
    val post503Count = new AtomicInteger(0)
    val post429Count = new AtomicInteger(0)
    val post429DateCount = new AtomicInteger(0)

    withServer { ex =>
      ex.getRequestBody.readAllBytes()
      ex.getRequestURI.getRawPath match
        case "/v1/time" =>
          val n = get503Count.incrementAndGet()
          if n < 3 then sendJson(ex, 503, """{"title":"Unavailable","status":503,"code":"unavailable"}""")
          else sendJson(ex, 200, """{"unix_seconds":1700000000}""")
        case "/v1/invoices" =>
          post503Count.incrementAndGet()
          sendJson(ex, 503, """{"title":"Unavailable","status":503,"code":"unavailable"}""")
        case "/v1/refunds" =>
          val n = post429Count.incrementAndGet()
          if n == 1 then
            sendJson(
              ex,
              429,
              """{"title":"Too Many Requests","status":429,"code":"rate_limited"}""",
              Seq("Retry-After" -> "0")
            )
          else sendJson(ex, 201, """{"withdrawal_id":"wdr_refund_1"}""")
        case "/v1/payment-channels" =>
          val n = post429DateCount.incrementAndGet()
          if n == 1 then
            val httpDate = DateTimeFormatter.RFC_1123_DATE_TIME.format(
              Instant.ofEpochSecond(1700000000L).atZone(ZoneOffset.UTC)
            )
            sendJson(
              ex,
              429,
              """{"title":"Too Many Requests","status":429,"code":"rate_limited"}""",
              Seq("Retry-After" -> httpDate)
            )
          else sendJson(ex, 201, """{"id":"pch_1"}""")
        case _ =>
          sendJson(ex, 404, """{"title":"Not Found","status":404}""")
    } { baseUrl =>
      val client = newTestClient(baseUrl, maxRetries = 2, baseDelayMs = 5L)
      try
        // GET 503 retries twice and succeeds on 3rd attempt
        val t = client.system.time()
        assertEquals(t.getLong("unix_seconds"), Some(1700000000L))
        assertEquals(get503Count.get(), 3)

        // POST 503 NEVER retries
        val err = intercept[UnavailableError] {
          client.invoices.create(CreateInvoiceRequest("prj_1", "10.00", "USD", "ord-503"))
        }
        assertEquals(err.statusCode, 503)
        assertEquals(post503Count.get(), 1)

        // POST 429 DOES retry (delta-seconds Retry-After)
        val refund = client.refunds.create("inv_1", "full", "ref-429")
        assertEquals(refund.getString("withdrawal_id"), Some("wdr_refund_1"))
        assertEquals(post429Count.get(), 2)

        // POST 429 DOES retry (HTTP-date Retry-After)
        val ch = client.paymentChannels.create(CreatePaymentChannelRequest("prj_1", "cust_429"))
        assertEquals(ch.getString("id"), Some("pch_1"))
        assertEquals(post429DateCount.get(), 2)
      finally client.close()
    }
  }

  test("302 redirect is NEVER followed") {
    val redirectTargetHits = new AtomicInteger(0)

    withServer { ex =>
      ex.getRequestBody.readAllBytes()
      ex.getRequestURI.getRawPath match
        case "/v1/time" =>
          ex.getResponseHeaders.set("Location", "/secret-redirect-target")
          sendJson(ex, 302, """{"title":"Redirect"}""")
        case "/secret-redirect-target" =>
          redirectTargetHits.incrementAndGet()
          sendJson(ex, 200, """{"ok":true}""")
        case _ =>
          sendJson(ex, 404, """{}""")
    } { baseUrl =>
      val client = newTestClient(baseUrl)
      try
        val err = intercept[ApiError](client.system.time())
        assertEquals(err.statusCode, 302)
        assertEquals(redirectTargetHits.get(), 0)
      finally client.close()
    }
  }

  test("oversized response is rejected for both Content-Length and chunked streaming") {
    withServer { ex =>
      ex.getRequestBody.readAllBytes()
      ex.getRequestURI.getRawPath match
        case "/v1/time" =>
          val big = ("\"" + ("a" * 4096) + "\"").getBytes(StandardCharsets.UTF_8)
          ex.sendResponseHeaders(200, big.length.toLong)
          ex.getResponseBody.write(big)
          ex.getResponseBody.close()
        case "/v1/balances" =>
          // Chunked transfer encoding (0 length in JDK HttpServer)
          ex.sendResponseHeaders(200, 0L)
          val out = ex.getResponseBody
          val chunk = ("a" * 1024).getBytes(StandardCharsets.UTF_8)
          try
            var i = 0
            while i < 16 do
              out.write(chunk)
              out.flush()
              i += 1
          catch case _: Throwable => ()
          finally out.close()
        case _ =>
          sendJson(ex, 404, """{}""")
    } { baseUrl =>
      val client = newTestClient(baseUrl, maxRetries = 0, maxResponseBytes = 2048)
      try
        intercept[TransportError](client.system.time())
        intercept[TransportError](client.balances.get())
      finally client.close()
    }
  }

  test("slowloris response body exceeds end-to-end deadline and aborts promptly") {
    withServer { ex =>
      ex.getRequestBody.readAllBytes()
      ex.sendResponseHeaders(200, 0L)
      val out = ex.getResponseBody
      try
        out.write("{".getBytes(StandardCharsets.UTF_8))
        out.flush()
        Thread.sleep(3000L)
      catch case _: Throwable => ()
      finally out.close()
    } { baseUrl =>
      val client = newTestClient(
        baseUrl,
        maxRetries = 0,
        requestTimeout = Duration.ofMillis(250)
      )
      try
        val started = System.nanoTime()
        intercept[TransportError](client.system.time())
        val elapsedMs = Duration.ofNanos(System.nanoTime() - started).toMillis
        assert(elapsedMs < 2000L, s"Expected prompt timeout abort, took ${elapsedMs}ms")
      finally client.close()
    }
  }

  test("pagination traverses multiple pages and rejects repeated cursor or maxPages overflow") {
    withServer { ex =>
      ex.getRequestBody.readAllBytes()
      val query = Option(ex.getRequestURI.getRawQuery).getOrElse("")
      if query.contains("cursor=c2") then
        sendJson(ex, 200, """{"items":[{"invoice_id":"inv_3"}],"next_cursor":null}""")
      else if query.contains("cursor=c1") then
        sendJson(ex, 200, """{"items":[{"invoice_id":"inv_2"}],"next_cursor":"c2"}""")
      else if query.contains("project_id=loop") then
        sendJson(ex, 200, """{"items":[{"invoice_id":"inv_loop"}],"next_cursor":"same_cur"}""")
      else
        sendJson(ex, 200, """{"items":[{"invoice_id":"inv_1"}],"next_cursor":"c1"}""")
    } { baseUrl =>
      val client = newTestClient(baseUrl)
      try
        // Clean 3-page traversal
        val ids = client.invoices
          .iterate(InvoiceListOptions(limit = Some(1)), maxPages = 3)
          .flatMap(_.path("invoice_id").flatMap(_.asString))
          .toVector
        assertEquals(ids, Vector("inv_1", "inv_2", "inv_3"))

        // Exceeding maxPages throws PaginationError
        intercept[PaginationError] {
          client.invoices.iterate(InvoiceListOptions(limit = Some(1)), maxPages = 2).toVector
        }

        // Repeated cursor throws PaginationError
        intercept[PaginationError] {
          client.invoices.iterate(InvoiceListOptions(projectId = Some("loop")), maxPages = 10).toVector
        }
      finally client.close()
    }
  }

  test("all 9 HTTP error status mappings, RFC 9457 ProblemDetails vectors, and secret redaction") {
    val statuses: Seq[(Int, String, String, Class[? <: HttpError])] = Seq(
      (
        400,
        "validation",
        """{"type":"about:blank","title":"Bad Request","status":400,"detail":"Validation failed.","code":"validation_failed","errors":[{"code":"field_required","field":"address","message":"Required."}]}""",
        classOf[ValidationError]
      ),
      (401, "authentication", """{"title":"Unauthorized","status":401,"code":"invalid_signature"}""", classOf[AuthenticationError]),
      (403, "permission", """{"title":"Forbidden","status":403,"code":"payout_key_required"}""", classOf[PermissionError]),
      (404, "not_found", """{"title":"Not Found","status":404,"code":"not_found"}""", classOf[NotFoundError]),
      (
        409,
        "conflict",
        """{"type":"about:blank","title":"Conflict","status":409,"detail":"Conflict.","code":"conflict","field":"client_request_id"}""",
        classOf[ConflictError]
      ),
      (410, "gone", """{"title":"Gone","status":410,"code":"expired"}""", classOf[GoneError]),
      (429, "rate_limit", """{"title":"Too Many Requests","status":429,"code":"rate_limited"}""", classOf[RateLimitError]),
      (500, "server", """{"title":"Internal Error","status":500,"code":"internal_error"}""", classOf[ServerError]),
      (503, "unavailable", """{"title":"Unavailable","status":503,"code":"service_unavailable"}""", classOf[UnavailableError])
    )

    withServer { ex =>
      ex.getRequestBody.readAllBytes()
      val code = ex.getRequestURI.getRawPath.stripPrefix("/v1/invoices/").toInt
      val (_, _, payload, _) = statuses.find(_._1 == code).get
      sendJson(ex, code, payload, Seq("X-Request-Id" -> s"req_$code", "Retry-After" -> "7"))
    } { baseUrl =>
      val client = newTestClient(baseUrl, maxRetries = 0)
      try
        // Config.toString never leaks apiSecret
        assert(!client.config.toString.contains(TestApiSecret))
        assert(client.config.toString.contains("<redacted>"))

        statuses.foreach { case (code, expectedKind, _, expectedClass) =>
          val err = intercept[HttpError](client.invoices.get(code.toString))
          assertEquals(err.getClass, expectedClass)
          assertEquals(err.statusCode, code)
          assertEquals(err.kind, expectedKind)
          assertEquals(err.requestId, Some(s"req_$code"))
          assertEquals(err.retryAfterSeconds, Some(7L))
          assert(!err.getMessage.contains(TestApiSecret))
          assert(!err.toString.contains(TestApiSecret))

          if code == 400 then
            assertEquals(err.code, Some("validation_failed"))
            assertEquals(err.problem.get.errors.length, 1)
            assertEquals(err.problem.get.errors.head.code, Some("field_required"))
            assertEquals(err.problem.get.errors.head.field, Some("address"))
          if code == 401 then
            assert(err.isInstanceOf[AuthenticationError])
            assert(!err.isInstanceOf[PermissionError])
          if code == 403 then
            // M-02: PermissionError MUST extend AuthenticationError per sdk-conformance
            assert(err.isInstanceOf[PermissionError])
            assert(err.isInstanceOf[AuthenticationError])
          if code == 409 then
            assertEquals(err.code, Some("conflict"))
            assertEquals(err.problem.get.field, Some("client_request_id"))
        }
      finally client.close()
    }
  }

  test("refund creation rejects forbidden server-calculated fields and invalid modes before sending") {
    val serverHits = new AtomicInteger(0)

    withServer { ex =>
      ex.getRequestBody.readAllBytes()
      serverHits.incrementAndGet()
      sendJson(ex, 201, """{"withdrawal_id":"wdr_1"}""")
    } { baseUrl =>
      val client = newTestClient(baseUrl)
      try
        val forbiddenFields = Seq("amount", "currency", "network", "destination_address", "address", "parts")
        forbiddenFields.foreach { field =>
          val badObj = JsonValue.JObj.of(
            "invoice_id" -> JsonValue.JStr("inv_1"),
            "mode" -> JsonValue.JStr("full"),
            "external_order_id" -> JsonValue.JStr("ref-1"),
            field -> JsonValue.JStr("forbidden")
          )
          intercept[IllegalArgumentException](client.refunds.create(badObj))
        }

        intercept[IllegalArgumentException](client.refunds.create("inv_1", "partial", "ref-1"))
        intercept[IllegalArgumentException](client.refunds.create("", "full", "ref-1"))
        intercept[IllegalArgumentException](client.refunds.create("inv_1", "overpayment", "   "))
        assertEquals(serverHits.get(), 0)
      finally client.close()
    }
  }

  test("transport failure retries on GET and does NOT retry on POST") {
    val getAttempts = new AtomicInteger(0)
    val postAttempts = new AtomicInteger(0)

    withServer { ex =>
      ex.getRequestBody.readAllBytes()
      ex.getRequestURI.getRawPath match
        case "/v1/time" =>
          if getAttempts.incrementAndGet() == 1 then ex.close()
          else sendJson(ex, 200, """{"unix_seconds":1700000000}""")
        case "/v1/invoices" =>
          postAttempts.incrementAndGet()
          ex.close()
        case _ =>
          sendJson(ex, 404, """{}""")
    } { baseUrl =>
      val client = newTestClient(baseUrl, maxRetries = 2, baseDelayMs = 5L)
      try
        val res = client.system.time()
        assertEquals(res.getLong("unix_seconds"), Some(1700000000L))
        assertEquals(getAttempts.get(), 2)

        intercept[TransportError] {
          client.invoices.create(CreateInvoiceRequest("prj_1", "10.00", "USD", "ord-eof"))
        }
        assertEquals(postAttempts.get(), 1)
      finally client.close()
    }
  }

  test("closed client fails subsequent calls cleanly") {
    val client = newTestClient("http://127.0.0.1:1")
    client.close()
    client.close() // idempotent
    val err = intercept[TransportError](client.system.time())
    assert(!err.retryable)
  }

  test("H-01: cancel requires non-blank reason (1..500 chars, no control chars) before sending") {
    val serverHits = new AtomicInteger(0)

    withServer { ex =>
      ex.getRequestBody.readAllBytes()
      serverHits.incrementAndGet()
      sendJson(ex, 200, """{"ok":true}""")
    } { baseUrl =>
      val client = newTestClient(baseUrl)
      try
        val badReasons = Seq(null, "", "   ", "a" * 501, "bad\nreason", "bad\rreason", "bad\u0085reason")
        badReasons.foreach { r =>
          intercept[IllegalArgumentException](client.invoices.cancel("inv_1", r))
          intercept[IllegalArgumentException](client.withdrawals.cancel("wdr_1", r))
        }
        assertEquals(serverHits.get(), 0)
      finally client.close()
    }
  }

  test("M-05 & L-03: non-problem JSON, non-JSON 502 requestId fallback, and uncapped Retry-After on RateLimitError") {
    withServer { ex =>
      ex.getRequestBody.readAllBytes()
      ex.getRequestURI.getRawPath match
        case "/v1/invoices/non_problem_json" =>
          sendJson(ex, 400, """{"foo":"bar"}""", Seq("X-Request-Id" -> "req_non_problem"))
        case "/v1/invoices/non_json_502" =>
          val body = "<html>Bad Gateway</html>".getBytes(StandardCharsets.UTF_8)
          ex.getResponseHeaders.set("Content-Type", "text/html")
          ex.getResponseHeaders.add("X-Request-Id", "req_502_html")
          ex.sendResponseHeaders(502, body.length.toLong)
          ex.getResponseBody.write(body)
          ex.getResponseBody.close()
        case "/v1/invoices/rate_limit_120" =>
          sendJson(
            ex,
            429,
            """{"title":"Too Many Requests","status":429,"code":"rate_limited","request_id":"req_body_429"}""",
            Seq("X-Request-Id" -> "req_hdr_429", "Retry-After" -> "120")
          )
        case _ =>
          sendJson(ex, 404, """{}""")
    } { baseUrl =>
      val client = newTestClient(baseUrl, maxRetries = 0)
      try
        val errJson = intercept[ValidationError](client.invoices.get("non_problem_json"))
        assertEquals(errJson.problem, None)
        assertEquals(errJson.requestId, Some("req_non_problem"))

        val errHtml = intercept[ApiError](client.invoices.get("non_json_502"))
        assertEquals(errHtml.statusCode, 502)
        assertEquals(errHtml.problem, None)
        assertEquals(errHtml.requestId, Some("req_502_html"))

        val err429 = intercept[RateLimitError](client.invoices.get("rate_limit_120"))
        assertEquals(err429.retryAfterSeconds, Some(120L))
        assertEquals(err429.requestId, Some("req_body_429"))
      finally client.close()
    }
  }

  test("M-03: concurrent close() during in-flight request terminates cleanly without RejectedExecutionException") {
    val arrived = new java.util.concurrent.CountDownLatch(1)
    val release = new java.util.concurrent.CountDownLatch(1)

    withServer { ex =>
      ex.getRequestBody.readAllBytes()
      ex.sendResponseHeaders(200, 0L)
      val out = ex.getResponseBody
      try
        out.write("{".getBytes(StandardCharsets.UTF_8))
        out.flush()
        arrived.countDown()
        release.await(5, java.util.concurrent.TimeUnit.SECONDS)
      catch case _: Throwable => ()
      finally out.close()
    } { baseUrl =>
      val client = newTestClient(baseUrl, maxRetries = 2, requestTimeout = Duration.ofSeconds(5))
      val closer = new Thread(() => {
        if arrived.await(3, java.util.concurrent.TimeUnit.SECONDS) then
          client.close()
          release.countDown()
      })
      closer.setDaemon(true)
      closer.start()

      try
        val err = intercept[TransportError](client.system.time())
        assert(!err.retryable, s"Expected non-retryable TransportError on close, got: ${err.getMessage}")
      finally
        release.countDown()
        closer.join(2000L)
        client.close()
    }
  }

  test("L-01, M-04 & L-02: config bounds, null element guards, and clean paginate error state") {
    // L-01: timeout upper cap (10 minutes max)
    PaymosConfig(
      apiKey = TestApiKey,
      apiSecret = TestApiSecret,
      connectTimeout = Duration.ofMinutes(10),
      requestTimeout = Duration.ofMinutes(10)
    )
    intercept[IllegalArgumentException](
      PaymosConfig(apiKey = TestApiKey, apiSecret = TestApiSecret, connectTimeout = Duration.ofMinutes(11))
    )
    intercept[IllegalArgumentException](
      PaymosConfig(apiKey = TestApiKey, apiSecret = TestApiSecret, requestTimeout = Duration.ofDays(365000))
    )

    // M-04: config validates secret UTF-16 & C1 controls, ASCII apiKey & userAgent
    intercept[IllegalArgumentException](PaymosConfig(apiKey = "pk_\u00e9", apiSecret = TestApiSecret))
    intercept[IllegalArgumentException](PaymosConfig(apiKey = TestApiKey, apiSecret = "sk_\uD800"))
    intercept[IllegalArgumentException](PaymosConfig(apiKey = TestApiKey, apiSecret = "sk_\u0085"))
    intercept[IllegalArgumentException](
      PaymosConfig(apiKey = TestApiKey, apiSecret = TestApiSecret, userAgent = "paymos-scala/1.0\u00a0")
    )
    intercept[IllegalArgumentException](
      PaymosConfig(apiKey = TestApiKey, apiSecret = TestApiSecret, userAgent = "paymos-caf\u00e9")
    )

    // L-02: null inner elements in products, RefundListOptions, paginate
    val dummyClient = newTestClient("http://127.0.0.1:1")
    try
      intercept[IllegalArgumentException](
        dummyClient.invoices.create(
          CreateInvoiceRequest("prj_1", "10.00", "USD", "ord-null-prod", products = Some(Seq(null)))
        )
      )
      intercept[IllegalArgumentException](
        dummyClient.refunds.list(RefundListOptions(createdFrom = Some(null)))
      )
      intercept[IllegalArgumentException](
        dummyClient.refunds.list(RefundListOptions(createdTo = Some(null)))
      )
      intercept[IllegalArgumentException](
        PaymosClient.paginate(_ => Page(Vector.empty, None, JsonValue.JObj.empty), initialCursor = Some(null))
      )

      // L-02: repeated cursor leaves NO dirty queued items if caller catches PaginationError
      val pages = new AtomicInteger(0)
      val it = PaymosClient.paginate(
        _ =>
          if pages.incrementAndGet() == 1 then
            Page(Vector(JsonValue.JStr("p1")), Some("c1"), JsonValue.JObj.empty)
          else
            Page(Vector(JsonValue.JStr("dirty_p2")), Some("c1"), JsonValue.JObj.empty),
        maxPages = 5
      )
      assertEquals(it.next(), JsonValue.JStr("p1"))
      intercept[PaginationError](it.hasNext)
      // Must NOT return dirty_p2 on subsequent call
      intercept[PaginationError](it.hasNext)
    finally dummyClient.close()
  }
