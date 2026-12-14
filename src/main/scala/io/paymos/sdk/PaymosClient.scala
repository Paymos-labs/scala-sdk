package io.paymos.sdk

import java.io.ByteArrayOutputStream
import java.io.IOException
import java.io.InputStream
import java.net.URI
import java.net.http.HttpClient
import java.net.http.HttpHeaders
import java.net.http.HttpRequest
import java.net.http.HttpResponse
import java.nio.charset.StandardCharsets
import java.time.Duration
import java.time.OffsetDateTime
import java.time.ZonedDateTime
import java.time.format.DateTimeFormatter
import java.time.format.DateTimeParseException
import java.util.Locale
import java.util.NoSuchElementException
import java.util.concurrent.ExecutionException
import java.util.concurrent.ExecutorService
import java.util.concurrent.Executors
import java.util.concurrent.RejectedExecutionException
import java.util.concurrent.ScheduledExecutorService
import java.util.concurrent.ScheduledFuture
import java.util.concurrent.ThreadFactory
import java.util.concurrent.TimeUnit
import java.util.concurrent.TimeoutException
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicInteger
import scala.collection.immutable.VectorMap
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

/** Product line item displayed on Paymos hosted checkout for an invoice (`products[]`).
  *
  * `description` is omitted on the wire when `None`.
  */
final case class InvoiceProduct(
    title: String,
    quantity: Int,
    unitAmount: String,
    description: Option[String] = None
):
  private[sdk] def toJson: JsonValue.JObj =
    if title == null || title.trim.isEmpty then
      throw new IllegalArgumentException("InvoiceProduct.title cannot be blank")
    if title.codePointCount(0, title.length) > 200 then
      throw new IllegalArgumentException("InvoiceProduct.title cannot exceed 200 Unicode scalar values")
    if quantity < 1 then
      throw new IllegalArgumentException("InvoiceProduct.quantity must be a positive 32-bit integer")
    if unitAmount == null || unitAmount.trim.isEmpty then
      throw new IllegalArgumentException("InvoiceProduct.unitAmount cannot be blank")

    val builder = VectorMap.newBuilder[String, JsonValue]
    builder += ("title" -> JsonValue.JStr(title))
    description.foreach { desc =>
      if desc == null then
        throw new IllegalArgumentException("InvoiceProduct.description cannot contain null")
      if desc.codePointCount(0, desc.length) > 2000 then
        throw new IllegalArgumentException(
          "InvoiceProduct.description cannot exceed 2000 Unicode scalar values"
        )
      builder += ("description" -> JsonValue.JStr(desc))
    }
    builder += ("quantity" -> JsonValue.JNum.fromInt(quantity))
    builder += ("unit_amount" -> JsonValue.JStr(unitAmount))
    JsonValue.JObj(builder.result())

/** Parameters for creating an invoice (`POST /v1/invoices`). */
final case class CreateInvoiceRequest(
    projectId: String,
    amount: String,
    currency: String,
    externalOrderId: String,
    network: Option[String] = None,
    customerFeePercent: Option[Int] = None,
    clientId: Option[String] = None,
    products: Option[Seq[InvoiceProduct]] = None
):
  private[sdk] def toJson: JsonValue.JObj =
    PaymosClient.requireNonBlank(projectId, "projectId")
    PaymosClient.requireNonBlank(amount, "amount")
    PaymosClient.requireNonBlank(currency, "currency")
    PaymosClient.requireNonBlank(externalOrderId, "externalOrderId")
    customerFeePercent.foreach { pct =>
      if pct < 0 || pct > 100 then
        throw new IllegalArgumentException("customerFeePercent must be between 0 and 100")
    }
    val builder = VectorMap.newBuilder[String, JsonValue]
    builder += ("project_id" -> JsonValue.JStr(projectId))
    builder += ("amount" -> JsonValue.JStr(amount))
    builder += ("currency" -> JsonValue.JStr(currency))
    builder += ("external_order_id" -> JsonValue.JStr(externalOrderId))
    network.foreach { n =>
      PaymosClient.requireNonBlank(n, "network")
      builder += ("network" -> JsonValue.JStr(n))
    }
    customerFeePercent.foreach(pct => builder += ("customer_fee_percent" -> JsonValue.JNum.fromInt(pct)))
    clientId.foreach { cid =>
      PaymosClient.requireNonBlank(cid, "clientId")
      builder += ("client_id" -> JsonValue.JStr(cid))
    }
    products.foreach { items =>
      if items == null || items.isEmpty || items.length > 50 then
        throw new IllegalArgumentException("products must contain between 1 and 50 items")
      val serialized = items.map { item =>
        if item == null then throw new IllegalArgumentException("products item cannot be null")
        item.toJson
      }.toVector
      builder += ("products" -> JsonValue.JArr(serialized))
    }
    JsonValue.JObj(builder.result())

/** Filter options for listing invoices (`GET /v1/invoices`). */
final case class InvoiceListOptions(
    limit: Option[Int] = None,
    cursor: Option[String] = None,
    statuses: Seq[String] = Seq.empty,
    externalOrderId: Option[String] = None,
    projectId: Option[String] = None,
    createdFrom: Option[Long] = None,
    createdTo: Option[Long] = None
):
  private[sdk] def toQueryParams: Seq[(String, String)] =
    PaymosClient.validateLimit(limit)
    PaymosClient.validateOptionalNonBlank(cursor, "cursor")
    PaymosClient.validateStatuses(statuses)
    PaymosClient.validateOptionalNonBlank(externalOrderId, "externalOrderId")
    PaymosClient.validateOptionalNonBlank(projectId, "projectId")
    PaymosClient.validateEpochRange(createdFrom, createdTo)
    val out = mutable.ArrayBuffer.empty[(String, String)]
    limit.foreach(v => out += ("limit" -> v.toString))
    cursor.foreach(v => out += ("cursor" -> v))
    statuses.foreach(v => out += ("status" -> v))
    externalOrderId.foreach(v => out += ("external_order_id" -> v))
    projectId.foreach(v => out += ("project_id" -> v))
    createdFrom.foreach(v => out += ("created_from" -> v.toString))
    createdTo.foreach(v => out += ("created_to" -> v.toString))
    out.toVector

/** Parameters for creating a withdrawal (`POST /v1/withdrawals`). */
final case class CreateWithdrawalRequest(
    destinationAddress: String,
    network: String,
    currency: String,
    amount: String,
    externalOrderId: String
):
  private[sdk] def toJson: JsonValue.JObj =
    PaymosClient.requireNonBlank(destinationAddress, "destinationAddress")
    PaymosClient.requireNonBlank(network, "network")
    PaymosClient.requireNonBlank(currency, "currency")
    PaymosClient.requireNonBlank(amount, "amount")
    PaymosClient.requireNonBlank(externalOrderId, "externalOrderId")
    JsonValue.JObj.of(
      "destination_address" -> JsonValue.JStr(destinationAddress),
      "network" -> JsonValue.JStr(network),
      "currency" -> JsonValue.JStr(currency),
      "amount" -> JsonValue.JStr(amount),
      "external_order_id" -> JsonValue.JStr(externalOrderId)
    )

/** Filter options for listing withdrawals (`GET /v1/withdrawals`). */
final case class WithdrawalListOptions(
    limit: Option[Int] = None,
    cursor: Option[String] = None,
    statuses: Seq[String] = Seq.empty,
    externalOrderId: Option[String] = None,
    createdFrom: Option[Long] = None,
    createdTo: Option[Long] = None
):
  private[sdk] def toQueryParams: Seq[(String, String)] =
    PaymosClient.validateLimit(limit)
    PaymosClient.validateOptionalNonBlank(cursor, "cursor")
    PaymosClient.validateStatuses(statuses)
    PaymosClient.validateOptionalNonBlank(externalOrderId, "externalOrderId")
    PaymosClient.validateEpochRange(createdFrom, createdTo)
    val out = mutable.ArrayBuffer.empty[(String, String)]
    limit.foreach(v => out += ("limit" -> v.toString))
    cursor.foreach(v => out += ("cursor" -> v))
    statuses.foreach(v => out += ("status" -> v))
    externalOrderId.foreach(v => out += ("external_order_id" -> v))
    createdFrom.foreach(v => out += ("created_from" -> v.toString))
    createdTo.foreach(v => out += ("created_to" -> v.toString))
    out.toVector

/** Filter options for listing refunds (`GET /v1/refunds`).
  *
  * `createdFrom` and `createdTo` use RFC 3339 timestamps with timezone offsets.
  */
final case class RefundListOptions(
    limit: Option[Int] = None,
    cursor: Option[String] = None,
    invoiceId: Option[String] = None,
    statuses: Seq[String] = Seq.empty,
    createdFrom: Option[String] = None,
    createdTo: Option[String] = None
):
  private[sdk] def toQueryParams: Seq[(String, String)] =
    PaymosClient.validateLimit(limit)
    PaymosClient.validateOptionalNonBlank(cursor, "cursor")
    PaymosClient.validateOptionalNonBlank(invoiceId, "invoiceId")
    PaymosClient.validateStatuses(statuses)
    val parsedFrom = createdFrom.map { ts =>
      if ts == null || ts.trim.isEmpty then
        throw new IllegalArgumentException("createdFrom must be valid RFC 3339")
      try OffsetDateTime.parse(ts)
      catch case ex: DateTimeParseException => throw new IllegalArgumentException("createdFrom must be valid RFC 3339", ex)
    }
    val parsedTo = createdTo.map { ts =>
      if ts == null || ts.trim.isEmpty then
        throw new IllegalArgumentException("createdTo must be valid RFC 3339")
      try OffsetDateTime.parse(ts)
      catch case ex: DateTimeParseException => throw new IllegalArgumentException("createdTo must be valid RFC 3339", ex)
    }
    (parsedFrom, parsedTo) match
      case (Some(f), Some(t)) if !f.isBefore(t) =>
        throw new IllegalArgumentException("createdTo must be later than createdFrom")
      case _ => ()

    val out = mutable.ArrayBuffer.empty[(String, String)]
    limit.foreach(v => out += ("limit" -> v.toString))
    cursor.foreach(v => out += ("cursor" -> v))
    invoiceId.foreach(v => out += ("invoice_id" -> v))
    statuses.foreach(v => out += ("status" -> v))
    createdFrom.foreach(v => out += ("created_from" -> v))
    createdTo.foreach(v => out += ("created_to" -> v))
    out.toVector

/** Parameters for creating a static payment channel (`POST /v1/payment-channels`). */
final case class CreatePaymentChannelRequest(
    projectId: String,
    externalId: String
):
  private[sdk] def toJson: JsonValue.JObj =
    PaymosClient.requireNonBlank(projectId, "projectId")
    PaymosClient.requireNonBlank(externalId, "externalId")
    if externalId.length > 128 then
      throw new IllegalArgumentException("externalId cannot exceed 128 characters")
    JsonValue.JObj.of(
      "project_id" -> JsonValue.JStr(projectId),
      "external_id" -> JsonValue.JStr(externalId)
    )

/** Filter options for listing payment channels (`GET /v1/payment-channels`). */
final case class PaymentChannelListOptions(
    limit: Option[Int] = None,
    cursor: Option[String] = None,
    statuses: Seq[String] = Seq.empty,
    externalId: Option[String] = None,
    projectId: Option[String] = None
):
  private[sdk] def toQueryParams: Seq[(String, String)] =
    PaymosClient.validateLimit(limit)
    PaymosClient.validateOptionalNonBlank(cursor, "cursor")
    PaymosClient.validateStatuses(statuses)
    PaymosClient.validateOptionalNonBlank(externalId, "externalId")
    PaymosClient.validateOptionalNonBlank(projectId, "projectId")
    val out = mutable.ArrayBuffer.empty[(String, String)]
    limit.foreach(v => out += ("limit" -> v.toString))
    cursor.foreach(v => out += ("cursor" -> v))
    statuses.foreach(v => out += ("status" -> v))
    externalId.foreach(v => out += ("external_id" -> v))
    projectId.foreach(v => out += ("project_id" -> v))
    out.toVector

/** Parameters for simulating a sandbox payment-channel deposit
  * (`POST /v1/sandbox/payment-channels/{id}/simulate-deposit`).
  */
final case class SimulateDepositRequest(
    amount: String,
    currency: String,
    network: String,
    stage: Option[String] = None
):
  private[sdk] def toJson: JsonValue.JObj =
    PaymosClient.requireNonBlank(amount, "amount")
    PaymosClient.requireNonBlank(currency, "currency")
    PaymosClient.requireNonBlank(network, "network")
    val builder = VectorMap.newBuilder[String, JsonValue]
    builder += ("amount" -> JsonValue.JStr(amount))
    builder += ("currency" -> JsonValue.JStr(currency))
    builder += ("network" -> JsonValue.JStr(network))
    stage.foreach { s =>
      if !PaymosClient.AllowedDepositSimulateStages.contains(s) then
        throw new IllegalArgumentException(
          s"stage must be one of ${PaymosClient.AllowedDepositSimulateStages.mkString(", ")}"
        )
      builder += ("stage" -> JsonValue.JStr(s))
    }
    JsonValue.JObj(builder.result())

/** Filter options for reading the payment-channel confirmed-deposit feed
  * (`GET /v1/payment-channel-deposits`).
  */
final case class PaymentChannelDepositListOptions(
    limit: Option[Int] = None,
    cursor: Option[String] = None,
    projectId: Option[String] = None,
    paymentChannelId: Option[String] = None,
    confirmedFrom: Option[Long] = None
):
  private[sdk] def toQueryParams: Seq[(String, String)] =
    PaymosClient.validateLimit(limit)
    PaymosClient.validateOptionalNonBlank(cursor, "cursor")
    PaymosClient.validateOptionalNonBlank(projectId, "projectId")
    PaymosClient.validateOptionalNonBlank(paymentChannelId, "paymentChannelId")
    confirmedFrom.foreach { ts =>
      if ts < 0L then throw new IllegalArgumentException("confirmedFrom cannot be negative")
    }
    val out = mutable.ArrayBuffer.empty[(String, String)]
    limit.foreach(v => out += ("limit" -> v.toString))
    cursor.foreach(v => out += ("cursor" -> v))
    projectId.foreach(v => out += ("project_id" -> v))
    paymentChannelId.foreach(v => out += ("payment_channel_id" -> v))
    confirmedFrom.foreach(v => out += ("confirmed_from" -> v.toString))
    out.toVector

/** One cursor-paginated response page from the Paymos Merchant API. */
final case class Page(
    items: Vector[JsonValue],
    nextCursor: Option[String],
    raw: JsonValue.JObj
)

/** Official zero-dependency Scala 3 client for the Paymos Merchant API.
  *
  * Implements canonical HMAC-SHA256 request signing, `Redirect.NEVER`, daemon worker threads,
  * bounded streaming response reads, end-to-end request deadlines, contract-exact retry rules,
  * safe cursor pagination, and all Merchant API resource operations.
  *
  * Call [[close]] (or manage with `scala.util.Using`) when done to release internal executor
  * resources cleanly.
  */
final class PaymosClient(val config: PaymosConfig) extends AutoCloseable:
  if config == null then throw new IllegalArgumentException("PaymosConfig cannot be null")

  private val closed = new AtomicBoolean(false)
  private val httpExecutor: ExecutorService = Executors.newCachedThreadPool(
    PaymosClient.daemonThreadFactory("paymos-sdk-http")
  )
  private val deadlineScheduler: ScheduledExecutorService = Executors.newSingleThreadScheduledExecutor(
    PaymosClient.daemonThreadFactory("paymos-sdk-deadline")
  )
  private val httpClient: HttpClient = HttpClient
    .newBuilder()
    .followRedirects(HttpClient.Redirect.NEVER)
    .connectTimeout(config.connectTimeout)
    .executor(httpExecutor)
    .build()

  /** Merchant API system operations (`GET /v1/time`). */
  val system: SystemResource = new SystemResource()

  /** Invoice operations (`POST/GET /v1/invoices`, cancel, confirm-payment, sandbox simulate). */
  val invoices: InvoicesResource = new InvoicesResource()

  /** Withdrawal operations (`POST/GET /v1/withdrawals`, cancel, sandbox simulate-completion). */
  val withdrawals: WithdrawalsResource = new WithdrawalsResource()

  /** Invoice refund operations (`POST/GET /v1/refunds`, sandbox simulate). */
  val refunds: RefundsResource = new RefundsResource()

  /** Merchant balance operations (`GET /v1/balances`). */
  val balances: BalancesResource = new BalancesResource()

  /** Static payment channel operations (`POST/GET /v1/payment-channels`, block, unblock, sandbox simulate). */
  val paymentChannels: PaymentChannelsResource = new PaymentChannelsResource()

  /** Payment channel deposit feed operations (`GET /v1/payment-channel-deposits`). */
  val paymentChannelDeposits: PaymentChannelDepositsResource = new PaymentChannelDepositsResource()

  /** Shuts down internal HTTP client and daemon executors idempotently. */
  override def close(): Unit =
    if closed.compareAndSet(false, true) then
      deadlineScheduler.shutdownNow()
      httpExecutor.shutdownNow()
      httpClient match
        case closeable: AutoCloseable =>
          try closeable.close()
          catch case _: Exception => ()
        case _ => ()

  /** Executes a signed HTTP request against the Paymos Merchant API with contract retry rules. */
  def request(
      method: String,
      path: String,
      queryParams: Seq[(String, String)] = Seq.empty,
      body: Option[JsonValue] = None
  ): JsonValue =
    if closed.get() then
      throw new TransportError("PaymosClient has been closed", retryable = false)

    val normalizedMethod =
      if method == null || method.isEmpty then
        throw new IllegalArgumentException("HTTP method cannot be empty")
      else method.toUpperCase(Locale.ROOT)
    PaymosCanonical.validatePath(path)
    val query = PaymosCanonical.canonicalQuery(queryParams)
    val bodyBytes: Array[Byte] = body match
      case None => Array.emptyByteArray
      case Some(json) =>
        PaymosCanonical.utf8BytesStrict(PaymosJson.stringify(json), "requestBody")

    val targetUri = URI.create(config.baseUrl + path + query)
    val safeMethod = PaymosClient.SafeRetryMethods.contains(normalizedMethod)
    val retry429Method = PaymosClient.Retry429Methods.contains(normalizedMethod)

    var attempt = 0
    while true do
      if closed.get() then
        throw new TransportError("PaymosClient has been closed", retryable = false)
      val timestamp = config.clock.instant().getEpochSecond.toString
      val signed = PaymosCanonical.signRequest(
        apiKey = config.apiKey,
        apiSecret = config.apiSecret,
        method = normalizedMethod,
        path = path,
        query = query,
        bodyBytes = bodyBytes,
        timestamp = timestamp
      )

      val reqBuilder = HttpRequest
        .newBuilder(targetUri)
        .timeout(config.requestTimeout)
        .header("Authorization", signed.authorization)
        .header(PaymosCanonical.TimestampHeaderName, signed.timestamp)
        .header("Accept", "application/json")
        .header("User-Agent", config.userAgent)

      if bodyBytes.nonEmpty then
        reqBuilder.header("Content-Type", "application/json; charset=utf-8")

      val bodyPublisher =
        if bodyBytes.isEmpty then HttpRequest.BodyPublishers.noBody()
        else HttpRequest.BodyPublishers.ofByteArray(bodyBytes)

      val httpReq = reqBuilder.method(normalizedMethod, bodyPublisher).build()

      var rawResponse: RawHttpResponse = null
      var transportFailure: TransportError = null
      try rawResponse = executeBounded(httpReq)
      catch
        case err: TransportError =>
          transportFailure = err

      if transportFailure != null then
        if transportFailure.retryable && safeMethod && attempt < config.maxRetries then
          sleepMs(backoffDelayMs(attempt))
          attempt += 1
        else throw transportFailure
      else
        val status = rawResponse.statusCode
        val retryAfterSec = parseRetryAfterSeconds(rawResponse.headers)
        val shouldRetry429 = status == 429 && retry429Method && attempt < config.maxRetries
        val shouldRetry5xx = status >= 500 && status <= 599 && safeMethod && attempt < config.maxRetries

        if shouldRetry429 || shouldRetry5xx then
          val delayMs = retryAfterSec match
            case Some(secs) =>
              Math.min(secs, PaymosConfig.DefaultMaxRetryAfterSeconds) * 1000L
            case None =>
              backoffDelayMs(attempt)
          sleepMs(delayMs)
          attempt += 1
        else if status < 200 || status >= 300 then
          val bodyText = new String(rawResponse.bodyBytes, StandardCharsets.UTF_8)
          val requestIdHeader = firstHeaderIgnoreCase(rawResponse.headers, "X-Request-Id")
          throw PaymosError.fromHttpResponse(
            statusCode = status,
            rawBody = bodyText,
            retryAfterSeconds = retryAfterSec,
            headerRequestId = requestIdHeader
          )
        else
          if rawResponse.bodyBytes.isEmpty then
            throw new JsonParseError("Paymos API returned an empty response body", 0)
          return PaymosJson.parseBytes(rawResponse.bodyBytes)

    throw new IllegalStateException("Unreachable retry loop state")

  /** Lazy cursor pagination iterator enforcing `maxPages` and rejecting repeated cursors. */
  def paginate(
      fetchPage: Option[String] => Page,
      initialCursor: Option[String] = None,
      maxPages: Int = PaymosConfig.DefaultMaxPages
  ): Iterator[JsonValue] =
    PaymosClient.paginate(fetchPage, initialCursor, maxPages)

  private final case class RawHttpResponse(
      statusCode: Int,
      headers: HttpHeaders,
      bodyBytes: Array[Byte]
  )

  private def executeBounded(httpReq: HttpRequest): RawHttpResponse =
    val deadlineNanos = System.nanoTime() + config.requestTimeout.toNanos
    val future =
      try httpClient.sendAsync(httpReq, HttpResponse.BodyHandlers.ofInputStream())
      catch
        case ex: RejectedExecutionException =>
          throw new TransportError("PaymosClient has been closed", retryable = false, ex)

    val response: HttpResponse[InputStream] =
      try
        val waitNanos = deadlineNanos - System.nanoTime()
        if waitNanos <= 0L then
          future.cancel(true)
          throw new TransportError("Paymos HTTP request timed out before response headers")
        future.get(waitNanos, TimeUnit.NANOSECONDS)
      catch
        case ex: TimeoutException =>
          future.cancel(true)
          throw new TransportError("Paymos HTTP request timed out waiting for response headers", retryable = true, ex)
        case ex: InterruptedException =>
          future.cancel(true)
          Thread.currentThread().interrupt()
          throw new TransportError("Paymos HTTP request interrupted", retryable = false, ex)
        case ex: ExecutionException =>
          val cause = if ex.getCause != null then ex.getCause else ex
          if closed.get() || cause.isInstanceOf[RejectedExecutionException] then
            throw new TransportError("PaymosClient has been closed", retryable = false, cause)
          throw new TransportError("Paymos HTTP transport failure", retryable = true, cause)

    val stream = response.body()
    val timedOut = new AtomicBoolean(false)
    var watchdog: ScheduledFuture[?] = null

    try
      // Pre-check declared Content-Length before allocating or reading.
      firstHeaderIgnoreCase(response.headers(), "Content-Length").foreach { rawLen =>
        try
          val declared = java.lang.Long.parseLong(rawLen.trim)
          if declared > config.maxResponseBytes.toLong then
            throw new TransportError(
              s"Paymos HTTP response Content-Length ($declared bytes) exceeds maximum of ${config.maxResponseBytes} bytes",
              retryable = false
            )
        catch case _: NumberFormatException => ()
      }

      val remainingForBody = deadlineNanos - System.nanoTime()
      if remainingForBody <= 0L then
        throw new TransportError("Paymos HTTP request deadline exceeded before reading body")

      watchdog =
        try
          deadlineScheduler.schedule(
            new Runnable:
              override def run(): Unit =
                timedOut.set(true)
                closeQuietly(stream)
                future.cancel(true)
            ,
            remainingForBody,
            TimeUnit.NANOSECONDS
          )
        catch
          case ex: RejectedExecutionException =>
            throw new TransportError("PaymosClient has been closed", retryable = false, ex)

      val buffer = new Array[Byte](8192)
      val out = new ByteArrayOutputStream(1024)
      var total = 0
      var done = false
      while !done do
        if (deadlineNanos - System.nanoTime()) <= 0L || timedOut.get() then
          throw new TransportError("Paymos HTTP response body deadline exceeded")
        val n = stream.read(buffer)
        if n < 0 then done = true
        else if n > 0 then
          total += n
          if total > config.maxResponseBytes then
            throw new TransportError(
              s"Paymos HTTP response body exceeds maximum of ${config.maxResponseBytes} bytes",
              retryable = false
            )
          out.write(buffer, 0, n)
      if timedOut.get() then
        throw new TransportError("Paymos HTTP response body deadline exceeded")
      RawHttpResponse(response.statusCode(), response.headers(), out.toByteArray)
    catch
      case err: TransportError =>
        throw err
      case ex: IOException =>
        if closed.get() && !timedOut.get() then
          throw new TransportError("PaymosClient has been closed", retryable = false, ex)
        else if timedOut.get() || (deadlineNanos - System.nanoTime()) <= 0L then
          throw new TransportError("Paymos HTTP response body deadline exceeded", retryable = true, ex)
        else
          throw new TransportError("Paymos HTTP response stream read failed", retryable = true, ex)
    finally
      if watchdog != null then watchdog.cancel(false)
      closeQuietly(stream)

  private def requestObject(
      method: String,
      path: String,
      queryParams: Seq[(String, String)] = Seq.empty,
      body: Option[JsonValue] = None
  ): JsonValue.JObj =
    request(method, path, queryParams, body) match
      case obj: JsonValue.JObj => obj
      case _ =>
        throw new JsonParseError(s"Expected JSON object response from $method $path", 0)

  private def requestPage(path: String, queryParams: Seq[(String, String)]): Page =
    val obj = requestObject("GET", path, queryParams, None)
    val items = obj
      .getArray("items")
      .getOrElse(throw new JsonParseError(s"Expected 'items' array in paginated response from $path", 0))
    val nextCursor: Option[String] = obj.fields.get("next_cursor") match
      case None | Some(JsonValue.JNull) => None
      case Some(JsonValue.JStr(s))      => if s.isEmpty then None else Some(s)
      case Some(_) =>
        throw new JsonParseError(s"Invalid non-string 'next_cursor' field in response from $path", 0)
    Page(items = items, nextCursor = nextCursor, raw = obj)

  private def parseRetryAfterSeconds(headers: HttpHeaders): Option[Long] =
    firstHeaderIgnoreCase(headers, "Retry-After").flatMap { raw =>
      val trimmed = raw.trim
      if trimmed.isEmpty then None
      else
        parseNonNegativeDeltaSeconds(trimmed)
          .orElse(parseHttpDateDeltaSeconds(trimmed))
          .map(sec => Math.max(0L, sec))
    }

  private def parseNonNegativeDeltaSeconds(raw: String): Option[Long] =
    var i = 0
    while i < raw.length do
      val c = raw.charAt(i)
      if c < '0' || c > '9' then return None
      i += 1
    try Some(java.lang.Long.parseLong(raw))
    catch case _: NumberFormatException => Some(Long.MaxValue)

  private def parseHttpDateDeltaSeconds(raw: String): Option[Long] =
    try
      val target = ZonedDateTime.parse(raw, DateTimeFormatter.RFC_1123_DATE_TIME).toInstant
      val diffMillis = Duration.between(config.clock.instant(), target).toMillis
      if diffMillis <= 0L then Some(0L)
      else Some((diffMillis + 999L) / 1000L)
    catch case _: DateTimeParseException => None

  private def backoffDelayMs(attempt: Int): Long =
    val factor = 1L << Math.min(attempt, 20)
    val computed = config.baseDelayMs * factor
    Math.min(computed, PaymosConfig.DefaultMaxRetryAfterSeconds * 1000L)

  private def sleepMs(ms: Long): Unit =
    if ms > 0L then
      try Thread.sleep(ms)
      catch
        case ex: InterruptedException =>
          Thread.currentThread().interrupt()
          throw new TransportError("Paymos retry backoff interrupted", retryable = false, ex)

  private def firstHeaderIgnoreCase(headers: HttpHeaders, name: String): Option[String] =
    val direct = headers.firstValue(name)
    if direct.isPresent then Some(direct.get())
    else
      headers
        .map()
        .asScala
        .collectFirst {
          case (k, vs) if k.equalsIgnoreCase(name) && !vs.isEmpty => vs.get(0)
        }

  private def closeQuietly(stream: InputStream): Unit =
    if stream != null then
      try stream.close()
      catch case _: IOException => ()

  /** System resource operations (`GET /v1/time`). */
  final class SystemResource private[PaymosClient] ():
    /** Returns authenticated server time (`GET /v1/time`). */
    def time(): JsonValue.JObj =
      requestObject("GET", "/v1/time")

  /** Invoice resource operations. */
  final class InvoicesResource private[PaymosClient] ():
    /** Creates an invoice (`POST /v1/invoices`). */
    def create(payload: CreateInvoiceRequest): JsonValue.JObj =
      if payload == null then throw new IllegalArgumentException("CreateInvoiceRequest cannot be null")
      requestObject("POST", "/v1/invoices", body = Some(payload.toJson))

    /** Retrieves an invoice by ID (`GET /v1/invoices/{id}`). */
    def get(id: String): JsonValue.JObj =
      val safeId = PaymosCanonical.encodeRfc3986(PaymosSecurity.validatePathId(id, "invoiceId"))
      requestObject("GET", s"/v1/invoices/$safeId")

    /** Lists one cursor page of invoices (`GET /v1/invoices`). */
    def list(options: InvoiceListOptions = InvoiceListOptions()): Page =
      if options == null then throw new IllegalArgumentException("InvoiceListOptions cannot be null")
      requestPage("/v1/invoices", options.toQueryParams)

    /** Lazily iterates invoice pages up to `maxPages`, rejecting repeated cursors. */
    def iterate(
        options: InvoiceListOptions = InvoiceListOptions(),
        maxPages: Int = PaymosConfig.DefaultMaxPages
    ): Iterator[JsonValue] =
      if options == null then throw new IllegalArgumentException("InvoiceListOptions cannot be null")
      paginate(
        cursorOpt => list(options.copy(cursor = cursorOpt)),
        initialCursor = options.cursor,
        maxPages = maxPages
      )

    /** Cancels an invoice with a required audit reason (`POST /v1/invoices/{id}/cancel`).
      *
      * `reason` must be 1 to 500 non-blank characters without control characters.
      */
    def cancel(id: String, reason: String): JsonValue.JObj =
      val safeId = PaymosCanonical.encodeRfc3986(PaymosSecurity.validatePathId(id, "invoiceId"))
      PaymosClient.validateReason(reason)
      requestObject(
        "POST",
        s"/v1/invoices/$safeId/cancel",
        body = Some(JsonValue.JObj.of("reason" -> JsonValue.JStr(reason)))
      )

    /** Confirms a payment currency and network for an invoice (`POST /v1/invoices/{id}/confirm-payment`). */
    def confirmPayment(id: String, currency: String, network: String): JsonValue.JObj =
      val safeId = PaymosCanonical.encodeRfc3986(PaymosSecurity.validatePathId(id, "invoiceId"))
      PaymosClient.requireNonBlank(currency, "currency")
      PaymosClient.requireNonBlank(network, "network")
      val payload = JsonValue.JObj.of(
        "currency" -> JsonValue.JStr(currency),
        "network" -> JsonValue.JStr(network)
      )
      requestObject("POST", s"/v1/invoices/$safeId/confirm-payment", body = Some(payload))

    /** Simulates a sandbox invoice payment stage (`POST /v1/sandbox/invoices/{id}/simulate-payment`). */
    def simulatePayment(id: String, stage: String): JsonValue.JObj =
      val safeId = PaymosCanonical.encodeRfc3986(PaymosSecurity.validatePathId(id, "invoiceId"))
      if stage == null || !PaymosClient.AllowedInvoiceSimulateStages.contains(stage) then
        throw new IllegalArgumentException(
          s"stage must be one of ${PaymosClient.AllowedInvoiceSimulateStages.mkString(", ")}"
        )
      requestObject(
        "POST",
        s"/v1/sandbox/invoices/$safeId/simulate-payment",
        body = Some(JsonValue.JObj.of("stage" -> JsonValue.JStr(stage)))
      )

  /** Withdrawal resource operations (requires a Payout key `rk_*`). */
  final class WithdrawalsResource private[PaymosClient] ():
    /** Creates a withdrawal (`POST /v1/withdrawals`). */
    def create(payload: CreateWithdrawalRequest): JsonValue.JObj =
      if payload == null then
        throw new IllegalArgumentException("CreateWithdrawalRequest cannot be null")
      requestObject("POST", "/v1/withdrawals", body = Some(payload.toJson))

    /** Retrieves a withdrawal by ID (`GET /v1/withdrawals/{id}`). */
    def get(id: String): JsonValue.JObj =
      val safeId = PaymosCanonical.encodeRfc3986(PaymosSecurity.validatePathId(id, "withdrawalId"))
      requestObject("GET", s"/v1/withdrawals/$safeId")

    /** Lists one cursor page of withdrawals (`GET /v1/withdrawals`). */
    def list(options: WithdrawalListOptions = WithdrawalListOptions()): Page =
      if options == null then
        throw new IllegalArgumentException("WithdrawalListOptions cannot be null")
      requestPage("/v1/withdrawals", options.toQueryParams)

    /** Lazily iterates withdrawal pages up to `maxPages`, rejecting repeated cursors. */
    def iterate(
        options: WithdrawalListOptions = WithdrawalListOptions(),
        maxPages: Int = PaymosConfig.DefaultMaxPages
    ): Iterator[JsonValue] =
      if options == null then
        throw new IllegalArgumentException("WithdrawalListOptions cannot be null")
      paginate(
        cursorOpt => list(options.copy(cursor = cursorOpt)),
        initialCursor = options.cursor,
        maxPages = maxPages
      )

    /** Cancels a withdrawal with a required audit reason (`POST /v1/withdrawals/{id}/cancel`).
      *
      * `reason` must be 1 to 500 non-blank characters without control characters.
      */
    def cancel(id: String, reason: String): JsonValue.JObj =
      val safeId = PaymosCanonical.encodeRfc3986(PaymosSecurity.validatePathId(id, "withdrawalId"))
      PaymosClient.validateReason(reason)
      requestObject(
        "POST",
        s"/v1/withdrawals/$safeId/cancel",
        body = Some(JsonValue.JObj.of("reason" -> JsonValue.JStr(reason)))
      )

    /** Simulates sandbox withdrawal completion (`POST /v1/sandbox/withdrawals/{id}/simulate-completion`). */
    def simulateCompletion(id: String): JsonValue.JObj =
      val safeId = PaymosCanonical.encodeRfc3986(PaymosSecurity.validatePathId(id, "withdrawalId"))
      requestObject("POST", s"/v1/sandbox/withdrawals/$safeId/simulate-completion")

  /** Invoice refund resource operations (requires a Payment key `pk_*`). */
  final class RefundsResource private[PaymosClient] ():
    /** Creates a server-calculated refund (`POST /v1/refunds`).
      *
      * Enforces `mode` in `full` / `overpayment` and non-blank `invoiceId` and `externalOrderId`.
      */
    def create(invoiceId: String, mode: String, externalOrderId: String): JsonValue.JObj =
      PaymosClient.requireNonBlank(invoiceId, "invoice_id")
      if mode == null || !PaymosClient.AllowedRefundModes.contains(mode) then
        throw new IllegalArgumentException("Refund mode must be 'full' or 'overpayment'")
      PaymosClient.requireNonBlank(externalOrderId, "external_order_id")
      val payload = JsonValue.JObj.of(
        "invoice_id" -> JsonValue.JStr(invoiceId),
        "mode" -> JsonValue.JStr(mode),
        "external_order_id" -> JsonValue.JStr(externalOrderId)
      )
      requestObject("POST", "/v1/refunds", body = Some(payload))

    /** Creates a refund from a raw JSON object payload (`POST /v1/refunds`).
      *
      * Rejects all forbidden server-calculated fields (`amount`, `currency`, `network`,
      * `destination_address`, `address`, `parts`) client-side before sending any HTTP request.
      */
    def create(payload: JsonValue.JObj): JsonValue.JObj =
      if payload == null then throw new IllegalArgumentException("Refund payload cannot be null")
      val forbidden = payload.fields.keys.filter(PaymosClient.ForbiddenRefundFields.contains).toVector.sorted
      if forbidden.nonEmpty then
        throw new IllegalArgumentException(
          s"Forbidden refund fields are server-calculated and rejected: ${forbidden.mkString(", ")}"
        )
      val allowedKeys = Set("invoice_id", "mode", "external_order_id")
      val unknown = payload.fields.keys.filterNot(allowedKeys.contains).toVector.sorted
      if unknown.nonEmpty then
        throw new IllegalArgumentException(
          s"Unexpected refund payload fields: ${unknown.mkString(", ")}"
        )
      val invoiceId = payload
        .getString("invoice_id")
        .getOrElse(throw new IllegalArgumentException("invoice_id must be a non-blank string"))
      val mode = payload
        .getString("mode")
        .getOrElse(throw new IllegalArgumentException("mode must be 'full' or 'overpayment'"))
      val externalOrderId = payload
        .getString("external_order_id")
        .getOrElse(throw new IllegalArgumentException("external_order_id must be a non-blank string"))
      create(invoiceId, mode, externalOrderId)

    /** Lists one cursor page of refunds (`GET /v1/refunds`). */
    def list(options: RefundListOptions = RefundListOptions()): Page =
      if options == null then throw new IllegalArgumentException("RefundListOptions cannot be null")
      requestPage("/v1/refunds", options.toQueryParams)

    /** Lazily iterates refund pages up to `maxPages`, rejecting repeated cursors. */
    def iterate(
        options: RefundListOptions = RefundListOptions(),
        maxPages: Int = PaymosConfig.DefaultMaxPages
    ): Iterator[JsonValue] =
      if options == null then throw new IllegalArgumentException("RefundListOptions cannot be null")
      paginate(
        cursorOpt => list(options.copy(cursor = cursorOpt)),
        initialCursor = options.cursor,
        maxPages = maxPages
      )

    /** Retrieves a refund by its withdrawal ID (`GET /v1/refunds/{id}`). */
    def get(id: String): JsonValue.JObj =
      val safeId = PaymosCanonical.encodeRfc3986(PaymosSecurity.validatePathId(id, "refundId"))
      requestObject("GET", s"/v1/refunds/$safeId")

    /** Simulates a terminal sandbox refund status (`POST /v1/sandbox/refunds/{id}/simulate`). */
    def simulate(id: String, status: String): JsonValue.JObj =
      val safeId = PaymosCanonical.encodeRfc3986(PaymosSecurity.validatePathId(id, "refundId"))
      if status == null || !PaymosClient.AllowedRefundSimulateStatuses.contains(status) then
        throw new IllegalArgumentException(
          s"Refund simulation status must be one of ${PaymosClient.AllowedRefundSimulateStatuses.mkString(", ")}"
        )
      requestObject(
        "POST",
        s"/v1/sandbox/refunds/$safeId/simulate",
        body = Some(JsonValue.JObj.of("status" -> JsonValue.JStr(status)))
      )

  /** Merchant balance operations (requires a Payout key `rk_*`). */
  final class BalancesResource private[PaymosClient] ():
    /** Retrieves available balances grouped by asset (`GET /v1/balances`). */
    def get(): Vector[JsonValue] =
      request("GET", "/v1/balances") match
        case JsonValue.JArr(items) => items
        case _ =>
          throw new JsonParseError("Expected JSON array response from GET /v1/balances", 0)

  /** Static payment channel resource operations. */
  final class PaymentChannelsResource private[PaymosClient] ():
    /** Creates or idempotently returns a payment channel (`POST /v1/payment-channels`). */
    def create(payload: CreatePaymentChannelRequest): JsonValue.JObj =
      if payload == null then
        throw new IllegalArgumentException("CreatePaymentChannelRequest cannot be null")
      requestObject("POST", "/v1/payment-channels", body = Some(payload.toJson))

    /** Retrieves a payment channel by ID (`GET /v1/payment-channels/{id}`). */
    def get(id: String): JsonValue.JObj =
      val safeId = PaymosCanonical.encodeRfc3986(PaymosSecurity.validatePathId(id, "paymentChannelId"))
      requestObject("GET", s"/v1/payment-channels/$safeId")

    /** Lists one cursor page of payment channels (`GET /v1/payment-channels`). */
    def list(options: PaymentChannelListOptions = PaymentChannelListOptions()): Page =
      if options == null then
        throw new IllegalArgumentException("PaymentChannelListOptions cannot be null")
      requestPage("/v1/payment-channels", options.toQueryParams)

    /** Lazily iterates payment channel pages up to `maxPages`, rejecting repeated cursors. */
    def iterate(
        options: PaymentChannelListOptions = PaymentChannelListOptions(),
        maxPages: Int = PaymosConfig.DefaultMaxPages
    ): Iterator[JsonValue] =
      if options == null then
        throw new IllegalArgumentException("PaymentChannelListOptions cannot be null")
      paginate(
        cursorOpt => list(options.copy(cursor = cursorOpt)),
        initialCursor = options.cursor,
        maxPages = maxPages
      )

    /** Blocks a payment channel from accepting new payments (`POST /v1/payment-channels/{id}/block`). */
    def block(id: String): JsonValue.JObj =
      val safeId = PaymosCanonical.encodeRfc3986(PaymosSecurity.validatePathId(id, "paymentChannelId"))
      requestObject("POST", s"/v1/payment-channels/$safeId/block")

    /** Re-enables a blocked payment channel (`POST /v1/payment-channels/{id}/unblock`). */
    def unblock(id: String): JsonValue.JObj =
      val safeId = PaymosCanonical.encodeRfc3986(PaymosSecurity.validatePathId(id, "paymentChannelId"))
      requestObject("POST", s"/v1/payment-channels/$safeId/unblock")

    /** Simulates a sandbox deposit to a payment channel
      * (`POST /v1/sandbox/payment-channels/{id}/simulate-deposit`).
      */
    def simulateDeposit(id: String, payload: SimulateDepositRequest): JsonValue.JObj =
      val safeId = PaymosCanonical.encodeRfc3986(PaymosSecurity.validatePathId(id, "paymentChannelId"))
      if payload == null then
        throw new IllegalArgumentException("SimulateDepositRequest cannot be null")
      requestObject(
        "POST",
        s"/v1/sandbox/payment-channels/$safeId/simulate-deposit",
        body = Some(payload.toJson)
      )

  /** Payment channel confirmed-deposit feed operations. */
  final class PaymentChannelDepositsResource private[PaymosClient] ():
    /** Reads one page of the confirmed-deposit feed (`GET /v1/payment-channel-deposits`).
      *
      * Store `page.nextCursor` after processing every page and pass it on the next poll.
      */
    def list(options: PaymentChannelDepositListOptions = PaymentChannelDepositListOptions()): Page =
      if options == null then
        throw new IllegalArgumentException("PaymentChannelDepositListOptions cannot be null")
      requestPage("/v1/payment-channel-deposits", options.toQueryParams)

    /** Retrieves a single payment channel deposit by ID (`GET /v1/payment-channel-deposits/{id}`). */
    def get(id: String): JsonValue.JObj =
      val safeId = PaymosCanonical.encodeRfc3986(PaymosSecurity.validatePathId(id, "depositId"))
      requestObject("GET", s"/v1/payment-channel-deposits/$safeId")

object PaymosClient:
  /** Refund payload keys that are strictly server-calculated and rejected before sending. */
  val ForbiddenRefundFields: Set[String] =
    Set("amount", "currency", "network", "destination_address", "address", "parts")

  /** Canonical refund creation modes. */
  val AllowedRefundModes: Set[String] = Set("full", "overpayment")

  /** Canonical sandbox invoice simulation stages. */
  val AllowedInvoiceSimulateStages: Set[String] =
    Set("paid", "overpaid", "underpay", "cancel", "paid_late")

  /** Canonical sandbox refund simulation terminal statuses. */
  val AllowedRefundSimulateStatuses: Set[String] = Set("completed", "failed", "cancelled")

  /** Canonical sandbox payment-channel deposit simulation stages. */
  val AllowedDepositSimulateStages: Set[String] = Set("confirming", "confirmed", "reorged")

  private val SafeRetryMethods: Set[String] = Set("GET", "HEAD", "OPTIONS")
  private val Retry429Methods: Set[String] = Set("GET", "HEAD", "OPTIONS", "POST")

  /** Convenience constructor using default production/sandbox origin `https://api.paymos.io`. */
  def apply(apiKey: String, apiSecret: String): PaymosClient =
    new PaymosClient(PaymosConfig(apiKey = apiKey, apiSecret = apiSecret))

  /** Creates a lazy cursor pagination iterator with strict repeated-cursor and `maxPages` checks.
    *
    * Throws [[PaginationError]] if the API repeats a previously seen cursor or returns another
    * `next_cursor` after `maxPages` pages have already been fetched.
    */
  def paginate(
      fetchPage: Option[String] => Page,
      initialCursor: Option[String] = None,
      maxPages: Int = PaymosConfig.DefaultMaxPages
  ): Iterator[JsonValue] =
    if fetchPage == null then throw new IllegalArgumentException("fetchPage cannot be null")
    if initialCursor == null then throw new IllegalArgumentException("initialCursor cannot be null")
    initialCursor.foreach { c =>
      if c == null then throw new IllegalArgumentException("initialCursor cannot contain null")
    }
    if maxPages < 1 then throw new IllegalArgumentException("maxPages must be at least 1")

    val sanitizedInitial = initialCursor.filter(_.nonEmpty)

    new Iterator[JsonValue]:
      private val seenCursors = mutable.HashSet.empty[String]
      private var nextCursorToFetch: Option[String] = sanitizedInitial
      private var currentItems: Iterator[JsonValue] = Iterator.empty
      private var pagesFetched: Int = 0
      private var finished: Boolean = false

      sanitizedInitial.foreach(seenCursors.add)

      override def hasNext: Boolean =
        while !currentItems.hasNext && !finished do
          if pagesFetched >= maxPages then
            throw new PaginationError(s"Pagination exceeded maximum page limit of $maxPages")
          val page = fetchPage(nextCursorToFetch)
          if page == null then throw new PaginationError("Pagination fetchPage returned null")
          val nextOpt = page.nextCursor match
            case None                                         => None
            case Some(next) if next == null || next.isEmpty   => None
            case Some(next) =>
              if !seenCursors.add(next) then
                throw new PaginationError(s"Repeated pagination cursor detected: $next")
              Some(next)
          pagesFetched += 1
          currentItems = page.items.iterator
          nextOpt match
            case None =>
              finished = true
            case Some(next) =>
              nextCursorToFetch = Some(next)
        currentItems.hasNext

      override def next(): JsonValue =
        if !hasNext then throw new NoSuchElementException("No more paginated items")
        currentItems.next()

  private[sdk] def requireNonBlank(value: String, fieldName: String): Unit =
    if value == null || value.trim.isEmpty then
      throw new IllegalArgumentException(s"$fieldName cannot be blank")

  private[sdk] def validateOptionalNonBlank(value: Option[String], fieldName: String): Unit =
    value.foreach { v =>
      if v == null || v.trim.isEmpty then
        throw new IllegalArgumentException(s"$fieldName cannot be blank")
    }

  private[sdk] def validateLimit(limit: Option[Int]): Unit =
    limit.foreach { n =>
      if n < 1 || n > 100 then throw new IllegalArgumentException("limit must be between 1 and 100")
    }

  private[sdk] def validateStatuses(statuses: Seq[String]): Unit =
    if statuses == null then throw new IllegalArgumentException("statuses cannot be null")
    if statuses.nonEmpty then
      val seen = mutable.HashSet.empty[String]
      statuses.foreach { s =>
        requireNonBlank(s, "status")
        if !seen.add(s) then
          throw new IllegalArgumentException(s"Duplicate status filter: $s")
      }

  private[sdk] def validateEpochRange(from: Option[Long], to: Option[Long]): Unit =
    from.foreach { f => if f < 0L then throw new IllegalArgumentException("createdFrom cannot be negative") }
    to.foreach { t => if t < 0L then throw new IllegalArgumentException("createdTo cannot be negative") }
    (from, to) match
      case (Some(f), Some(t)) if f >= t =>
        throw new IllegalArgumentException("createdTo must be later than createdFrom")
      case _ => ()

  private[sdk] def validateReason(reason: String): Unit =
    if reason == null || reason.trim.isEmpty || reason.length > 500 then
      throw new IllegalArgumentException("Cancellation reason must contain 1 to 500 characters")
    if PaymosCanonical.hasControlChar(reason) then
      throw new IllegalArgumentException("Cancellation reason cannot contain control characters")

  private def daemonThreadFactory(prefix: String): ThreadFactory =
    val counter = new AtomicInteger(1)
    new ThreadFactory:
      override def newThread(r: Runnable): Thread =
        val t = new Thread(r, s"$prefix-${counter.getAndIncrement()}")
        t.setDaemon(true)
        t
