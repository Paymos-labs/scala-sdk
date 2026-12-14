package io.paymos.sdk

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import java.time.Instant
import scala.collection.mutable.ArrayBuffer

/** Verified Paymos webhook event parsed from raw UTF-8 request bytes.
  *
  * @param eventId
  *   unique identifier of this webhook delivery (`event_id`)
  * @param eventType
  *   canonical event name (for example, `invoice.paid`, `withdrawal.completed`,
  *   `payment_channel.deposit.confirmed`)
  * @param version
  *   positive integer schema version (`version`)
  * @param occurredAt
  *   event creation timestamp in Unix seconds (`occurred_at`)
  * @param data
  *   parsed event payload object (`data`)
  * @param rawJson
  *   verified raw UTF-8 JSON string
  */
final case class WebhookEvent(
    eventId: String,
    eventType: String,
    version: Int,
    occurredAt: Long,
    data: JsonValue.JObj,
    rawJson: String
)

/** Hardened verifier and parser for Paymos `X-Webhook-Signature` webhook deliveries.
  *
  * Enforces strict header grammar with no `.trim()` normalization, rejects whitespace smuggling and
  * ASCII control characters, rejects malformed `v1=` tokens even when another `v1=` token is valid,
  * performs overflow-safe timestamp tolerance checks, and compares 32-byte digests with
  * `MessageDigest.isEqual` across every candidate secret and signature without early-exit leaks.
  */
object PaymosWebhook:
  /** Canonical Paymos webhook signature HTTP header name. */
  val SignatureHeaderName: String = "X-Webhook-Signature"

  /** Default replay tolerance window in seconds (5 minutes). */
  val DefaultToleranceSeconds: Long = 300L

  /** Maximum accepted `X-Webhook-Signature` header length in characters. */
  val MaxHeaderLength: Int = 4096

  /** Maximum accepted comma-separated tokens in `X-Webhook-Signature`. */
  val MaxHeaderParts: Int = 32

  /** Maximum number of candidate secrets accepted in a single verification call. */
  val MaxSecrets: Int = 32

  private val DigestHexLength: Int = 64
  private val DigestByteLength: Int = 32

  /** Verifies `X-Webhook-Signature` against raw webhook request bytes using a single secret.
    *
    * Returns `true` if and only if the header, timestamp window, and HMAC-SHA256 digest are all
    * valid; returns `false` on any failure.
    */
  def verifySignature(
      secret: String,
      header: String,
      rawBody: Array[Byte],
      toleranceSeconds: Long = DefaultToleranceSeconds,
      nowEpochSeconds: Long = Instant.now().getEpochSecond
  ): Boolean =
    verifySignature(Seq(secret), header, rawBody, toleranceSeconds, nowEpochSeconds)

  /** Verifies `X-Webhook-Signature` across multiple secrets (for zero-downtime secret rotation)
    * using the default tolerance window and current UTC clock.
    */
  def verifySignature(
      secrets: Seq[String],
      header: String,
      rawBody: Array[Byte]
  ): Boolean =
    verifySignature(secrets, header, rawBody, DefaultToleranceSeconds, Instant.now().getEpochSecond)

  /** Verifies `X-Webhook-Signature` across multiple secrets with an explicit tolerance window and
    * current UTC clock.
    */
  def verifySignature(
      secrets: Seq[String],
      header: String,
      rawBody: Array[Byte],
      toleranceSeconds: Long
  ): Boolean =
    verifySignature(secrets, header, rawBody, toleranceSeconds, Instant.now().getEpochSecond)

  /** Verifies `X-Webhook-Signature` across multiple secrets with explicit tolerance and clock. */
  def verifySignature(
      secrets: Seq[String],
      header: String,
      rawBody: Array[Byte],
      toleranceSeconds: Long,
      nowEpochSeconds: Long
  ): Boolean =
    try
      assertValidSignature(secrets, header, rawBody, toleranceSeconds, nowEpochSeconds)
      true
    catch case _: WebhookVerificationError => false

  /** Validates `X-Webhook-Signature` against raw webhook request bytes, throwing
    * [[WebhookVerificationError]] on any validation failure.
    */
  def assertValidSignature(
      secret: String,
      header: String,
      rawBody: Array[Byte],
      toleranceSeconds: Long = DefaultToleranceSeconds,
      nowEpochSeconds: Long = Instant.now().getEpochSecond
  ): Unit =
    assertValidSignature(Seq(secret), header, rawBody, toleranceSeconds, nowEpochSeconds)

  /** Validates `X-Webhook-Signature` across multiple secrets using default tolerance and UTC clock. */
  def assertValidSignature(
      secrets: Seq[String],
      header: String,
      rawBody: Array[Byte]
  ): Unit =
    assertValidSignature(
      secrets,
      header,
      rawBody,
      DefaultToleranceSeconds,
      Instant.now().getEpochSecond
    )

  /** Validates `X-Webhook-Signature` across multiple secrets with an explicit tolerance window. */
  def assertValidSignature(
      secrets: Seq[String],
      header: String,
      rawBody: Array[Byte],
      toleranceSeconds: Long
  ): Unit =
    assertValidSignature(secrets, header, rawBody, toleranceSeconds, Instant.now().getEpochSecond)

  /** Validates `X-Webhook-Signature` across multiple secrets with explicit tolerance and clock. */
  def assertValidSignature(
      secrets: Seq[String],
      header: String,
      rawBody: Array[Byte],
      toleranceSeconds: Long,
      nowEpochSeconds: Long
  ): Unit =
    val validatedSecrets = validateSecrets(secrets)
    if rawBody == null then
      throw new WebhookVerificationError("Raw webhook body cannot be null")
    if toleranceSeconds < 0L then
      throw new WebhookVerificationError("Webhook toleranceSeconds cannot be negative")

    val parsed = parseHeader(header)

    val diff = (BigInt(nowEpochSeconds) - BigInt(parsed.timestamp)).abs
    if diff > BigInt(toleranceSeconds) then
      throw new WebhookVerificationError("Webhook timestamp is outside the allowed tolerance window")

    val prefixBytes = (parsed.timestampRaw + ".").getBytes(StandardCharsets.US_ASCII)
    var matched = false
    var sIdx = 0
    while sIdx < validatedSecrets.length do
      val expected = PaymosCanonical.hmacSha256(validatedSecrets(sIdx), prefixBytes, rawBody)
      var dIdx = 0
      while dIdx < parsed.v1Digests.length do
        val eq = MessageDigest.isEqual(expected, parsed.v1Digests(dIdx))
        matched = matched | eq
        dIdx += 1
      sIdx += 1

    if !matched then
      throw new WebhookVerificationError("Webhook signature verification failed")

  /** Verifies `X-Webhook-Signature` on raw bytes BEFORE strictly parsing the webhook JSON envelope. */
  def verifyAndParse(
      secret: String,
      header: String,
      rawBody: Array[Byte],
      toleranceSeconds: Long = DefaultToleranceSeconds,
      nowEpochSeconds: Long = Instant.now().getEpochSecond
  ): WebhookEvent =
    verifyAndParse(Seq(secret), header, rawBody, toleranceSeconds, nowEpochSeconds)

  /** Verifies across multiple secrets and strictly parses the webhook JSON envelope using default
    * tolerance and UTC clock.
    */
  def verifyAndParse(
      secrets: Seq[String],
      header: String,
      rawBody: Array[Byte]
  ): WebhookEvent =
    verifyAndParse(secrets, header, rawBody, DefaultToleranceSeconds, Instant.now().getEpochSecond)

  /** Verifies across multiple secrets and strictly parses the webhook JSON envelope with explicit
    * tolerance.
    */
  def verifyAndParse(
      secrets: Seq[String],
      header: String,
      rawBody: Array[Byte],
      toleranceSeconds: Long
  ): WebhookEvent =
    verifyAndParse(secrets, header, rawBody, toleranceSeconds, Instant.now().getEpochSecond)

  /** Verifies across multiple secrets and strictly parses the webhook JSON envelope with explicit
    * tolerance and clock.
    */
  def verifyAndParse(
      secrets: Seq[String],
      header: String,
      rawBody: Array[Byte],
      toleranceSeconds: Long,
      nowEpochSeconds: Long
  ): WebhookEvent =
    if rawBody == null then
      throw new WebhookVerificationError("Raw webhook body cannot be null")
    if rawBody.length > PaymosJson.MaxInputBytes then
      throw new WebhookVerificationError(
        s"Webhook body exceeds maximum size of ${PaymosJson.MaxInputBytes} bytes"
      )

    assertValidSignature(secrets, header, rawBody, toleranceSeconds, nowEpochSeconds)

    val rawJson =
      try PaymosCanonical.decodeUtf8Strict(rawBody, "Webhook body")
      catch
        case ex: IllegalArgumentException =>
          throw new WebhookVerificationError("Webhook body is not valid UTF-8", ex)

    val parsedJson =
      try PaymosJson.parse(rawJson)
      catch
        case ex: JsonParseError =>
          throw new WebhookVerificationError("Webhook body is not valid RFC 8259 JSON", ex)

    val root = parsedJson match
      case obj: JsonValue.JObj => obj
      case _ =>
        throw new WebhookVerificationError("Webhook payload root must be a JSON object")

    val eventId = root
      .getString("event_id")
      .filter(_.trim.nonEmpty)
      .getOrElse(throw new WebhookVerificationError("Webhook envelope is missing non-blank event_id"))

    val eventType = root
      .getString("event_type")
      .filter(_.trim.nonEmpty)
      .getOrElse(throw new WebhookVerificationError("Webhook envelope is missing non-blank event_type"))

    val version = root
      .getInt("version")
      .filter(_ >= 1)
      .getOrElse(throw new WebhookVerificationError("Webhook envelope is missing positive integer version"))

    val occurredAt = root
      .getLong("occurred_at")
      .filter(_ >= 0L)
      .getOrElse(throw new WebhookVerificationError("Webhook envelope is missing non-negative occurred_at"))

    val data = root
      .getObject("data")
      .getOrElse(throw new WebhookVerificationError("Webhook envelope is missing object data field"))

    WebhookEvent(
      eventId = eventId,
      eventType = eventType,
      version = version,
      occurredAt = occurredAt,
      data = data,
      rawJson = rawJson
    )

  private final case class ParsedHeader(
      timestamp: Long,
      timestampRaw: String,
      v1Digests: Vector[Array[Byte]]
  )

  private def validateSecrets(secrets: Seq[String]): Vector[Array[Byte]] =
    if secrets == null then
      throw new WebhookVerificationError("At least one webhook secret is required")
    val out = Vector.newBuilder[Array[Byte]]
    val it = secrets.iterator
    var count = 0
    while it.hasNext do
      if count >= MaxSecrets then
        throw new WebhookVerificationError(s"Too many webhook secrets (maximum $MaxSecrets)")
      val secret = it.next()
      if secret == null || secret.isEmpty then
        throw new WebhookVerificationError("Webhook secret cannot be empty")
      if PaymosCanonical.hasControlChar(secret) then
        throw new WebhookVerificationError("Webhook secret cannot contain control characters")
      try out += PaymosCanonical.utf8BytesStrict(secret, "webhookSecret")
      catch
        case ex: IllegalArgumentException =>
          throw new WebhookVerificationError("Webhook secret contains invalid UTF-16 characters", ex)
      count += 1
    if count == 0 then
      throw new WebhookVerificationError("At least one webhook secret is required")
    out.result()

  private def parseHeader(header: String): ParsedHeader =
    if header == null || header.isEmpty then
      throw new WebhookVerificationError("Webhook signature header is missing")
    if header.length > MaxHeaderLength then
      throw new WebhookVerificationError(
        s"Webhook signature header exceeds maximum length of $MaxHeaderLength"
      )
    if !PaymosCanonical.isPrintableAsciiNoSpace(header) then
      throw new WebhookVerificationError(
        "Webhook signature header must contain only printable ASCII characters (0x21-0x7E)"
      )

    val parts = header.split(",", -1)
    if parts.isEmpty || parts.length > MaxHeaderParts then
      throw new WebhookVerificationError(
        s"Webhook signature header must contain between 1 and $MaxHeaderParts parts"
      )

    var timestampOpt: Option[Long] = None
    var timestampRawOpt: Option[String] = None
    val digests = new ArrayBuffer[Array[Byte]](parts.length)

    var i = 0
    while i < parts.length do
      val part = parts(i)
      if part.isEmpty then
        throw new WebhookVerificationError("Webhook signature header contains an empty part")
      val eqIdx = part.indexOf('=')
      if eqIdx <= 0 then
        throw new WebhookVerificationError("Webhook signature header contains a malformed token")
      val key = part.substring(0, eqIdx)
      val value = part.substring(eqIdx + 1)

      key match
        case "t" =>
          if timestampOpt.isDefined then
            throw new WebhookVerificationError("Duplicate timestamp 't=' token in webhook signature header")
          val ts = parseStrictTimestamp(value)
          timestampOpt = Some(ts)
          timestampRawOpt = Some(value)
        case "v1" =>
          digests += decodeStrictLowerHex32(value)
        case other =>
          if !isValidExtensionKey(other) || value.isEmpty || value.indexOf('=') >= 0 then
            throw new WebhookVerificationError("Malformed token in webhook signature header")
      i += 1

    val timestamp = timestampOpt.getOrElse {
      throw new WebhookVerificationError("Missing 't=' timestamp token in webhook signature header")
    }
    val timestampRaw = timestampRawOpt.getOrElse {
      throw new WebhookVerificationError("Missing 't=' timestamp token in webhook signature header")
    }
    if digests.isEmpty then
      throw new WebhookVerificationError("Missing 'v1=' signature token in webhook signature header")

    ParsedHeader(timestamp, timestampRaw, digests.toVector)

  private def parseStrictTimestamp(value: String): Long =
    if value.isEmpty || value.length > 19 then
      throw new WebhookVerificationError("Webhook timestamp must contain 1 to 19 ASCII digits")
    if value.length > 1 && value.charAt(0) == '0' then
      throw new WebhookVerificationError("Webhook timestamp cannot contain leading zeros")
    var i = 0
    while i < value.length do
      val c = value.charAt(i)
      if c < '0' || c > '9' then
        throw new WebhookVerificationError("Webhook timestamp must contain only ASCII digits")
      i += 1
    try
      val parsed = java.lang.Long.parseLong(value)
      if parsed < 0L then
        throw new WebhookVerificationError("Webhook timestamp cannot be negative")
      parsed
    catch
      case _: NumberFormatException =>
        throw new WebhookVerificationError("Webhook timestamp exceeds signed 64-bit range")

  private def decodeStrictLowerHex32(hex: String): Array[Byte] =
    if hex.length != DigestHexLength then
      throw new WebhookVerificationError("Webhook v1 signature must be exactly 64 lowercase hex characters")
    val out = new Array[Byte](DigestByteLength)
    var i = 0
    while i < DigestByteLength do
      val hi = lowerHexNibble(hex.charAt(i * 2))
      val lo = lowerHexNibble(hex.charAt(i * 2 + 1))
      if hi < 0 || lo < 0 then
        throw new WebhookVerificationError("Webhook v1 signature must contain only lowercase hexadecimal digits")
      out(i) = ((hi << 4) | lo).toByte
      i += 1
    out

  private def lowerHexNibble(c: Char): Int =
    if c >= '0' && c <= '9' then c - '0'
    else if c >= 'a' && c <= 'f' then 10 + (c - 'a')
    else -1

  private def isValidExtensionKey(key: String): Boolean =
    if key.isEmpty then return false
    var i = 0
    while i < key.length do
      val c = key.charAt(i)
      val ok = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_' || c == '-'
      if !ok then return false
      i += 1
    true
