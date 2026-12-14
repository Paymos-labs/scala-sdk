package io.paymos.sdk

import java.nio.ByteBuffer
import java.nio.CharBuffer
import java.nio.charset.CharacterCodingException
import java.nio.charset.CodingErrorAction
import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import java.util.Base64
import java.util.Locale
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec

/** Canonical RFC 3986 encoding, SHA-256 hashing, and HMAC-SHA256 request signing for Paymos. */
object PaymosCanonical:
  /** Canonical authorization scheme prefix (`HMAC-SHA256`). */
  val AuthorizationScheme: String = "HMAC-SHA256"

  /** Canonical request timestamp header name (`X-Request-Timestamp`). */
  val TimestampHeaderName: String = "X-Request-Timestamp"

  private val LowerHexDigits: Array[Char] = "0123456789abcdef".toCharArray
  private val UpperHexDigits: Array[Char] = "0123456789ABCDEF".toCharArray

  /** Signed Paymos request headers produced by [[signRequest]].
    *
    * @param authorization
    *   full `Authorization` header value (`HMAC-SHA256 {apiKey}:{base64Signature}`)
    * @param timestamp
    *   Unix epoch seconds string sent in `X-Request-Timestamp`
    * @param signature
    *   Base64-encoded HMAC-SHA256 digest
    */
  final case class SignedHeaders(
      authorization: String,
      timestamp: String,
      signature: String
  ):
    /** Returns the headers as an immutable map ready to attach to an HTTP request. */
    def toHeaderMap: Map[String, String] =
      Map(
        "Authorization" -> authorization,
        TimestampHeaderName -> timestamp
      )

  /** Percent-encodes `value` according to RFC 3986 §2.3 using uppercase UTF-8 hex escapes.
    *
    * Unreserved characters (`A-Z`, `a-z`, `0-9`, `-`, `.`, `_`, `~`) remain unencoded.
    */
  def encodeRfc3986(value: String): String =
    if value == null then throw new IllegalArgumentException("Value to RFC 3986 encode cannot be null")
    val bytes = utf8BytesStrict(value, "value")
    val sb = new java.lang.StringBuilder(bytes.length * 2)
    var i = 0
    while i < bytes.length do
      val b = bytes(i) & 0xff
      if isUnreserved(b) then sb.append(b.toChar)
      else
        sb.append('%')
        sb.append(UpperHexDigits(b >>> 4))
        sb.append(UpperHexDigits(b & 0x0f))
      i += 1
    sb.toString

  /** Builds a canonical sorted RFC 3986 query string.
    *
    * Keys are sorted lexicographically, and repeated values for the same key are sorted
    * lexicographically. Returns `""` when `params` is empty, otherwise `"?k=v&..."`.
    */
  def canonicalQuery(params: Seq[(String, String)]): String =
    if params == null then throw new IllegalArgumentException("Query parameters cannot be null")
    if params.isEmpty then ""
    else
      val validated = params.map { pair =>
        if pair == null then
          throw new IllegalArgumentException("Query parameter entry cannot be null")
        val (k, v) = pair
        if k == null || k.isEmpty then
          throw new IllegalArgumentException("Query parameter key cannot be null or empty")
        if v == null then
          throw new IllegalArgumentException(s"Query parameter value for '$k' cannot be null")
        (k, v)
      }
      val sorted = validated.sorted
      val sb = new java.lang.StringBuilder()
      sb.append('?')
      var i = 0
      while i < sorted.length do
        if i > 0 then sb.append('&')
        val (k, v) = sorted(i)
        sb.append(encodeRfc3986(k))
        sb.append('=')
        sb.append(encodeRfc3986(v))
        i += 1
      sb.toString

  /** Computes the lowercase hexadecimal SHA-256 digest of `bytes`. */
  def sha256Hex(bytes: Array[Byte]): String =
    if bytes == null then throw new IllegalArgumentException("Bytes to hash cannot be null")
    val digest = MessageDigest.getInstance("SHA-256").digest(bytes)
    bytesToLowerHex(digest)

  /** Computes canonical Paymos HMAC-SHA256 request signing headers.
    *
    * Signs `"{timestamp}\n{METHOD}\n{path}\n{query}\n{bodyHash}"`, where `bodyHash` is `""` when
    * `bodyBytes` is empty (never `sha256("")`) and lowercase hex SHA-256 otherwise.
    */
  def signRequest(
      apiKey: String,
      apiSecret: String,
      method: String,
      path: String,
      query: String,
      bodyBytes: Array[Byte],
      timestamp: String
  ): SignedHeaders =
    validateApiKey(apiKey)
    validateApiSecret(apiSecret)
    val normalizedMethod = validateAndNormalizeMethod(method)
    validatePath(path)
    validateQuery(query)
    if bodyBytes == null then throw new IllegalArgumentException("Request body bytes cannot be null")
    validateTimestampString(timestamp)

    val bodyHash = if bodyBytes.isEmpty then "" else sha256Hex(bodyBytes)
    val canonical = s"$timestamp\n$normalizedMethod\n$path\n$query\n$bodyHash"
    val secretBytes = utf8BytesStrict(apiSecret, "apiSecret")
    val canonicalBytes = utf8BytesStrict(canonical, "canonical")
    val macBytes = hmacSha256(secretBytes, canonicalBytes)
    val sig = Base64.getEncoder.encodeToString(macBytes)
    SignedHeaders(
      authorization = s"$AuthorizationScheme $apiKey:$sig",
      timestamp = timestamp,
      signature = sig
    )

  /** Computes canonical Paymos HMAC-SHA256 request signing headers using an epoch-second timestamp. */
  def signRequest(
      apiKey: String,
      apiSecret: String,
      method: String,
      path: String,
      query: String,
      bodyBytes: Array[Byte],
      timestampEpochSeconds: Long
  ): SignedHeaders =
    if timestampEpochSeconds < 0L then
      throw new IllegalArgumentException("Request timestamp cannot be negative")
    signRequest(apiKey, apiSecret, method, path, query, bodyBytes, timestampEpochSeconds.toString)

  private[sdk] def hmacSha256(secretBytes: Array[Byte], parts: Array[Byte]*): Array[Byte] =
    val mac = Mac.getInstance("HmacSHA256")
    mac.init(new SecretKeySpec(secretBytes, "HmacSHA256"))
    parts.foreach(mac.update)
    mac.doFinal()

  private[sdk] def bytesToLowerHex(bytes: Array[Byte]): String =
    val out = new Array[Char](bytes.length * 2)
    var i = 0
    while i < bytes.length do
      val v = bytes(i) & 0xff
      out(i * 2) = LowerHexDigits(v >>> 4)
      out(i * 2 + 1) = LowerHexDigits(v & 0x0f)
      i += 1
    new String(out)

  private[sdk] def hasControlChar(s: String): Boolean =
    var i = 0
    while i < s.length do
      val c = s.charAt(i)
      if c <= 0x1f || c == 0x7f || Character.isISOControl(c) then return true
      i += 1
    false

  private[sdk] def hasWhitespaceOrControl(s: String): Boolean =
    var i = 0
    while i < s.length do
      val c = s.charAt(i)
      if c <= 0x20 || c == 0x7f || Character.isISOControl(c) || Character.isWhitespace(c) || Character.isSpaceChar(c) then
        return true
      i += 1
    false

  private[sdk] def isPrintableAscii(s: String): Boolean =
    var i = 0
    while i < s.length do
      val c = s.charAt(i)
      if c < 0x20 || c > 0x7e then return false
      i += 1
    true

  private[sdk] def isPrintableAsciiNoSpace(s: String): Boolean =
    var i = 0
    while i < s.length do
      val c = s.charAt(i)
      if c < 0x21 || c > 0x7e then return false
      i += 1
    true

  private[sdk] def utf8BytesStrict(s: String, fieldName: String): Array[Byte] =
    if s == null then throw new IllegalArgumentException(s"$fieldName cannot be null")
    val encoder = StandardCharsets.UTF_8
      .newEncoder()
      .onMalformedInput(CodingErrorAction.REPORT)
      .onUnmappableCharacter(CodingErrorAction.REPORT)
    try
      val buf: ByteBuffer = encoder.encode(CharBuffer.wrap(s))
      val out = new Array[Byte](buf.remaining())
      buf.get(out)
      out
    catch
      case _: CharacterCodingException =>
        throw new IllegalArgumentException(s"$fieldName contains invalid UTF-16 surrogate sequences")

  private[sdk] def decodeUtf8Strict(bytes: Array[Byte], context: String): String =
    if bytes == null then throw new IllegalArgumentException(s"$context cannot be null")
    val decoder = StandardCharsets.UTF_8
      .newDecoder()
      .onMalformedInput(CodingErrorAction.REPORT)
      .onUnmappableCharacter(CodingErrorAction.REPORT)
    try decoder.decode(ByteBuffer.wrap(bytes)).toString
    catch
      case ex: CharacterCodingException =>
        throw new IllegalArgumentException(s"$context contains invalid UTF-8 bytes", ex)

  private[sdk] def validateApiKey(apiKey: String): Unit =
    if apiKey == null || apiKey.isEmpty then
      throw new IllegalArgumentException("apiKey cannot be null or empty")
    if !isPrintableAsciiNoSpace(apiKey) then
      throw new IllegalArgumentException("apiKey must contain only printable ASCII characters (0x21-0x7E)")
    if apiKey.indexOf(':') >= 0 then
      throw new IllegalArgumentException("apiKey cannot contain ':'")

  private[sdk] def validateApiSecret(apiSecret: String): Unit =
    if apiSecret == null || apiSecret.isEmpty then
      throw new IllegalArgumentException("apiSecret cannot be null or empty")
    if hasControlChar(apiSecret) then
      throw new IllegalArgumentException("apiSecret cannot contain control characters")
    utf8BytesStrict(apiSecret, "apiSecret")
    ()

  private def validateAndNormalizeMethod(method: String): String =
    if method == null || method.isEmpty then
      throw new IllegalArgumentException("HTTP method cannot be null or empty")
    var i = 0
    while i < method.length do
      val c = method.charAt(i)
      if !((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')) then
        throw new IllegalArgumentException("HTTP method must contain only ASCII letters")
      i += 1
    method.toUpperCase(Locale.ROOT)

  private[sdk] def validatePath(path: String): Unit =
    if path == null || !path.startsWith("/") then
      throw new IllegalArgumentException("Request path must start with '/'")
    if !isPrintableAsciiNoSpace(path) then
      throw new IllegalArgumentException("Request path must contain only printable ASCII characters (0x21-0x7E)")
    if path.indexOf('\\') >= 0 || path.indexOf('?') >= 0 || path.indexOf('#') >= 0 then
      throw new IllegalArgumentException("Request path cannot contain '\\', '?' or '#'")

  private def validateQuery(query: String): Unit =
    if query == null then throw new IllegalArgumentException("Request query cannot be null")
    if query.nonEmpty then
      if !query.startsWith("?") then
        throw new IllegalArgumentException("Non-empty query must start with '?'")
      if !isPrintableAsciiNoSpace(query) then
        throw new IllegalArgumentException("Request query must contain only printable ASCII characters (0x21-0x7E)")
      if query.indexOf('#') >= 0 then
        throw new IllegalArgumentException("Request query cannot contain '#'")

  private def validateTimestampString(timestamp: String): Unit =
    if timestamp == null || timestamp.isEmpty || timestamp.length > 19 then
      throw new IllegalArgumentException("Timestamp must be 1 to 19 ASCII digits")
    if timestamp.length > 1 && timestamp.charAt(0) == '0' then
      throw new IllegalArgumentException("Timestamp cannot have leading zeros")
    var i = 0
    while i < timestamp.length do
      val c = timestamp.charAt(i)
      if c < '0' || c > '9' then
        throw new IllegalArgumentException("Timestamp must contain only ASCII digits")
      i += 1
    try
      val parsed = java.lang.Long.parseLong(timestamp)
      if parsed < 0L then throw new IllegalArgumentException("Timestamp cannot be negative")
    catch
      case _: NumberFormatException =>
        throw new IllegalArgumentException("Timestamp exceeds signed 64-bit range")

  private def isUnreserved(b: Int): Boolean =
    (b >= 'A' && b <= 'Z') ||
      (b >= 'a' && b <= 'z') ||
      (b >= '0' && b <= '9') ||
      b == '-' || b == '.' || b == '_' || b == '~'
