package io.paymos.sdk

import java.time.Clock
import java.time.Duration

/** Immutable, validated configuration for [[PaymosClient]].
  *
  * Production (`pk_live_*` / `rk_live_*`) and Sandbox (`pk_test_*` / `rk_test_*`) credentials
  * share the single canonical Merchant API host `https://api.paymos.io`.
  *
  * `toString` always redacts `apiSecret` and masks `apiKey`.
  */
final class PaymosConfig private (
    val apiKey: String,
    val apiSecret: String,
    val baseUrl: String,
    val connectTimeout: Duration,
    val requestTimeout: Duration,
    val maxRetries: Int,
    val baseDelayMs: Long,
    val maxResponseBytes: Int,
    val userAgent: String,
    val allowInsecureLocalhost: Boolean,
    val clock: Clock
):
  override def toString: String =
    s"PaymosConfig(apiKey=${PaymosConfig.maskKey(apiKey)}, apiSecret=<redacted>, baseUrl=$baseUrl, " +
      s"connectTimeout=$connectTimeout, requestTimeout=$requestTimeout, maxRetries=$maxRetries, " +
      s"baseDelayMs=$baseDelayMs, maxResponseBytes=$maxResponseBytes, userAgent=$userAgent)"

object PaymosConfig:
  /** Current SDK version string. */
  val SdkVersion: String = "1.0.0"

  /** Single shared Merchant API origin for both Production and Sandbox credentials. */
  val DefaultBaseUrl: String = "https://api.paymos.io"

  /** Default `User-Agent` header sent on all API requests (`paymos-` prefix per contract). */
  val DefaultUserAgent: String = s"paymos-scala/$SdkVersion"

  /** Default TCP/TLS connection timeout (10 seconds). */
  val DefaultConnectTimeout: Duration = Duration.ofSeconds(10)

  /** Default end-to-end request timeout covering headers and full response body (30 seconds). */
  val DefaultRequestTimeout: Duration = Duration.ofSeconds(30)

  /** Default maximum retries after the initial attempt (`contract.json`: 2). */
  val DefaultMaxRetries: Int = 2

  /** Default exponential backoff base delay in milliseconds (`contract.json`: 150). */
  val DefaultBaseDelayMs: Long = 150L

  /** Maximum respected `Retry-After` delay in seconds (60 seconds). */
  val DefaultMaxRetryAfterSeconds: Long = 60L

  /** Default maximum accepted HTTP response body size in bytes (2 MiB). */
  val DefaultMaxResponseBytes: Int = 2 * 1024 * 1024

  /** Default maximum pages followed by cursor pagination helpers (`contract.json`: 100). */
  val DefaultMaxPages: Int = 100

  /** Maximum allowed connect/request timeout duration (10 minutes), preventing nanosecond overflow. */
  val MaxAllowedTimeout: Duration = Duration.ofMinutes(10)

  private val MinResponseBytes: Int = 1024
  private val MaxAllowedResponseBytes: Int = 16 * 1024 * 1024
  private val MaxAllowedRetries: Int = 10
  private val MaxAllowedBaseDelayMs: Long = 30000L

  /** Creates a validated [[PaymosConfig]] instance. */
  def apply(
      apiKey: String,
      apiSecret: String,
      baseUrl: String = DefaultBaseUrl,
      connectTimeout: Duration = DefaultConnectTimeout,
      requestTimeout: Duration = DefaultRequestTimeout,
      maxRetries: Int = DefaultMaxRetries,
      baseDelayMs: Long = DefaultBaseDelayMs,
      maxResponseBytes: Int = DefaultMaxResponseBytes,
      userAgent: String = DefaultUserAgent,
      allowInsecureLocalhost: Boolean = false,
      clock: Clock = Clock.systemUTC()
  ): PaymosConfig =
    PaymosCanonical.validateApiKey(apiKey)
    PaymosCanonical.validateApiSecret(apiSecret)
    val normalizedBaseUrl = PaymosSecurity.validateBaseUrl(baseUrl, allowInsecureLocalhost)

    if connectTimeout == null || connectTimeout.isZero || connectTimeout.isNegative then
      throw new IllegalArgumentException("connectTimeout must be positive")
    if connectTimeout.compareTo(MaxAllowedTimeout) > 0 then
      throw new IllegalArgumentException(s"connectTimeout cannot exceed $MaxAllowedTimeout")
    if requestTimeout == null || requestTimeout.isZero || requestTimeout.isNegative then
      throw new IllegalArgumentException("requestTimeout must be positive")
    if requestTimeout.compareTo(MaxAllowedTimeout) > 0 then
      throw new IllegalArgumentException(s"requestTimeout cannot exceed $MaxAllowedTimeout")
    if maxRetries < 0 || maxRetries > MaxAllowedRetries then
      throw new IllegalArgumentException(s"maxRetries must be between 0 and $MaxAllowedRetries")
    if baseDelayMs < 0L || baseDelayMs > MaxAllowedBaseDelayMs then
      throw new IllegalArgumentException(s"baseDelayMs must be between 0 and $MaxAllowedBaseDelayMs")
    if maxResponseBytes < MinResponseBytes || maxResponseBytes > MaxAllowedResponseBytes then
      throw new IllegalArgumentException(
        s"maxResponseBytes must be between $MinResponseBytes and $MaxAllowedResponseBytes"
      )
    if userAgent == null || userAgent.isEmpty || !userAgent.startsWith("paymos-") then
      throw new IllegalArgumentException("userAgent must start with 'paymos-'")
    if !PaymosCanonical.isPrintableAscii(userAgent) then
      throw new IllegalArgumentException("userAgent must contain only printable ASCII characters (0x20-0x7E)")
    if clock == null then
      throw new IllegalArgumentException("clock cannot be null")

    new PaymosConfig(
      apiKey = apiKey,
      apiSecret = apiSecret,
      baseUrl = normalizedBaseUrl,
      connectTimeout = connectTimeout,
      requestTimeout = requestTimeout,
      maxRetries = maxRetries,
      baseDelayMs = baseDelayMs,
      maxResponseBytes = maxResponseBytes,
      userAgent = userAgent,
      allowInsecureLocalhost = allowInsecureLocalhost,
      clock = clock
    )

  private[sdk] def maskKey(key: String): String =
    if key == null || key.length <= 8 then "<redacted>"
    else s"${key.substring(0, 8)}***"
