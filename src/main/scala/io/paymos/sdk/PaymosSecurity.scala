package io.paymos.sdk

import java.net.URI
import java.net.URISyntaxException
import java.util.Locale

/** Security validation utilities for API origins, path identifiers, and hosted checkout URLs. */
object PaymosSecurity:
  /** Maximum allowed character length for a resource path identifier. */
  val MaxPathIdLength: Int = 128

  /** Maximum allowed character length for a hosted checkout URL. */
  val MaxCheckoutUrlLength: Int = 2048

  /** Validates and normalizes an API base URL.
    *
    * Requires `https` by default; `http` is permitted strictly for `127.0.0.1` or `localhost` when
    * `allowInsecureLocalhost` is `true`. Rejects userinfo, query strings, fragments, non-root
    * paths, whitespace, backslashes, and control characters, and strips a single trailing `/`.
    */
  def validateBaseUrl(url: String, allowInsecureLocalhost: Boolean = false): String =
    if url == null || url.isEmpty then
      throw new IllegalArgumentException("Base URL cannot be null or empty")
    if PaymosCanonical.hasWhitespaceOrControl(url) then
      throw new IllegalArgumentException("Base URL cannot contain whitespace or control characters")
    if url.indexOf('\\') >= 0 || url.indexOf('?') >= 0 || url.indexOf('#') >= 0 then
      throw new IllegalArgumentException("Base URL cannot contain backslashes, query strings, or fragments")

    val uri = parseUri(url, "Base URL")
    if !uri.isAbsolute then
      throw new IllegalArgumentException("Base URL must be an absolute URI")

    val scheme = Option(uri.getScheme).map(_.toLowerCase(Locale.ROOT)).getOrElse("")
    val rawAuthority = Option(uri.getRawAuthority).getOrElse("")
    if uri.getRawUserInfo != null || rawAuthority.indexOf('@') >= 0 then
      throw new IllegalArgumentException("Base URL cannot contain userinfo")

    val host = Option(uri.getHost).filter(_.nonEmpty).getOrElse {
      throw new IllegalArgumentException("Base URL must include a valid host")
    }

    if rawAuthority.endsWith(":") then
      throw new IllegalArgumentException("Base URL cannot contain an empty port")
    if uri.getPort != -1 && (uri.getPort < 1 || uri.getPort > 65535) then
      throw new IllegalArgumentException("Base URL port must be between 1 and 65535")

    val lowerHost = host.toLowerCase(Locale.ROOT)
    scheme match
      case "https" => ()
      case "http" =>
        if !allowInsecureLocalhost || (lowerHost != "127.0.0.1" && lowerHost != "localhost") then
          throw new IllegalArgumentException(
            "Base URL must use https (http is allowed only for 127.0.0.1 or localhost when allowInsecureLocalhost is true)"
          )
      case _ =>
        throw new IllegalArgumentException("Base URL must use the https scheme")

    if uri.getRawQuery != null || uri.getRawFragment != null then
      throw new IllegalArgumentException("Base URL cannot contain query or fragment components")

    val rawPath = Option(uri.getRawPath).getOrElse("")
    if rawPath.nonEmpty && rawPath != "/" then
      throw new IllegalArgumentException("Base URL must be an origin without a path")

    if url.endsWith("/") then url.dropRight(1) else url

  /** Validates a Paymos resource path identifier before URL interpolation.
    *
    * Rejects blank values, length over 128, `/`, `\`, `..`, `.`, `%`, `?`, `#`, whitespace, control
    * characters, and invalid UTF-16 surrogate pairs.
    */
  def validatePathId(id: String, fieldName: String = "id"): String =
    val label = if fieldName == null || fieldName.isEmpty then "id" else fieldName
    if id == null || id.isEmpty || id.trim.isEmpty then
      throw new IllegalArgumentException(s"$label cannot be blank")
    if id.length > MaxPathIdLength then
      throw new IllegalArgumentException(s"$label cannot exceed $MaxPathIdLength characters")
    if PaymosCanonical.hasWhitespaceOrControl(id) then
      throw new IllegalArgumentException(s"$label cannot contain whitespace or control characters")
    if id == "." || id.contains("..") then
      throw new IllegalArgumentException(s"$label cannot contain path traversal sequences")
    var i = 0
    while i < id.length do
      val c = id.charAt(i)
      if c == '/' || c == '\\' || c == '%' || c == '?' || c == '#' then
        throw new IllegalArgumentException(s"$label contains forbidden character '$c'")
      i += 1
    // Verify valid UTF-16 scalar values
    PaymosCanonical.utf8BytesStrict(id, label)
    id

  /** Validates a Paymos hosted checkout URL before redirecting a customer.
    *
    * Allows ONLY printable ASCII (`0x21..0x7E`) `https` URLs on `checkout.paymos.io`,
    * `pay.paymos.io`, `paymos.io`, or valid `*.paymos.io` subdomains with the default port only
    * (no explicit `:port`), no userinfo, no malformed percent escapes or percent-encoded ASCII
    * control characters (`%00`–`%1F`, `%7F`), and no path traversal (`..`, `%2e`, `%2f`, `%5c`,
    * `%25`).
    */
  def validateCheckoutUrl(url: String): String =
    if url == null || url.isEmpty then
      throw new IllegalArgumentException("Checkout URL cannot be null or empty")
    if url.length > MaxCheckoutUrlLength then
      throw new IllegalArgumentException(s"Checkout URL exceeds maximum length of $MaxCheckoutUrlLength")
    if !PaymosCanonical.isPrintableAsciiNoSpace(url) then
      throw new IllegalArgumentException("Checkout URL must contain only printable ASCII characters (0x21-0x7E)")
    if url.indexOf('\\') >= 0 then
      throw new IllegalArgumentException("Checkout URL cannot contain backslashes")
    validatePercentEscapes(url)

    val uri = parseUri(url, "Checkout URL")
    if !uri.isAbsolute then
      throw new IllegalArgumentException("Checkout URL must be an absolute URI")

    val scheme = Option(uri.getScheme).map(_.toLowerCase(Locale.ROOT)).getOrElse("")
    if scheme != "https" then
      throw new IllegalArgumentException("Checkout URL must use the https scheme")

    val rawAuthority = Option(uri.getRawAuthority).getOrElse("")
    if uri.getRawUserInfo != null || rawAuthority.indexOf('@') >= 0 then
      throw new IllegalArgumentException("Checkout URL cannot contain userinfo")
    if uri.getPort != -1 || rawAuthority.indexOf(':') >= 0 then
      throw new IllegalArgumentException("Checkout URL must use the default HTTPS port without an explicit :port")

    val host = Option(uri.getHost).filter(_.nonEmpty).getOrElse {
      throw new IllegalArgumentException("Checkout URL must include a valid host")
    }
    val lowerHost = host.toLowerCase(Locale.ROOT)
    if rawAuthority.toLowerCase(Locale.ROOT) != lowerHost then
      throw new IllegalArgumentException("Checkout URL authority must match canonical host")
    if !isAllowedPaymosHost(lowerHost) then
      throw new IllegalArgumentException("Checkout URL host must be paymos.io or a *.paymos.io subdomain")

    val rawPath = Option(uri.getRawPath).getOrElse("")
    val lowerPath = rawPath.toLowerCase(Locale.ROOT)
    if lowerPath.contains("..") ||
      lowerPath.contains("%2e") ||
      lowerPath.contains("%2f") ||
      lowerPath.contains("%5c") ||
      lowerPath.contains("%25") ||
      lowerPath.contains("//")
    then
      throw new IllegalArgumentException("Checkout URL path contains forbidden traversal or encoded path characters")

    if rawPath.nonEmpty then
      val segments = rawPath.split("/", -1)
      var idx = 0
      while idx < segments.length do
        val seg = segments(idx)
        if seg == "." || seg == ".." then
          throw new IllegalArgumentException("Checkout URL path contains dot-segment traversal")
        idx += 1

    url

  private def validatePercentEscapes(url: String): Unit =
    var i = 0
    val len = url.length
    while i < len do
      if url.charAt(i) == '%' then
        if i + 2 >= len then
          throw new IllegalArgumentException("Checkout URL contains an incomplete percent-escape")
        val hi = asciiHexNibble(url.charAt(i + 1))
        val lo = asciiHexNibble(url.charAt(i + 2))
        if hi < 0 || lo < 0 then
          throw new IllegalArgumentException("Checkout URL contains a malformed percent-escape")
        val decoded = (hi << 4) | lo
        if decoded <= 0x1f || decoded == 0x7f then
          throw new IllegalArgumentException("Checkout URL cannot contain percent-encoded control characters")
        i += 3
      else i += 1

  private def asciiHexNibble(c: Char): Int =
    if c >= '0' && c <= '9' then c - '0'
    else if c >= 'a' && c <= 'f' then 10 + (c - 'a')
    else if c >= 'A' && c <= 'F' then 10 + (c - 'A')
    else -1

  private def parseUri(raw: String, label: String): URI =
    try new URI(raw)
    catch
      case ex: URISyntaxException =>
        throw new IllegalArgumentException(s"$label is not a valid URI", ex)

  private def isAllowedPaymosHost(lowerHost: String): Boolean =
    if lowerHost == "checkout.paymos.io" || lowerHost == "pay.paymos.io" || lowerHost == "paymos.io" then
      true
    else if lowerHost.endsWith(".paymos.io") then
      val prefix = lowerHost.stripSuffix(".paymos.io")
      isValidDnsPrefix(prefix)
    else false

  private def isValidDnsPrefix(prefix: String): Boolean =
    if prefix.isEmpty then return false
    val labels = prefix.split("\\.", -1)
    var i = 0
    while i < labels.length do
      val label = labels(i)
      if label.isEmpty || label.length > 63 then return false
      if label.charAt(0) == '-' || label.charAt(label.length - 1) == '-' then return false
      var j = 0
      while j < label.length do
        val c = label.charAt(j)
        val ok = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '-'
        if !ok then return false
        j += 1
      i += 1
    true
