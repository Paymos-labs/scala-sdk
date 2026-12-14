package io.paymos.sdk

import scala.collection.immutable.VectorMap
import scala.collection.mutable

/** Immutable AST for strict RFC 8259 JSON values. */
sealed trait JsonValue:
  /** Returns the string content if this value is a [[JsonValue.JStr]]. */
  def asString: Option[String] = this match
    case JsonValue.JStr(v) => Some(v)
    case _                 => None

  /** Returns the boolean content if this value is a [[JsonValue.JBool]]. */
  def asBoolean: Option[Boolean] = this match
    case JsonValue.JBool(v) => Some(v)
    case _                  => None

  /** Returns the numeric content if this value is a [[JsonValue.JNum]]. */
  def asBigDecimal: Option[BigDecimal] = this match
    case JsonValue.JNum(v) => Some(v)
    case _                 => None

  /** Returns an exact `Long` if this value is an integral [[JsonValue.JNum]] in `Long` range. */
  def asLong: Option[Long] = this match
    case JsonValue.JNum(v) =>
      try Some(v.bigDecimal.longValueExact())
      catch case _: ArithmeticException => None
    case _ => None

  /** Returns an exact `Int` if this value is an integral [[JsonValue.JNum]] in `Int` range. */
  def asInt: Option[Int] = this match
    case JsonValue.JNum(v) =>
      try Some(v.bigDecimal.intValueExact())
      catch case _: ArithmeticException => None
    case _ => None

  /** Returns elements if this value is a [[JsonValue.JArr]]. */
  def asArray: Option[Vector[JsonValue]] = this match
    case JsonValue.JArr(vs) => Some(vs)
    case _                  => None

  /** Returns this value as a [[JsonValue.JObj]] if it is an object. */
  def asObject: Option[JsonValue.JObj] = this match
    case obj: JsonValue.JObj => Some(obj)
    case _                   => None

  /** Looks up a field on a [[JsonValue.JObj]]; returns `None` for non-objects. */
  def get(key: String): Option[JsonValue] = this match
    case JsonValue.JObj(fields) => fields.get(key)
    case _                      => None

  /** Navigates nested [[JsonValue.JObj]] fields along `keys`. */
  def path(keys: String*): Option[JsonValue] =
    var cur: Option[JsonValue] = Some(this)
    val it = keys.iterator
    while it.hasNext && cur.isDefined do cur = cur.flatMap(_.get(it.next()))
    cur

object JsonValue:
  /** JSON `null`. */
  case object JNull extends JsonValue

  /** JSON boolean (`true` / `false`). */
  final case class JBool(value: Boolean) extends JsonValue

  /** JSON number stored as an exact `BigDecimal`. */
  final case class JNum(value: BigDecimal) extends JsonValue

  object JNum:
    /** Constructs a [[JNum]] from an `Int`. */
    def fromInt(n: Int): JNum = JNum(BigDecimal(n))

    /** Constructs a [[JNum]] from a `Long`. */
    def fromLong(n: Long): JNum = JNum(BigDecimal(n))

    /** Constructs a [[JNum]] from a finite `Double`, rejecting `NaN` and infinities. */
    def fromDouble(d: Double): JNum =
      if java.lang.Double.isNaN(d) || java.lang.Double.isInfinite(d) then
        throw new IllegalArgumentException("JSON numbers cannot be NaN or Infinite")
      JNum(BigDecimal.decimal(d))

  /** JSON UTF-8 string. */
  final case class JStr(value: String) extends JsonValue

  /** JSON array preserving element order. */
  final case class JArr(values: Vector[JsonValue]) extends JsonValue

  object JArr:
    /** Empty JSON array. */
    val empty: JArr = JArr(Vector.empty)

    /** Builds a [[JArr]] from vararg elements. */
    def of(values: JsonValue*): JArr = JArr(values.toVector)

  /** JSON object preserving insertion order and guaranteeing unique keys. */
  final case class JObj(fields: VectorMap[String, JsonValue]) extends JsonValue:
    /** Returns `true` if `key` exists in this object. */
    def contains(key: String): Boolean = fields.contains(key)

    /** Looks up a string field. */
    def getString(key: String): Option[String] = fields.get(key).flatMap(_.asString)

    /** Looks up a boolean field. */
    def getBoolean(key: String): Option[Boolean] = fields.get(key).flatMap(_.asBoolean)

    /** Looks up an exact `Long` field. */
    def getLong(key: String): Option[Long] = fields.get(key).flatMap(_.asLong)

    /** Looks up an exact `Int` field. */
    def getInt(key: String): Option[Int] = fields.get(key).flatMap(_.asInt)

    /** Looks up a nested object field. */
    def getObject(key: String): Option[JObj] = fields.get(key).flatMap(_.asObject)

    /** Looks up a nested array field. */
    def getArray(key: String): Option[Vector[JsonValue]] = fields.get(key).flatMap(_.asArray)

  object JObj:
    /** Empty JSON object. */
    val empty: JObj = JObj(VectorMap.empty)

    /** Builds a [[JObj]] from key-value pairs, rejecting duplicate keys. */
    def of(entries: (String, JsonValue)*): JObj =
      val seen = mutable.HashSet.empty[String]
      val builder = VectorMap.newBuilder[String, JsonValue]
      entries.foreach { case (k, v) =>
        if k == null then throw new IllegalArgumentException("JSON object key cannot be null")
        if v == null then throw new IllegalArgumentException(s"JSON object value for '$k' cannot be null")
        if !seen.add(k) then throw new IllegalArgumentException(s"Duplicate JSON object key: $k")
        builder += (k -> v)
      }
      JObj(builder.result())

/** Zero-dependency strict RFC 8259 JSON parser and serializer.
  *
  * Enforces:
  *   - Maximum input size of 1 MiB (`1,048,576` UTF-8 bytes)
  *   - Maximum nesting depth of 64
  *   - Maximum number literal length of 128 characters and bounded exponent range
  *   - Rejection of duplicate object keys, trailing garbage, leading zeros, `NaN`/`Infinity`,
  *     unescaped control characters, non-ASCII `\uXXXX` hex digits, and lone UTF-16 surrogates
  */
object PaymosJson:
  /** Maximum JSON payload size in bytes (1 MiB). */
  val MaxInputBytes: Int = 1024 * 1024

  /** Maximum allowed nesting depth for arrays and objects. */
  val MaxNestingDepth: Int = 64

  /** Maximum character length for a single numeric literal. */
  val MaxNumberLength: Int = 128

  /** Maximum absolute value of a numeric literal's base-10 exponent. */
  val MaxExponentAbs: Int = 1024

  private val LowerHexDigits: Array[Char] = "0123456789abcdef".toCharArray

  /** Parses raw UTF-8 JSON bytes strictly per RFC 8259. */
  def parseBytes(bytes: Array[Byte]): JsonValue =
    if bytes == null then throw new JsonParseError("JSON input cannot be null", 0)
    if bytes.length > MaxInputBytes then
      throw new JsonParseError(s"JSON input exceeds maximum size of $MaxInputBytes bytes", 0)
    val text =
      try PaymosCanonical.decodeUtf8Strict(bytes, "JSON input")
      catch case _: IllegalArgumentException => throw new JsonParseError("JSON input is not valid UTF-8", 0)
    parse(text)

  /** Parses a JSON string strictly per RFC 8259. */
  def parse(input: String): JsonValue =
    if input == null then throw new JsonParseError("JSON input cannot be null", 0)
    if input.length > MaxInputBytes then
      throw new JsonParseError(s"JSON input exceeds maximum size of $MaxInputBytes bytes", 0)
    if utf8ByteLength(input) > MaxInputBytes then
      throw new JsonParseError(s"JSON input exceeds maximum size of $MaxInputBytes bytes", 0)
    val parser = new Parser(input)
    parser.parseDocument()

  /** Serializes a [[JsonValue]] to a compact RFC 8259 JSON string. */
  def stringify(value: JsonValue): String =
    if value == null then throw new JsonParseError("Cannot serialize null JsonValue")
    val sb = new java.lang.StringBuilder(128)
    writeValue(sb, value, 0)
    sb.toString

  private def writeValue(sb: java.lang.StringBuilder, value: JsonValue, depth: Int): Unit =
    if depth > MaxNestingDepth then
      throw new JsonParseError(s"JSON nesting depth exceeds maximum of $MaxNestingDepth")
    value match
      case JsonValue.JNull =>
        sb.append("null")
      case JsonValue.JBool(b) =>
        sb.append(if b then "true" else "false")
      case JsonValue.JNum(n) =>
        if n == null || n.bigDecimal == null then
          throw new JsonParseError("Cannot serialize null JSON number")
        val rendered = n.bigDecimal.toString
        if rendered.length > MaxNumberLength then
          throw new JsonParseError(s"JSON number literal exceeds maximum length of $MaxNumberLength")
        sb.append(rendered)
      case JsonValue.JStr(s) =>
        if s == null then throw new JsonParseError("Cannot serialize null JSON string")
        writeString(sb, s)
      case JsonValue.JArr(values) =>
        if values == null then throw new JsonParseError("Cannot serialize null JSON array")
        if depth + 1 > MaxNestingDepth then
          throw new JsonParseError(s"JSON nesting depth exceeds maximum of $MaxNestingDepth")
        sb.append('[')
        var i = 0
        while i < values.length do
          if i > 0 then sb.append(',')
          writeValue(sb, values(i), depth + 1)
          i += 1
        sb.append(']')
      case JsonValue.JObj(fields) =>
        if fields == null then throw new JsonParseError("Cannot serialize null JSON object")
        if depth + 1 > MaxNestingDepth then
          throw new JsonParseError(s"JSON nesting depth exceeds maximum of $MaxNestingDepth")
        sb.append('{')
        var first = true
        val it = fields.iterator
        while it.hasNext do
          val (k, v) = it.next()
          if !first then sb.append(',')
          first = false
          writeString(sb, k)
          sb.append(':')
          writeValue(sb, v, depth + 1)
        sb.append('}')

  private def writeString(sb: java.lang.StringBuilder, s: String): Unit =
    if s == null then throw new JsonParseError("Cannot serialize null JSON string")
    sb.append('"')
    var i = 0
    val len = s.length
    while i < len do
      val ch = s.charAt(i)
      if ch == '"' then sb.append("\\\"")
      else if ch == '\\' then sb.append("\\\\")
      else if ch == '\b' then sb.append("\\b")
      else if ch == '\f' then sb.append("\\f")
      else if ch == '\n' then sb.append("\\n")
      else if ch == '\r' then sb.append("\\r")
      else if ch == '\t' then sb.append("\\t")
      else if ch < 0x20 then
        sb.append("\\u00")
        sb.append(LowerHexDigits((ch >>> 4) & 0x0f))
        sb.append(LowerHexDigits(ch & 0x0f))
      else if Character.isHighSurrogate(ch) then
        if i + 1 >= len || !Character.isLowSurrogate(s.charAt(i + 1)) then
          throw new JsonParseError("Cannot serialize unpaired high UTF-16 surrogate", i)
        sb.append(ch)
        sb.append(s.charAt(i + 1))
        i += 1
      else if Character.isLowSurrogate(ch) then
        throw new JsonParseError("Cannot serialize unpaired low UTF-16 surrogate", i)
      else sb.append(ch)
      i += 1
    sb.append('"')

  private def utf8ByteLength(s: String): Int =
    var bytes = 0
    var i = 0
    val len = s.length
    while i < len do
      val c = s.charAt(i)
      if c < 0x80 then bytes += 1
      else if c < 0x800 then bytes += 2
      else if Character.isHighSurrogate(c) && i + 1 < len && Character.isLowSurrogate(s.charAt(i + 1)) then
        bytes += 4
        i += 1
      else bytes += 3
      if bytes > MaxInputBytes then return bytes
      i += 1
    bytes

  private final class Parser(s: String):
    private val len: Int = s.length
    private var pos: Int = 0

    def parseDocument(): JsonValue =
      skipWhitespace()
      if pos >= len then fail("Unexpected end of JSON input")
      val value = parseValue(0)
      skipWhitespace()
      if pos < len then fail("Unexpected trailing characters after JSON value")
      value

    private def parseValue(depth: Int): JsonValue =
      if pos >= len then fail("Unexpected end of JSON input")
      s.charAt(pos) match
        case '{' => parseObject(depth)
        case '[' => parseArray(depth)
        case '"' => JsonValue.JStr(parseString())
        case 't' => parseLiteral("true", JsonValue.JBool(true))
        case 'f' => parseLiteral("false", JsonValue.JBool(false))
        case 'n' => parseLiteral("null", JsonValue.JNull)
        case c if c == '-' || (c >= '0' && c <= '9') => parseNumber()
        case _   => fail("Unexpected token in JSON input")

    private def parseObject(depth: Int): JsonValue.JObj =
      val nextDepth = depth + 1
      if nextDepth > MaxNestingDepth then
        fail(s"JSON nesting depth exceeds maximum of $MaxNestingDepth")
      pos += 1 // consume '{'
      skipWhitespace()
      if pos >= len then fail("Unterminated JSON object")
      if s.charAt(pos) == '}' then
        pos += 1
        return JsonValue.JObj.empty

      val seen = mutable.HashSet.empty[String]
      val builder = VectorMap.newBuilder[String, JsonValue]
      var continue = true
      while continue do
        skipWhitespace()
        if pos >= len || s.charAt(pos) != '"' then fail("Expected string key in JSON object")
        val keyOffset = pos
        val key = parseString()
        if !seen.add(key) then
          throw new JsonParseError(
            s"Duplicate key '${sanitizeKeySnippet(key)}' in JSON object",
            keyOffset
          )
        skipWhitespace()
        if pos >= len || s.charAt(pos) != ':' then fail("Expected ':' after JSON object key")
        pos += 1 // consume ':'
        skipWhitespace()
        val value = parseValue(nextDepth)
        builder += (key -> value)
        skipWhitespace()
        if pos >= len then fail("Unterminated JSON object")
        s.charAt(pos) match
          case ',' =>
            pos += 1
          case '}' =>
            pos += 1
            continue = false
          case _ =>
            fail("Expected ',' or '}' in JSON object")
      JsonValue.JObj(builder.result())

    private def parseArray(depth: Int): JsonValue.JArr =
      val nextDepth = depth + 1
      if nextDepth > MaxNestingDepth then
        fail(s"JSON nesting depth exceeds maximum of $MaxNestingDepth")
      pos += 1 // consume '['
      skipWhitespace()
      if pos >= len then fail("Unterminated JSON array")
      if s.charAt(pos) == ']' then
        pos += 1
        return JsonValue.JArr.empty

      val builder = Vector.newBuilder[JsonValue]
      var continue = true
      while continue do
        skipWhitespace()
        builder += parseValue(nextDepth)
        skipWhitespace()
        if pos >= len then fail("Unterminated JSON array")
        s.charAt(pos) match
          case ',' =>
            pos += 1
          case ']' =>
            pos += 1
            continue = false
          case _ =>
            fail("Expected ',' or ']' in JSON array")
      JsonValue.JArr(builder.result())

    private def parseString(): String =
      pos += 1 // consume opening '"'
      val sb = new java.lang.StringBuilder()
      while pos < len do
        val ch = s.charAt(pos)
        if ch == '"' then
          pos += 1
          return sb.toString
        else if ch < 0x20 then
          fail("Unescaped control character in JSON string")
        else if ch == '\\' then
          pos += 1
          if pos >= len then fail("Unterminated escape sequence in JSON string")
          s.charAt(pos) match
            case '"'  => sb.append('"'); pos += 1
            case '\\' => sb.append('\\'); pos += 1
            case '/'  => sb.append('/'); pos += 1
            case 'b'  => sb.append('\b'); pos += 1
            case 'f'  => sb.append('\f'); pos += 1
            case 'n'  => sb.append('\n'); pos += 1
            case 'r'  => sb.append('\r'); pos += 1
            case 't'  => sb.append('\t'); pos += 1
            case 'u' =>
              pos += 1
              val hi = parseHex4()
              if Character.isHighSurrogate(hi) then
                if pos + 6 > len || s.charAt(pos) != '\\' || s.charAt(pos + 1) != 'u' then
                  fail("Unpaired high UTF-16 surrogate escape in JSON string")
                pos += 2
                val lo = parseHex4()
                if !Character.isLowSurrogate(lo) then
                  fail("Expected low UTF-16 surrogate escape after high surrogate")
                sb.append(hi)
                sb.append(lo)
              else if Character.isLowSurrogate(hi) then
                fail("Unpaired low UTF-16 surrogate escape in JSON string")
              else sb.append(hi)
            case _ =>
              fail("Invalid escape sequence in JSON string")
        else if Character.isHighSurrogate(ch) then
          if pos + 1 >= len || !Character.isLowSurrogate(s.charAt(pos + 1)) then
            fail("Unpaired high UTF-16 surrogate in JSON string")
          sb.append(ch)
          sb.append(s.charAt(pos + 1))
          pos += 2
        else if Character.isLowSurrogate(ch) then
          fail("Unpaired low UTF-16 surrogate in JSON string")
        else
          sb.append(ch)
          pos += 1
      fail("Unterminated JSON string")

    private def parseHex4(): Char =
      if pos + 4 > len then fail("Incomplete \\uXXXX escape sequence")
      var value = 0
      var i = 0
      while i < 4 do
        val nibble = asciiHexNibble(s.charAt(pos + i))
        if nibble < 0 then fail("Invalid non-ASCII hexadecimal digit in \\uXXXX escape")
        value = (value << 4) | nibble
        i += 1
      pos += 4
      value.toChar

    private def parseNumber(): JsonValue.JNum =
      val start = pos
      if s.charAt(pos) == '-' then
        pos += 1
        if pos >= len then fail("Incomplete negative JSON number")

      val intStart = pos
      val firstDigit = s.charAt(pos)
      if firstDigit == '0' then
        pos += 1
        if pos < len && isAsciiDigit(s.charAt(pos)) then
          fail("Leading zeros are forbidden in JSON numbers")
      else if firstDigit >= '1' && firstDigit <= '9' then
        pos += 1
        while pos < len && isAsciiDigit(s.charAt(pos)) do pos += 1
      else fail("Expected digit in JSON number", intStart)

      if pos < len && s.charAt(pos) == '.' then
        pos += 1
        if pos >= len || !isAsciiDigit(s.charAt(pos)) then
          fail("Expected digit after decimal point in JSON number")
        while pos < len && isAsciiDigit(s.charAt(pos)) do pos += 1

      var expStart = -1
      var expEnd = -1
      if pos < len && (s.charAt(pos) == 'e' || s.charAt(pos) == 'E') then
        pos += 1
        if pos < len && (s.charAt(pos) == '+' || s.charAt(pos) == '-') then pos += 1
        if pos >= len || !isAsciiDigit(s.charAt(pos)) then
          fail("Expected digit in JSON number exponent")
        expStart = pos
        while pos < len && isAsciiDigit(s.charAt(pos)) do pos += 1
        expEnd = pos

      if pos - start > MaxNumberLength then
        fail(s"JSON number literal exceeds maximum length of $MaxNumberLength characters", start)

      if expStart >= 0 then
        var expVal = 0L
        var i = expStart
        while i < expEnd do
          expVal = expVal * 10L + (s.charAt(i) - '0')
          if expVal > MaxExponentAbs then
            fail(s"JSON number exponent exceeds maximum supported magnitude of $MaxExponentAbs", expStart)
          i += 1

      val literal = s.substring(start, pos)
      try JsonValue.JNum(BigDecimal(new java.math.BigDecimal(literal)))
      catch case _: NumberFormatException => fail("Invalid JSON number literal", start)

    private def parseLiteral(expected: String, result: JsonValue): JsonValue =
      val end = pos + expected.length
      if end <= len && s.regionMatches(pos, expected, 0, expected.length) then
        pos = end
        result
      else fail(s"Expected '$expected'")

    private def skipWhitespace(): Unit =
      while pos < len do
        s.charAt(pos) match
          case ' ' | '\t' | '\n' | '\r' => pos += 1
          case _                        => return

    private def asciiHexNibble(c: Char): Int =
      if c >= '0' && c <= '9' then c - '0'
      else if c >= 'a' && c <= 'f' then 10 + (c - 'a')
      else if c >= 'A' && c <= 'F' then 10 + (c - 'A')
      else -1

    private def isAsciiDigit(c: Char): Boolean = c >= '0' && c <= '9'

    private def sanitizeKeySnippet(key: String): String =
      val maxChars = 64
      val limit = Math.min(key.length, maxChars)
      val sb = new java.lang.StringBuilder(limit + 3)
      var i = 0
      while i < limit do
        val c = key.charAt(i)
        if c >= 0x20 && c <= 0x7e then sb.append(c)
        else sb.append(' ')
        i += 1
      if key.length > maxChars then sb.append("...")
      sb.toString

    private def fail(msg: String, offset: Int = pos): Nothing =
      throw new JsonParseError(s"$msg at offset $offset", offset)
