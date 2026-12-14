package io.paymos.sdk

import munit.FunSuite

final class PaymosJsonSuite extends FunSuite:

  test("roundtrips all JSON types, escapes, and valid UTF-16 surrogate pairs") {
    val original = JsonValue.JObj.of(
      "nullVal" -> JsonValue.JNull,
      "boolT" -> JsonValue.JBool(true),
      "boolF" -> JsonValue.JBool(false),
      "int" -> JsonValue.JNum.fromInt(42),
      "negDec" -> JsonValue.JNum(BigDecimal("-10.50")),
      "text" -> JsonValue.JStr("line1\nline2\t\"quoted\"\\slash\u0001😀"),
      "arr" -> JsonValue.JArr.of(JsonValue.JNum.fromInt(1), JsonValue.JStr("two")),
      "nested" -> JsonValue.JObj.of("k" -> JsonValue.JStr("v"))
    )

    val serialized = PaymosJson.stringify(original)
    val parsed = PaymosJson.parse(serialized)
    assertEquals(parsed, original)

    // Valid escaped surrogate pair decodes to the emoji
    val emoji = PaymosJson.parse("""{"emoji":"\uD83D\uDE00"}""")
    assertEquals(emoji.path("emoji"), Some(JsonValue.JStr("😀")))
  }

  test("rejects duplicate object keys including Unicode-escaped aliases and sanitizes error message") {
    intercept[JsonParseError](PaymosJson.parse("""{"a":1,"a":2}"""))
    intercept[JsonParseError](PaymosJson.parse("""{"outer":{"x":1,"x":2}}"""))
    intercept[JsonParseError](PaymosJson.parse("""{"a":1,"\u0061":2}"""))
    intercept[IllegalArgumentException](JsonValue.JObj.of("dup" -> JsonValue.JNull, "dup" -> JsonValue.JNull))

    // L-03: duplicate key error message sanitizes control chars and truncates long keys
    val longBadKey = "line1\\nline2_" + ("k" * 100)
    val err = intercept[JsonParseError](PaymosJson.parse(s"""{"$longBadKey":1,"$longBadKey":2}"""))
    assert(!err.getMessage.contains("\n"))
    assert(!err.getMessage.contains("\r"))
    assert(err.getMessage.contains("..."))
    assert(err.getMessage.length < 160)

    // L-02: null backing collections in JArr / JObj fail with JsonParseError
    intercept[JsonParseError](PaymosJson.stringify(JsonValue.JArr(null)))
    intercept[JsonParseError](PaymosJson.stringify(JsonValue.JObj(null)))
  }

  test("rejects trailing garbage, trailing commas, malformed numbers, and NaN/Infinity") {
    val badInputs = Seq(
      "",
      "   ",
      "{} extra",
      "123 456",
      "[1,]",
      """{"a":1,}""",
      "01",
      "-01",
      "00",
      "+1",
      ".5",
      "1.",
      "1e",
      "1e+",
      "1e-",
      "0x10",
      "NaN",
      "Infinity",
      "-Infinity",
      "1e1025",
      "1e99999999",
      "1" + ("0" * 128), // 129 chars > 128 max
      "\uFEFF{}"
    )

    badInputs.foreach { raw =>
      intercept[JsonParseError](PaymosJson.parse(raw))
    }

    // Exact 128-char number literal succeeds
    val maxNum = "1" + ("0" * 127)
    assert(PaymosJson.parse(maxNum).asBigDecimal.isDefined)

    intercept[IllegalArgumentException](JsonValue.JNum.fromDouble(Double.NaN))
    intercept[IllegalArgumentException](JsonValue.JNum.fromDouble(Double.PositiveInfinity))
    intercept[IllegalArgumentException](JsonValue.JNum.fromDouble(Double.NegativeInfinity))
  }

  test("rejects unescaped control chars, non-ASCII hex escapes, and lone UTF-16 surrogates") {
    intercept[JsonParseError](PaymosJson.parse("\"raw\nnewline\""))
    intercept[JsonParseError](PaymosJson.parse("\"raw\u0000nul\""))
    intercept[JsonParseError](PaymosJson.parse("\"raw\ttab\""))
    intercept[JsonParseError](PaymosJson.parse(""" "\x20" """))
    // Arabic-Indic digit in \uXXXX escape
    intercept[JsonParseError](PaymosJson.parse("\"\\u\u0660041\""))
    // Lone surrogates (escaped and literal)
    intercept[JsonParseError](PaymosJson.parse(""" "\uD800" """))
    intercept[JsonParseError](PaymosJson.parse(""" "\uD800\u0041" """))
    intercept[JsonParseError](PaymosJson.parse(""" "\uDC00" """))
    intercept[JsonParseError](PaymosJson.parse("\"\uD800\""))
    intercept[JsonParseError](PaymosJson.parse("\"\uDC00\""))
    intercept[JsonParseError](PaymosJson.stringify(JsonValue.JStr("\uD800")))
    intercept[JsonParseError](PaymosJson.stringify(JsonValue.JStr("\uDC00")))
  }

  test("enforces max nesting depth 64 and max input size 1 MiB") {
    val depth64 = ("[" * 64) + ("]" * 64)
    assert(PaymosJson.parse(depth64).asArray.isDefined)

    val depth65 = ("[" * 65) + ("]" * 65)
    intercept[JsonParseError](PaymosJson.parse(depth65))

    val objDepth65 = ("{\"a\":" * 65) + "1" + ("}" * 65)
    intercept[JsonParseError](PaymosJson.parse(objDepth65))

    val tooLargeAscii = "\"" + ("a" * (PaymosJson.MaxInputBytes + 1)) + "\""
    intercept[JsonParseError](PaymosJson.parse(tooLargeAscii))

    // Multibyte UTF-8 exceeding 1 MiB bytes even though char length < 1 MiB
    val tooLargeMultibyte = "\"" + ("é" * ((PaymosJson.MaxInputBytes / 2) + 10)) + "\""
    intercept[JsonParseError](PaymosJson.parse(tooLargeMultibyte))
  }
