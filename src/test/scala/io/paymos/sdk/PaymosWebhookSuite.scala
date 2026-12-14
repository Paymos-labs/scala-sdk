package io.paymos.sdk

import java.nio.charset.StandardCharsets
import munit.FunSuite

final class PaymosWebhookSuite extends FunSuite:

  private final case class TonVector(
      name: String,
      eventId: String,
      eventType: String,
      version: Int,
      header: String,
      rawBody: String,
      expectations: Seq[(Seq[String], JsonValue)]
  )

  private val TonSecret = "whsec_sdk_fixture"
  private val TonNow = 1700000000L

  private val TonRawAddr = "0:ca6e321c7cce9ecedf0a8ca2492ec8592494aa5fb5ce0387dff96ef6af982a3e"
  private val TonRawContract = "0:b113a994b5024a16719f69139328eb759596c38a25f59028b146fecdc3621dfe"
  private val TonFriendlyAddr = "UQDKbjIcfM6ezt8KjKJJLshZJJSqX7XOA4ff-W72r5gqPuwA"
  private val TonFriendlyContract = "EQCxE6mUtQJKFnGfaROTKOt1lZbDiiX1kCixRv7Nw2Id_sDs"

  private val TonVectors: Vector[TonVector] = Vector(
    TonVector(
      name = "invoice_raw",
      eventId = "evt_invoice_raw",
      eventType = "invoice.paid",
      version = 1,
      header = "t=1700000000,v1=a4fa25190387f446a419bb30ab7e77845a420ca711044b55c4e2cc9cb0face4c",
      rawBody =
        s"""{"event_id":"evt_invoice_raw","event_type":"invoice.paid","version":1,"occurred_at":1700000000,"data":{"invoice_id":"inv_1","status":"paid","is_test":false,"payment":{"network":"TON","currency":"USDT","address":"$TonRawAddr","contract_address":"$TonRawContract","expected":"10.50"}}}""",
      expectations = Seq(
        Seq("payment", "address") -> JsonValue.JStr(TonRawAddr),
        Seq("payment", "contract_address") -> JsonValue.JStr(TonRawContract),
        Seq("payment", "expected") -> JsonValue.JStr("10.50"),
        Seq("payment", "network") -> JsonValue.JStr("TON"),
        Seq("is_test") -> JsonValue.JBool(false)
      )
    ),
    TonVector(
      name = "withdrawal_raw",
      eventId = "evt_withdrawal_raw",
      eventType = "withdrawal.completed",
      version = 1,
      header = "t=1700000000,v1=d2ddcc287aa77e0270f4a75af04e9f4008306ad8bb6f57803e6dc706875eac26",
      rawBody =
        s"""{"event_id":"evt_withdrawal_raw","event_type":"withdrawal.completed","version":1,"occurred_at":1700000000,"data":{"withdrawal_id":"wdr_1","status":"completed","is_test":false,"network":"TON","currency":"USDT","amount":"10.50","destination_address":"$TonRawAddr"}}""",
      expectations = Seq(
        Seq("destination_address") -> JsonValue.JStr(TonRawAddr),
        Seq("amount") -> JsonValue.JStr("10.50"),
        Seq("network") -> JsonValue.JStr("TON"),
        Seq("is_test") -> JsonValue.JBool(false)
      )
    ),
    TonVector(
      name = "refund_raw",
      eventId = "evt_refund_raw",
      eventType = "withdrawal.completed",
      version = 1,
      header = "t=1700000000,v1=624a1fe24a1af4dbc4937b739dd56e858f38f9077b1424ada3ddcef8e77bf649",
      rawBody =
        s"""{"event_id":"evt_refund_raw","event_type":"withdrawal.completed","version":1,"occurred_at":1700000000,"data":{"withdrawal_id":"wdr_2","invoice_id":"inv_1","mode":"overpayment","external_order_id":"refund-order-1","status":"completed","is_final":true,"is_test":false,"amount":"10.50","currency":"USDT","network":"TON","destination_address":"$TonRawAddr","first_sender":"$TonRawAddr","created_at":1700000000,"completed_at":1700000000}}""",
      expectations = Seq(
        Seq("destination_address") -> JsonValue.JStr(TonRawAddr),
        Seq("first_sender") -> JsonValue.JStr(TonRawAddr),
        Seq("amount") -> JsonValue.JStr("10.50"),
        Seq("network") -> JsonValue.JStr("TON"),
        Seq("is_test") -> JsonValue.JBool(false),
        Seq("invoice_id") -> JsonValue.JStr("inv_1"),
        Seq("mode") -> JsonValue.JStr("overpayment"),
        Seq("external_order_id") -> JsonValue.JStr("refund-order-1"),
        Seq("is_final") -> JsonValue.JBool(true),
        Seq("created_at") -> JsonValue.JNum.fromLong(1700000000L),
        Seq("completed_at") -> JsonValue.JNum.fromLong(1700000000L)
      )
    ),
    TonVector(
      name = "channel_deposit_raw",
      eventId = "evt_channel_deposit_raw",
      eventType = "payment_channel.deposit.confirmed",
      version = 1,
      header = "t=1700000000,v1=65304a7b178cf3585bd4dbf8896e7819539aa23a66b566f12142cc0f601e304b",
      rawBody =
        s"""{"event_id":"evt_channel_deposit_raw","event_type":"payment_channel.deposit.confirmed","version":1,"occurred_at":1700000000,"data":{"id":"pcd_1","status":"confirmed","is_test":false,"network":"TON","currency":"USDT","gross":"10.50","contract_address":"$TonRawContract","source_address":"$TonRawAddr","destination_address":"$TonRawAddr"}}""",
      expectations = Seq(
        Seq("contract_address") -> JsonValue.JStr(TonRawContract),
        Seq("source_address") -> JsonValue.JStr(TonRawAddr),
        Seq("destination_address") -> JsonValue.JStr(TonRawAddr),
        Seq("gross") -> JsonValue.JStr("10.50"),
        Seq("network") -> JsonValue.JStr("TON"),
        Seq("is_test") -> JsonValue.JBool(false)
      )
    ),
    TonVector(
      name = "invoice_friendly",
      eventId = "evt_invoice_friendly",
      eventType = "invoice.paid",
      version = 1,
      header = "t=1700000000,v1=443f23a357da0190dbe80a62a3543cbe31d901d94a56fbb02164b9670755b4e3",
      rawBody =
        s"""{"event_id":"evt_invoice_friendly","event_type":"invoice.paid","version":1,"occurred_at":1700000000,"data":{"invoice_id":"inv_1","status":"paid","is_test":false,"payment":{"network":"TON","currency":"USDT","address":"$TonFriendlyAddr","contract_address":"$TonFriendlyContract","expected":"10.50"}}}""",
      expectations = Seq(
        Seq("payment", "address") -> JsonValue.JStr(TonFriendlyAddr),
        Seq("payment", "contract_address") -> JsonValue.JStr(TonFriendlyContract),
        Seq("payment", "expected") -> JsonValue.JStr("10.50"),
        Seq("payment", "network") -> JsonValue.JStr("TON"),
        Seq("is_test") -> JsonValue.JBool(false)
      )
    ),
    TonVector(
      name = "withdrawal_friendly",
      eventId = "evt_withdrawal_friendly",
      eventType = "withdrawal.completed",
      version = 1,
      header = "t=1700000000,v1=db8ec30417aa24b9f9a1fef4029d6ee9783b9c4d51fa910552f3f69f3e85f76e",
      rawBody =
        s"""{"event_id":"evt_withdrawal_friendly","event_type":"withdrawal.completed","version":1,"occurred_at":1700000000,"data":{"withdrawal_id":"wdr_1","status":"completed","is_test":false,"network":"TON","currency":"USDT","amount":"10.50","destination_address":"$TonFriendlyAddr"}}""",
      expectations = Seq(
        Seq("destination_address") -> JsonValue.JStr(TonFriendlyAddr),
        Seq("amount") -> JsonValue.JStr("10.50"),
        Seq("network") -> JsonValue.JStr("TON"),
        Seq("is_test") -> JsonValue.JBool(false)
      )
    ),
    TonVector(
      name = "refund_friendly",
      eventId = "evt_refund_friendly",
      eventType = "withdrawal.completed",
      version = 1,
      header = "t=1700000000,v1=12091805f2b1ef4272463081317ebe8397d0f435f7cc614b28f621dd76af3a1b",
      rawBody =
        s"""{"event_id":"evt_refund_friendly","event_type":"withdrawal.completed","version":1,"occurred_at":1700000000,"data":{"withdrawal_id":"wdr_2","invoice_id":"inv_1","mode":"overpayment","external_order_id":"refund-order-1","status":"completed","is_final":true,"is_test":false,"amount":"10.50","currency":"USDT","network":"TON","destination_address":"$TonFriendlyAddr","first_sender":"$TonFriendlyAddr","created_at":1700000000,"completed_at":1700000000,"type":"refund","project_id":"prj_1"}}""",
      expectations = Seq(
        Seq("destination_address") -> JsonValue.JStr(TonFriendlyAddr),
        Seq("first_sender") -> JsonValue.JStr(TonFriendlyAddr),
        Seq("amount") -> JsonValue.JStr("10.50"),
        Seq("network") -> JsonValue.JStr("TON"),
        Seq("is_test") -> JsonValue.JBool(false),
        Seq("invoice_id") -> JsonValue.JStr("inv_1"),
        Seq("mode") -> JsonValue.JStr("overpayment"),
        Seq("external_order_id") -> JsonValue.JStr("refund-order-1"),
        Seq("is_final") -> JsonValue.JBool(true),
        Seq("created_at") -> JsonValue.JNum.fromLong(1700000000L),
        Seq("completed_at") -> JsonValue.JNum.fromLong(1700000000L),
        Seq("type") -> JsonValue.JStr("refund"),
        Seq("project_id") -> JsonValue.JStr("prj_1")
      )
    ),
    TonVector(
      name = "channel_deposit_friendly",
      eventId = "evt_channel_deposit_friendly",
      eventType = "payment_channel.deposit.confirmed",
      version = 1,
      header = "t=1700000000,v1=71d49447016c1f340b666a1b9098d8389347898e1bbf0eb43dda2b72ae0908c3",
      rawBody =
        s"""{"event_id":"evt_channel_deposit_friendly","event_type":"payment_channel.deposit.confirmed","version":1,"occurred_at":1700000000,"data":{"id":"pcd_1","status":"confirmed","is_test":false,"network":"TON","currency":"USDT","gross":"10.50","contract_address":"$TonFriendlyContract","source_address":"$TonFriendlyAddr","destination_address":"$TonFriendlyAddr"}}""",
      expectations = Seq(
        Seq("contract_address") -> JsonValue.JStr(TonFriendlyContract),
        Seq("source_address") -> JsonValue.JStr(TonFriendlyAddr),
        Seq("destination_address") -> JsonValue.JStr(TonFriendlyAddr),
        Seq("gross") -> JsonValue.JStr("10.50"),
        Seq("network") -> JsonValue.JStr("TON"),
        Seq("is_test") -> JsonValue.JBool(false)
      )
    ),
    TonVector(
      name = "invoice_v1",
      eventId = "evt_invoice_v1",
      eventType = "invoice.paid",
      version = 1,
      header = "t=1700000000,v1=5c3feef93b8332f1d0bb4b66f5bfca34e9d45d6a798ecf195877c3eeefe71196",
      rawBody =
        s"""{"event_id":"evt_invoice_v1","event_type":"invoice.paid","version":1,"occurred_at":1700000000,"data":{"invoice_id":"inv_1","status":"paid","is_test":false,"payment":{"network":"TON","currency":"USDT","address":"$TonRawAddr","contract_address":"$TonRawContract","expected":"10.50"}}}""",
      expectations = Seq(
        Seq("payment", "address") -> JsonValue.JStr(TonRawAddr),
        Seq("payment", "contract_address") -> JsonValue.JStr(TonRawContract),
        Seq("payment", "expected") -> JsonValue.JStr("10.50"),
        Seq("payment", "network") -> JsonValue.JStr("TON"),
        Seq("is_test") -> JsonValue.JBool(false)
      )
    ),
    TonVector(
      name = "withdrawal_v1",
      eventId = "evt_withdrawal_v1",
      eventType = "withdrawal.completed",
      version = 1,
      header = "t=1700000000,v1=fdbbc099095180b35f8939c8021bf73158cb3d2c99cf478b89ce7fd860447c63",
      rawBody =
        s"""{"event_id":"evt_withdrawal_v1","event_type":"withdrawal.completed","version":1,"occurred_at":1700000000,"data":{"withdrawal_id":"wdr_1","status":"completed","is_test":false,"network":"TON","currency":"USDT","amount":"10.50","destination_address":"$TonRawAddr"}}""",
      expectations = Seq(
        Seq("destination_address") -> JsonValue.JStr(TonRawAddr),
        Seq("amount") -> JsonValue.JStr("10.50"),
        Seq("network") -> JsonValue.JStr("TON"),
        Seq("is_test") -> JsonValue.JBool(false)
      )
    ),
    TonVector(
      name = "refund_v1",
      eventId = "evt_refund_v1",
      eventType = "withdrawal.completed",
      version = 1,
      header = "t=1700000000,v1=64ea37ea6428a281e13bc1edb5965f9b826f7fdbce04e859548cbf0f5989dbba",
      rawBody =
        s"""{"event_id":"evt_refund_v1","event_type":"withdrawal.completed","version":1,"occurred_at":1700000000,"data":{"withdrawal_id":"wdr_2","invoice_id":"inv_1","type":"refund","status":"completed","is_test":false,"network":"TON","currency":"USDT","amount":"10.50","destination_address":"$TonRawAddr","first_sender":"$TonRawAddr"}}""",
      expectations = Seq(
        Seq("destination_address") -> JsonValue.JStr(TonRawAddr),
        Seq("first_sender") -> JsonValue.JStr(TonRawAddr),
        Seq("amount") -> JsonValue.JStr("10.50"),
        Seq("network") -> JsonValue.JStr("TON"),
        Seq("is_test") -> JsonValue.JBool(false),
        Seq("type") -> JsonValue.JStr("refund"),
        Seq("invoice_id") -> JsonValue.JStr("inv_1")
      )
    ),
    TonVector(
      name = "channel_deposit_v1",
      eventId = "evt_channel_deposit_v1",
      eventType = "payment_channel.deposit.confirmed",
      version = 1,
      header = "t=1700000000,v1=26171784044cbce51177d844f98bd4dff1ccb33f7ea9be273ee5a266eb396557",
      rawBody =
        s"""{"event_id":"evt_channel_deposit_v1","event_type":"payment_channel.deposit.confirmed","version":1,"occurred_at":1700000000,"data":{"id":"pcd_1","status":"confirmed","is_test":false,"network":"TON","currency":"USDT","gross":"10.50","contract_address":"$TonRawContract","source_address":"$TonRawAddr","destination_address":"$TonRawAddr"}}""",
      expectations = Seq(
        Seq("contract_address") -> JsonValue.JStr(TonRawContract),
        Seq("source_address") -> JsonValue.JStr(TonRawAddr),
        Seq("destination_address") -> JsonValue.JStr(TonRawAddr),
        Seq("gross") -> JsonValue.JStr("10.50"),
        Seq("network") -> JsonValue.JStr("TON"),
        Seq("is_test") -> JsonValue.JBool(false)
      )
    ),
    TonVector(
      name = "invoice_v2",
      eventId = "evt_invoice_v2",
      eventType = "invoice.paid",
      version = 2,
      header = "t=1700000000,v1=b8aab224da702b154a069dd39a1c0ffa2bc3b5670436f577fe46e7a7d57e7bea",
      rawBody =
        s"""{"event_id":"evt_invoice_v2","event_type":"invoice.paid","version":2,"occurred_at":1700000000,"data":{"invoice_id":"inv_1","status":"paid","is_test":false,"payment":{"network":"TON","currency":"USDT","address":"$TonFriendlyAddr","contract_address":"$TonFriendlyContract","expected":"10.50"}}}""",
      expectations = Seq(
        Seq("payment", "address") -> JsonValue.JStr(TonFriendlyAddr),
        Seq("payment", "contract_address") -> JsonValue.JStr(TonFriendlyContract),
        Seq("payment", "expected") -> JsonValue.JStr("10.50"),
        Seq("payment", "network") -> JsonValue.JStr("TON"),
        Seq("is_test") -> JsonValue.JBool(false)
      )
    ),
    TonVector(
      name = "withdrawal_v2",
      eventId = "evt_withdrawal_v2",
      eventType = "withdrawal.completed",
      version = 2,
      header = "t=1700000000,v1=188597aa50246e9c4906d31728643cc9c539c1e4bdec083cd0a312a305882fc5",
      rawBody =
        s"""{"event_id":"evt_withdrawal_v2","event_type":"withdrawal.completed","version":2,"occurred_at":1700000000,"data":{"withdrawal_id":"wdr_1","status":"completed","is_test":false,"network":"TON","currency":"USDT","amount":"10.50","destination_address":"$TonFriendlyAddr"}}""",
      expectations = Seq(
        Seq("destination_address") -> JsonValue.JStr(TonFriendlyAddr),
        Seq("amount") -> JsonValue.JStr("10.50"),
        Seq("network") -> JsonValue.JStr("TON"),
        Seq("is_test") -> JsonValue.JBool(false)
      )
    ),
    TonVector(
      name = "refund_v2",
      eventId = "evt_refund_v2",
      eventType = "withdrawal.completed",
      version = 2,
      header = "t=1700000000,v1=7a9ebb281ce92c8e2e3860f5111ba39400ca62b7ca1433d83d541381c1508276",
      rawBody =
        s"""{"event_id":"evt_refund_v2","event_type":"withdrawal.completed","version":2,"occurred_at":1700000000,"data":{"withdrawal_id":"wdr_2","invoice_id":"inv_1","type":"refund","status":"completed","is_test":false,"network":"TON","currency":"USDT","amount":"10.50","destination_address":"$TonFriendlyAddr","first_sender":"$TonFriendlyAddr"}}""",
      expectations = Seq(
        Seq("destination_address") -> JsonValue.JStr(TonFriendlyAddr),
        Seq("first_sender") -> JsonValue.JStr(TonFriendlyAddr),
        Seq("amount") -> JsonValue.JStr("10.50"),
        Seq("network") -> JsonValue.JStr("TON"),
        Seq("is_test") -> JsonValue.JBool(false),
        Seq("type") -> JsonValue.JStr("refund"),
        Seq("invoice_id") -> JsonValue.JStr("inv_1")
      )
    ),
    TonVector(
      name = "channel_deposit_v2",
      eventId = "evt_channel_deposit_v2",
      eventType = "payment_channel.deposit.confirmed",
      version = 2,
      header = "t=1700000000,v1=97136e2e98719857858cae4a2db9cdc3a4592b8fd45d0b064f81192ecc1d732f",
      rawBody =
        s"""{"event_id":"evt_channel_deposit_v2","event_type":"payment_channel.deposit.confirmed","version":2,"occurred_at":1700000000,"data":{"id":"pcd_1","status":"confirmed","is_test":false,"network":"TON","currency":"USDT","gross":"10.50","contract_address":"$TonFriendlyContract","source_address":"$TonFriendlyAddr","destination_address":"$TonFriendlyAddr"}}""",
      expectations = Seq(
        Seq("contract_address") -> JsonValue.JStr(TonFriendlyContract),
        Seq("source_address") -> JsonValue.JStr(TonFriendlyAddr),
        Seq("destination_address") -> JsonValue.JStr(TonFriendlyAddr),
        Seq("gross") -> JsonValue.JStr("10.50"),
        Seq("network") -> JsonValue.JStr("TON"),
        Seq("is_test") -> JsonValue.JBool(false)
      )
    )
  )

  private val GeneralSecret = "whsec_test_secret"
  private val GeneralRawBody =
    """{"event_id":"evt_123","event_type":"invoice.paid","version":1,"occurred_at":1700000000,"data":{"invoice_id":"inv_123"}}"""
  private val GeneralSig = "8f62822925c2d12af1b822edcc1e9392ce064c20d003cbbc11f131485348005b"
  private val GeneralHeader =
    s"t=1700000000,v1=ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff,v1=$GeneralSig"

  test("conformance vectors: all 16 TON webhook fixtures verify and parse every expected field") {
    assertEquals(TonVectors.length, 16)
    TonVectors.foreach { vec =>
      val bytes = vec.rawBody.getBytes(StandardCharsets.UTF_8)
      assert(
        PaymosWebhook.verifySignature(
          secret = TonSecret,
          header = vec.header,
          rawBody = bytes,
          toleranceSeconds = 300L,
          nowEpochSeconds = TonNow
        ),
        s"TON vector '${vec.name}' failed verifySignature"
      )

      val event = PaymosWebhook.verifyAndParse(
        secret = TonSecret,
        header = vec.header,
        rawBody = bytes,
        toleranceSeconds = 300L,
        nowEpochSeconds = TonNow
      )
      assertEquals(event.eventId, vec.eventId, s"event_id mismatch for ${vec.name}")
      assertEquals(event.eventType, vec.eventType, s"event_type mismatch for ${vec.name}")
      assertEquals(event.version, vec.version, s"version mismatch for ${vec.name}")
      assertEquals(event.occurredAt, 1700000000L, s"occurred_at mismatch for ${vec.name}")
      assertEquals(event.rawJson, vec.rawBody, s"rawJson mismatch for ${vec.name}")

      vec.expectations.foreach { case (path, expectedVal) =>
        assertEquals(
          event.data.path(path*),
          Some(expectedVal),
          s"data.${path.mkString(".")} mismatch for ${vec.name}"
        )
      }
    }
  }

  test("conformance vector: general multi-v1 webhook verifies and parses") {
    val bytes = GeneralRawBody.getBytes(StandardCharsets.UTF_8)
    assert(
      PaymosWebhook.verifySignature(
        secret = GeneralSecret,
        header = GeneralHeader,
        rawBody = bytes,
        toleranceSeconds = 300L,
        nowEpochSeconds = 1700000000L
      )
    )
    val event = PaymosWebhook.verifyAndParse(
      secret = GeneralSecret,
      header = GeneralHeader,
      rawBody = bytes,
      toleranceSeconds = 300L,
      nowEpochSeconds = 1700000000L
    )
    assertEquals(event.eventId, "evt_123")
    assertEquals(event.eventType, "invoice.paid")
    assertEquals(event.version, 1)
    assertEquals(event.occurredAt, 1700000000L)
    assertEquals(event.data.getString("invoice_id"), Some("inv_123"))
  }

  test("multi-secret rotation accepts matching secret across candidates") {
    val bytes = GeneralRawBody.getBytes(StandardCharsets.UTF_8)
    assert(
      PaymosWebhook.verifySignature(
        secrets = Seq("whsec_new_rotated", GeneralSecret),
        header = GeneralHeader,
        rawBody = bytes,
        toleranceSeconds = 300L,
        nowEpochSeconds = 1700000000L
      )
    )
    val parsed = PaymosWebhook.verifyAndParse(
      secrets = Seq("whsec_other_1", GeneralSecret, "whsec_other_2"),
      header = GeneralHeader,
      rawBody = bytes,
      toleranceSeconds = 300L,
      nowEpochSeconds = 1700000000L
    )
    assertEquals(parsed.eventId, "evt_123")
  }

  test("timestamp window boundaries and overflow-safe tolerance enforcement") {
    val bytes = GeneralRawBody.getBytes(StandardCharsets.UTF_8)
    // Exact lower and upper tolerance boundaries succeed
    assert(PaymosWebhook.verifySignature(GeneralSecret, GeneralHeader, bytes, 300L, 1700000300L))
    assert(PaymosWebhook.verifySignature(GeneralSecret, GeneralHeader, bytes, 300L, 1699999700L))
    assert(PaymosWebhook.verifySignature(GeneralSecret, GeneralHeader, bytes, 0L, 1700000000L))

    // 1 second past boundary fails
    assert(!PaymosWebhook.verifySignature(GeneralSecret, GeneralHeader, bytes, 300L, 1700000301L))
    assert(!PaymosWebhook.verifySignature(GeneralSecret, GeneralHeader, bytes, 300L, 1699999699L))

    // Overflow extremes fail safely instead of throwing ArithmeticException or wrapping
    assert(!PaymosWebhook.verifySignature(GeneralSecret, GeneralHeader, bytes, 300L, Long.MaxValue))
    assert(!PaymosWebhook.verifySignature(GeneralSecret, GeneralHeader, bytes, 300L, Long.MinValue))

    // Negative tolerance rejected
    assert(!PaymosWebhook.verifySignature(GeneralSecret, GeneralHeader, bytes, -1L, 1700000000L))
  }

  test("hardening: rejects whitespace, control chars, duplicate t=, oversized headers, and any malformed v1=") {
    val bytes = GeneralRawBody.getBytes(StandardCharsets.UTF_8)

    val badHeaders = Seq(
      "",
      s" $GeneralHeader",
      s"$GeneralHeader ",
      s"t=1700000000, v1=$GeneralSig",
      s"t=1700000000,\tv1=$GeneralSig",
      s"t=1700000000\r\n,v1=$GeneralSig",
      s"t=1700000000,v1=$GeneralSig\u0000",
      s"t=1700000000,v1=$GeneralSig\u007f",
      s"t=1700000000,t=1700000000,v1=$GeneralSig",
      s"t=01700000000,v1=$GeneralSig",
      s"t=-1700000000,v1=$GeneralSig",
      s"t=1700000000,v1=${GeneralSig.toUpperCase}",
      // Malformed v1= alongside a valid v1= MUST reject the entire header
      s"t=1700000000,v1=short,v1=$GeneralSig",
      s"t=1700000000,v1=$GeneralSig,v1=${GeneralSig.toUpperCase}",
      s"t=1700000000,v1=,v1=$GeneralSig",
      s"t=1700000000,v1=${"g" * 64},v1=$GeneralSig",
      s"t=1700000000,v1=$GeneralSig,",
      s",t=1700000000,v1=$GeneralSig",
      s"t=1700000000",
      s"v1=$GeneralSig",
      // > 32 parts
      s"t=1700000000," + Seq.fill(32)(s"v1=$GeneralSig").mkString(","),
      // > 4096 chars
      s"t=1700000000,v1=$GeneralSig,v2=" + ("a" * 4100),
      // M-01: strict printable ASCII header (reject NBSP, BOM, C1 controls, non-ASCII, lone surrogate)
      s"\uFEFFt=1700000000,v1=$GeneralSig",
      s"t=1700000000,v1=$GeneralSig\u00a0",
      s"t=1700000000,v1=$GeneralSig\u0085",
      s"t=1700000000,v1=$GeneralSig,v2=caf\u00e9",
      s"t=1700000000,v1=$GeneralSig,v2=\uD800"
    )

    badHeaders.foreach { hdr =>
      assert(
        !PaymosWebhook.verifySignature(GeneralSecret, hdr, bytes, 300L, 1700000000L),
        s"Expected header to be rejected: ${hdr.take(80)}"
      )
    }
  }

  test("hardening: enforces MaxSecrets cap, rejects C1 controls in secrets, and bounds body size pre-HMAC") {
    val bytes = GeneralRawBody.getBytes(StandardCharsets.UTF_8)

    // C1 control char in secret rejected
    assert(!PaymosWebhook.verifySignature("whsec_\u0085bad", GeneralHeader, bytes, 300L, 1700000000L))

    // Exactly MaxSecrets (32) succeeds when last matches
    val thirtyTwo = Seq.fill(PaymosWebhook.MaxSecrets - 1)("whsec_other") :+ GeneralSecret
    assert(PaymosWebhook.verifySignature(thirtyTwo, GeneralHeader, bytes, 300L, 1700000000L))

    // MaxSecrets + 1 (33) and unbounded LazyList rejected incrementally
    val thirtyThree = Seq.fill(PaymosWebhook.MaxSecrets)("whsec_other") :+ GeneralSecret
    assert(!PaymosWebhook.verifySignature(thirtyThree, GeneralHeader, bytes, 300L, 1700000000L))
    val hugeLazy = LazyList.continually("whsec_other")
    intercept[WebhookVerificationError] {
      PaymosWebhook.assertValidSignature(hugeLazy, GeneralHeader, bytes, 300L, 1700000000L)
    }

    // verifyAndParse enforces null & > 1 MiB body limit BEFORE signature/HMAC work
    val oversized = new Array[Byte](PaymosJson.MaxInputBytes + 1)
    val errOversized = intercept[WebhookVerificationError] {
      PaymosWebhook.verifyAndParse("whsec_irrelevant", "not-even-a-header", oversized, 300L, 1700000000L)
    }
    assert(errOversized.getMessage.contains("exceeds maximum size"))

    intercept[WebhookVerificationError] {
      PaymosWebhook.verifyAndParse(GeneralSecret, GeneralHeader, null, 300L, 1700000000L)
    }
  }

  test("hardening: rejects invalid secrets, tampered payloads, and invalid envelopes") {
    val bytes = GeneralRawBody.getBytes(StandardCharsets.UTF_8)

    assert(!PaymosWebhook.verifySignature("", GeneralHeader, bytes, 300L, 1700000000L))
    assert(!PaymosWebhook.verifySignature("whsec\n_bad", GeneralHeader, bytes, 300L, 1700000000L))
    assert(!PaymosWebhook.verifySignature("whsec\u0000_bad", GeneralHeader, bytes, 300L, 1700000000L))
    assert(!PaymosWebhook.verifySignature(Seq.empty[String], GeneralHeader, bytes, 300L, 1700000000L))
    assert(!PaymosWebhook.verifySignature(Seq(GeneralSecret, ""), GeneralHeader, bytes, 300L, 1700000000L))

    // Tampered single byte fails
    val tampered = bytes.clone()
    tampered(tampered.length - 3) = '4'.toByte
    assert(!PaymosWebhook.verifySignature(GeneralSecret, GeneralHeader, tampered, 300L, 1700000000L))

    // Valid signature on non-object or missing-field JSON fails verifyAndParse
    val badBody = """{"event_id":"evt_1","event_type":"invoice.paid","version":0,"occurred_at":1700000000,"data":{}}"""
    val badBytes = badBody.getBytes(StandardCharsets.UTF_8)
    val sig = PaymosCanonical.bytesToLowerHex(
      PaymosCanonical.hmacSha256(
        GeneralSecret.getBytes(StandardCharsets.UTF_8),
        "1700000000.".getBytes(StandardCharsets.US_ASCII),
        badBytes
      )
    )
    val hdr = s"t=1700000000,v1=$sig"
    assert(PaymosWebhook.verifySignature(GeneralSecret, hdr, badBytes, 300L, 1700000000L))
    intercept[WebhookVerificationError] {
      PaymosWebhook.verifyAndParse(GeneralSecret, hdr, badBytes, 300L, 1700000000L)
    }
  }
