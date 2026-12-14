# Paymos Scala SDK (`paymos-scala`)

Official zero-dependency Scala 3 SDK (`io.paymos:paymos-scala_3`) for the [Paymos](https://paymos.io) Merchant API.

Paymos is a custodial crypto payment processor with unified double-entry merchant balances per asset, supporting **4 stablecoins (`USDT`, `USDC`, `USD1`, `DAI`) and gold-backed `XAUT`** across **13 mainnet deposit networks** (`TRC20`, `ERC20`, `BEP20`, `POLYGON`, `ARBITRUM`, `OPTIMISM`, `BASE`, `TON`, `AVAX`, `SOL`, `NEAR`, `SUI`, `PLASMA` — 11 withdrawal networks; `NEAR` and `SUI` are deposit-only).

## Features

- **Scala 3.3 LTS & JDK 17+:** Compiles cleanly to Java 17 bytecode (`-release:17`) with zero third-party runtime dependencies (only `scala3-library_3` and JDK standard libraries).
- **Canonical HMAC-SHA256 signing (`PaymosCanonical`):** Strict RFC 3986 query canonicalization, empty-string body hash for body-less requests, `Authorization: HMAC-SHA256 {api_key}:{signature}` and `X-Request-Timestamp`.
- **Hardened webhook verification (`PaymosWebhook`):** Constant-time `MessageDigest.isEqual` verification of `X-Webhook-Signature` over exact raw UTF-8 bytes, multi-secret rotation, strict header grammar (no whitespace trimming), and overflow-safe replay window checks.
- **Strict RFC 8259 JSON codec (`PaymosJson`):** Built-in parser/serializer rejecting duplicate keys, trailing garbage, leading zeros, unescaped control characters, lone UTF-16 surrogates, and excessive nesting/input sizes.
- **Complete Merchant API coverage (`PaymosClient`):** All canonical routes across `system`, `invoices`, `withdrawals`, `refunds`, `balances`, `paymentChannels`, and `paymentChannelDeposits`, with `Redirect.NEVER`, bounded streaming response reads, end-to-end deadlines, contract-exact retries, safe cursor pagination, and typed RFC 9457 `ProblemDetails` errors.
- **URL & ID guardrails (`PaymosSecurity`):** Validates API origins, path identifiers, and hosted checkout redirect URLs (`https://checkout.paymos.io/invoice/{invoice_id}`).

## Installation

Add `paymos-scala` to `build.sbt` (Scala 3.3+, JDK 17+):

```scala
libraryDependencies += "io.paymos" %% "paymos-scala" % "1.0.0"
```

## Quickstart

Both Production (`pk_live_*` / `rk_live_*`) and Sandbox (`pk_test_*` / `rk_test_*`) credentials share the single canonical API host **`https://api.paymos.io`**.

```scala
import io.paymos.sdk.*
import scala.util.Using

val config = PaymosConfig(
  apiKey = sys.env("PAYMOS_API_KEY"),
  apiSecret = sys.env("PAYMOS_API_SECRET")
)

Using.resource(new PaymosClient(config)) { client =>
  // Create an invoice with optional checkout line items
  val invoice = client.invoices.create(
    CreateInvoiceRequest(
      projectId = "prj_1",
      amount = "47.00",
      currency = "USD",
      externalOrderId = "order-1001",
      products = Some(
        Seq(
          InvoiceProduct(
            title = "Studio Pro",
            quantity = 2,
            unitAmount = "24.50",
            description = Some("One-month access")
          )
        )
      )
    )
  )

  // Validate hosted checkout redirect URL before sending the customer to payment
  val checkoutUrl = invoice.getString("payment_url").map(PaymosSecurity.validateCheckoutUrl)
  println(s"Created invoice ${invoice.getString("invoice_id").getOrElse("")} -> $checkoutUrl")
}
```

## API Surface

| Resource | Operations | Canonical Endpoints |
|---|---|---|
| `client.system` | `time()` | `GET /v1/time` |
| `client.invoices` | `create`, `get`, `list`, `iterate`, `cancel`, `confirmPayment`, `simulatePayment` | `/v1/invoices`, `/v1/invoices/{id}`, `/v1/invoices/{id}/cancel`, `/v1/invoices/{id}/confirm-payment`, `/v1/sandbox/invoices/{id}/simulate-payment` |
| `client.withdrawals` | `create`, `get`, `list`, `iterate`, `cancel`, `simulateCompletion` | `/v1/withdrawals`, `/v1/withdrawals/{id}`, `/v1/withdrawals/{id}/cancel`, `/v1/sandbox/withdrawals/{id}/simulate-completion` |
| `client.refunds` | `create`, `list`, `iterate`, `get`, `simulate` | `/v1/refunds`, `/v1/refunds/{id}`, `/v1/sandbox/refunds/{id}/simulate` |
| `client.balances` | `get()` | `GET /v1/balances` |
| `client.paymentChannels` | `create`, `get`, `list`, `iterate`, `block`, `unblock`, `simulateDeposit` | `/v1/payment-channels`, `/v1/payment-channels/{id}`, `/v1/payment-channels/{id}/block`, `/v1/payment-channels/{id}/unblock`, `/v1/sandbox/payment-channels/{id}/simulate-deposit` |
| `client.paymentChannelDeposits` | `list`, `get` | `/v1/payment-channel-deposits`, `/v1/payment-channel-deposits/{id}` |

### Key Scopes

- **Payment keys (`pk_live_*` / `pk_test_*`):** Invoices, payment channels, payment channel deposits, refunds, and system time.
- **Payout keys (`rk_live_*` / `rk_test_*`):** Withdrawals and balances.

### Refunds (Server-Calculated)

Refunds are created using a Payment key (`pk_*`) with `mode` set to `"full"` or `"overpayment"` and an idempotent `external_order_id`. Server-calculated fields (`amount`, `currency`, `network`, `destination_address`, `address`, `parts`) are rejected client-side before sending:

```scala
val refund = client.refunds.create(
  invoiceId = "inv_74BPZFhr9qy9Uz2fbRkdJX",
  mode = "full",
  externalOrderId = "refund-order-1"
)
```

### Static Payment Channels & Deposit Feed

```scala
val channel = client.paymentChannels.create(
  CreatePaymentChannelRequest(projectId = "prj_1", externalId = "customer_42")
)

val page = client.paymentChannelDeposits.list(
  PaymentChannelDepositListOptions(limit = Some(100), cursor = savedCursor)
)
page.items.foreach(processDepositOnceById)
page.nextCursor.foreach(saveCursor)
```

## Verifying Webhooks (`X-Webhook-Signature`)

Always verify the exact raw UTF-8 request body bytes before parsing JSON:

```scala
import io.paymos.sdk.*

val event: WebhookEvent = PaymosWebhook.verifyAndParse(
  secret = sys.env("PAYMOS_WEBHOOK_SECRET"),
  header = requestHeader("X-Webhook-Signature"),
  rawBody = rawRequestBytes
)

event.eventType match
  case "invoice.paid" =>
    val invoiceId = event.data.getString("invoice_id")
    println(s"Paid invoice: $invoiceId")
  case "payment_channel.deposit.confirmed" if event.data.getBoolean("is_final").contains(true) =>
    val depositId = event.data.getString("id")
    println(s"Confirmed deposit: $depositId")
  case _ => ()
```

For zero-downtime secret rotation, pass all active secrets (`Seq(currentSecret, previousSecret)`):

```scala
val valid = PaymosWebhook.verifySignature(
  secrets = Seq(currentSecret, previousSecret),
  header = requestHeader("X-Webhook-Signature"),
  rawBody = rawRequestBytes
)
```

## Error Handling & Retries

All API errors inherit from the sealed `PaymosError` hierarchy with exact contract status mapping:

| HTTP Status | Exception | Category (`kind`) |
|---|---|---|
| `400` | `ValidationError` | `validation` |
| `401` | `AuthenticationError` | `authentication` |
| `403` | `PermissionError` (extends `AuthenticationError`) | `permission` |
| `404` | `NotFoundError` | `not_found` |
| `409` | `ConflictError` | `conflict` |
| `410` | `GoneError` | `gone` |
| `429` | `RateLimitError` | `rate_limit` |
| `500` | `ServerError` | `server` |
| `503` | `UnavailableError` | `unavailable` |

- `GET`, `HEAD`, and `OPTIONS` retry on transport errors, `5xx`, and `429` (up to `maxRetries = 2`, honoring `Retry-After` up to 60s).
- `POST` retries **only** on `429` and never on `5xx` or transport failures.
- `401` indicates invalid/missing credentials or timestamp skew; `403` indicates key scope mismatch or account/project state refusal (inspect `error.code`).

## Pricing & Onboarding

- Incoming processing fee: **1.0%** standard per settled incoming transfer (configurable 0–100% payer pass-through; reduced down to **0.3%** on request for high-volume merchants).
- Withdrawals: no Paymos withdrawal commission (disclosed subsidised network fee only).
- Self-serve onboarding with no KYC/KYB gating Sandbox or Production at sign-up.

## Documentation & Links

- [Paymos Overview](https://paymos.io/docs/overview)
- [Server SDKs](https://paymos.io/docs/server-sdks)
- [Webhooks](https://paymos.io/docs/webhooks) & [Signature Verification](https://paymos.io/docs/webhooks/verify)
- [Supported Currencies & Networks](https://paymos.io/docs/supported-currencies)
- [Sandbox Testing](https://paymos.io/docs/testing)
- [Error Codes](https://paymos.io/docs/errors/codes)
- [Pricing](https://paymos.io/pricing)

## License

MIT — Copyright (c) 2026 Paymos Labs. See [LICENSE](LICENSE).
