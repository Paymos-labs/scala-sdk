# Changelog

All notable changes to `paymos-scala` (`io.paymos:paymos-scala_3`) are documented in this file.

## [1.0.0] - 2026-12-14

### Added

- Initial production release of the official zero-dependency Scala 3 SDK (`io.paymos:paymos-scala_3:1.0.0`) targeting Scala 3.3 LTS and JDK 17+.
- Canonical RFC 3986 query encoding and HMAC-SHA256 request signing (`PaymosCanonical`).
- Hardened `X-Webhook-Signature` verification and envelope parsing (`PaymosWebhook`) with multi-secret rotation support, constant-time comparison, strict grammar validation, and overflow-safe replay window checks.
- Zero-dependency strict RFC 8259 JSON parser and serializer (`PaymosJson`) with nesting, size, surrogate, and duplicate-key protections.
- URL and path ID validation utilities (`PaymosSecurity`).
- Typed `PaymosError` hierarchy with RFC 9457 `ProblemDetails` parsing for all canonical HTTP status mappings (`400`, `401`, `403`, `404`, `409`, `410`, `429`, `500`, `503`).
- `PaymosClient` covering all canonical Merchant API resources: `system`, `invoices`, `withdrawals`, `refunds`, `balances`, `paymentChannels`, and `paymentChannelDeposits`, with `Redirect.NEVER`, bounded streaming reads, end-to-end deadlines, exact retry semantics, and safe cursor pagination.
