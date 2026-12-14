# Security Policy

## Reporting a Vulnerability

If you discover a security vulnerability in `paymos-scala`, please report it privately to
[security@paymos.io](mailto:security@paymos.io) instead of opening a public GitHub issue.

Please include:

- The affected SDK version and JDK / Scala version.
- A minimal reproduction or proof of concept.
- Any relevant headers, error codes, or stack traces (with API secrets and webhook secrets redacted).

## Security Practices

- **Credential isolation:** API secrets (`sk_live_*`, `sk_test_*`) and webhook secrets (`whsec_*`) must remain strictly server-side and are never logged or exposed in `PaymosConfig.toString` or `PaymosError` messages.
- **Strict transport security:** `PaymosClient` requires HTTPS by default (`https://api.paymos.io`), disables HTTP redirects (`Redirect.NEVER`), enforces bounded streaming response reads (`2 MiB` default), and applies an end-to-end request deadline.
- **Constant-time webhook verification:** `PaymosWebhook` verifies raw UTF-8 request bytes against `X-Webhook-Signature` using `MessageDigest.isEqual` across all candidate secrets and `v1=` signatures without early-exit leaks, rejecting malformed headers, whitespace smuggling, control characters, and stale timestamps.
- **Checkout redirect validation:** Always validate hosted checkout redirect URLs with `PaymosSecurity.validateCheckoutUrl` before sending customers to payment pages.
