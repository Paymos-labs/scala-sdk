package io.paymos.sdk

/** Field-level validation error entry inside an RFC 9457 Problem Details envelope.
  *
  * @param code
  *   stable machine-readable error code for the field, if provided
  * @param field
  *   request field name, if provided
  * @param message
  *   human-readable explanation for the field, if provided
  */
final case class ProblemFieldError(
    code: Option[String],
    field: Option[String],
    message: Option[String]
)

/** Parsed RFC 9457 Problem Details error payload returned by the Paymos Merchant API.
  *
  * @param title
  *   short human-readable summary of the problem type
  * @param detail
  *   human-readable explanation specific to this occurrence
  * @param problemType
  *   URI reference identifying the problem type (`type` field in JSON)
  * @param status
  *   HTTP status code reported in the problem envelope
  * @param code
  *   stable Paymos machine-readable error code
  * @param field
  *   offending field name for single-field errors
  * @param requestId
  *   server correlation identifier (`request_id` or `X-Request-Id` header)
  * @param errors
  *   list of field-level validation issues, if present
  */
final case class ProblemDetails(
    title: Option[String],
    detail: Option[String],
    problemType: Option[String],
    status: Option[Int],
    code: Option[String],
    field: Option[String],
    requestId: Option[String],
    errors: Vector[ProblemFieldError]
):
  /** Alias matching the RFC 9457 JSON member name `type`. */
  def `type`: Option[String] = problemType

object ProblemDetails:
  /** Safely parses an RFC 9457 Problem Details JSON body without throwing secondary errors.
    *
    * @param rawBody
    *   raw HTTP response body
    * @param headerRequestId
    *   optional fallback correlation ID extracted from response headers
    * @return
    *   parsed problem details if the body is a JSON object containing Problem Details fields
    */
  def parse(rawBody: String, headerRequestId: Option[String] = None): Option[ProblemDetails] =
    if rawBody == null || rawBody.isEmpty then None
    else
      try
        PaymosJson.parse(rawBody) match
          case obj: JsonValue.JObj =>
            val title = obj.getString("title")
            val detail = obj.getString("detail")
            val problemType = obj.getString("type")
            val status = obj.getInt("status")
            val code = obj.getString("code")
            val field = obj.getString("field")
            val bodyRequestId = obj.getString("request_id")
            val errors = obj
              .getArray("errors")
              .map { items =>
                items.collect { case item: JsonValue.JObj =>
                  ProblemFieldError(
                    code = item.getString("code"),
                    field = item.getString("field"),
                    message = item.getString("message")
                  )
                }
              }
              .getOrElse(Vector.empty)

            val hasProblemField =
              title.isDefined || detail.isDefined || problemType.isDefined ||
                status.isDefined || code.isDefined || field.isDefined ||
                bodyRequestId.isDefined || errors.nonEmpty

            if hasProblemField then
              Some(
                ProblemDetails(
                  title = title,
                  detail = detail,
                  problemType = problemType,
                  status = status,
                  code = code,
                  field = field,
                  requestId = bodyRequestId.orElse(headerRequestId),
                  errors = errors
                )
              )
            else None
          case _ => None
      catch case _: PaymosError => None

/** Base sealed exception for all Paymos Scala SDK errors.
  *
  * Error messages never include API secrets or webhook secrets.
  */
sealed abstract class PaymosError(
    message: String,
    cause: Throwable | Null = null
) extends RuntimeException(message, cause)

/** Base sealed exception for non-2xx HTTP responses from the Paymos Merchant API.
  *
  * @param statusCode
  *   HTTP response status code
  * @param kind
  *   canonical error category from the Paymos SDK contract
  * @param problem
  *   parsed RFC 9457 Problem Details envelope, when available
  * @param rawBody
  *   raw HTTP response body (truncated if needed in formatted messages)
  * @param retryAfterSeconds
  *   parsed `Retry-After` delay in seconds, when present
  */
sealed abstract class HttpError(
    val statusCode: Int,
    val kind: String,
    val problem: Option[ProblemDetails],
    val rawBody: String,
    val retryAfterSeconds: Option[Long],
    val headerRequestId: Option[String],
    message: String
) extends PaymosError(message, null):
  /** Stable machine-readable Paymos error code from Problem Details, if present. */
  def code: Option[String] = problem.flatMap(_.code)

  /** Request correlation identifier from Problem Details or response headers, if present. */
  def requestId: Option[String] = problem.flatMap(_.requestId).orElse(headerRequestId)

/** HTTP 400 Bad Request (`validation`). */
final class ValidationError(
    problem: Option[ProblemDetails],
    rawBody: String,
    retryAfterSeconds: Option[Long],
    headerRequestId: Option[String],
    message: String
) extends HttpError(400, "validation", problem, rawBody, retryAfterSeconds, headerRequestId, message)

/** HTTP 401 Unauthorized (`authentication`), and base class for HTTP 403 [[PermissionError]]. */
sealed class AuthenticationError(
    statusCode: Int,
    kind: String,
    problem: Option[ProblemDetails],
    rawBody: String,
    retryAfterSeconds: Option[Long],
    headerRequestId: Option[String],
    message: String
) extends HttpError(statusCode, kind, problem, rawBody, retryAfterSeconds, headerRequestId, message):
  /** Constructs an HTTP 401 Unauthorized (`authentication`) error. */
  def this(
      problem: Option[ProblemDetails],
      rawBody: String,
      retryAfterSeconds: Option[Long],
      headerRequestId: Option[String],
      message: String
  ) = this(401, "authentication", problem, rawBody, retryAfterSeconds, headerRequestId, message)

/** HTTP 403 Forbidden (`permission`), extending [[AuthenticationError]] per SDK contract. */
final class PermissionError(
    problem: Option[ProblemDetails],
    rawBody: String,
    retryAfterSeconds: Option[Long],
    headerRequestId: Option[String],
    message: String
) extends AuthenticationError(403, "permission", problem, rawBody, retryAfterSeconds, headerRequestId, message)

/** HTTP 404 Not Found (`not_found`). */
final class NotFoundError(
    problem: Option[ProblemDetails],
    rawBody: String,
    retryAfterSeconds: Option[Long],
    headerRequestId: Option[String],
    message: String
) extends HttpError(404, "not_found", problem, rawBody, retryAfterSeconds, headerRequestId, message)

/** HTTP 409 Conflict (`conflict`). */
final class ConflictError(
    problem: Option[ProblemDetails],
    rawBody: String,
    retryAfterSeconds: Option[Long],
    headerRequestId: Option[String],
    message: String
) extends HttpError(409, "conflict", problem, rawBody, retryAfterSeconds, headerRequestId, message)

/** HTTP 410 Gone (`gone`). */
final class GoneError(
    problem: Option[ProblemDetails],
    rawBody: String,
    retryAfterSeconds: Option[Long],
    headerRequestId: Option[String],
    message: String
) extends HttpError(410, "gone", problem, rawBody, retryAfterSeconds, headerRequestId, message)

/** HTTP 429 Too Many Requests (`rate_limit`). */
final class RateLimitError(
    problem: Option[ProblemDetails],
    rawBody: String,
    retryAfterSeconds: Option[Long],
    headerRequestId: Option[String],
    message: String
) extends HttpError(429, "rate_limit", problem, rawBody, retryAfterSeconds, headerRequestId, message)

/** HTTP 500 Internal Server Error (`server`). */
final class ServerError(
    problem: Option[ProblemDetails],
    rawBody: String,
    retryAfterSeconds: Option[Long],
    headerRequestId: Option[String],
    message: String
) extends HttpError(500, "server", problem, rawBody, retryAfterSeconds, headerRequestId, message)

/** HTTP 503 Service Unavailable (`unavailable`). */
final class UnavailableError(
    problem: Option[ProblemDetails],
    rawBody: String,
    retryAfterSeconds: Option[Long],
    headerRequestId: Option[String],
    message: String
) extends HttpError(503, "unavailable", problem, rawBody, retryAfterSeconds, headerRequestId, message)

/** Fallback exception for non-2xx HTTP responses outside the nine named status codes. */
final class ApiError(
    statusCode: Int,
    problem: Option[ProblemDetails],
    rawBody: String,
    retryAfterSeconds: Option[Long],
    headerRequestId: Option[String],
    message: String
) extends HttpError(statusCode, "api_error", problem, rawBody, retryAfterSeconds, headerRequestId, message)

/** Raised when webhook signature validation, timestamp window verification, or envelope parsing fails. */
final class WebhookVerificationError(
    message: String,
    cause: Throwable | Null = null
) extends PaymosError(message, cause)

/** Raised on network I/O errors, timeouts, response size limit violations, or client closure. */
final class TransportError(
    message: String,
    val retryable: Boolean = true,
    cause: Throwable | Null = null
) extends PaymosError(message, cause)

/** Raised when cursor pagination detects a repeated cursor or exceeds `maxPages`. */
final class PaginationError(
    message: String
) extends PaymosError(message, null)

/** Raised when strict RFC 8259 JSON parsing or serialization fails. */
final class JsonParseError(
    message: String,
    val offset: Int = -1
) extends PaymosError(message, null)

/** Factory helpers for mapping HTTP responses to typed [[PaymosError]] instances. */
object PaymosError:
  private val MaxMessageSnippetLength = 256

  /** Maps an HTTP status code and response payload to the canonical [[HttpError]] subclass. */
  def fromHttpResponse(
      statusCode: Int,
      rawBody: String,
      retryAfterSeconds: Option[Long] = None,
      headerRequestId: Option[String] = None
  ): HttpError =
    val safeBody = if rawBody == null then "" else rawBody
    val problem = ProblemDetails.parse(safeBody, headerRequestId)
    val kind = statusCode match
      case 400 => "validation"
      case 401 => "authentication"
      case 403 => "permission"
      case 404 => "not_found"
      case 409 => "conflict"
      case 410 => "gone"
      case 429 => "rate_limit"
      case 500 => "server"
      case 503 => "unavailable"
      case _   => "api_error"

    val summary = problem
      .flatMap(p => p.detail.orElse(p.title).orElse(p.code))
      .map(sanitizeMessageFragment)
      .filter(_.nonEmpty)
      .getOrElse("request failed")

    val codeSuffix = problem.flatMap(_.code).map(c => s" [code=${sanitizeMessageFragment(c)}]").getOrElse("")
    val msg = s"Paymos API error (HTTP $statusCode, $kind)$codeSuffix: $summary"

    statusCode match
      case 400 => new ValidationError(problem, safeBody, retryAfterSeconds, headerRequestId, msg)
      case 401 => new AuthenticationError(problem, safeBody, retryAfterSeconds, headerRequestId, msg)
      case 403 => new PermissionError(problem, safeBody, retryAfterSeconds, headerRequestId, msg)
      case 404 => new NotFoundError(problem, safeBody, retryAfterSeconds, headerRequestId, msg)
      case 409 => new ConflictError(problem, safeBody, retryAfterSeconds, headerRequestId, msg)
      case 410 => new GoneError(problem, safeBody, retryAfterSeconds, headerRequestId, msg)
      case 429 => new RateLimitError(problem, safeBody, retryAfterSeconds, headerRequestId, msg)
      case 500 => new ServerError(problem, safeBody, retryAfterSeconds, headerRequestId, msg)
      case 503 => new UnavailableError(problem, safeBody, retryAfterSeconds, headerRequestId, msg)
      case _   => new ApiError(statusCode, problem, safeBody, retryAfterSeconds, headerRequestId, msg)

  private def sanitizeMessageFragment(raw: String): String =
    val sb = new java.lang.StringBuilder(Math.min(raw.length, MaxMessageSnippetLength))
    var i = 0
    val limit = Math.min(raw.length, MaxMessageSnippetLength)
    while i < limit do
      val c = raw.charAt(i)
      if c >= 0x20 && c != 0x7f then sb.append(c)
      else sb.append(' ')
      i += 1
    sb.toString.trim
