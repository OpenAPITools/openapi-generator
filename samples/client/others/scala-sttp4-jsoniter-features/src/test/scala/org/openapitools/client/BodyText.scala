package org.openapitools.client

import sttp.client4.{ByteArrayBody, StringBody}

/** The text of a request body or part: JSON bodies are sent as UTF-8 bytes (Helpers.jsonBody),
  * other text as a String.
  */
object BodyText:
  def unapply(body: Any): Option[String] = body match
    case StringBody(s, _, _) => Some(s)
    case ByteArrayBody(b, _) => Some(String(b, java.nio.charset.StandardCharsets.UTF_8))
    case _                   => None

extension (body: Any)
  def asText: String = body match
    case BodyText(s) => s
    case other       => throw AssertionError(s"not a text body: $other")
