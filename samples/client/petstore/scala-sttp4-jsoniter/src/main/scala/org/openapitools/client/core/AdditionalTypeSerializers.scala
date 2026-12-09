package org.openapitools.client.core

import java.net.{URI, URISyntaxException}
import java.time.OffsetDateTime
import java.time.format.DateTimeFormatter
import com.github.plokhotnyuk.jsoniter_scala.core.*

trait AdditionalTypeSerializers:

  implicit final lazy val URICodec: JsonValueCodec[URI] = new JsonValueCodec[URI]:
    def nullValue: URI = null
    def decodeValue(in: JsonReader, default: URI): URI =
      try
        val uriString = in.readString(null)
        if (uriString != null) new URI(uriString) else default
      catch
        case e: URISyntaxException =>
          in.decodeError(s"Invalid URI syntax: ${e.getMessage}")

    def encodeValue(uri: URI, out: JsonWriter): Unit =
      if (uri != null) out.writeVal(uri.toString)
      else out.writeNull()

  /** format: date-time is RFC 3339, which requires seconds: jsoniter's own writer drops zero
    * seconds (`12:10Z`), so values are written as `12:10:00Z`. Reading stays jsoniter's.
    */
  implicit final lazy val OffsetDateTimeCodec: JsonValueCodec[OffsetDateTime] = new JsonValueCodec[OffsetDateTime]:
    def nullValue: OffsetDateTime = null
    def decodeValue(in: JsonReader, default: OffsetDateTime): OffsetDateTime = in.readOffsetDateTime(default)
    def encodeValue(x: OffsetDateTime, out: JsonWriter): Unit =
      if (x != null) out.writeVal(DateTimeFormatter.ISO_OFFSET_DATE_TIME.format(x))
      else out.writeNull()
