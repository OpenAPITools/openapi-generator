package org.openapitools.client

import java.time.OffsetDateTime
import com.github.plokhotnyuk.jsoniter_scala.core.*
import org.openapitools.client.core.AdditionalTypeSerializers

case class Stamped(at: OffsetDateTime, maybe: Option[OffsetDateTime] = None)

type Color = org.openapitools.client.api.QueryFormExplodeEnumEnums.Color
case class Painted(color: Color, maybe: Option[Color] = None, many: Seq[Color] = Nil)

/** Derived the way the generated JsonSupport derives its codecs. */
object StampedSupport extends AdditionalTypeSerializers:
  given JsonValueCodec[Stamped] = com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker.make
  given JsonValueCodec[Painted] = com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker.make

/** format: date-time is RFC 3339 (§5.6), where seconds are required. */
class JsonSupportSuite extends munit.FunSuite:
  import StampedSupport.given

  test("date-time with zero seconds keeps them") {
    val at = OffsetDateTime.parse("2019-01-08T12:10:00Z")
    assertEquals(writeToString(Stamped(at, Some(at))), """{"at":"2019-01-08T12:10:00Z","maybe":"2019-01-08T12:10:00Z"}""")
  }
  test("date-time offset and fraction") {
    val at = OffsetDateTime.parse("2013-10-20T19:20:30.123-05:00")
    assertEquals(writeToString(Stamped(at)), """{"at":"2013-10-20T19:20:30.123-05:00"}""")
  }
  test("date-time read back unchanged") {
    val json = """{"at":"2016-01-30T23:50:00+01:00"}"""
    assertEquals(writeToString(readFromString[Stamped](json)), json)
  }

  // ---- generated string enum codec ---------------------------------------------------
  private val Color = org.openapitools.client.api.QueryFormExplodeEnumEnums.Color

  test("enum: written as its wire value, alone and inside a model") {
    assertEquals(writeToString(Color.`grey:light`), "\"grey:light\"")
    assertEquals(writeToString(Painted(Color.`sky-blue`, Some(Color.blue), Seq(Color.`grey:light`))),
      """{"color":"sky-blue","maybe":"blue","many":["grey:light"]}""")
  }
  test("enum: read from its wire value; null and a missing key are None") {
    assertEquals(readFromString[Color]("\"sky-blue\""), Color.`sky-blue`)
    assertEquals(readFromString[Painted]("""{"color":"blue","maybe":null}"""), Painted(Color.blue))
    assertEquals(readFromString[Painted]("""{"color":"blue"}"""), Painted(Color.blue))
  }
  test("enum: an unknown value is rejected with the value in the message") {
    val e = intercept[JsonReaderException](readFromString[Color]("\"purple\""))
    assert(e.getMessage.contains("illegal enum value \"purple\""), e.getMessage)
  }

