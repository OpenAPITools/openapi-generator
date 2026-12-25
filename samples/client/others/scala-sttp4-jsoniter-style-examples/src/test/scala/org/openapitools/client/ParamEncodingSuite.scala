package org.openapitools.client

import scala.compiletime.testing.typeCheckErrors
import sttp.client4.*
import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import com.github.plokhotnyuk.jsoniter_scala.macros.{named, JsonCodecMaker}
import org.openapitools.client.core.*

// Types the generator does not emit for the style-examples spec but does for others.
case class Point(x: Int, y: Int)
case class Filter(
  name: Option[String] = None,
  tags: Seq[String] = Nil,
  point: Option[Point] = None,
  @named("max-size") maxSize: Option[Int] = None
)
case class Tree(label: String, child: Option[Tree])
case class Range(from: Option[Int], to: Option[Int])
case class RangeFilter(name: Option[String] = None, range: Option[Range] = None)
case class Opaque(cells: Array[Int])
case class TwoBad(a: Point, b: Opaque)
case class Items(points: Seq[Point])

sealed trait Animal
case class Dog(name: String) extends Animal
case class Bird(wings: Int) extends Animal
object Animal:
  given JsonValueCodec[Animal] = JsonCodecMaker.make

sealed trait Untyped
case class Leaf(v: String) extends Untyped

enum Status:
  case active, inactive
object Status:
  given JsonValueCodec[Status] = JsonCodecMaker.make(
    com.github.plokhotnyuk.jsoniter_scala.macros.CodecMakerConfig.withDiscriminatorFieldName(None)
  )

object RangeEncoding:
  given ParamEncoder[Range] = ParamEncoder.scalar(r => s"${r.from.getOrElse("")}-${r.to.getOrElse("")}")

/** What the parameter macro does beyond the style table: nested and optional values,
  * collections of objects, enums, oneOf values, user encoders, and the compile errors
  * for values a style cannot carry (OAS 3.1.1 §4.8.12.4, "Style Values").
  */
class ParamEncodingSuite extends munit.FunSuite:

  private def q(segments: Seq[sttp.model.Uri.QuerySegment]): String =
    uri"http://h/".addQuerySegments(segments).toString.stripPrefix("http://h/").stripPrefix("?")

  private def errors(code: List[scala.compiletime.testing.Error]): String = code.map(_.message).mkString("\n")

  // ---- values the macro sends -------------------------------------------------------
  test("absent optional parameter: no query segment") {
    assertEquals(q(ParamEncoding.query("p", Option.empty[String], ParamStyle.FORM, true)), "")
  }
  test("form explode object: unset optional fields are left out, @named renames") {
    assertEquals(q(ParamEncoding.query("f", Filter(name = Some("x"), maxSize = Some(3)), ParamStyle.FORM, true)),
      "name=x&max-size=3")
  }
  test("form explode object: array field repeats its key") {
    assertEquals(q(ParamEncoding.query("f", Filter(tags = Seq("a", "b")), ParamStyle.FORM, true)), "tags=a&tags=b")
  }
  test("form explode object: nested object in brackets") {
    assertEquals(q(ParamEncoding.query("f", Filter(point = Some(Point(1, 2))), ParamStyle.FORM, true)),
      "point%5Bx%5D=1&point%5By%5D=2")
  }
  test("deepObject: array field indexed, nested object bracketed") {
    assertEquals(q(ParamEncoding.query("f", Filter(tags = Seq("a"), point = Some(Point(1, 2))), ParamStyle.DEEPOBJECT, true)),
      "f%5Btags%5D%5B0%5D=a&f%5Bpoint%5D%5Bx%5D=1&f%5Bpoint%5D%5By%5D=2")
  }
  test("deepObject: Map[String, String]") {
    assertEquals(q(ParamEncoding.query("m", Map("a" -> "1"), ParamStyle.DEEPOBJECT, true)), "m%5Ba%5D=1")
  }
  test("deepObject: array-of-objects field indexed") {
    assertEquals(q(ParamEncoding.query("i", Items(Seq(Point(1, 2), Point(3, 4))), ParamStyle.DEEPOBJECT, true)),
      "i%5Bpoints%5D%5B0%5D%5Bx%5D=1&i%5Bpoints%5D%5B0%5D%5By%5D=2&i%5Bpoints%5D%5B1%5D%5Bx%5D=3&i%5Bpoints%5D%5B1%5D%5By%5D=4")
  }
  test("comma inside an item of a comma-joined array is escaped") {
    assertEquals(q(ParamEncoding.query("p", Seq("a,b", "c"), ParamStyle.FORM, false)), "p=a%2Cb,c")
  }
  test("allowReserved=false: reserved characters in a value are percent-encoded") {
    assertEquals(q(ParamEncoding.query("s", "env=prod,tier!=db", ParamStyle.FORM, true)), "s=env%3Dprod%2Ctier%21%3Ddb")
    assertEquals(q(ParamEncoding.query("s", Seq("name:desc", "a b", "1+1"), ParamStyle.FORM, true)),
      "s=name%3Adesc&s=a%20b&s=1%2B1") // RFC 6570: a space is %20, a literal `+` is %2B
    assertEquals(q(ParamEncoding.query("s", Seq("a|b", "c"), ParamStyle.PIPEDELIMITED, false)), "s=a%7Cb%7Cc")
  }
  test("allowReserved=true: reserved characters and existing escapes pass through, the rest is encoded") {
    assertEquals(q(ParamEncoding.query("s", "env=prod,tier!=db", ParamStyle.FORM, true, allowReserved = true)),
      "s=env=prod,tier!=db")
    assertEquals(q(ParamEncoding.query("s", "/a/b?c#d[0]@x", ParamStyle.FORM, true, allowReserved = true)),
      "s=/a/b?c#d[0]@x")
    assertEquals(q(ParamEncoding.query("s", "a b%2Fcafé%zz", ParamStyle.FORM, true, allowReserved = true)),
      "s=a%20b%2Fcaf%C3%A9%25zz") // %2F is kept as an escape, %zz is not one: its % is encoded
    // escaping a reserved character that is data is the caller's part (OAS 3.1.2, Appendix C)
    assertEquals(q(ParamEncoding.query("s", "a%23b%26c%2Bd", ParamStyle.FORM, true, allowReserved = true)), "s=a%23b%26c%2Bd")
    assertEquals(q(ParamEncoding.query("s", Seq("a/b", "c d"), ParamStyle.FORM, false, allowReserved = true)),
      "s=a/b,c%20d")
  }
  // ---- cookie values (style=form: RFC 6570 percent-encoding, OAS 3.2.0 4.12.8) -------
  test("cookie: values are percent-encoded, delimiters are not") {
    assertEquals(ParamEncoding.cookie("greeting", "Hello, world!", true), Seq("greeting" -> "Hello%2C%20world%21"))
    assertEquals(ParamEncoding.cookie("c", Seq("a;b", "c d"), false), Seq("c" -> "a%3Bb,c%20d"))
    assertEquals(ParamEncoding.cookie("c", Seq("a;b", "c d"), true), Seq("c" -> "a%3Bb", "c" -> "c%20d"))
    assertEquals(ParamEncoding.cookie("c", Map("k=1" -> "v,2"), true), Seq("k%3D1" -> "v%2C2"))
  }
  // ---- path values (RFC 6570: reserved characters percent-encoded) ----------------
  test("format: byte (Array[Byte]) is sent as base64, then percent-encoded; Byte as a number") {
    val bytes = Array[Byte](-5, -17, 63, 0)
    assertEquals(java.util.Base64.getEncoder.encodeToString(bytes), "++8/AA==")
    assertEquals(q(ParamEncoding.query("b", bytes, ParamStyle.FORM, true)), "b=%2B%2B8%2FAA%3D%3D")
    assertEquals(ParamEncoding.header("B", bytes, false), Map("B" -> "++8/AA=="))
    assertEquals(q(ParamEncoding.query("n", 7.toByte, ParamStyle.FORM, true)), "n=7")
  }
  test("path: reserved characters, slash, space, plus and non-ASCII are percent-encoded") {
    assertEquals(ParamEncoding.path("p", "a:b/c d+e,f", ParamStyle.SIMPLE, false), "a%3Ab%2Fc%20d%2Be%2Cf")
    assertEquals(ParamEncoding.path("p", "café", ParamStyle.SIMPLE, false), "caf%C3%A9")
  }
  test("path: a comma inside an item is escaped, the delimiter is not") {
    assertEquals(ParamEncoding.path("p", Seq("a,b", "c"), ParamStyle.SIMPLE, false), "a%2Cb,c")
    assertEquals(ParamEncoding.path("p", Seq("a.b", "c;d"), ParamStyle.LABEL, true), ".a.b.c%3Bd")
  }
  test("path: matrix and label object keys and values are encoded") {
    assertEquals(ParamEncoding.path("p", Map("k=1" -> "v;2"), ParamStyle.MATRIX, true), ";k%3D1=v%3B2")
    assertEquals(ParamEncoding.path("p", Map("k" -> "v w"), ParamStyle.LABEL, false), ".k,v%20w")
  }
  test("path: an empty array or object is undefined (RFC 6570), so it expands to nothing") {
    // style and explode must be literals, as the generated code passes them
    val empty = Seq(
      ParamEncoding.path("p", Seq.empty[String], ParamStyle.SIMPLE, false),
      ParamEncoding.path("p", Seq.empty[String], ParamStyle.SIMPLE, true),
      ParamEncoding.path("p", Seq.empty[String], ParamStyle.LABEL, false),
      ParamEncoding.path("p", Seq.empty[String], ParamStyle.LABEL, true),
      ParamEncoding.path("p", Seq.empty[String], ParamStyle.MATRIX, false),
      ParamEncoding.path("p", Seq.empty[String], ParamStyle.MATRIX, true),
      ParamEncoding.path("p", Map.empty[String, String], ParamStyle.SIMPLE, false),
      ParamEncoding.path("p", Map.empty[String, String], ParamStyle.SIMPLE, true),
      ParamEncoding.path("p", Map.empty[String, String], ParamStyle.LABEL, false),
      ParamEncoding.path("p", Map.empty[String, String], ParamStyle.LABEL, true),
      ParamEncoding.path("p", Map.empty[String, String], ParamStyle.MATRIX, false),
      ParamEncoding.path("p", Map.empty[String, String], ParamStyle.MATRIX, true),
      ParamEncoding.path("p", Range(None, None), ParamStyle.SIMPLE, false),
      ParamEncoding.path("p", Range(None, None), ParamStyle.SIMPLE, true),
      ParamEncoding.path("p", Range(None, None), ParamStyle.LABEL, false),
      ParamEncoding.path("p", Range(None, None), ParamStyle.LABEL, true),
      ParamEncoding.path("p", Range(None, None), ParamStyle.MATRIX, false),
      ParamEncoding.path("p", Range(None, None), ParamStyle.MATRIX, true),
    )
    assertEquals(empty, Seq.fill(empty.size)(""))
  }
  test("url: segments are appended to the base URL's path without being encoded again") {
    assertEquals(ParamEncoding.url(sttp.model.Uri.unsafeParse("http://h/v1"), "pets", "a%3Ab").toString, "http://h/v1/pets/a%3Ab")
    assertEquals(ParamEncoding.url(sttp.model.Uri.unsafeParse("http://h/v1/"), "pets").toString, "http://h/v1/pets")
    assertEquals(ParamEncoding.url(sttp.model.Uri.unsafeParse("http://h"), "files", s"${"x%20y"}.json").toString, "http://h/files/x%20y.json")
    assertEquals(ParamEncoding.url(sttp.model.Uri.unsafeParse("http://h"), "pets", "").toString, "http://h/pets/")
    assertEquals(ParamEncoding.url(sttp.model.Uri.unsafeParse("http://h"), "").toString, "http://h/")
  }
  test("path: a `.` or `..` value is escaped, so it is not removed as a dot segment") {
    val up = ParamEncoding.path("id", "..", ParamStyle.SIMPLE, false)
    assertEquals(up, "%2E%2E")
    assertEquals(ParamEncoding.url(sttp.model.Uri.unsafeParse("http://h"), "items", up).toString, "http://h/items/%2E%2E")
    assertEquals(ParamEncoding.path("id", ".", ParamStyle.SIMPLE, false), "%2E")
    assertEquals(ParamEncoding.path("id", Seq(".."), ParamStyle.SIMPLE, false), "%2E%2E")
    assertEquals(ParamEncoding.path("id", ".", ParamStyle.LABEL, false), ".%2E") // not `..`
    // anything else with dots is not a dot segment, and stays as RFC 6570 expands it
    assertEquals(ParamEncoding.path("id", "...", ParamStyle.SIMPLE, false), "...")
    assertEquals(ParamEncoding.path("id", "a..b", ParamStyle.SIMPLE, false), "a..b")
    assertEquals(ParamEncoding.path("id", "", ParamStyle.LABEL, false), ".") // the spec's own example
  }

  // ---- numbers, empty strings and other scalars --------------------------------------
  test("numbers: plain notation, never scientific; values without an exponent are unchanged") {
    assertEquals(q(ParamEncoding.query("d", 1e10, ParamStyle.FORM, true)), "d=10000000000")
    assertEquals(q(ParamEncoding.query("d", 1e-7, ParamStyle.FORM, true)), "d=0.0000001")
    assertEquals(q(ParamEncoding.query("d", 2.5, ParamStyle.FORM, true)), "d=2.5")
    assertEquals(q(ParamEncoding.query("d", 2.0, ParamStyle.FORM, true)), "d=2.0")
    assertEquals(q(ParamEncoding.query("d", -1.5e-8, ParamStyle.FORM, true)), "d=-0.000000015")
    assertEquals(q(ParamEncoding.query("f", 1.1f, ParamStyle.FORM, true)), "f=1.1")
    assertEquals(q(ParamEncoding.query("f", 3e9f, ParamStyle.FORM, true)), "f=3000000000")
    assertEquals(q(ParamEncoding.query("b", BigDecimal("1E+3"), ParamStyle.FORM, true)), "b=1000")
    assertEquals(q(ParamEncoding.query("b", BigDecimal("0.0000001"), ParamStyle.FORM, true)), "b=0.0000001")
    assertEquals(q(ParamEncoding.query("b", BigDecimal("1.50"), ParamStyle.FORM, true)), "b=1.50")
    assertEquals(q(ParamEncoding.query("l", Long.MaxValue, ParamStyle.FORM, true)), "l=9223372036854775807")
    assertEquals(q(ParamEncoding.query("i", Int.MinValue, ParamStyle.FORM, true)), "i=-2147483648")
    assertEquals(ParamEncoding.path("p", Seq(1e10, 0.5), ParamStyle.SIMPLE, false), "10000000000,0.5")
    assertEquals(ParamEncoding.header("H", 1e21, false), Map("H" -> "1000000000000000000000"))
  }
  test("numbers: NaN and the infinities cannot be sent") {
    for d <- Seq(Double.NaN, Double.PositiveInfinity, Double.NegativeInfinity) do
      intercept[IllegalArgumentException](ParamEncoding.query("d", d, ParamStyle.FORM, true))
    intercept[IllegalArgumentException](ParamEncoding.query("f", Float.NaN, ParamStyle.FORM, true))
  }
  test("empty string: defined in RFC 6570, so it is sent, empty, in every style") {
    assertEquals(q(ParamEncoding.query("s", "", ParamStyle.FORM, true)), "s=")
    assertEquals(q(ParamEncoding.query("s", Option(""), ParamStyle.FORM, true)), "s=")
    assertEquals(q(ParamEncoding.query("a", Seq(""), ParamStyle.FORM, false)), "a=")
    assertEquals(ParamEncoding.path("p", "", ParamStyle.SIMPLE, false), "")
    assertEquals(ParamEncoding.path("p", "", ParamStyle.LABEL, false), ".")
    assertEquals(ParamEncoding.path("p", "", ParamStyle.MATRIX, false), ";p")
    assertEquals(ParamEncoding.header("H", "", false), Map("H" -> ""))
    assertEquals(ParamEncoding.cookie("c", "", false), Seq("c" -> ""))
  }
  test("UUID, date and date-time: their RFC 3339 / RFC 4122 text, percent-encoded") {
    assertEquals(q(ParamEncoding.query("u", java.util.UUID.fromString("123e4567-e89b-12d3-a456-426614174000"), ParamStyle.FORM, true)),
      "u=123e4567-e89b-12d3-a456-426614174000")
    assertEquals(q(ParamEncoding.query("d", java.time.LocalDate.of(2024, 1, 2), ParamStyle.FORM, true)), "d=2024-01-02")
    assertEquals(q(ParamEncoding.query("t", java.time.OffsetDateTime.parse("2024-01-02T03:04:00Z"), ParamStyle.FORM, true)),
      "t=2024-01-02T03%3A04%3A00Z")
    assertEquals(q(ParamEncoding.query("t", java.time.OffsetDateTime.parse("2024-01-02T03:04:05.000000001+05:30"), ParamStyle.FORM, true)),
      "t=2024-01-02T03%3A04%3A05.000000001%2B05%3A30")
  }
  test("date and date-time: the text of the JDK's ISO formatters, for any value") {
    import java.time.*, java.time.format.DateTimeFormatter.*
    val random = scala.util.Random(6570)
    def one(t: OffsetDateTime) =
      assertEquals(ParamSerializer.dateTime(t), ISO_OFFSET_DATE_TIME.format(t), t)
      assertEquals(ParamEncoding.header("d", t.toLocalDate, false), Map("d" -> ISO_LOCAL_DATE.format(t.toLocalDate)))
    // every width of fraction, offsets with seconds, years that need a sign or a fifth digit
    val edges = Seq(-10000, -1, 0, 1, 999, 1000, 9999, 10000, 999999999)
    for year <- edges; nano <- Seq(0, 1, 10, 100_000, 120_000_000, 999_999_999) do
      one(OffsetDateTime.of(year, 12, 31, 23, 59, 59, nano, ZoneOffset.ofTotalSeconds(-(18 * 3600))))
    for _ <- 1 to 20000 do
      val nano = random.nextInt(4) match
        case 0 => 0
        case 1 => random.nextInt(1000) * 1_000_000
        case _ => random.nextInt(1_000_000_000)
      one(OffsetDateTime.of(random.between(-3000, 12000), random.between(1, 13), random.between(1, 29),
        random.nextInt(24), random.nextInt(60), random.nextInt(60), nano,
        ZoneOffset.ofTotalSeconds(random.between(-18 * 3600, 18 * 3600 + 1))))
  }
  test("percent-encoding: the same as a plain byte-by-byte encoder, for any text") {
    // the encoder as it was written first: simple, and slow
    def reference(s: String, kept: String, keepEscapes: Boolean): String =
      def isKept(c: Int) = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || kept.indexOf(c) >= 0
      val bytes = s.getBytes(java.nio.charset.StandardCharsets.UTF_8)
      def isHex(i: Int) = i < bytes.length && Character.digit(bytes(i).toChar, 16) >= 0
      val b = StringBuilder()
      for i <- bytes.indices do
        val c = bytes(i) & 0xff
        if isKept(c) || (keepEscapes && c == '%' && isHex(i + 1) && isHex(i + 2)) then b.append(c.toChar)
        else b.append(f"%%$c%02X")
      b.toString
    val random = scala.util.Random(3986)
    val pool   = ((0 until 128).map(_.toChar) ++ "%%%%aF09zZéß€\u0000ÿ😀\ud800").mkString
    def value(segments: Seq[sttp.model.Uri.QuerySegment]) = segments match
      case Seq(sttp.model.Uri.QuerySegment.KeyValue(_, v, _, _)) => v
      case other                                                  => fail(s"one segment expected, got $other")
    for _ <- 1 to 20000 do
      val s = Seq.fill(random.nextInt(24))(pool(random.nextInt(pool.length))).mkString
      assertEquals(value(ParamSerializer.query("q", ParamValue.Scalar(s), ParamStyle.FORM, true)),
        reference(s, "-._~", keepEscapes = false), s)
      assertEquals(value(ParamSerializer.query("q", ParamValue.Scalar(s), ParamStyle.FORM, true, allowReserved = true)),
        reference(s, "-._~:/?#[]@!$&'()*+,;=", keepEscapes = true), s)
  }

  // ---- names and headers -------------------------------------------------------------
  test("query names are percent-encoded like values: a space is %20, not +") {
    assertEquals(q(ParamEncoding.query("a b&c=d", "x", ParamStyle.FORM, true)), "a%20b%26c%3Dd=x")
    assertEquals(q(ParamEncoding.query("paginacao.paginaAtual", 2, ParamStyle.FORM, true)), "paginacao.paginaAtual=2")
    assertEquals(q(ParamEncoding.queryJson("a b", Point(1, 2))), "a%20b=%7B%22x%22%3A1%2C%22y%22%3A2%7D")
  }
  test("header: a value with a control character is rejected, non-ASCII is passed on") {
    for bad <- Seq("a\r\nX-Injected: 1", "a\nb", "a\u0000b", "a\u007fb") do
      intercept[IllegalArgumentException](ParamEncoding.header("H", bad, false))
    intercept[IllegalArgumentException](ParamEncoding.header("H", Seq("ok", "a\rb"), false))
    assertEquals(ParamEncoding.header("H", "a\tb", false), Map("H" -> "a\tb"))
    assertEquals(ParamEncoding.header("H", "café", false), Map("H" -> "café"))
  }

  test("enum: sent as its wire value, not JSON-quoted") {
    assertEquals(q(ParamEncoding.query("s", Status.active, ParamStyle.FORM, true)), "s=active")
    assertEquals(q(ParamEncoding.query("s", Seq(Status.active, Status.inactive), ParamStyle.FORM, false)), "s=active,inactive")
  }
  test("enum: a wire value is cached with its codec, so another codec of the type gets its own") {
    import com.github.plokhotnyuk.jsoniter_scala.core.{JsonReader, JsonWriter}
    val upper: JsonValueCodec[Status] = new JsonValueCodec[Status]:
      def nullValue: Status                                    = null
      def decodeValue(in: JsonReader, default: Status): Status = throw UnsupportedOperationException()
      def encodeValue(x: Status, out: JsonWriter): Unit        = out.writeVal(x.toString.toUpperCase)
    assert(Status.active.isInstanceOf[scala.runtime.EnumValue]) // what the cache keys on
    for _ <- 1 to 2 do
      assertEquals(ParamSerializer.enumWireValue(Status.active), "active")
      assertEquals(ParamSerializer.enumWireValue(Status.active)(using upper), "ACTIVE")
      assertEquals(ParamSerializer.enumWireValue(Status.inactive), "inactive")
  }
  test("optional items and map values: a None is left out, an empty string is sent (RFC 6570)") {
    val tags = Seq(Some("a"), None, Some(""), Some("b"))
    assertEquals(q(ParamEncoding.query("t", tags, ParamStyle.FORM, true)), "t=a&t=&t=b")
    assertEquals(q(ParamEncoding.query("t", tags, ParamStyle.FORM, false)), "t=a,,b")
    assertEquals(ParamEncoding.header("T", Seq(Some(1), None, Some(2)), false), Map("T" -> "1,2"))
    assertEquals(q(ParamEncoding.query("m", Map("x" -> Some(1), "y" -> None), ParamStyle.DEEPOBJECT, true)), "m%5Bx%5D=1")
    // nothing left: the same as an empty array
    assertEquals(q(ParamEncoding.query("t", Seq[Option[String]](None), ParamStyle.FORM, true)), "")
    assertEquals(q(ParamEncoding.query("t", Seq[Option[String]](None), ParamStyle.FORM, false)),
      q(ParamEncoding.query("t", Seq.empty[String], ParamStyle.FORM, false)))
  }
  test("union of scalars: each member sent as its type is, in every style") {
    val code: String | Int = 5
    val text: String | Int = "a b"
    val ratio: Int | Double = 1e10
    assertEquals(q(ParamEncoding.query("c", code, ParamStyle.FORM, true)), "c=5")
    assertEquals(q(ParamEncoding.query("c", text, ParamStyle.FORM, true)), "c=a%20b")
    assertEquals(q(ParamEncoding.query("r", ratio, ParamStyle.FORM, true)), "r=10000000000")
    assertEquals(q(ParamEncoding.query("c", Seq[String | Int](1, "x"), ParamStyle.FORM, false)), "c=1,x")
    assertEquals(ParamEncoding.path("c", text, ParamStyle.LABEL, false), ".a%20b")
    assertEquals(ParamEncoding.header("C", Option[String | Int](3), false), Map("C" -> "3"))
  }
  test("union of single values: an enum, a date and a URI are sent as they are alone") {
    val day: java.time.LocalDate | Status = java.time.LocalDate.of(2024, 1, 2)
    val status: java.time.LocalDate | Status = Status.inactive
    val link: java.net.URI | Boolean = java.net.URI("http://a/b")
    assertEquals(q(ParamEncoding.query("d", day, ParamStyle.FORM, true)), "d=2024-01-02")
    assertEquals(q(ParamEncoding.query("d", status, ParamStyle.FORM, true)), "d=inactive")
    assertEquals(q(ParamEncoding.query("l", link, ParamStyle.FORM, true)), "l=http%3A%2F%2Fa%2Fb")
  }
  test("union with an array or an object: sent as the member that the value is") {
    val list: String | Seq[String] = Seq("a", "b c")
    val one: String | Seq[String]  = "a"
    assertEquals(q(ParamEncoding.query("u", list, ParamStyle.FORM, true)), "u=a&u=b%20c")
    assertEquals(q(ParamEncoding.query("u", list, ParamStyle.PIPEDELIMITED, false)), "u=a%7Cb%20c")
    assertEquals(q(ParamEncoding.query("u", one, ParamStyle.PIPEDELIMITED, false)), "u=a")
    assertEquals(ParamEncoding.path("u", list, ParamStyle.LABEL, true), ".a.b%20c")
    assertEquals(ParamEncoding.header("U", Option(list), false), Map("U" -> "a,b c"))
    val point: String | Point = Point(1, 2)
    val text: String | Point  = "t"
    assertEquals(q(ParamEncoding.query("u", point, ParamStyle.FORM, true)), "x=1&y=2")
    assertEquals(q(ParamEncoding.query("u", point, ParamStyle.DEEPOBJECT, true)), "u%5Bx%5D=1&u%5By%5D=2")
    assertEquals(q(ParamEncoding.query("u", text, ParamStyle.DEEPOBJECT, true)), "u=t")
  }
  test("compile error: a union member that the style cannot carry") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("u", ("a": String | Seq[Int]), ParamStyle.DEEPOBJECT, true)""")),
      """Cannot serialize query parameter `u` (style=deepObject, explode=true) of type String | Seq[Int]:
  - u: Seq[Int]
      deepObject applies to objects only""")
  }
  test("compile error: union members of one class at runtime") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("u", (Seq(1): Seq[Int] | Seq[String]), ParamStyle.FORM, true)""")),
      """Cannot serialize query parameter `u` (style=form, explode=true) of type Seq[Int] | Seq[String]:
  - u: Seq[Int] | Seq[String]
      a union with members of the same class, which a value does not tell apart
      hint: give a ParamEncoder[Seq[Int] | Seq[String]] in scope""")
  }
  test("compile error: a style the location does not allow (OpenAPI 3.1, Style Values)") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.path("id", 5, ParamStyle.FORM, false)""")),
      "path parameter `id`: style=form is not allowed there; OpenAPI allows matrix, label, simple")
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("q", 5, ParamStyle.MATRIX, true)""")),
      "query parameter `q`: style=matrix is not allowed there; OpenAPI allows form, spaceDelimited, pipeDelimited, deepObject")
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.urlencoded("f", 5, ParamStyle.SIMPLE, true)""")),
      "form field `f`: style=simple is not allowed there; OpenAPI allows form, spaceDelimited, pipeDelimited, deepObject")
  }
  test("a style the location does not allow, in a call to ParamSerializer written by hand") {
    val path = intercept[IllegalArgumentException](ParamSerializer.path("id", ParamValue.Absent, ParamStyle.FORM, false))
    assertEquals(path.getMessage, "style=form is not allowed in a path; OpenAPI allows matrix, label, simple")
    val query = intercept[IllegalArgumentException](ParamSerializer.query("q", ParamValue.Scalar("5"), ParamStyle.LABEL, true))
    assertEquals(query.getMessage, "style=label is not allowed in a query; OpenAPI allows form, spaceDelimited, pipeDelimited, deepObject")
    val field = intercept[IllegalArgumentException](ParamSerializer.multipart("f", ParamValue.Scalar("5"), ParamStyle.SIMPLE, true))
    assertEquals(field.getMessage, "style=simple is not allowed in a form field; OpenAPI allows form, spaceDelimited, pipeDelimited, deepObject")
  }
  test("oneOf value with a codec: sent as its JSON") {
    assertEquals(ParamEncoding.header("A", Dog("rex"): Animal, false), Map("A" -> """{"type":"Dog","name":"rex"}"""))
  }
  test("JSON-content query parameter (content: application/json)") {
    assertEquals(q(ParamEncoding.queryJson("p", Point(1, 2))), "p=%7B%22x%22%3A1%2C%22y%22%3A2%7D")
    assertEquals(q(ParamEncoding.queryJson("p", Option.empty[Point])), "")
  }

  test("JSON-content header parameter: the JSON as is, non-ASCII escaped") {
    assertEquals(ParamEncoding.headerJson("X-P", Point(1, 2)), Map("X-P" -> """{"x":1,"y":2}"""))
    assertEquals(ParamEncoding.headerJson("X-S", "café"), Map("X-S" -> "\"caf\\u00e9\""))
    assertEquals(ParamEncoding.headerJson("X-P", Option.empty[Point]), Map.empty)
  }

  test("JSON-content path parameter: one percent-encoded segment") {
    assertEquals(ParamEncoding.pathJson(Point(1, 2)), "%7B%22x%22%3A1%2C%22y%22%3A2%7D")
    assertEquals(ParamEncoding.pathJson("a/b"), "%22a%2Fb%22")
  }

  test("JSON-content cookie parameter: percent-encoded, as RFC 6265 forbids quotes and commas") {
    assertEquals(ParamEncoding.cookieJson("c", Point(1, 2)), Seq("c" -> "%7B%22x%22%3A1%2C%22y%22%3A2%7D"))
    assertEquals(ParamEncoding.cookieJson("c", Option.empty[Point]), Seq.empty)
  }
  test("form body: same rules as query") {
    assertEquals(ParamEncoding.multipart("f", Filter(tags = Seq("a", "b")), ParamStyle.FORM, true), Seq("tags" -> "a", "tags" -> "b"))
  }

  // ---- user encoders ----------------------------------------------------------------
  test("user ParamEncoder: used for an array item") {
    import RangeEncoding.given
    assertEquals(q(ParamEncoding.query("r", Seq(Range(Some(1), Some(5)), Range(None, Some(9))), ParamStyle.FORM, false)),
      "r=1-5,-9")
  }
  test("user ParamEncoder: used for a field") {
    import RangeEncoding.given
    assertEquals(q(ParamEncoding.query("f", RangeFilter(Some("x"), Some(Range(Some(1), None))), ParamStyle.DEEPOBJECT, true)),
      "f%5Bname%5D=x&f%5Brange%5D=1-")
  }

  // ---- compile errors -----------------------------------------------------------------
  test("compile error: pipeDelimited on a single value") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("q", "x", ParamStyle.PIPEDELIMITED, false)""")),
      """Cannot serialize query parameter `q` (style=pipeDelimited, explode=false) of type String:
  - q: String
      style=pipeDelimited applies to arrays, and to objects with explode=false""")
  }

  test("deepObject: explode has no effect, so the default explode=false is sent the same") {
    val f = Filter(tags = Seq("a"), point = Some(Point(1, 2)))
    assertEquals(q(ParamEncoding.query("f", f, ParamStyle.DEEPOBJECT, false)),
      q(ParamEncoding.query("f", f, ParamStyle.DEEPOBJECT, true)))
  }

  test("compile error: recursive type") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("t", Tree("a", None), ParamStyle.DEEPOBJECT, true)""")),
      """Cannot serialize query parameter `t` (style=deepObject, explode=true) of type Tree:
  - t.child: Tree
      recursive type
      hint: give a ParamEncoder[Tree] in scope""")
  }

  test("compile error: oneOf value without a JsonValueCodec") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("u", Leaf("v"): Untyped, ParamStyle.FORM, true)""")),
      """Cannot serialize query parameter `u` (style=form, explode=true) of type Untyped:
  - u: Untyped
      oneOf/anyOf model has no JsonValueCodec to send it as JSON
      hint: give a ParamEncoder[Untyped] in scope""")
  }

  test("compile error: field type no rule knows") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("o", Opaque(Array[Int]()), ParamStyle.FORM, true)""")),
      """Cannot serialize query parameter `o` (style=form, explode=true) of type Opaque:
  - o.cells: Array[Int]
      no rule knows how to send this type as a parameter
      hint: give a ParamEncoder[Array[Int]] in scope""")
  }

  test("compile error: every problem reported at once, with its field path") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("t", TwoBad(Point(1, 2), Opaque(Array[Int]())), ParamStyle.FORM, false)""")),
      """Cannot serialize query parameter `t` (style=form, explode=false) of type TwoBad:
  - t.b.cells: Array[Int]
      no rule knows how to send this type as a parameter
      hint: give a ParamEncoder[Array[Int]] in scope
  - t.a: Point
      an array or object field in style=form: OpenAPI leaves its format implementation-defined
      hint: use explode=true or style=deepObject, or send the parameter with content: application/json, or give a ParamEncoder for this field's type
  - t.b: Opaque
      an array or object field in style=form: OpenAPI leaves its format implementation-defined
      hint: use explode=true or style=deepObject, or send the parameter with content: application/json, or give a ParamEncoder for this field's type""")
  }

  test("compile error: a map whose values are not single is reported once") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.header("H", Map("a" -> Seq("x")), false)""")),
      """Cannot serialize header `H` (style=simple, explode=false) of type Map[String, Seq[String]]:
  - H.<value>: Seq[String]
      map values that are arrays or objects: OpenAPI leaves its format implementation-defined
      hint: send the parameter with content: application/json, or give a ParamEncoder[Seq[String]] in scope""")
  }

  test("compile error: header object with nested fields") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.header("H", Filter(), true)""")),
      """Cannot serialize header `H` (style=simple, explode=true) of type Filter:
  - H.tags: Seq[String]
      an array or object field in style=simple: OpenAPI leaves its format implementation-defined
      hint: send the parameter with content: application/json, or give a ParamEncoder for this field's type
  - H.point: Point
      an array or object field in style=simple: OpenAPI leaves its format implementation-defined
      hint: send the parameter with content: application/json, or give a ParamEncoder for this field's type""")
  }

  test("compile error: path object with nested fields") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.path("p", Filter(), ParamStyle.SIMPLE, false)""")),
      """Cannot serialize path parameter `p` (style=simple, explode=false) of type Filter:
  - p.tags: Seq[String]
      an array or object field in style=simple: OpenAPI leaves its format implementation-defined
      hint: send the parameter with content: application/json, or give a ParamEncoder for this field's type
  - p.point: Point
      an array or object field in style=simple: OpenAPI leaves its format implementation-defined
      hint: send the parameter with content: application/json, or give a ParamEncoder for this field's type""")
  }

  test("compile error: cookie object with nested fields") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.cookie("c", Filter(), true)""")),
      """Cannot serialize cookie `c` (style=form, explode=true) of type Filter:
  - c.tags: Seq[String]
      an array or object field in style=form: OpenAPI leaves its format implementation-defined
      hint: send the parameter with content: application/json, or give a ParamEncoder for this field's type
  - c.point: Point
      an array or object field in style=form: OpenAPI leaves its format implementation-defined
      hint: send the parameter with content: application/json, or give a ParamEncoder for this field's type""")
  }

  test("compile error: form explode=false object with nested fields") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("f", Filter(), ParamStyle.FORM, false)""")),
      """Cannot serialize query parameter `f` (style=form, explode=false) of type Filter:
  - f.tags: Seq[String]
      an array or object field in style=form: OpenAPI leaves its format implementation-defined
      hint: use explode=true or style=deepObject, or send the parameter with content: application/json, or give a ParamEncoder for this field's type
  - f.point: Point
      an array or object field in style=form: OpenAPI leaves its format implementation-defined
      hint: use explode=true or style=deepObject, or send the parameter with content: application/json, or give a ParamEncoder for this field's type""")
  }

  test("compile error: array of objects as the parameter itself") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("p", Seq(Point(1, 2)), ParamStyle.DEEPOBJECT, true)""")),
      """Cannot serialize query parameter `p` (style=deepObject, explode=true) of type Seq[Point]:
  - p: Seq[Point]
      an array of objects in style=deepObject: OpenAPI leaves its format implementation-defined
      hint: send the parameter with content: application/json, or give a ParamEncoder for the item type""")
  }

  test("form explode: array-of-objects field compiles (indexed, bracketed)") {
    assertEquals(q(ParamEncoding.query("i", Items(Seq(Point(1, 2))), ParamStyle.FORM, true)),
      "points%5B0%5D%5Bx%5D=1&points%5B0%5D%5By%5D=2")
  }
