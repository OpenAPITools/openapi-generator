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
    assertEquals(q(ParamEncoding.query("p", Option.empty[String], FormStyleFormat.FORM, true)), "")
  }
  test("form explode object: unset optional fields are left out, @named renames") {
    assertEquals(q(ParamEncoding.query("f", Filter(name = Some("x"), maxSize = Some(3)), FormStyleFormat.FORM, true)),
      "name=x&max-size=3")
  }
  test("form explode object: array field repeats its key") {
    assertEquals(q(ParamEncoding.query("f", Filter(tags = Seq("a", "b")), FormStyleFormat.FORM, true)), "tags=a&tags=b")
  }
  test("form explode object: nested object in brackets") {
    assertEquals(q(ParamEncoding.query("f", Filter(point = Some(Point(1, 2))), FormStyleFormat.FORM, true)),
      "point%5Bx%5D=1&point%5By%5D=2")
  }
  test("deepObject: array field indexed, nested object bracketed") {
    assertEquals(q(ParamEncoding.query("f", Filter(tags = Seq("a"), point = Some(Point(1, 2))), FormStyleFormat.DEEPOBJECT, true)),
      "f%5Btags%5D%5B0%5D=a&f%5Bpoint%5D%5Bx%5D=1&f%5Bpoint%5D%5By%5D=2")
  }
  test("deepObject: Map[String, String]") {
    assertEquals(q(ParamEncoding.query("m", Map("a" -> "1"), FormStyleFormat.DEEPOBJECT, true)), "m%5Ba%5D=1")
  }
  test("deepObject: array-of-objects field indexed") {
    assertEquals(q(ParamEncoding.query("i", Items(Seq(Point(1, 2), Point(3, 4))), FormStyleFormat.DEEPOBJECT, true)),
      "i%5Bpoints%5D%5B0%5D%5Bx%5D=1&i%5Bpoints%5D%5B0%5D%5By%5D=2&i%5Bpoints%5D%5B1%5D%5Bx%5D=3&i%5Bpoints%5D%5B1%5D%5By%5D=4")
  }
  test("comma inside an item of a comma-joined array is escaped") {
    assertEquals(q(ParamEncoding.query("p", Seq("a,b", "c"), FormStyleFormat.FORM, false)), "p=a%2Cb,c")
  }
  test("allowReserved=false: reserved characters in a value are percent-encoded") {
    assertEquals(q(ParamEncoding.query("s", "env=prod,tier!=db", FormStyleFormat.FORM, true)), "s=env%3Dprod%2Ctier%21%3Ddb")
    assertEquals(q(ParamEncoding.query("s", Seq("name:desc", "a b", "1+1"), FormStyleFormat.FORM, true)),
      "s=name%3Adesc&s=a%20b&s=1%2B1") // RFC 6570: a space is %20, a literal `+` is %2B
    assertEquals(q(ParamEncoding.query("s", Seq("a|b", "c"), FormStyleFormat.PIPEDELIMITED, false)), "s=a%7Cb%7Cc")
  }
  test("allowReserved=true: reserved characters and existing escapes pass through, the rest is encoded") {
    assertEquals(q(ParamEncoding.query("s", "env=prod,tier!=db", FormStyleFormat.FORM, true, allowReserved = true)),
      "s=env=prod,tier!=db")
    assertEquals(q(ParamEncoding.query("s", "/a/b?c#d[0]@x", FormStyleFormat.FORM, true, allowReserved = true)),
      "s=/a/b?c#d[0]@x")
    assertEquals(q(ParamEncoding.query("s", "a b%2Fcafé%zz", FormStyleFormat.FORM, true, allowReserved = true)),
      "s=a%20b%2Fcaf%C3%A9%25zz") // %2F is kept as an escape, %zz is not one: its % is encoded
    assertEquals(q(ParamEncoding.query("s", Seq("a/b", "c d"), FormStyleFormat.FORM, false, allowReserved = true)),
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
    assertEquals(q(ParamEncoding.query("b", bytes, FormStyleFormat.FORM, true)), "b=%2B%2B8%2FAA%3D%3D")
    assertEquals(ParamEncoding.header("B", bytes, false), Map("B" -> "++8/AA=="))
    assertEquals(q(ParamEncoding.query("n", 7.toByte, FormStyleFormat.FORM, true)), "n=7")
  }
  test("path: reserved characters, slash, space, plus and non-ASCII are percent-encoded") {
    assertEquals(ParamEncoding.path("p", "a:b/c d+e,f", PathStyleFormat.SIMPLE, false), "a%3Ab%2Fc%20d%2Be%2Cf")
    assertEquals(ParamEncoding.path("p", "café", PathStyleFormat.SIMPLE, false), "caf%C3%A9")
  }
  test("path: a comma inside an item is escaped, the delimiter is not") {
    assertEquals(ParamEncoding.path("p", Seq("a,b", "c"), PathStyleFormat.SIMPLE, false), "a%2Cb,c")
    assertEquals(ParamEncoding.path("p", Seq("a.b", "c;d"), PathStyleFormat.LABEL, true), ".a.b.c%3Bd")
  }
  test("path: matrix and label object keys and values are encoded") {
    assertEquals(ParamEncoding.path("p", Map("k=1" -> "v;2"), PathStyleFormat.MATRIX, true), ";k%3D1=v%3B2")
    assertEquals(ParamEncoding.path("p", Map("k" -> "v w"), PathStyleFormat.LABEL, false), ".k,v%20w")
  }
  test("path: an empty array or object is undefined (RFC 6570), so it expands to nothing") {
    // style and explode must be literals, as the generated code passes them
    val empty = Seq(
      ParamEncoding.path("p", Seq.empty[String], PathStyleFormat.SIMPLE, false),
      ParamEncoding.path("p", Seq.empty[String], PathStyleFormat.SIMPLE, true),
      ParamEncoding.path("p", Seq.empty[String], PathStyleFormat.LABEL, false),
      ParamEncoding.path("p", Seq.empty[String], PathStyleFormat.LABEL, true),
      ParamEncoding.path("p", Seq.empty[String], PathStyleFormat.MATRIX, false),
      ParamEncoding.path("p", Seq.empty[String], PathStyleFormat.MATRIX, true),
      ParamEncoding.path("p", Map.empty[String, String], PathStyleFormat.SIMPLE, false),
      ParamEncoding.path("p", Map.empty[String, String], PathStyleFormat.SIMPLE, true),
      ParamEncoding.path("p", Map.empty[String, String], PathStyleFormat.LABEL, false),
      ParamEncoding.path("p", Map.empty[String, String], PathStyleFormat.LABEL, true),
      ParamEncoding.path("p", Map.empty[String, String], PathStyleFormat.MATRIX, false),
      ParamEncoding.path("p", Map.empty[String, String], PathStyleFormat.MATRIX, true),
      ParamEncoding.path("p", Range(None, None), PathStyleFormat.SIMPLE, false),
      ParamEncoding.path("p", Range(None, None), PathStyleFormat.SIMPLE, true),
      ParamEncoding.path("p", Range(None, None), PathStyleFormat.LABEL, false),
      ParamEncoding.path("p", Range(None, None), PathStyleFormat.LABEL, true),
      ParamEncoding.path("p", Range(None, None), PathStyleFormat.MATRIX, false),
      ParamEncoding.path("p", Range(None, None), PathStyleFormat.MATRIX, true),
    )
    assertEquals(empty, Seq.fill(empty.size)(""))
  }
  test("url: segments are appended to the base URL's path without being encoded again") {
    assertEquals(ParamEncoding.url("http://h/v1", "pets", "a%3Ab").toString, "http://h/v1/pets/a%3Ab")
    assertEquals(ParamEncoding.url("http://h/v1/", "pets").toString, "http://h/v1/pets")
    assertEquals(ParamEncoding.url("http://h", "files", s"${"x%20y"}.json").toString, "http://h/files/x%20y.json")
    assertEquals(ParamEncoding.url("http://h", "pets", "").toString, "http://h/pets/")
    assertEquals(ParamEncoding.url("http://h", "").toString, "http://h/")
  }

  test("enum: sent as its wire value, not JSON-quoted") {
    assertEquals(q(ParamEncoding.query("s", Status.active, FormStyleFormat.FORM, true)), "s=active")
    assertEquals(q(ParamEncoding.query("s", Seq(Status.active, Status.inactive), FormStyleFormat.FORM, false)), "s=active,inactive")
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
    assertEquals(ParamEncoding.form("f", Filter(tags = Seq("a", "b")), FormStyleFormat.FORM, true), Seq("tags" -> "a", "tags" -> "b"))
  }

  // ---- user encoders ----------------------------------------------------------------
  test("user ParamEncoder: used for an array item") {
    import RangeEncoding.given
    assertEquals(q(ParamEncoding.query("r", Seq(Range(Some(1), Some(5)), Range(None, Some(9))), FormStyleFormat.FORM, false)),
      "r=1-5,-9")
  }
  test("user ParamEncoder: used for a field") {
    import RangeEncoding.given
    assertEquals(q(ParamEncoding.query("f", RangeFilter(Some("x"), Some(Range(Some(1), None))), FormStyleFormat.DEEPOBJECT, true)),
      "f%5Bname%5D=x&f%5Brange%5D=1-")
  }

  // ---- compile errors -----------------------------------------------------------------
  test("compile error: pipeDelimited on a single value") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("q", "x", FormStyleFormat.PIPEDELIMITED, false)""")),
      """Cannot serialize query parameter `q` (style=pipeDelimited, explode=false) of type String:
  - q: String
      style=pipeDelimited applies to arrays, and to objects with explode=false""")
  }

  test("compile error: deepObject with explode=false") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("f", Filter(), FormStyleFormat.DEEPOBJECT, false)""")),
      """Cannot serialize query parameter `f` (style=deepObject, explode=false) of type Filter:
  - f: Filter
      deepObject is only defined for explode=true""")
  }

  test("compile error: recursive type") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("t", Tree("a", None), FormStyleFormat.DEEPOBJECT, true)""")),
      """Cannot serialize query parameter `t` (style=deepObject, explode=true) of type Tree:
  - t.child: Tree
      recursive type
      hint: give a ParamEncoder[Tree] in scope""")
  }

  test("compile error: oneOf value without a JsonValueCodec") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("u", Leaf("v"): Untyped, FormStyleFormat.FORM, true)""")),
      """Cannot serialize query parameter `u` (style=form, explode=true) of type Untyped:
  - u: Untyped
      oneOf/anyOf model has no JsonValueCodec to send it as JSON
      hint: give a ParamEncoder[Untyped] in scope""")
  }

  test("compile error: field type no rule knows") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("o", Opaque(Array[Int]()), FormStyleFormat.FORM, true)""")),
      """Cannot serialize query parameter `o` (style=form, explode=true) of type Opaque:
  - o.cells: Array[Int]
      no rule knows how to send this type as a parameter
      hint: give a ParamEncoder[Array[Int]] in scope""")
  }

  test("compile error: every problem reported at once, with its field path") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("t", TwoBad(Point(1, 2), Opaque(Array[Int]())), FormStyleFormat.FORM, false)""")),
      """Cannot serialize query parameter `t` (style=form, explode=false) of type TwoBad:
  - t.b.cells: Array[Int]
      no rule knows how to send this type as a parameter
      hint: give a ParamEncoder[Array[Int]] in scope
  - t.a: Point
      style=form can only carry single-valued fields
      hint: use explode=true or style=deepObject, or give a ParamEncoder for this field's type
  - t.b: Opaque
      style=form can only carry single-valued fields
      hint: use explode=true or style=deepObject, or give a ParamEncoder for this field's type""")
  }

  test("compile error: a map whose values are not single is reported once") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.header("H", Map("a" -> Seq("x")), false)""")),
      """Cannot serialize header `H` (style=simple, explode=false) of type Map[String, Seq[String]]:
  - H.<value>: Seq[String]
      map values must be single values
      hint: give a ParamEncoder[Seq[String]] in scope""")
  }

  test("compile error: header object with nested fields") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.header("H", Filter(), true)""")),
      """Cannot serialize header `H` (style=simple, explode=true) of type Filter:
  - H.tags: Seq[String]
      style=simple can only carry single-valued fields
      hint: give a ParamEncoder for this field's type
  - H.point: Point
      style=simple can only carry single-valued fields
      hint: give a ParamEncoder for this field's type""")
  }

  test("compile error: path object with nested fields") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.path("p", Filter(), PathStyleFormat.SIMPLE, false)""")),
      """Cannot serialize path parameter `p` (style=simple, explode=false) of type Filter:
  - p.tags: Seq[String]
      style=simple can only carry single-valued fields
      hint: give a ParamEncoder for this field's type
  - p.point: Point
      style=simple can only carry single-valued fields
      hint: give a ParamEncoder for this field's type""")
  }

  test("compile error: cookie object with nested fields") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.cookie("c", Filter(), true)""")),
      """Cannot serialize cookie `c` (style=form, explode=true) of type Filter:
  - c.tags: Seq[String]
      style=form can only carry single-valued fields
      hint: give a ParamEncoder for this field's type
  - c.point: Point
      style=form can only carry single-valued fields
      hint: give a ParamEncoder for this field's type""")
  }

  test("compile error: form explode=false object with nested fields") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("f", Filter(), FormStyleFormat.FORM, false)""")),
      """Cannot serialize query parameter `f` (style=form, explode=false) of type Filter:
  - f.tags: Seq[String]
      style=form can only carry single-valued fields
      hint: use explode=true or style=deepObject, or give a ParamEncoder for this field's type
  - f.point: Point
      style=form can only carry single-valued fields
      hint: use explode=true or style=deepObject, or give a ParamEncoder for this field's type""")
  }

  test("compile error: array of objects as the parameter itself") {
    assertNoDiff(errors(typeCheckErrors("""ParamEncoding.query("p", Seq(Point(1, 2)), FormStyleFormat.DEEPOBJECT, true)""")),
      """Cannot serialize query parameter `p` (style=deepObject, explode=true) of type Seq[Point]:
  - p: Seq[Point]
      style=deepObject has no layout for an array of objects
      hint: give a ParamEncoder for the item type, or send it with content: application/json""")
  }

  test("form explode: array-of-objects field compiles (indexed, bracketed)") {
    assertEquals(q(ParamEncoding.query("i", Items(Seq(Point(1, 2))), FormStyleFormat.FORM, true)),
      "points%5B0%5D%5Bx%5D=1&points%5B0%5D%5By%5D=2")
  }
