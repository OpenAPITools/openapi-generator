package org.openapitools.client

import com.github.plokhotnyuk.jsoniter_scala.core.*
import sttp.client4.*
import sttp.client4.testing.SyncBackendStub
import org.openapitools.client.api.FeaturesApi
import org.openapitools.client.core.JsonSupport.given
import org.openapitools.client.model.*

/** oneOf/anyOf with objects and arrays (features.yaml): each is a union of its members' types,
  * and its codec finds the member that a JSON value is.
  */
class UnionsSuite extends munit.FunSuite:

  private def read[T: JsonValueCodec](json: String): T = readFromString[T](json)

  /** The message of a failed read, without the position and the bytes that jsoniter adds. */
  private def error[T: JsonValueCodec](json: String): String =
    intercept[JsonReaderException](read[T](json)).getMessage.linesIterator.next().replaceFirst(", offset: .*", "")

  private def roundTrip[T: JsonValueCodec](value: T, json: String): Unit =
    assertEquals(writeToString(value), json)
    assertEquals(read[T](json), value)

  // ---- choosing the member --------------------------------------------------------------
  test("discriminator: the value names the member, by mapping or schema name, wherever it is in the object") {
    assertEquals(read[Pet]("""{"petType":"cat","name":"a","lives":9}"""), Cat("cat", "a", Some(9)): Pet)
    assertEquals(read[Pet](""" { "name" : "b" , "bark" : true , "petType" : "dog" } """), Dog("dog", "b", Some(true)): Pet)
    assertEquals(read[Pet]("""{"petType":"Dog","name":"b"}"""), Dog("Dog", "b"): Pet)
    // the one of the object itself, not of an object in it
    assertEquals(read[Pet]("""{"more":{"petType":"cat"},"name":"b","petType":"dog"}"""), Dog("dog", "b"): Pet)
  }
  test("discriminator: an unknown value is an error, not a guess") {
    assertEquals(error[Pet]("""{"petType":"fish","name":"a"}"""), "petType \"fish\" is none of cat, dog, Cat, Dog")
    assertEquals(error[Pet]("""{"name":"a"}"""), "expected one of Cat | Dog, but Cat requires petType; Dog requires petType")
  }
  test("discriminator: an unknown value is any other object, where the union has one") {
    assertEquals(read[PetOrOther]("""{"petType":"dog","name":"b"}"""), Dog("dog", "b"): PetOrOther)
    val fish = """{"petType":"fish","fins":2}"""
    read[PetOrOther](fish) match
      case other: io.circe.Json => assertEquals(other.noSpaces, fish)
      case pet                  => fail(s"guessed $pet")
  }
  test("discriminator: a value that is not a string names no member, and the fields decide") {
    // both members have the fields, and neither reads a number as its petType
    assertEquals(error[Pet]("""{"petType":3,"name":"a"}"""), "expected one of Cat | Dog, but Cat: expected '\"'")
    assertEquals(error[Pet]("""{"petType":null}"""), "expected one of Cat | Dog, but Cat requires name; Dog requires name")
  }
  test("discriminator: schemas with the same members can have one each, and any of them names the member") {
    import org.openapitools.client.core.JsonSupport.{catCodec, dogCodec}
    import org.openapitools.client.core.ObjectUnionCodec
    val codec = ObjectUnionCodec[Cat | Dog](
      discriminators = Seq(ObjectUnionCodec.Discriminator("petType", Map("cat" -> "Cat", "dog" -> "Dog")),
        ObjectUnionCodec.Discriminator("sound", Map("meow" -> "Cat", "woof" -> "Dog"))),
      objects = Seq(ObjectUnionCodec.objectOf[Cat]("Cat", catCodec, Seq("petType", "name"), Seq("lives")),
        ObjectUnionCodec.objectOf[Dog]("Dog", dogCodec, Seq("petType", "name"), Seq("bark"))),
      values = Seq())
    assertEquals(readFromString("""{"petType":"dog","name":"b"}""")(using codec), Dog("dog", "b"): Cat | Dog)
    assertEquals(readFromString("""{"sound":"woof","petType":"x","name":"b"}""")(using codec), Dog("x", "b"): Cat | Dog)
  }
  test("discriminator: one the members do not declare is written by the codec") {
    roundTrip[Tagged](Circle(1.5), """{"shape":"round","radius":1.5}""")
    roundTrip[Tagged](Square(2), """{"shape":"Square","side":2.0}""")
    roundTrip[Tagged](Blank(), """{"shape":"Blank"}""")
    // only in the union: the model on its own has no such field
    assertEquals(writeToString[Shape](Circle(1.5)), """{"radius":1.5}""")
  }
  test("no discriminator: the required fields that are there tell the member") {
    assertEquals(read[Shape]("""{"radius":1}"""), Circle(1): Shape)
    assertEquals(read[Shape]("""{"label":"s","side":2}"""), Square(2, Some("s")): Shape)
    // an anyOf can be both: the member with the most fields in it
    assertEquals(read[Shape]("""{"radius":1,"side":2,"label":"s"}"""), Square(2, Some("s")): Shape)
    assertEquals(error[Shape]("""{"x":1}"""), "expected one of Circle | Square, but Circle requires radius; Square requires side")
  }
  test("no discriminator: a member that does not read the object leaves it to the next") {
    assertEquals(read[Shape]("""{"radius":"no number","side":2}"""), Square(2): Shape)
    assertEquals(error[Shape]("""{"radius":"a","side":"b"}"""), "expected one of Circle | Square, but Circle: illegal number")
  }
  test("a constant in each member works as a discriminator") {
    val drawing = read[Drawing]("""{"shape":{"side":1},"parts":[{"type":"text","text":"t"},{"url":"u","type":"image"}]}""")
    drawing.parts match
      case Some(Seq(text: DrawingPartsAnyOfInnerOneOf, image: DrawingPartsAnyOfInnerOneOf1)) =>
        assertEquals((text.text, image.url), ("t", "u"))
      case other => fail(s"unexpected parts: $other")
    assertEquals(error[Drawing]("""{"shape":{"side":1},"parts":[{"type":"audio","text":"t"}]}"""), "type \"audio\" is none of text, image")
  }

  // ---- what a member can be ------------------------------------------------------------
  private def drawing(field: String): Drawing = read[Drawing](s"""{"shape":{"radius":1},$field}""")

  test("a string or an array of strings") {
    assertEquals(drawing(""""title":"a"""").title, Some("a"))
    assertEquals(drawing(""""title":["a","b"]""").title, Some(Seq("a", "b")))
  }
  test("some strings or an object: the strings are a String") {
    assertEquals(drawing(""""choice":"auto"""").choice, Some("auto"))
    assertEquals(drawing(""""choice":{"radius":2}""").choice, Some(Circle(2)))
  }
  test("a known object or a map: the map is for the objects that are not the known one") {
    assertEquals(drawing(""""extra":{"a":"b"}""").extra, Some(Map("a" -> "b")))
    // Placed is a union too: a union of unions is one
    assertEquals(drawing(""""extra":{"x":1,"radius":2}""").extra, Some(PlacedCircle(2, 1)))
    assertEquals(drawing(""""extra":{"x":"1","radius":"2"}""").extra, Some(Map("x" -> "1", "radius" -> "2")))
  }
  test("a known object or a free-form one: any JSON object") {
    assertEquals(drawing(""""free":{"radius":2}""").free, Some(Circle(2)))
    assertEquals(drawing(""""free":{"a":[1]}""").free, Some(io.circe.Json.obj("a" -> io.circe.Json.arr(io.circe.Json.fromInt(1)))))
  }
  test("a value that is none of the members is an error that names them") {
    assertEquals(error[Pet]("3"), "expected one of Cat | Dog")
    assertEquals(error[Drawing]("""{"shape":{"radius":1},"choice":true}"""), "expected one of Circle | String")
  }
  test("null and a missing value are None") {
    assertEquals(drawing(""""background":null""").background, None)
    assertEquals(drawing(""""title":"a"""").background, None)
  }
  test("properties next to oneOf are in every member") {
    roundTrip[Placed](PlacedSquare(side = 2, x = 1), """{"side":2.0,"x":1}""")
    roundTrip[Animal](Hen("Hen", Some(3)), """{"kind":"Hen","eggs":3}""")
  }
  test("allOf a union is a union of its members, each with the other properties") {
    roundTrip[Colored](ColoredCircle(radius = 1, color = "red"), """{"radius":1.0,"color":"red"}""")
    assertEquals(read[Colored]("""{"color":"red","side":2}"""), ColoredSquare(side = 2, color = "red"): Colored)
  }
  test("allOf a union that has properties of its own: each member has them all") {
    assertEquals(read[Herded]("""{"herd":"h","kind":"Cow","milk":2}"""), HerdedCow(kind = "Cow", milk = Some(2), herd = "h"): Herded)
    assertEquals(read[Herded]("""{"eggs":3,"herd":"h","kind":"Hen"}"""), HerdedHen(kind = "Hen", eggs = Some(3), herd = "h"): Herded)
  }
  test("a schema that contains itself with no object in between is any JSON value") {
    assertEquals(drawing(""""anything":["a",["b"]]""").anything.map(_.noSpaces), Some("""["a",["b"]]"""))
  }

  // ---- in larger values ------------------------------------------------------------------
  test("recursive: a member with items of its own union") {
    roundTrip[Tree](Node(Seq(Leaf("a"), Node(Seq(Leaf("b"), Node(Seq()))))), """{"children":[{"value":"a"},{"children":[{"value":"b"},{"children":[]}]}]}""")
  }
  test("a value with every union writes and reads back") {
    val value = Drawing(shape = Square(1, Some("s")), background = Some(Circle(2)), tagged = Some(Square(3)), title = Some(Seq("t")),
      parts = Some("p"), choice = Some(Circle(4)), extra = Some(Map("k" -> "v")), free = Some(Circle(5)),
      tree = Some(Node(Seq(Leaf("l")))), animal = Some(Cow("Cow", Some(6))), placed = Some(PlacedCircle(7, 8)), colored = Some(ColoredSquare(side = 9, color = "red")))
    assertEquals(read[Drawing](writeToString(value)), value)
  }
  test("read from a stream through a small buffer") {
    val json = s"""{"children":[${Seq.fill(500)("""{"padding":"0123456789","value":"v"}""").mkString(",")}]}"""
    val in   = java.io.ByteArrayInputStream(json.getBytes)
    readFromStream[Tree](in, ReaderConfig.withPreferredBufSize(16)) match
      case Node(children) => assertEquals(children, Seq.fill(500)(Leaf("v"): Tree))
      case other          => fail(s"unexpected tree: $other")
  }
  test("the compiler checks that a match has every member") {
    def area(shape: Shape): Double = shape match
      case Circle(radius)  => math.Pi * radius * radius
      case Square(side, _) => side * side
    assertEquals(area(Square(3)), 9.0)
  }

  // ---- in a request ----------------------------------------------------------------------
  test("parameters: the member that the value is, in the parameter's style") {
    val api = FeaturesApi().withApiKeyAuth("key")
    def query(ids: Option[String | Seq[String]], filter: Option[ReplacePetFilterParameter]) =
      api.replacePet(Cat("cat", "a"), ids, filter).uri.toString.dropWhile(_ != '?')
    assertEquals(query(Some("a"), Some("f")), "?ids=a&filter=f")
    assertEquals(query(Some(Seq("a", "b")), Some(Circle(2))), "?ids=a&ids=b&filter%5Bradius%5D=2.0")
    assertEquals(query(None, None), "")
    assertEquals(api.replacePet(Cat("cat", "a"), near = Some(Circle(1))).uri.toString.dropWhile(_ != '?'), "?near=%7B%22radius%22%3A1.0%7D")
  }
  test("multipart: a text part for a string, without quotes, and a JSON part for an object") {
    val file    = java.nio.file.Files.createTempFile("unions", ".bin").toFile
    val request = FeaturesApi().withApiKeyAuth("key").upload(file, 1, attachment = Some("a \"b\""), attachments = Seq("c", Circle(2)))
    file.delete()
    request.body match
      case m: MultipartBody[?] =>
        assertEquals(m.parts.filter(_.name.startsWith("attachment")).map(p => (p.name, p.body.asInstanceOf[StringBody].s, p.contentType.map(_.takeWhile(_ != ';')))), Seq(
          ("attachment", "a \"b\"", Some("text/plain")),
          ("attachments", "c", Some("text/plain")),
          ("attachments", """{"radius":2.0}""", Some("application/json"))))
      case other => fail(s"not a multipart body: $other")
  }
  test("body and response") {
    var sent    = ""
    val backend = SyncBackendStub.whenRequestMatches { r =>
      sent = r.body match { case StringBody(s, _, _) => s; case other => other.toString }
      true
    }.thenRespondAdjust("""{"petType":"dog","name":"b"}""")
    val response = FeaturesApi().withApiKeyAuth("key").replacePet(Cat("cat", "a")).send(backend)
    assertEquals(sent, """{"petType":"cat","name":"a"}""")
    assertEquals(response.body, Right(Dog("dog", "b")))
  }
