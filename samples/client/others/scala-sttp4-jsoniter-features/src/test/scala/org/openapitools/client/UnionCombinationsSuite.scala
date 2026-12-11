package org.openapitools.client

import java.nio.file.Files
import java.time.{LocalDate, OffsetDateTime}
import java.util.UUID
import com.github.plokhotnyuk.jsoniter_scala.core.*
import sttp.client4.*
import sttp.client4.testing.SyncBackendStub
import sttp.model.StatusCode
import org.openapitools.client.api.FeaturesApi
import org.openapitools.client.core.JsonSupport
import org.openapitools.client.core.JsonSupport.given
import org.openapitools.client.model.*

/** oneOf/anyOf together with the client's other features: enums, formats, nullable fields,
  * containers, allOf, every place a parameter can be in, and every kind of body and response.
  */
class UnionCombinationsSuite extends munit.FunSuite:

  private given JsonValueCodec[Receipt] = JsonSupport.deriveJsonCodec

  private val api  = FeaturesApi().withApiKeyAuth("key")
  private val card = Card(CardEnums.Kind.`card`, BigDecimal("1.10"), None)
  private val cash = Cash(CashEnums.Kind.`cash`)

  private def receipt(field: String): Receipt =
    readFromString[Receipt](s"""{"payment":{"kind":"cash"},"refund":null,"code":"c",$field}""")

  private def send[T](request: Request[T], body: Any = "", status: StatusCode = StatusCode.Ok): T =
    request.send(SyncBackendStub.whenAnyRequest.thenRespondAdjust(body, status)).body

  private def text(body: GenericRequestBody[?]): String = body match
    case StringBody(s, _, _) => s
    case other               => fail(s"not a string body: $other")

  // ---- in models -------------------------------------------------------------------------
  test("a member keeps its own features: constants, numbers in strings, dates, enums, bytes, null") {
    val json = """{"kind":"card","amount":"1.10","note":null,"at":"2024-01-02T03:04:00Z","level":2,"signature":"AQI="}"""
    readFromString[Payment](json) match
      case c: Card =>
        assertEquals((c.amount, c.note, c.at, c.level), (BigDecimal("1.10"), None, Some(OffsetDateTime.parse("2024-01-02T03:04:00Z")), Some(Level.`2`)))
        assertEquals(c.signature.map(_.toSeq), Some(Seq[Byte](1, 2)))
        assertEquals(writeToString[Payment](c), json)
      case other => fail(s"not a card: $other")
  }
  test("a member with a union of primitives in it") {
    val json = """{"kind":"cash","codes":["a",1],"x-rate":0.5,"type":"t"}"""
    assertEquals(readFromString[Payment](json), Cash(CashEnums.Kind.`cash`, Some(Seq("a", 1)), Some(0.5), Some("t")): Payment)
    assertEquals(writeToString(readFromString[Payment](json)), json)
  }
  test("required and nullable: null is None, and is written") {
    val none = Receipt(payment = cash, refund = None, code = "c")
    assertEquals(writeToString(none), """{"payment":{"kind":"cash"},"refund":null,"code":"c"}""")
    assertEquals(receipt(""""list":[]""").refund, None)
    assertEquals(readFromString[Receipt](writeToString(none.copy(refund = Some(card)))).refund, Some(card))
  }
  test("a union of primitives as a member: one union with its members") {
    def code(json: String) = readFromString[Receipt](s"""{"payment":{"kind":"cash"},"refund":null,"code":$json}""").code
    assertEquals(code("\"c\""), "c")
    assertEquals(code("9000000000"), 9000000000L)
    assertEquals(code("""{"kind":"cash"}"""), cash)
  }
  test("string formats next to an object") {
    assertEquals(receipt(""""when":"2024-01-02T03:04:05Z"""").when, Some(OffsetDateTime.parse("2024-01-02T03:04:05Z")))
    val id = UUID.fromString("123e4567-e89b-12d3-a456-426614174000")
    assertEquals(receipt(s""""when":"$id"""").when, Some(id))
    assertEquals(receipt(""""when":{"radius":1}""").when, Some(Circle(1)))
    intercept[JsonReaderException](receipt(""""when":"tomorrow""""))
  }
  test("a string enum, a numeric enum and an object") {
    assertEquals(receipt(""""status":"active"""").status, Some(Status.`active`))
    assertEquals(receipt(""""status":3""").status, Some(Level.`3`))
    assertEquals(receipt(""""status":{"radius":1}""").status, Some(Circle(1)))
    intercept[JsonReaderException](receipt(""""status":"frozen""""))
  }
  test("in arrays, arrays of arrays and maps") {
    val all = Receipt(cash, None, "c", list = Some(Seq(card, cash)), nested = Some(Seq(Seq(cash), Seq(), Seq(card))), byName = Some(Map("a" -> card)))
    assertEquals(readFromString[Receipt](writeToString(all)), all)
    assertEquals(receipt(""""maps":{"a":{"kind":"cash"}}""").maps, Some(Map("a" -> cash)))
    assertEquals(receipt(""""maps":"none"""").maps, Some("none"))
  }
  test("a boolean, a number or an array of numbers") {
    assertEquals(receipt(""""numbers":true""").numbers, Some(true))
    assertEquals(receipt(""""numbers":2""").numbers, Some(2.0))
    assertEquals(receipt(""""numbers":[1,2.5]""").numbers, Some(Seq(1.0, 2.5)))
  }
  test("a member with additionalProperties is told by its fields") {
    assertEquals(receipt(""""open":{"open":true,"more":"m"}""").open, Some(Open(true)))
    assertEquals(receipt(""""open":{"radius":1}""").open, Some(Circle(1)))
  }
  test("allOf: of a union alone, and as a member that has all the fields of another") {
    assertEquals(receipt(""""wrapped":{"kind":"cash"}""").wrapped, Some(cash))
    assertEquals(receipt(""""either":{"radius":1}""").either, Some(Circle(1)))
    assertEquals(receipt(""""either":{"radius":1,"color":"red","hole":{"side":2}}""").either, Some(ColoredRing(1, "red", Some(Square(2)))))
  }

  // ---- parameters ------------------------------------------------------------------------
  test("path, query, header and cookie: one value or several, of enums and dates too") {
    val one = api.pay(Level.`1`, status = Some(Status.`active`), days = Some(LocalDate.of(2024, 1, 2)), codes = Seq("a", 2), seen = Some("s"))
    assertEquals(one.uri.toString, "http://localhost/v1/payments/1?status=active&days=2024-01-02&codes=a&codes=2")
    assertEquals(one.header("Cookie"), Some("seen=s"))
    assertEquals(one.header("X-Trace"), None)

    val many = api.pay(Seq(Level.`1`, Level.`3`), status = Some(Seq(Status.`active`, Status.`retired`)),
      days = Some(Seq(LocalDate.of(2024, 1, 2), LocalDate.of(2024, 1, 3))), xTrace = Some(Circle(2)), seen = Some(Seq("a", "b")))
    assertEquals(many.uri.toString, "http://localhost/v1/payments/1,3?status=active&status=retired&days=2024-01-02%7C2024-01-03")
    assertEquals(many.header("Cookie"), Some("seen=a; seen=b"))
    assertEquals(many.header("X-Trace"), Some("radius,2.0"))
  }

  // ---- bodies and responses ----------------------------------------------------------------
  test("an optional body: None sends none, and any member is sent as JSON") {
    val none = api.pay(Level.`1`)
    assertEquals((none.body, none.header("Content-Type")), (NoBody, None))
    val some = api.pay(Level.`1`, payment = Some(cash))
    assertEquals((text(some.body), some.header("Content-Type")), ("""{"kind":"cash"}""", Some("application/json")))
  }
  test("a success status of another type is an unexpected status, though it is one of the members") {
    val json = """{"kind":"card","amount":"1.10","note":null}"""
    assertEquals(send(api.pay(Level.`1`), json), Right(card))
    send(api.pay(Level.`1`), json, StatusCode.Created) match
      case Left(ResponseException.UnexpectedStatusCode(_, meta)) => assertEquals(meta.code, StatusCode.Created)
      case other                                                 => fail(s"expected an unexpected status, got $other")
  }
  test("a value of no member is a deserialization error") {
    send(api.pay(Level.`1`), """{"kind":"cheque"}""") match
      case Left(e: ResponseException.DeserializationException) => assert(e.getMessage.contains("kind \"cheque\" is none of card, cash"), e.getMessage)
      case other                                               => fail(s"expected a deserialization error, got $other")
  }
  test("an array of a union as the body, and a map of it as the response") {
    val request = api.payAll(Seq(card, cash))
    assertEquals(text(request.body), """[{"kind":"card","amount":"1.10","note":null},{"kind":"cash"}]""")
    assertEquals(send(request, """{"a":{"kind":"cash"}}"""), Right(Map("a" -> cash)))
  }
  test("text/plain: the text itself, not a JSON string") {
    assertEquals((text(api.textCode("a \"b\"").body), text(api.textCode(5).body)), ("a \"b\"", "5"))
    assertEquals(send(api.textCode(5), "2024-01-02"), Right(LocalDate.of(2024, 1, 2)))
    assertEquals(send(api.textCode(5), "some \"words\""), Right("some \"words\""))
    assertEquals(send(api.textCode(5), "\"2024-01-02\""), Right("\"2024-01-02\""))
    assertEquals(send(api.textCode(5), "null"), Right("null"))
  }
  test("urlencoded: a value, an array or an object's fields") {
    assertEquals(text(api.payByForm("a b", Some("t")).body), "by=a%20b&tags=t")
    assertEquals(text(api.payByForm(Circle(1), Some(Seq("t", "u"))).body), "radius=1.0&tags=t,u")
  }
  test("multipart: next to a file, as text, JSON or a style's fields") {
    val file = Files.createTempFile("receipt", ".bin").toFile
    def parts(request: Request[?]) = request.body match
      case m: MultipartBody[?] => m.parts.tail.map(p => (p.name, p.body.asInstanceOf[StringBody].s, p.contentType.map(_.takeWhile(_ != ';'))))
      case other               => fail(s"not a multipart body: $other")
    assertEquals(parts(api.payByUpload(file, Some(OffsetDateTime.parse("2024-01-02T03:04:00Z")), Some(Status.`active`), Some(Square(1, Some("s"))))), Seq(
      ("when", "2024-01-02T03:04:00Z", Some("text/plain")),
      ("status", "active", Some("text/plain")),
      ("styled[side]", "1.0", Some("text/plain")),
      ("styled[label]", "s", Some("text/plain"))))
    assertEquals(parts(api.payByUpload(file, Some(Circle(1)), Some(Circle(2)))), Seq(
      ("when", """{"radius":1.0}""", Some("application/json")), ("status", """{"radius":2.0}""", Some("application/json"))))
    // null is JSON: as text it would be the string "null"
    assertEquals(parts(api.payByUpload(file, extras = Seq(Some(Circle(1)), None, Some("null")))), Seq(
      ("extras", """{"radius":1.0}""", Some("application/json")),
      ("extras", "null", Some("application/json")),
      ("extras", "null", Some("text/plain"))))
    file.delete()
  }
