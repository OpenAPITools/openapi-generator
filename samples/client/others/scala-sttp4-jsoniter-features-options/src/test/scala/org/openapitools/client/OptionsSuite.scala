package org.openapitools.client

import java.nio.file.Files
import com.github.plokhotnyuk.jsoniter_scala.core.*
import sttp.client4.*
import sttp.client4.testing.SyncBackendStub
import sttp.model.StatusCode
import org.openapitools.client.api.FeaturesApi
import org.openapitools.client.core.JsonSupport.given
import org.openapitools.client.model.*

/** The generator options that change the client's API, on features.yaml:
  *   - separateErrorChannel=false: every operation returns its value, and a failure is thrown
  *     instead of returned as a Left. Covers each kind of response the generator writes.
  *   - enumUnknownDefaultCase=true: an enum value the spec does not list is read as the
  *     `unknown_default_open_api` case instead of failing.
  */
class OptionsSuite extends munit.FunSuite:

  private val api = FeaturesApi().withApiKeyAuth("key")

  private def send[T](request: Request[T], body: Any = "", status: StatusCode = StatusCode.Ok): T =
    request.send(SyncBackendStub.whenAnyRequest.thenRespondAdjust(body, status)).body

  /** sttp throws a failure raised while handling the response wrapped in a
    * ResponseHandlingException; the client's own exception is its cause.
    */
  private def thrown(f: => Any): Throwable =
    intercept[SttpClientException.ResponseHandlingException[?]](f).getCause

  private def unexpectedStatus(f: => Any): (StatusCode, String) =
    thrown(f) match
      case ResponseException.UnexpectedStatusCode(body: String, meta) => (meta.code, body)
      case other                                                       => fail(s"expected an unexpected status, got $other")

  // ---- separateErrorChannel=false --------------------------------------------------------
  test("JSON response: the value, or a thrown error") {
    assertEquals(send(api.getThing(7), """{"id":7,"name":"seven","note":null}"""), Thing(7L, "seven", None))
    assertEquals(unexpectedStatus(send(api.getThing(7), "gone", StatusCode.NotFound)), (StatusCode.NotFound, "gone"))
    assert(thrown(send(api.getThing(7), """{"id":""")).isInstanceOf[ResponseException.DeserializationException])
  }
  test("a union: the value of a member, or a thrown error") {
    assertEquals(send(api.replacePet(Cat("cat", "a")), """{"petType":"dog","name":"b"}"""), Dog("dog", "b"): Pet)
    assert(thrown(send(api.replacePet(Cat("cat", "a")), """{"petType":"fish"}""")).isInstanceOf[ResponseException.DeserializationException])
    assertEquals(unexpectedStatus(send(api.pay(Level.`1`), "{}", StatusCode.Created)), (StatusCode.Created, "{}"))
    assertEquals(send(api.textCode(5), "2024-01-02"), java.time.LocalDate.of(2024, 1, 2): java.time.LocalDate | String)
    assert(thrown(send(api.payAll(Seq.empty), """{"a":1}""")).isInstanceOf[ResponseException.DeserializationException])
  }
  test("no content: Unit, or a thrown error") {
    assertEquals(send(api.deleteThing(7), status = StatusCode.NoContent), ())
    assertEquals(unexpectedStatus(send(api.deleteThing(7), "boom", StatusCode.InternalServerError)),
      (StatusCode.InternalServerError, "boom"))
  }
  test("text/plain response: the text, or a thrown error") {
    assertEquals(send(api.getThingName(7), "seven"), "seven")
    assertEquals(unexpectedStatus(send(api.getThingName(7), "no", StatusCode.NotFound)), (StatusCode.NotFound, "no"))
  }
  test("binary download: the file, or a thrown error") {
    val f = Files.createTempFile("download", ".bin").toFile
    f.deleteOnExit()
    Files.writeString(f.toPath, "bytes")
    assertEquals(Files.readString(send(api.downloadThingFile(7), sttp.client4.internal.SttpFile.fromFile(f)).toPath), "bytes")
    assertEquals(unexpectedStatus(send(api.downloadThingFile(7), "missing", StatusCode.NotFound)), (StatusCode.NotFound, "missing"))
  }
  test("default-only response: the value") {
    assertEquals(send(api.defaultOnly, """{"id":3}"""), Ref(3L))
  }
  test("a success status of another type: thrown as an unexpected status") {
    assertEquals(send(api.createThing, """{"id":7,"name":"seven","note":null}"""), Thing(7L, "seven", None))
    assertEquals(unexpectedStatus(send(api.createThing, """{"id":1}""", StatusCode.Created)), (StatusCode.Created, """{"id":1}"""))
  }

  // ---- enumUnknownDefaultCase=true -----------------------------------------------------
  test("unknown enum values are read as unknown_default_open_api: numeric, string, inline") {
    val read = send(api.getThing(7), """{"id":7,"name":"x","note":null,"level":9,"status":"lost","kind":"other"}""")
    assertEquals(read.level, Some(Level.`unknown_default_open_api`))
    assertEquals(read.status, Some(Status.`unknown_default_open_api`))
    assertEquals(read.kind, Some(ThingEnums.Kind.`unknown_default_open_api`))
  }
  test("known enum values are still read as their case") {
    val read = readFromString[Thing]("""{"id":7,"name":"x","note":null,"level":2,"status":"active","kind":"thing"}""")
    assertEquals((read.level, read.status, read.kind), (Some(Level.`2`), Some(Status.`active`), Some(ThingEnums.Kind.`thing`)))
  }
  test("in a union, an unknown enum value is the last resort: a later member reads it first") {
    def moment(json: String) = readFromString[Thing](s"""{"id":7,"name":"x","note":null,"moment":$json}""").moment
    // String | Status | LocalDate | UUID: a string the enum does not list is a String
    assertEquals(moment("\"lost\""), Some("lost"))
    assertEquals(moment("\"active\""), Some(Status.`active`))
    // with no later member that reads it, the unknown case
    import org.openapitools.client.core.PrimitiveUnionCodec
    val statusOrUri = PrimitiveUnionCodec[Status | java.net.URI](
      PrimitiveUnionCodec.enumOf[Status]("Status", PrimitiveUnionCodec.stringStart), PrimitiveUnionCodec.uri)
    assertEquals(readFromString("\"a b\"")(using statusOrUri), Status.`unknown_default_open_api`)
    assertEquals(readFromString("\"http://a\"")(using statusOrUri), java.net.URI("http://a"))
  }
  test("unknown enum values in a union: the unknown case of an enum member, but not of a constant that names the member") {
    def status(json: String) = readFromString[ReceiptStatus](json)
    assertEquals(status("\"frozen\""), Status.`unknown_default_open_api`: ReceiptStatus)
    assertEquals(status("9"), Level.`unknown_default_open_api`: ReceiptStatus)
    assertEquals(status("""{"radius":1}"""), Circle(1): ReceiptStatus)
    // a field of the member
    readFromString[Payment]("""{"kind":"card","amount":"1","note":null,"level":9}""") match
      case c: Card => assertEquals(c.level, Some(Level.`unknown_default_open_api`))
      case other   => fail(s"not a card: $other")
    // neither a Card nor a Cash: reading it as one of them would be a guess
    intercept[JsonReaderException](readFromString[Payment]("""{"kind":"cheque","amount":"1","note":null}"""))
  }
