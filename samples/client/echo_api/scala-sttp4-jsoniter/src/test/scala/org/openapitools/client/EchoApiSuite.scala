package org.openapitools.client

import java.io.File
import java.nio.file.Files
import java.time.{LocalDate, OffsetDateTime}
import sttp.client4.*
import org.openapitools.client.api.*
import org.openapitools.client.model.*

/** Sends each operation of echo_api.yaml to the echo server and checks what went on the
  * wire. Expected values follow the other clients' echo tests (Python, Java) and, where
  * those disagree or say nothing, the OpenAPI spec.
  */
class EchoApiSuite extends munit.FunSuite:

  override val munitTimeout = scala.concurrent.duration.Duration(30, "s")

  private val backend = DefaultSyncBackend()

  override def afterAll(): Unit = backend.close()

  /** What the server received. Reads the raw response, so these tests check only what
    * the client sends; how it decodes responses is tested separately below.
    */
  private def echo(request: Request[?]): Echo =
    Echo.parse(request.response(asStringAlways).send(backend).body)

  private val pet = Pet(
    id = Some(12345L),
    name = "Hello World",
    photoUrls = Seq("http://a.com", "http://b.com"),
    status = Some(PetEnums.Status.available)
  )

  // ---- path ----------------------------------------------------------------------

  test("path: string, integer and enums") {
    val e = echo(PathApi().testsPathStringPathStringIntegerPathIntegerEnumNonrefStringPathEnumRefStringPath(
      "string_value", 123,
      TestsPathStringPathStringIntegerPathIntegerEnumNonrefStringPathEnumRefStringPathEnums.EnumNonrefStringPath.success,
      StringEnumRef.failure))
    assertEquals(e.path, "/path/string/string_value/integer/123/success/failure")
  }

  // ---- header --------------------------------------------------------------------

  test("header: integer, boolean, string and enums") {
    val e = echo(HeaderApi().testHeaderIntegerBooleanStringEnums(
      Some(123), Some(true), Some("string_value"),
      Some(TestHeaderIntegerBooleanStringEnumsEnums.EnumNonrefStringHeader.success), Some(StringEnumRef.failure)))
    assertEquals(e.header("integer_header"), Some("123"))
    assertEquals(e.header("boolean_header"), Some("true"))
    assertEquals(e.header("string_header"), Some("string_value"))
    assertEquals(e.header("enum_nonref_string_header"), Some("success"))
    assertEquals(e.header("enum_ref_string_header"), Some("failure"))
  }

  test("header: an absent optional header is not sent") {
    val e = echo(HeaderApi().testHeaderIntegerBooleanStringEnums(integerHeader = Some(1)))
    assertEquals(e.header("integer_header"), Some("1"))
    assertEquals(e.header("string_header"), None)
  }

  // ---- query: single values ------------------------------------------------------

  test("query: enums go on the wire as their value") {
    val e = echo(QueryApi().testEnumRefString(
      Some(TestEnumRefStringEnums.EnumNonrefStringQuery.success), Some(StringEnumRef.unclassified)))
    assertEquals(e.query, Seq("enum_nonref_string_query" -> "success", "enum_ref_string_query" -> "unclassified"))
  }

  test("query: date-time, date and string") {
    val e = echo(QueryApi().testQueryDatetimeDateString(
      Some(OffsetDateTime.parse("2013-10-20T19:20:30-05:00")), Some(LocalDate.of(2013, 10, 20)), Some("string_query_example")))
    assertEquals(e.query, Seq(
      "datetime_query" -> "2013-10-20T19:20:30-05:00",
      "date_query"     -> "2013-10-20",
      "string_query"   -> "string_query_example"))
  }

  test("query: integer, boolean and string") {
    val e = echo(QueryApi().testQueryIntegerBooleanString(Some(1), Some(true), Some("Hello World")))
    assertEquals(e.query, Seq("integer_query" -> "1", "boolean_query" -> "true", "string_query" -> "Hello World"))
  }

  test("query: absent optional parameters are left out") {
    val e = echo(QueryApi().testQueryIntegerBooleanString(integerQuery = Some(1)))
    assertEquals(e.query, Seq("integer_query" -> "1"))
  }

  // ---- query: arrays -------------------------------------------------------------

  test("query: style=form, explode=false, array of integers") {
    val e = echo(QueryApi().testQueryStyleFormExplodeFalseArrayInteger(Seq(1, 2, 3)))
    assertEquals(e.query, Seq("query_object" -> "1,2,3"))
  }

  test("query: an optional array left at its default is not sent") {
    val e = echo(QueryApi().testQueryStyleFormExplodeFalseArrayInteger())
    assertEquals(e.query, Seq.empty)
  }

  test("query: style=form, explode=false, a comma inside an item is escaped, the separator is not") {
    val e = echo(QueryApi().testQueryStyleFormExplodeFalseArrayString(Seq("Oh, hello world", "abc", "DEF")))
    val items = e.rawQueryValue("query_object").get.split(",").toSeq.map(Echo.percentDecode)
    assertEquals(items, Seq("Oh, hello world", "abc", "DEF"))
  }

  test("query: style=form, explode=true, an object's array property repeats its name") {
    val e = echo(QueryApi().testQueryStyleFormExplodeTrueArrayString(
      Some(TestQueryStyleFormExplodeTrueArrayStringQueryObjectParameter(Some(Seq("hello world 1", "hello world 2"))))))
    assertEquals(e.query, Seq("values" -> "hello world 1", "values" -> "hello world 2"))
  }

  // ---- query: objects ------------------------------------------------------------

  test("query: style=form, explode=true, object") {
    val e = echo(QueryApi().testQueryStyleFormExplodeTrueObject(Some(pet)))
    assertEquals(e.query, Seq(
      "id"        -> "12345",
      "name"      -> "Hello World",
      "photoUrls" -> "http://a.com",
      "photoUrls" -> "http://b.com",
      "status"    -> "available"))
  }

  test("query: style=form, explode=true, unset properties are left out") {
    val e = echo(QueryApi().testQueryStyleFormExplodeTrueObject(Some(Pet(name = "Hello World", photoUrls = Seq("http://a.com")))))
    assertEquals(e.query, Seq("name" -> "Hello World", "photoUrls" -> "http://a.com"))
  }

  test("query: style=form, explode=true, allOf object") {
    val q = DataQuery(
      id = Some(1L),
      outcomes = Some(Seq(DataQueryEnums.Outcomes.SUCCESS, DataQueryEnums.Outcomes.FAILURE)),
      text = Some("Some text"),
      date = Some(OffsetDateTime.parse("2020-01-02T03:04:05Z")))
    val e = echo(QueryApi().testQueryStyleFormExplodeTrueObjectAllOf(Some(q)))
    assertEquals(e.query, Seq(
      "id"       -> "1",
      "outcomes" -> "SUCCESS",
      "outcomes" -> "FAILURE",
      "text"     -> "Some text",
      "date"     -> "2020-01-02T03:04:05Z"))
  }

  test("query: style=deepObject, nested object and array") {
    val p = pet.copy(category = Some(Category(Some(987L), Some("new category"))), status = None)
    val e = echo(QueryApi().testQueryStyleDeepObjectExplodeTrueObject(Some(p)))
    assertEquals(e.query, Seq(
      "query_object[id]"             -> "12345",
      "query_object[name]"           -> "Hello World",
      "query_object[category][id]"   -> "987",
      "query_object[category][name]" -> "new category",
      "query_object[photoUrls][0]"   -> "http://a.com",
      "query_object[photoUrls][1]"   -> "http://b.com"))
  }

  test("query: style=deepObject, allOf object") {
    val e = echo(QueryApi().testQueryStyleDeepObjectExplodeTrueObjectAllOf(Some(
      TestQueryStyleDeepObjectExplodeTrueObjectAllOfQueryObjectParameter(
        size = Some("small"), color = Some("red"), id = Some(12345L), name = Some("Hello World")))))
    assertEquals(e.query, Seq(
      "query_object[size]"  -> "small",
      "query_object[color]" -> "red",
      "query_object[id]"    -> "12345",
      "query_object[name]"  -> "Hello World"))
  }

  test("query: content=application/json sends the value as JSON") {
    val p = Pet(id = Some(1L), name = "n", photoUrls = Seq("u"))
    val e = echo(QueryApi().testQueryStyleJsonSerializationObject(Some(p), Some(Seq(p))))
    assertEquals(e.query, Seq(
      "json_serialized_object_ref_string_query"       -> """{"id":1,"name":"n","photoUrls":["u"]}""",
      "json_serialized_object_array_ref_string_query" -> """[{"id":1,"name":"n","photoUrls":["u"]}]"""))
  }

  // ---- form bodies ---------------------------------------------------------------

  test("form: integer, boolean and string fields") {
    val e = echo(FormApi().testFormIntegerBooleanString(Some(1), Some(true), Some("Hello World")))
    assertEquals(e.method, "POST")
    assert(e.header("Content-Type").exists(_.startsWith("application/x-www-form-urlencoded")), e.headers)
    assertEquals(e.form, Seq("integer_form" -> "1", "boolean_form" -> "true", "string_form" -> "Hello World"))
  }

  test("form: oneOf body sends only the fields that are set") {
    val e = echo(FormApi().testFormOneof(form1 = Some("a"), form2 = Some(2)))
    assertEquals(e.form, Seq("form1" -> "a", "form2" -> "2"))
  }

  test("form: multipart object property is sent as JSON") {
    val e = echo(FormApi().testFormObjectMultipart(TestFormObjectMultipartRequestMarker(Some("name"))))
    assert(e.header("Content-Type").exists(_.startsWith("multipart/form-data")), e.headers)
    assert(e.body.contains("""name="marker""""), e.body)
    assert(e.body.contains("""{"name":"name"}"""), e.body)
  }

  // ---- bodies --------------------------------------------------------------------

  test("body: a Pet comes back as the same Pet") {
    val response = BodyApi().testEchoBodyPet(Some(pet)).send(backend).body
    assertEquals(response, Right(pet))
  }

  test("body: a string enum comes back as the enum") {
    val response = BodyApi().testEchoBodyStringEnum(Some(StringEnumRef.success)).send(backend).body
    assertEquals(response, Right(StringEnumRef.success))
  }

  test("body: multipart with an array of files sends one part per file") {
    def file(content: String): File =
      val f = Files.createTempFile("echo", ".txt").toFile
      f.deleteOnExit()
      Files.writeString(f.toPath, content)
      f
    val e = echo(BodyApi().testBodyMultipartFormdataArrayOfBinary(Seq(file("first"), file("second"))))
    assertEquals("""name="files"""".r.findAllMatchIn(e.body).size, 2, e.body)
    assert(e.body.contains("first") && e.body.contains("second"), e.body)
  }

  test("body: binary gif response") {
    // The echo server answers other requests with 200 and the request as text, so check
    // the bytes: it always sends this 1x1 GIF.
    val gif      = java.util.Base64.getDecoder.decode("R0lGODlhAQABAIABAP///wAAACH5BAEKAAEALAAAAAABAAEAAAICTAEAOw==")
    val response = BodyApi().testBinaryGif.send(backend).body
    assertEquals(response.map(f => Files.readAllBytes(f.toPath).toSeq), Right(gif.toSeq))
  }

  test("response: a text/plain string response is returned as the text") {
    val response = QueryApi().testQueryIntegerBooleanString(integerQuery = Some(1)).send(backend).body
    assert(response.exists(_.startsWith("GET /query/integer/boolean/string?integer_query=1 ")), response)
  }

  // ---- auth ----------------------------------------------------------------------

  test("auth: http basic") {
    val e = echo(AuthApi.withBasicAuth("http://localhost:3000", "username", "password").testAuthHttpBasic)
    assertEquals(e.header("Authorization"), Some("Basic dXNlcm5hbWU6cGFzc3dvcmQ="))
  }

  test("auth: http bearer") {
    val e = echo(AuthApi.withBearerTokenAuth("http://localhost:3000", "fixed_token").testAuthHttpBearer)
    assertEquals(e.header("Authorization"), Some("Bearer fixed_token"))
  }
