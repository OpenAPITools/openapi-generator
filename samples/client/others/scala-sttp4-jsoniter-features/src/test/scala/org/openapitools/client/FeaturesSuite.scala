package org.openapitools.client

import java.io.File
import java.net.URI
import java.nio.file.Files
import java.time.{LocalDate, OffsetDateTime}
import java.util.UUID
import com.github.plokhotnyuk.jsoniter_scala.core.*
import io.circe.Json
import sttp.client4.*
import sttp.client4.testing.SyncBackendStub
import sttp.model.{Method, StatusCode}
import org.openapitools.client.api.FeaturesApi
import org.openapitools.client.core.JsonSupport.given
import org.openapitools.client.model.*

/** What the client does beyond parameter styles (features.yaml, OpenAPI 3.1), against a stub
  * backend that records the request and returns a canned response.
  */
class FeaturesSuite extends munit.FunSuite:

  // the top-level security requirement applies to every operation that does not override it
  private val api = FeaturesApi().withApiKeyAuth("key")

  /** Sends `request` to a backend that answers `body` with `status`, and returns the request
    * as sent with the response's body.
    */
  private def exchange[T](request: Request[T], body: Any = "", status: StatusCode = StatusCode.Ok): (GenericRequest[?, ?], T) =
    var sent: GenericRequest[?, ?] = null
    val backend = SyncBackendStub.whenRequestMatches { r => sent = r; true }.thenRespondAdjust(body, status)
    val response = request.send(backend)
    (sent, response.body)

  private def parts(r: GenericRequest[?, ?]): Seq[(String, String, Option[String])] =
    r.body match
      case m: MultipartBody[?] =>
        m.parts.map { p =>
          val content = p.body match
            case BodyText(s)  => s
            case FileBody(f, _)       => s"file:${f.name}"
            case other                => other.toString
          (p.name, content, p.contentType)
        }
      case other => fail(s"not a multipart body: $other")

  private def tempFile(content: String): File =
    val f = Files.createTempFile("features", ".bin").toFile
    f.deleteOnExit()
    Files.writeString(f.toPath, content)
    f

  /** The stub can only stand in a file for a file body; a real backend streams the bytes into it. */
  private def fileResponse(content: String) = sttp.client4.internal.SttpFile.fromFile(tempFile(content))

  private def unexpectedStatus[T](body: Either[ResponseException[String], T]): (StatusCode, String) =
    body match
      case Left(ResponseException.UnexpectedStatusCode(b, meta)) => (meta.code, b)
      case other                                                 => fail(s"expected an unexpected-status error, got $other")

  private val thing = Thing(
    id = 7L, name = "seven", note = None,
    ratio = Some(0.5), score = Some(1.5f), price = Some(9.99), amount = Some(BigDecimal("12.50")),
    when = Some(OffsetDateTime.parse("2024-01-02T03:04:00Z")), day = Some(LocalDate.of(2024, 1, 2)),
    uuid = Some(UUID.fromString("123e4567-e89b-12d3-a456-426614174000")), link = Some(URI.create("https://example.com/a?b=c")),
    level = Some(Level.`2`), status = Some(Status.`retired`), kind = Some(Thing.Kind.`thing`), `type` = Some("t"),
    labels = Some(Map("env" -> "prod")), refs = Some(Map("a" -> Ref(1L))),
    grid = Some(Seq(Seq(1, 2), Seq(), Seq(3))), extra = Some(Json.obj("k" -> Json.fromInt(1))),
    either = Some(3), measure = Some(2.5), code = Some(9000000000L)
  )

  // ---- servers and authentication -----------------------------------------------------
  test("servers: the default base URL fills in the server variables' defaults") {
    val (r, _) = exchange(api.getThing(7), writeToString(thing))
    assertEquals(r.uri.toString, "http://localhost/v1/things/7")
  }
  test("auth: apiKey in a header, from the top-level security requirement") {
    val (r, _) = exchange(api.withApiKeyAuth("k1").authHeader, status = StatusCode.NoContent)
    assertEquals(r.header("X-API-Key"), Some("k1"))
  }
  test("auth: apiKey in the query, percent-encoded") {
    val (r, _) = exchange(api.withApiKeyAuth("a b&c").authQuery, status = StatusCode.NoContent)
    assertEquals(r.uri.toString, "http://localhost/v1/auth/query?api_key=a%20b%26c")
    assertEquals(r.header("X-API-Key"), None)
  }
  test("auth: apiKey in a cookie") {
    val (r, _) = exchange(api.withApiKeyAuth("k3").authCookie, status = StatusCode.NoContent)
    assertEquals(r.header("Cookie"), Some("session=k3"))
  }
  test("auth: security: [] sends no credentials, even when they are configured") {
    val (r, _) = exchange(api.publicInfo, status = StatusCode.NoContent)
    assertEquals(r.header("X-API-Key"), None)
    assertEquals(r.uri.toString, "http://localhost/v1/public")
  }
  test("auth: security: [{}, ...] makes the key optional: sent when configured, the call allowed without") {
    assertEquals(exchange(api.withApiKeyAuth("k1").optionalAuthThing, status = StatusCode.NoContent)._1.header("X-API-Key"), Some("k1"))
    assertEquals(exchange(FeaturesApi().optionalAuthThing, status = StatusCode.NoContent)._1.header("X-API-Key"), None)
  }
  test("auth: alternative security requirements: either credential is enough") {
    assertEquals(exchange(api.withApiKeyAuth("k1").eitherAuthThing, status = StatusCode.NoContent)._1.header("X-API-Key"), Some("k1"))
    val (bearer, _) = exchange(FeaturesApi().withBearerTokenAuth("t").eitherAuthThing, status = StatusCode.NoContent)
    assertEquals((bearer.header("Authorization"), bearer.header("X-API-Key")), (Some("Bearer t"), None))
    assert(compileErrors("FeaturesApi().eitherAuthThing").nonEmpty)
  }
  test("auth: an operation that needs a key does not compile on a client without one") {
    assert(compileErrors("FeaturesApi().getThing(7)").nonEmpty)
    assert(compileErrors("FeaturesApi().withBearerTokenAuth(\"t\").getThing(7)").nonEmpty)
    assertEquals(compileErrors("FeaturesApi().publicInfo"), "")
  }

  // ---- responses -----------------------------------------------------------------------
  test("response: a JSON body is decoded") {
    val (r, body) = exchange(api.getThing(7), writeToString(thing))
    assertEquals(r.method, Method.GET)
    assertEquals(body, Right(thing))
  }
  test("response: an unknown field is skipped") {
    val (_, body) = exchange(api.getThing(7), """{"id":7,"name":"seven","note":null,"added":{"x":[1]}}""")
    assertEquals(body, Right(Thing(7L, "seven", None)))
  }
  test("response: a missing required field is a deserialization error") {
    val (_, body) = exchange(api.getThing(7), """{"id":7}""")
    body match
      case Left(e: ResponseException.DeserializationException) => assert(e.getMessage.contains("name"), e.getMessage)
      case other                                               => fail(s"expected a deserialization error, got $other")
  }
  test("response: malformed JSON is a deserialization error") {
    val (_, body) = exchange(api.getThing(7), """{"id":""")
    assert(body.left.exists(_.isInstanceOf[ResponseException.DeserializationException]), body)
  }
  test("response: JSON is read from the body's bytes, in the charset the Content-Type gives") {
    import java.nio.charset.StandardCharsets.{ISO_8859_1, UTF_8}
    def respond[T](request: Request[T], body: Array[Byte], contentType: String, status: StatusCode = StatusCode.Ok): T =
      val headers = Seq(sttp.model.Header(sttp.model.HeaderNames.ContentType, contentType))
      request.send(SyncBackendStub.whenAnyRequest.thenRespond(
        sttp.client4.testing.ResponseStub.adjust(body, status, headers))).body
    val json = """{"id":7,"name":"café"}"""
    // UTF-8, said or not, and any other charset decoded as it says, as sttp's asString does
    assertEquals(respond(api.getThing(7), json.getBytes(UTF_8), "application/json").map(_.name), Right("café"))
    assertEquals(respond(api.getThing(7), json.getBytes(UTF_8), "application/json; charset=UTF-8").map(_.name), Right("café"))
    assertEquals(respond(api.getThing(7), json.getBytes(ISO_8859_1), "application/json; charset=ISO-8859-1").map(_.name),
      Right("café"))
    assertEquals(respond(api.getThing(7), json.getBytes(ISO_8859_1), "application/json; charset=\"iso-8859-1\"").map(_.name),
      Right("café"))
    // an error's body is its text, in its charset
    assertEquals(unexpectedStatus(respond(api.getThing(7), json.getBytes(ISO_8859_1), "application/json; charset=ISO-8859-1",
      StatusCode.NotFound)), (StatusCode.NotFound, json))
    // a charset the JVM does not know, or a name no charset can have, is an error, not an exception;
    // the body is shown as UTF-8
    for (charset, error) <- Seq("x-no-such-charset" -> "UnsupportedCharsetException", "bad name!" -> "IllegalCharsetNameException") do
      respond(api.getThing(7), json.getBytes(UTF_8), s"application/json; charset=$charset") match
        case Left(e: ResponseException.DeserializationException) =>
          assertEquals((e.body, e.cause.getClass.getSimpleName), (json, error))
        case other => fail(s"expected a deserialization error for charset $charset, got $other")
    // with an error status, the status is what matters
    assertEquals(unexpectedStatus(respond(api.getThing(7), json.getBytes(UTF_8), "application/json; charset=x-no-such-charset",
      StatusCode.NotFound)), (StatusCode.NotFound, json))
    // an empty or blank body is null for an Option, so None
    assertEquals(respond(api.trackShipment(None, None, None, None, None, None), " \n".getBytes(UTF_8), "application/json"),
      Right(None))
    // an empty body is empty in any charset, even an unknown one; whether other bytes are blank
    // depends on the charset, so with one the JVM does not know they are an error
    val unknownCharset = "application/json; charset=x-no-such-charset"
    assertEquals(respond(api.trackShipment(None, None, None, None, None, None), Array.emptyByteArray, unknownCharset), Right(None))
    respond(api.trackShipment(None, None, None, None, None, None), " ".getBytes(UTF_8), unknownCharset) match
      case Left(e: ResponseException.DeserializationException) =>
        assertEquals((e.body, e.cause.getClass.getSimpleName), (" ", "UnsupportedCharsetException"))
      case other => fail(s"expected a deserialization error for a blank body in an unknown charset, got $other")
    // bytes that are not UTF-8 are an error, with the body's text: they are not replaced unseen
    val malformed = """{"id":7,"name":"caf""".getBytes(UTF_8) ++ Array(0xff.toByte) ++ "\"}".getBytes(UTF_8)
    respond(api.getThing(7), malformed, "application/json") match
      case Left(e: ResponseException.DeserializationException) => assert(e.body.startsWith("""{"id":7,"name":"caf"""), e.body)
      case other                                               => fail(s"expected a deserialization error, got $other")
  }
  test("response: an error status keeps its status and body") {
    val (_, body) = exchange(api.getThing(7), """{"code":404,"message":"no thing"}""", StatusCode.NotFound)
    val (code, b) = unexpectedStatus(body)
    assertEquals(code, StatusCode.NotFound)
    assertEquals(readFromString[Error](b)(using ErrorBody.codec), Error(Some(404), Some("no thing")))
  }
  test("response: 204 with no body is Unit, an error status is an error") {
    assertEquals(exchange(api.deleteThing(7), status = StatusCode.NoContent)._2, Right(()))
    assertEquals(unexpectedStatus(exchange(api.deleteThing(7), "boom", StatusCode.InternalServerError)._2),
      (StatusCode.InternalServerError, "boom"))
  }
  test("response: text/plain is returned as the text, not parsed as JSON") {
    assertEquals(exchange(api.getThingName(7), "seven \"7\"")._2, Right("seven \"7\""))
  }
  test("response: a binary download (contentMediaType) is written to a file") {
    exchange(api.downloadThingFile(7), fileResponse("bytes\u0000here"))._2 match
      case Right(f) => assertEquals(Files.readString(f.toPath), "bytes\u0000here")
      case other    => fail(s"expected a file, got $other")
  }
  test("response: a failed download is an unexpected-status error, not a deserialization one") {
    assertEquals(unexpectedStatus(exchange(api.downloadThingFile(7), "missing", StatusCode.NotFound)._2),
      (StatusCode.NotFound, "missing"))
  }
  test("response: a download creates its file only when a successful response is written") {
    // a real backend: the stub does not write files
    val server = com.sun.net.httpserver.HttpServer.create(java.net.InetSocketAddress("127.0.0.1", 0), 0)
    server.createContext("/", exchange => {
      val found = exchange.getRequestURI.getPath == "/things/7/file"
      val body  = (if found then "bytes" else "missing").getBytes
      exchange.sendResponseHeaders(if found then 200 else 404, body.length)
      exchange.getResponseBody.write(body)
      exchange.close()
    })
    val backend   = DefaultSyncBackend()
    val tmpdir    = System.getProperty("java.io.tmpdir")
    val downloads = Files.createTempDirectory("downloads").toFile
    def saved     = downloads.listFiles.toSeq
    server.start()
    System.setProperty("java.io.tmpdir", downloads.getPath)
    try
      val client = FeaturesApi(s"http://127.0.0.1:${server.getAddress.getPort}").withApiKeyAuth("key")
      val found  = client.downloadThingFile(7)
      assertEquals(saved, Seq.empty) // built, not sent
      assertEquals(unexpectedStatus(client.downloadThingFile(8).send(backend).body), (StatusCode.NotFound, "missing"))
      assertEquals(saved, Seq.empty) // an error status
      val file = found.send(backend).body.fold(throw _, identity)
      assertEquals((saved, Files.readString(file.toPath)), (Seq(file), "bytes"))
    finally
      System.setProperty("java.io.tmpdir", tmpdir)
      backend.close()
      server.stop(0)
      saved.foreach(_.delete())
      downloads.delete()
  }
  test("response: an operation with only a default response decodes it") {
    assertEquals(exchange(api.defaultOnly, """{"id":3}""")._2, Right(Ref(3L)))
  }
  test("response: a success status of another type is an unexpected status, not misread") {
    // 200 is a Thing, 201 a Ref: the method returns a Thing, and a 201 cannot be read as one
    assertEquals(exchange(api.createThing, writeToString(thing))._2, Right(thing))
    assertEquals(unexpectedStatus(exchange(api.createThing, """{"id":1}""", StatusCode.Created)._2),
      (StatusCode.Created, """{"id":1}"""))
    assertEquals(unexpectedStatus(exchange(api.createThing, "nope", StatusCode.BadRequest)._2),
      (StatusCode.BadRequest, "nope"))
  }

  // ---- request bodies ------------------------------------------------------------------
  test("body: JSON, with Content-Type") {
    val (r, _) = exchange(api.putThing(7, thing), status = StatusCode.NoContent)
    assertEquals(r.method, Method.PUT)
    assert(r.header("Content-Type").exists(_.startsWith("application/json")), r.headers)
    r.body match
      case BodyText(s) => assertEquals(readFromString[Thing](s), thing)
      case other               => fail(s"expected a JSON body, got $other")
  }
  test("body: text/plain is sent as the text, not as a JSON string") {
    val (r, _) = exchange(api.renameThing(7, "new \"name\""), status = StatusCode.NoContent)
    assert(r.header("Content-Type").exists(_.startsWith("text/plain")), r.headers)
    r.body match
      case BodyText(s) => assertEquals(s, "new \"name\"")
      case other               => fail(s"expected a text body, got $other")
  }
  test("body: an optional body left out sends no body and no Content-Type") {
    val (none, _) = exchange(api.optionalBody(), status = StatusCode.NoContent)
    assertEquals(none.body, NoBody)
    assertEquals(none.header("Content-Type"), None)
    val (some, _) = exchange(api.optionalBody(Some(Ref(4L))), status = StatusCode.NoContent)
    assertEquals(some.body.asText, """{"id":4}""")
    assert(some.header("Content-Type").exists(_.startsWith("application/json")), some.headers)
  }
  test("body: an optional array or map left out sends no body, an empty one is sent") {
    def sent(request: Request[Either[ResponseException[String], Unit]]) =
      val (r, _) = exchange(request, status = StatusCode.NoContent)
      (r.body match { case BodyText(s) => Some(s); case _ => None }, r.header("Content-Type").map(_.takeWhile(_ != ';')))
    val json = Some("application/json")
    assertEquals(sent(api.optionalArrayBody()), (None, None))
    assertEquals(sent(api.optionalArrayBody(Some(Seq.empty))), (Some("[]"), json))
    assertEquals(sent(api.optionalArrayBody(Some(Seq(Ref(4L))))), (Some("""[{"id":4}]"""), json))
    assertEquals(sent(api.optionalMapBody()), (None, None))
    assertEquals(sent(api.optionalMapBody(Some(Map.empty))), (Some("{}"), json))
    assertEquals(sent(api.optionalMapBody(Some(Map("a" -> "b")))), (Some("""{"a":"b"}"""), json))
  }
  test("body: a file as application/octet-stream (contentMediaType)") {
    val f = tempFile("raw")
    val (r, _) = exchange(api.uploadThingFile(7, f), status = StatusCode.NoContent)
    assertEquals(r.header("Content-Type"), Some("application/octet-stream"))
    r.body match
      case FileBody(sent, _) => assertEquals(sent.toFile, f)
      case other             => fail(s"expected a file body, got $other")
  }
  test("body: content with no schema is raw bytes, in both directions") {
    val f = tempFile("in")
    val (r, body) = exchange(api.echoRaw(f), fileResponse("out"))
    assertEquals(r.header("Content-Type"), Some("application/octet-stream"))
    r.body match
      case FileBody(sent, _) => assertEquals(sent.toFile, f)
      case other             => fail(s"expected a file body, got $other")
    assertEquals(body.map(out => Files.readString(out.toPath)), Right("out"))
  }
  test("multipart: files, plain values, one part per array item, JSON for an object") {
    val (f, a, g, h) = (tempFile("f"), tempFile("a"), tempFile("g"), tempFile("h"))
    val (r, _) = exchange(
      api.upload(f, 3, avatar = Some(a), files = Seq(g, h), ratio = Some(1e10),
        when = Some(OffsetDateTime.parse("2024-01-02T03:04:00Z")), tags = Seq("a b", "c,d"),
        level = Some(Level.`3`), signature = Some("sig".getBytes), meta = Some(Ref(5L))),
      status = StatusCode.NoContent)
    assert(r.header("Content-Type").exists(_.startsWith("multipart/form-data")), r.headers)
    val sent = parts(r).map((n, c, t) => (n, c, t.map(_.takeWhile(_ != ';'))))
    assertEquals(sent, Seq(
      ("file", s"file:${f.getName}", Some("application/octet-stream")),
      ("avatar", s"file:${a.getName}", Some("application/octet-stream")), // contentMediaType: a file part
      ("files", s"file:${g.getName}", Some("application/octet-stream")),
      ("files", s"file:${h.getName}", Some("application/octet-stream")),
      ("count", "3", Some("text/plain")),
      ("ratio", "10000000000", Some("text/plain")),     // plain notation, not 1.0E10
      ("when", "2024-01-02T03:04:00Z", Some("text/plain")), // RFC 3339, seconds kept
      ("tags", "a b", Some("text/plain")),               // a part per item, not percent-encoded
      ("tags", "c,d", Some("text/plain")),
      ("level", "3", Some("text/plain")),                // an enum's wire value
      ("signature", "c2ln", Some("application/octet-stream")), // contentEncoding: bytes, not text
      ("meta", """{"id":5}""", Some("application/json"))
    ))
  }
  test("multipart: an array of objects, maps or arrays is a JSON part per item, a union is a text part") {
    val (r, _) = exchange(
      api.upload(tempFile("f"), 1, refs = Seq(Ref(1L), Ref(2L)), attributes = Seq(Map("a" -> "b")),
        grid = Seq(Seq(1, 2), Seq(3)), code = Some("A1")),
      status = StatusCode.NoContent)
    val sent = parts(r).map((n, c, t) => (n, c, t.map(_.takeWhile(_ != ';'))))
    assertEquals(sent.drop(2), Seq( // after file and count
      ("refs", """{"id":1}""", Some("application/json")),
      ("refs", """{"id":2}""", Some("application/json")),
      ("attributes", """{"a":"b"}""", Some("application/json")),
      ("grid", "[1,2]", Some("application/json")),
      ("grid", "[3]", Some("application/json")),
      ("code", "A1", Some("text/plain")) // not the JSON string "A1" in quotes
    ))
  }
  test("multipart: style and explode lay out a part as a form field, not percent-encoded") {
    val error = Some(Error(code = Some(4), message = Some("a b&c")))
    val (r, _) = exchange(
      api.uploadStyled(joined = Seq("a b", "c"), piped = Seq(1, 2), deep = error, exploded = error, flat = error,
        labels = Map("env" -> "prod"), refs = Seq(Ref(1L), Ref(2L)), json = Some(Ref(3L))),
      status = StatusCode.NoContent)
    val sent = parts(r).map((n, c, t) => (n, c, t.map(_.takeWhile(_ != ';'))))
    assertEquals(sent, Seq(
      ("joined", "a b,c", Some("text/plain")),
      ("piped", "1|2", Some("text/plain")),
      ("deep[code]", "4", Some("text/plain")),
      ("deep[message]", "a b&c", Some("text/plain")),
      ("code", "4", Some("text/plain")), // explode: a part per property
      ("message", "a b&c", Some("text/plain")),
      ("flat", "code,4,message,a b&c", Some("text/plain")),
      ("labels[env]", "prod", Some("text/plain")),
      ("refs", """{"id":1}""", Some("application/json")), // no style has a layout for these
      ("refs", """{"id":2}""", Some("application/json")),
      ("json", """{"id":3}""", Some("application/json"))
    ))
  }
  test("multipart: unset optional values and empty arrays send no part") {
    val (r, _) = exchange(api.upload(tempFile("f"), 1), status = StatusCode.NoContent)
    assertEquals(parts(r).map(_._1), Seq("file", "count"))
  }
  test("form: urlencoded fields, an array repeated, plain numbers and RFC 3339 dates") {
    val (r, _) = exchange(
      api.submitForm("a b&c", ids = Seq(1, 2), ratio = Some(1e-7), when = Some(OffsetDateTime.parse("2024-01-02T03:04:00Z"))),
      status = StatusCode.NoContent)
    assert(r.header("Content-Type").exists(_.startsWith("application/x-www-form-urlencoded")), r.headers)
    r.body match
      case BodyText(s) =>
        // explode=true, the default for a field without an Encoding entry: an array repeats its name
        assertEquals(s, "name=a%20b%26c&ids=1&ids=2&ratio=0.0000001&when=2024-01-02T03%3A04%3A00Z")
      case other => fail(s"expected a form body, got $other")
  }

  test("form: the delimiter of a joined array is not encoded, one in an item is") {
    assertEquals(api.payByForm("x", Some(Seq("a,b", "c"))).body.asText, "by=x&tags=a%2Cb,c")
  }

  // ---- a single value as a whole body or response -----------------------------------------
  private def echoed[T](json: String)(request: T => Request[Either[ResponseException[String], T]])(value: T): Unit =
    val (sent, body) = exchange(request(value), json)
    assertEquals(sent.body.asText, json)
    body match
      // arrays of bytes are equal by their items
      case Right(read: Array[Byte]) => assertEquals(read.toSeq, value.asInstanceOf[Array[Byte]].toSeq)
      case other                    => assertEquals(other, Right(value))

  test("body and response: a bare UUID, date-time, bytes or decimal") {
    echoed("\"123e4567-e89b-12d3-a456-426614174000\"")(api.bareUuid)(UUID.fromString("123e4567-e89b-12d3-a456-426614174000"))
    echoed("\"2024-01-02T03:04:00Z\"")(api.bareDateTime)(OffsetDateTime.parse("2024-01-02T03:04:00Z")) // the seconds are kept
    echoed("\"AQI=\"")(api.bareBytes)(Array[Byte](1, 2))
    echoed("\"1.10\"")(api.bareDecimal)(BigDecimal("1.10"))
  }
  test("body and response: arrays of decimals in strings, of inline enums and of unions") {
    echoed("""["1.10","2"]""")(api.bareDecimalStrings)(Seq(BigDecimal("1.10"), BigDecimal(2)))
    // an inline enum is a type of what is sent; what is read has no model to declare it in
    import org.openapitools.client.api.BareEnumsEnums.RequestBody
    val (sent, body) = exchange(api.bareEnums(Seq(RequestBody.`up`, RequestBody.`down`)), """["up"]""")
    assertEquals(sent.body.asText, """["up","down"]""")
    assertEquals(body, Right(Seq("up")))
    echoed("""["a",1]""")(api.bareCodes)(Seq("a", 1))
  }
  test("models: inline enums and decimals in strings, in maps and arrays at any depth") {
    given JsonValueCodec[Containers] = org.openapitools.client.core.JsonSupport.deriveJsonCodec
    val json = """{"sizes":{"a":"large"},"grid":[["x","o"],[]],"marks":[2],"prices":{"eur":["1.10","2.00"]}}"""
    val read = readFromString[Containers](json)
    assertEquals(read.sizes, Some(Map("a" -> Containers.Sizes.`large`)))
    assertEquals(read.grid, Some(Seq(Seq(Containers.Grid.`x`, Containers.Grid.`o`), Seq())))
    assertEquals(read.marks, Some(Set(Containers.Marks.`2`)))
    assertEquals(read.prices, Some(Map("eur" -> Seq(BigDecimal("1.10"), BigDecimal("2.00")))))
    assertEquals(writeToString(read), json)
  }
  test("models: an inline enum named like its model is the model's Mode.Mode") {
    given JsonValueCodec[Mode] = org.openapitools.client.core.JsonSupport.deriveJsonCodec
    assertEquals(readFromString[Mode]("""{"mode":"off"}"""), Mode(Mode.Mode.`off`))
    assertEquals(writeToString(Mode(Mode.Mode.`on`)), """{"mode":"on"}""")
  }

  // ---- paths ---------------------------------------------------------------------------
  test("paths: an operation from components/pathItems is generated") {
    val (r, _) = exchange(api.sharedPathItem, status = StatusCode.NoContent)
    assertEquals((r.method, r.uri.toString), (Method.GET, "http://localhost/v1/shared"))
  }

  // ---- enums ---------------------------------------------------------------------------
  test("numeric enum: sent as its number, in a parameter and in JSON") {
    val (r, _) = exchange(api.levels(Level.`1`, Seq(Level.`2`, Level.`3`)), status = StatusCode.NoContent)
    assertEquals(r.uri.toString, "http://localhost/v1/levels?level=1&others=2&others=3")
    assert(writeToString(thing.copy(level = Some(Level.`3`))).contains("\"level\":3"))
  }
  test("enum: an unknown number or string is rejected") {
    for json <- Seq("""{"id":7,"name":"x","note":null,"level":9}""", """{"id":7,"name":"x","note":null,"status":"lost"}""") do
      val (_, body) = exchange(api.getThing(7), json)
      assert(body.left.exists(_.isInstanceOf[ResponseException.DeserializationException]), body)
  }
  test("const: an enum of its one value") {
    assert(writeToString(thing).contains("\"kind\":\"thing\""))
    intercept[JsonReaderException](readFromString[Thing]("""{"id":1,"name":"a","note":null,"kind":"other"}"""))
  }

  // ---- model JSON ------------------------------------------------------------------------
  test("model: a required nullable field is written as null, unset optional fields are left out") {
    assertEquals(writeToString(Thing(1L, "a", None)), """{"id":1,"name":"a","note":null}""")
    assertEquals(writeToString(Thing(1L, "a", Some("n"))), """{"id":1,"name":"a","note":"n"}""")
  }
  test("model: every field type round-trips with its JSON form") {
    val json = writeToString(thing)
    for expected <- Seq(
        "\"amount\":\"12.50\"",            // format: decimal is a string, so no precision is lost
        "\"labels\":{\"env\":\"prod\"}", "\"refs\":{\"a\":{\"id\":1}}", "\"grid\":[[1,2],[],[3]]",
        "\"extra\":{\"k\":1}", "\"link\":\"https://example.com/a?b=c\"",
        "\"when\":\"2024-01-02T03:04:00Z\"", "\"day\":\"2024-01-02\"", "\"status\":\"retired\"",
        "\"type\":\"t\"",                  // a Scala keyword keeps its JSON name
        "\"either\":3", "\"measure\":2.5", "\"code\":9000000000")
    do assert(json.contains(expected), s"$expected in $json")
    assertEquals(readFromString[Thing](json), thing)
  }
  test("union: type [string, integer] is String | Int, told apart by the JSON") {
    def either(json: String) = readFromString[Thing](s"""{"id":1,"name":"a","note":null,"either":$json}""").either
    assertEquals(either("\"x\""), Some("x"))
    assertEquals(either("2"), Some(2))
    // a String | Int holds neither a fraction nor a boolean
    intercept[JsonReaderException](either("2.5"))
    intercept[JsonReaderException](either("true"))
    assertEquals(writeToString(Thing(1L, "a", None, either = Some("x"))), """{"id":1,"name":"a","note":null,"either":"x"}""")
  }
  test("union: a number is read as the first member it fits, a oneOf is a union too") {
    def thingOf(field: String) = readFromString[Thing](s"""{"id":1,"name":"a","note":null,$field}""")
    // Int | Double: a whole number is an Int, a fraction a Double
    assertEquals(thingOf("\"measure\":3").measure, Some(3))
    assert(thingOf("\"measure\":3").measure.exists(_.isInstanceOf[Int]))
    assertEquals(thingOf("\"measure\":3.5").measure, Some(3.5))
    // oneOf [string, int64]: String | Long
    assertEquals(thingOf("\"code\":9000000000").code, Some(9000000000L))
    assertEquals(thingOf("\"code\":\"A1\"").code, Some("A1"))
  }
  test("union: as a parameter each member is sent as its type is; as a body and a response, as JSON") {
    val (r, body) = exchange(api.putCode("A 1", 9000000000L, alt = Some(2)), "\"B2\"")
    assertEquals(r.uri.toString, "http://localhost/v1/codes/A%201?alt=2")
    assertEquals(r.body.asText, "9000000000")
    assertEquals(body, Right("B2"))
    val (n, number) = exchange(api.putCode(7L, "x", alt = Some("y z")), "8")
    assertEquals(n.uri.toString, "http://localhost/v1/codes/7?alt=y%20z")
    assertEquals(n.body.asText, "\"x\"")
    assertEquals(number, Right(8L))
  }
  test("union: a string format is its Scala type, read and written as alone") {
    def thingOf(field: String) = readFromString[Thing](s"""{"id":1,"name":"a","note":null,$field}""")
    val at = OffsetDateTime.parse("2024-01-02T03:04:00Z")
    assertEquals(thingOf("\"stamp\":\"2024-01-02T03:04:00Z\"").stamp, Some(at))
    assertEquals(thingOf("\"stamp\":5").stamp, Some(5))
    intercept[JsonReaderException](thingOf("\"stamp\":\"soon\""))
    assertEquals(writeToString(Thing(1L, "a", None, stamp = Some(at))), """{"id":1,"name":"a","note":null,"stamp":"2024-01-02T03:04:00Z"}""")
    // a uri and a decimal: URI | Boolean, BigDecimal | String
    assertEquals(thingOf("\"href\":\"http://a/b\"").href, Some(URI("http://a/b")))
    assertEquals(thingOf("\"href\":false").href, Some(false))
    assertEquals(thingOf("\"quote\":12.50").quote, Some(BigDecimal("12.50")))
    assertEquals(thingOf("\"quote\":\"n/a\"").quote, Some("n/a"))
  }
  test("union: a value is the narrowest member that reads it, a string the last resort") {
    def moment(json: String) = readFromString[Thing](s"""{"id":1,"name":"a","note":null,"moment":$json}""").moment
    val id = UUID.fromString("3fa85f64-5717-4562-b3fc-2c963f66afa6")
    assertEquals(moment("\"3fa85f64-5717-4562-b3fc-2c963f66afa6\""), Some(id))
    assertEquals(moment("\"2024-01-02\""), Some(LocalDate.of(2024, 1, 2)))
    assertEquals(moment("\"active\""), Some(Status.active))
    assertEquals(moment("\"someone@example.com\""), Some("someone@example.com"))
    intercept[JsonReaderException](moment("1"))
    for value <- Seq[String | Status | LocalDate | UUID](id, LocalDate.of(2024, 1, 2), Status.retired, "x") do
      assertEquals(readFromString[Thing](writeToString(Thing(1L, "a", None, moment = Some(value)))).moment, Some(value))
  }
  test("union: of one Scala type is that type; of bytes and a number, any JSON value") {
    // Label: oneOf [email, string], both String
    assertEquals(readFromString[Thing]("""{"id":1,"name":"a","note":null,"label":"x"}""").label, Some("x"))
    // base64 text and a string look the same: no union of them
    def encoded(json: String) = readFromString[Thing](s"""{"id":1,"name":"a","note":null,"encoded":$json}""").encoded
    assertEquals(encoded("\"c2ln\""), Some(Json.fromString("c2ln")))
    assertEquals(encoded("5"), Some(Json.fromInt(5)))
  }
  test("union: with an enum and formats, as a parameter, sent as its member is") {
    def uriOf(moment: String | Status | LocalDate | UUID) =
      exchange(api.putCode(1L, 1L, moment = Some(moment)), "1")._1.uri.toString
    assertEquals(uriOf(Status.active), "http://localhost/v1/codes/1?moment=active")
    assertEquals(uriOf(LocalDate.of(2024, 1, 2)), "http://localhost/v1/codes/1?moment=2024-01-02")
    assertEquals(uriOf(UUID.fromString("3fa85f64-5717-4562-b3fc-2c963f66afa6")),
      "http://localhost/v1/codes/1?moment=3fa85f64-5717-4562-b3fc-2c963f66afa6")
  }
  test("model: type null reads null, and an unset field is left out") {
    assertEquals(readFromString[Thing]("""{"id":1,"name":"a","note":null,"nothing":null}""").nothing, None)
    assert(!writeToString(Thing(1L, "a", None)).contains("nothing"))
  }
  test("model: a required field that is missing or null is rejected") {
    intercept[JsonReaderException](readFromString[Thing]("""{"name":"a","note":null}"""))
    intercept[JsonReaderException](readFromString[Thing]("""{"id":null,"name":"a","note":null}"""))
  }
  test("model: a required nullable field is read as None whether it is null or missing") {
    // jsoniter never requires an Option field; reading leniently keeps a response that leaves
    // the field out usable, and None is what both mean
    assertEquals(readFromString[Thing]("""{"id":1,"name":"a","note":null}"""), Thing(1L, "a", None))
    assertEquals(readFromString[Thing]("""{"id":1,"name":"a"}"""), Thing(1L, "a", None))
  }
  test("model: bytes (contentEncoding: base64 and format: byte) are base64 strings") {
    val (r, body) = exchange(api.echoBlob(Blob(Some("hi".getBytes), Some(Array[Byte](0, -1)))), """{"data":"aGk=","legacy":"AP8="}""")
    assertEquals(r.body.asText, """{"data":"aGk=","legacy":"AP8="}""")
    val blob = body.toOption.get
    assertEquals(blob.data.map(_.toSeq), Some("hi".getBytes.toSeq))
    assertEquals(blob.legacy.map(_.toSeq), Some(Seq[Byte](0, -1)))
  }

  // ---- allOf ------------------------------------------------------------------------------
  // fields only, so JsonSupport has no codec of them: derived as it derives the others
  private given JsonValueCodec[Address]         = org.openapitools.client.core.JsonSupport.deriveJsonCodec
  private given JsonValueCodec[ShippingAddress] = org.openapitools.client.core.JsonSupport.deriveJsonCodec
  private val home     = Address("1 Main St", Some("Springfield"))
  private val shipment = Shipment(
    to = ShippingAddress("2 Elm St", "Shelbyville", Some("back door")),
    from = home,
    returnTo = None)

  test("allOf: a model with the fields of every part, flat in the JSON") {
    val json = """{"street":"2 Elm St","city":"Shelbyville","instructions":"back door"}"""
    assertEquals(writeToString(shipment.to), json)
    assertEquals(readFromString[ShippingAddress](json), shipment.to)
  }
  test("allOf: a part with only `required` makes the field of another part required") {
    // Address leaves city optional; ShippingAddress requires it
    assertEquals(readFromString[Address]("""{"street":"x"}"""), Address("x"))
    val e = intercept[JsonReaderException](readFromString[ShippingAddress]("""{"street":"x"}"""))
    assert(e.getMessage.contains("city"), e.getMessage)
  }
  test("allOf: one reference with a description is that model; a required nullable one is written as null") {
    val (r, body) = exchange(api.ship(shipment), writeToString(shipment.copy(returnTo = Some(home))))
    assertEquals(r.body.asText,
      """{"to":{"street":"2 Elm St","city":"Shelbyville","instructions":"back door"},""" +
        """"from":{"street":"1 Main St","city":"Springfield"},"returnTo":null}""")
    assertEquals(body, Right(shipment.copy(returnTo = Some(home))))
    assertEquals(readFromString[Shipment]("""{"to":{"street":"a","city":"b"},"from":{"street":"c"},"returnTo":null}""").returnTo, None)
  }

  // ---- null (OpenAPI 3.1: type [T, "null"], or oneOf T and {type: "null"}) ------------------
  test("null: a required parameter that may be null is an Option; None is undefined (RFC 6570), so sent as nothing, or as null if its content is JSON") {
    val (r, _) = exchange(api.trackShipment(None, None, None, None, None, None), "null")
    // an undefined path value expands to nothing; JSON content says null
    assertEquals(r.uri.toString, "http://localhost/v1/shipments//track?near=null")
    assertEquals(r.header("X-Region"), None)
    assertEquals(r.header("Cookie"), None)
  }
  test("null: the same parameters with values are sent as any other") {
    val (r, _) = exchange(api.trackShipment(Some("ups"), Some(LocalDate.of(2024, 1, 2)), Some(Seq(1, 2)), Some("eu"), Some("s1"), Some(home)), "null")
    assertEquals(r.uri.toString,
      "http://localhost/v1/shipments/ups/track?since=2024-01-02&codes=1&codes=2&near=%7B%22street%22%3A%221%20Main%20St%22%2C%22city%22%3A%22Springfield%22%7D")
    assertEquals(r.header("X-Region"), Some("eu"))
    assertEquals(r.header("Cookie"), Some("session=s1"))
  }
  test("null: a response that may be null is an Option, null is None") {
    assertEquals(exchange(api.trackShipment(None, None, None, None, None, None), "null")._2, Right(None))
    assertEquals(exchange(api.trackShipment(None, None, None, None, None, None), writeToString(shipment))._2, Right(Some(shipment)))
    assertEquals(exchange(api.saveDraft(None), "null")._2, Right(None))
    assertEquals(exchange(api.saveDraft(None), "[]")._2, Right(Some(Seq())))
  }
  test("null: a required JSON body that may be null sends None as null, with its Content-Type") {
    val (cleared, _) = exchange(api.saveDraft(None), "null")
    assertEquals(cleared.body.asText, "null")
    assert(cleared.header("Content-Type").exists(_.startsWith("application/json")), cleared.headers)
    val (saved, _) = exchange(api.saveDraft(Some(shipment)), "null")
    assertEquals(readFromString[Shipment](saved.body.asText), shipment)
    // written as bytes, as any other JSON body, not as a String the backend encodes again
    assert(cleared.body.isInstanceOf[sttp.client4.ByteArrayBody], cleared.body)
    assert(saved.body.isInstanceOf[sttp.client4.ByteArrayBody], saved.body)
  }
  test("null: a form field that is None is left out; a multipart JSON part says null, a text part is left out") {
    assertEquals(exchange(api.printLabel(None, None))._1.body.asText, "")
    assertEquals(exchange(api.printLabel(Some("pdf"), Some(2)))._1.body.asText, "format=pdf&copies=2")
    assertEquals(parts(exchange(api.uploadLabel(None, None, None, None, None))._1), Seq(("to", "null", Some("application/json"))))
    // a file has no null either: a None leaves its part out. Each file part has the Content-Type
    // its Encoding Object gives
    val (scan, page) = (tempFile("scan"), tempFile("page"))
    assertEquals(parts(exchange(api.uploadLabel(None, None, None, Some(scan), Some(Seq(page, page))))._1), Seq(
      ("to", "null", Some("application/json")),
      ("scan", s"file:${scan.getName}", Some("application/pdf")),
      ("pages", s"file:${page.getName}", Some("image/png")),
      ("pages", s"file:${page.getName}", Some("image/png"))))
    // a string with a contentEncoding is application/octet-stream (OAS 3.1.1 4.8.15.1.1)
    assertEquals(parts(exchange(api.uploadLabel(None, None, None, None, None, Some("hi".getBytes)))._1).last,
      ("stamp", "aGk=", Some("application/octet-stream")))
    assertEquals(parts(exchange(api.uploadLabel(Some("fragile"), Some(home), Some(Seq(home)), None, None))._1), Seq(
      ("note", "fragile", Some("text/plain; charset=utf-8")),
      ("to", """{"street":"1 Main St","city":"Springfield"}""", Some("application/json")),
      ("extras", """{"street":"1 Main St","city":"Springfield"}""", Some("application/json"))))
  }

/** Error is only an error body, so JsonSupport, which has body and response types, has no codec for it. */
object ErrorBody:
  import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker
  val codec: JsonValueCodec[Error] = JsonCodecMaker.make
