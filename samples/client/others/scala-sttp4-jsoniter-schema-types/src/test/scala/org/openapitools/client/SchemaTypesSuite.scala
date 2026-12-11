package org.openapitools.client

import java.net.{URI, URLDecoder}
import java.time.{LocalDate, OffsetDateTime}
import java.util.UUID
import scala.compiletime.summonFrom
import scala.compiletime.testing.{Error, typeCheckErrors}
import com.github.plokhotnyuk.jsoniter_scala.circe.JsoniterScalaCodec.*
import com.github.plokhotnyuk.jsoniter_scala.core.*
import io.circe.Json
import sttp.client4.*
import sttp.client4.testing.SyncBackendStub
import org.openapitools.client.api.*
import org.openapitools.client.core.*
import org.openapitools.client.core.JsonSupport.{*, given}
import org.openapitools.client.model.*

/** Every type of schema, in every place it can be (schema-types.yaml). A type has one operation
  * with a parameter for each location, style and explode that OpenAPI defines for it, one where
  * they are all optional, and one for each other body; the models have a field of each type.
  * What is sent is compared with the OpenAPI style rules, which `Expected` writes out on its
  * own, from the value as JSON. Combinations without a format must not compile.
  */
class SchemaTypesSuite extends munit.FunSuite:

  private val base = "http://h"
  private val types1 = Types1Api(base)
  private val types2 = Types2Api(base)
  private val types3 = Types3Api(base)
  private val types4 = Types4Api(base)
  /** What the styles make of a value. */
  private enum Shape:
    case Single, Array, Object
    /** Arrays and objects in each other, for which OpenAPI defines no format. */
    case Nested
    /** Any JSON, which is only sent as JSON here. */
    case Any
  import Shape.*

  /** OAS 3.1.1 §4.8.12.4 "Style Values" and RFC 6570, for a value of one level. */
  private final class Expected(value: Json, shape: Shape):
    private def text(v: Json): String = v.asString.getOrElse(v.noSpaces)
    /** A null is undefined in RFC 6570 (§2.3): it is left out, where an empty string is not. */
    private def items: Seq[String] = value.asArray.get.filterNot(_.isNull).map(text)
    private def fields: Seq[(String, String)] = value.asObject.get.toList.collect { case (k, v) if !v.isNull => k -> text(v) }
    private def flat: Seq[String] = fields.flatMap((k, v) => Seq(k, v))

    private def encoded(s: String): String =
      s.getBytes("UTF-8").map(b => if b.toChar.toString.matches("[A-Za-z0-9._~-]") then b.toChar.toString else f"%%${b & 0xff}%02X").mkString

    /** Query parameters and fields of an urlencoded form. */
    def form(name: String, explode: Boolean): String = shape match
      case Single             => s"$name=${encoded(text(value))}"
      case Array if explode   => items.map(i => s"$name=${encoded(i)}").mkString("&")
      case Object if explode  => fields.map((k, v) => s"${encoded(k)}=${encoded(v)}").mkString("&")
      case _                 => delimited(name, ",")

    def delimited(name: String, delimiter: String): String =
      s"$name=${(if shape == Array then items else flat).map(encoded).mkString(delimiter)}"

    def deepObject(name: String): String = fields.map((k, v) => s"$name%5B${encoded(k)}%5D=${encoded(v)}").mkString("&")

    def all(prefix: String): Seq[String] =
      def single = Seq(form(prefix + "Form", explode = true), form(prefix + "FormJoined", explode = false))
      def joined = Seq(delimited(prefix + "Space", "%20"), delimited(prefix + "Pipe", "%7C"))
      shape match
        case Single => single
        case Array  => single ++ joined
        case _      => single ++ joined :+ deepObject(prefix + "Deep")

    private def list(encode: String => String, explode: Boolean, delimiter: String): String = shape match
      case Single            => encode(text(value))
      case Array             => items.map(encode).mkString(delimiter)
      case _ if explode      => fields.map((k, v) => s"${encode(k)}=${encode(v)}").mkString(delimiter)
      case _                 => flat.map(encode).mkString(delimiter)

    private def matrix(name: String, explode: Boolean): String = shape match
      case Array if explode  => items.map(i => s";$name=${encoded(i)}").mkString
      case Object if explode => fields.map((k, v) => s";${encoded(k)}=${encoded(v)}").mkString
      case _                 => s";$name=" + list(encoded, explode = false, ",")

    def paths: Seq[String] = Seq(
      list(encoded, explode = false, ","), list(encoded, explode = true, ","),
      "." + list(encoded, explode = false, ","), "." + list(encoded, explode = true, "."),
      matrix("pMatrix", explode = false), matrix("pMatrixExploded", explode = true))

    /** Headers are not percent-encoded. */
    def header(explode: Boolean): String = list(identity, explode, ",")
    def cookies: Seq[String] = Seq(form("cJoined", explode = false), form("cExploded", explode = true)).map(_.replace("&", "; "))

    /** The parts of a multipart body: one for each item of an array, and an object is JSON. A null
      * next to JSON items is JSON too; a text part has no null, so it is left out.
      */
    def parts: Seq[(String, Boolean)] =
      def isJson(v: Json) = v.isObject || v.isArray
      val values = value.asArray.getOrElse(Seq(value))
      val hasJson = values.exists(isJson)
      values.filter(v => hasJson || !v.isNull).map(v => if isJson(v) || v.isNull then (v.noSpaces, true) else (text(v), false))

    def plain: String = text(value)

  private def json(s: String): Json = readFromString[Json](s)

  /** JsonSupport's codec, or a derived one for a type that no body or response has. */
  private inline def codecOf[T]: JsonValueCodec[T] = summonFrom {
    case codec: JsonValueCodec[T] => codec
    case _                        => JsonSupport.deriveJsonCodec[T]
  }
  private inline def read[T](s: String): T = readFromString[T](s)(using codecOf[T])

  private def body(request: Request[?]): String = request.body match
    case StringBody(s, _, _) => s
    case other               => fail(s"not a string body: $other")

  private def assertJson(sent: String, expected: String)(using munit.Location): Unit = assertEquals(json(sent), json(expected))

  /** What is read from a response, as JSON: values such as arrays of bytes have no equality. */
  private def assertRead(request: Request[?], response: String, expected: String, codec: JsonValueCodec[?]): Unit =
    request.asInstanceOf[Request[Either[ResponseException[String], Any]]]
      .send(SyncBackendStub.whenAnyRequest.thenRespondAdjust(response)).body match
      case Right(value) =>
        // the response of an inline enum is a String
        val written = value match
          case s: String                                      => Json.fromString(s).noSpaces
          case texts: Seq[?] if texts.forall(_.isInstanceOf[String]) => Json.fromValues(texts.map(t => Json.fromString(t.toString))).noSpaces
          case other                                          => writeToString(other)(using codec.asInstanceOf[JsonValueCodec[Any]])
        assertJson(written, expected)
      case Left(error) => fail(s"not read: $error")

  /** The types that have the text null as a value: strings, a relative URI and the base64 of three
    * bytes. The response of an inline enum or a const is a String. No other type has it.
    */
  private val nullIsAValue = Set("string", "uri", "byte", "base64", "email", "password", "enumInline", "const", "alias",
    "nullable", "typeArray", "primitives", "stringOrArray", "stringOrObject")

  private type Send[T] = (T, String) => Request[?]

  private def schemaType[T](name: String, value: String, shape: Shape, codec: JsonValueCodec[T])(
      everywhere: Send[T], optional: Send[T], unset: Request[?],
      form: Send[T] | Null, part: Send[T] | Null, text: Send[T] | Null): Unit =
    def typed    = readFromString[T](value)(using codec)
    val expected = Expected(json(value), shape)
    val styled   = shape != Nested && shape != Any

    def checkParameters(request: Request[?], path: Boolean): Unit =
      val (url, query) = request.uri.toString.span(_ != '?')
      if path then
        val segments = url.stripPrefix(s"$base/types/$name/").split('/').toSeq
        if styled then assertEquals(segments.init, expected.paths)
        assertJson(URLDecoder.decode(segments.last, "UTF-8"), value)
      val parameters = query.drop(1).split("&(?=jsonQuery=)")
      if styled then assertEquals(parameters.head, expected.all("q").mkString("&"))
      assertJson(URLDecoder.decode(parameters.last.stripPrefix("jsonQuery="), "UTF-8"), value)
      if styled then
        assertEquals(request.header("hJoined"), Some(expected.header(explode = false)))
        assertEquals(request.header("hExploded"), Some(expected.header(explode = true)))
      assertJson(request.header("jsonHeader").get, value)
      val cookies = request.headers.filter(_.name == "Cookie").map(_.value).mkString("; ").split("(^|; )(?=jsonCookie=)")
      if styled then assertEquals(cookies.head.stripSuffix("; "), expected.cookies.mkString("; "))
      assertJson(URLDecoder.decode(cookies.last.stripPrefix("; ").stripPrefix("jsonCookie="), "UTF-8"), value)

    test(s"$name: as a parameter in every place and style, a body and a response") {
      val request = everywhere(typed, value)
      checkParameters(request, path = true)
      assertJson(body(request), value)
      assertRead(request, value, value, codec)
    }
    test(s"$name: optional") {
      val request = optional(typed, value)
      checkParameters(request, path = false)
      assertJson(body(request), value)
      assertEquals(unset.uri.toString, s"$base/types/$name/optional")
      assertEquals(unset.body, NoBody)
      assertEquals(unset.headers.map(_.name).filterNot(Set("Accept-Encoding")), Nil)
    }
    if form != null then
      test(s"$name: a field of a form, in every style") {
        assertEquals(body(form(typed, value)), expected.all("f").mkString("&"))
      }
    if part != null then
      test(s"$name: a multipart field") {
        part(typed, value).body match
          case m: MultipartBody[?] =>
            val sent = m.parts.map(p => (p.body.asInstanceOf[StringBody].s, p.contentType.exists(_.startsWith("application/json"))))
            assertEquals(sent.map(_._2), expected.parts.map(_._2))
            sent.zip(expected.parts).foreach { case ((s, isJson), (e, _)) => if isJson then assertJson(s, e) else assertEquals(s, e) }
          case other => fail(s"not a multipart body: $other")
      }
    if text != null then
      test(s"$name: text/plain, sent and read") {
        val request = text(typed, value)
        assertEquals(body(request), expected.plain)
        assertRead(request, expected.plain, value, codec)
      }
      test(s"$name: text/plain that says null, ${if nullIsAValue(name) then "a text as any other" else "an error"}") {
        val request = text(typed, value)
        if nullIsAValue(name) then assertRead(request, "null", "\"null\"", codec)
        else
          request.asInstanceOf[Request[Either[ResponseException[String], Any]]]
            .send(SyncBackendStub.whenAnyRequest.thenRespondAdjust("null")).body match
            case Left(_: ResponseException.DeserializationException) => ()
            case other                                               => fail(s"not a deserialization error: $other")
      }

  /** Reads and writes a model with one of its fields, or with all if they are required. */
  private inline def inModel[T](place: String, required: Boolean)(fields: (String, String)*): Unit =
    val codec = JsonSupport.deriveJsonCodec[T]
    def check(value: String): Unit = assertJson(writeToString(readFromString[T](value)(using codec))(using codec), value)
    if required then test(s"every type: $place")(check(fields.map((k, v) => s""""$k":$v""").mkString("{", ",", "}")))
    else
      fields.foreach((k, v) => test(s"$k: $place")(check(s"""{"$k":$v}""")))
      test(s"every type: $place, left out")(check("{}"))

  /** None of these compiles, and it is the macro that says so. */
  private inline def rejected(name: String)(inline errors: Seq[List[Error]]): Unit =
    val messages = errors.map(_.map(_.message).mkString)
    test(s"$name: what its styles cannot carry does not compile") {
      messages.foreach(m => assert(m.startsWith("Cannot serialize"), s"compiled, or failed otherwise: $m"))
    }

  // ---- in a request ------------------------------------------------------------------------

  schemaType[String]("string", """"Café & Bar, 1/2"""", Shape.Single, codecOf[String])(
    everywhere = (v, json) => types1.stringEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types1.stringOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types1.stringOptional(),
    form = (v, json) => types1.stringForm(v, v),
    part = (v, json) => types1.stringPart(v),
    text = (v, json) => types1.stringText(v))

  schemaType[OffsetDateTime]("dateTime", """"2024-01-02T03:04:05Z"""", Shape.Single, codecOf[OffsetDateTime])(
    everywhere = (v, json) => types1.dateTimeEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types1.dateTimeOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types1.dateTimeOptional(),
    form = (v, json) => types1.dateTimeForm(v, v),
    part = (v, json) => types1.dateTimePart(v),
    text = (v, json) => types1.dateTimeText(v))

  schemaType[LocalDate]("date", """"2024-01-02"""", Shape.Single, codecOf[LocalDate])(
    everywhere = (v, json) => types1.dateEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types1.dateOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types1.dateOptional(),
    form = (v, json) => types1.dateForm(v, v),
    part = (v, json) => types1.datePart(v),
    text = (v, json) => types1.dateText(v))

  schemaType[UUID]("uuid", """"123e4567-e89b-12d3-a456-426614174000"""", Shape.Single, codecOf[UUID])(
    everywhere = (v, json) => types1.uuidEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types1.uuidOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types1.uuidOptional(),
    form = (v, json) => types1.uuidForm(v, v),
    part = (v, json) => types1.uuidPart(v),
    text = (v, json) => types1.uuidText(v))

  schemaType[URI]("uri", """"https://e.com/a?b=c"""", Shape.Single, codecOf[URI])(
    everywhere = (v, json) => types1.uriEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types1.uriOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types1.uriOptional(),
    form = (v, json) => types1.uriForm(v, v),
    part = (v, json) => types1.uriPart(v),
    text = (v, json) => types1.uriText(v))

  schemaType[Array[Byte]]("byte", """"AQI="""", Shape.Single, codecOf[Array[Byte]])(
    everywhere = (v, json) => types1.byteEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types1.byteOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types1.byteOptional(),
    form = (v, json) => types1.byteForm(v, v),
    part = (v, json) => types1.bytePart(v),
    text = (v, json) => types1.byteText(v))

  schemaType[Array[Byte]]("base64", """"AQID"""", Shape.Single, codecOf[Array[Byte]])(
    everywhere = (v, json) => types1.base64Everywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types1.base64Optional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types1.base64Optional(),
    form = (v, json) => types1.base64Form(read[String](json), read[String](json)),
    part = (v, json) => types1.base64Part(read[String](json)),
    text = (v, json) => types1.base64Text(v))

  schemaType[String]("email", """"a@b.c"""", Shape.Single, codecOf[String])(
    everywhere = (v, json) => types1.emailEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types1.emailOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types1.emailOptional(),
    form = (v, json) => types1.emailForm(v, v),
    part = (v, json) => types1.emailPart(v),
    text = (v, json) => types1.emailText(v))

  schemaType[String]("password", """"pass word"""", Shape.Single, codecOf[String])(
    everywhere = (v, json) => types1.passwordEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types1.passwordOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types1.passwordOptional(),
    form = (v, json) => types1.passwordForm(v, v),
    part = (v, json) => types1.passwordPart(v),
    text = (v, json) => types1.passwordText(v))

  schemaType[BigDecimal]("decimalText", """"1.10"""", Shape.Single, JsonSupport.deriveStringNumbersCodec[BigDecimal])(
    everywhere = (v, json) => types1.decimalTextEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types1.decimalTextOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types1.decimalTextOptional(),
    form = (v, json) => types1.decimalTextForm(v, v),
    part = (v, json) => types1.decimalTextPart(v),
    text = (v, json) => types1.decimalTextText(v))

  schemaType[Int]("integer", """5""", Shape.Single, codecOf[Int])(
    everywhere = (v, json) => types1.integerEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types1.integerOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types1.integerOptional(),
    form = (v, json) => types1.integerForm(v, v),
    part = (v, json) => types1.integerPart(v),
    text = (v, json) => types1.integerText(v))

  schemaType[Int]("int32", """5""", Shape.Single, codecOf[Int])(
    everywhere = (v, json) => types1.int32Everywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types1.int32Optional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types1.int32Optional(),
    form = (v, json) => types1.int32Form(v, v),
    part = (v, json) => types1.int32Part(v),
    text = (v, json) => types1.int32Text(v))

  schemaType[Long]("int64", """9000000000""", Shape.Single, codecOf[Long])(
    everywhere = (v, json) => types1.int64Everywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types1.int64Optional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types1.int64Optional(),
    form = (v, json) => types1.int64Form(v, v),
    part = (v, json) => types1.int64Part(v),
    text = (v, json) => types1.int64Text(v))

  schemaType[Double]("number", """1.5""", Shape.Single, codecOf[Double])(
    everywhere = (v, json) => types1.numberEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types1.numberOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types1.numberOptional(),
    form = (v, json) => types1.numberForm(v, v),
    part = (v, json) => types1.numberPart(v),
    text = (v, json) => types1.numberText(v))

  schemaType[Double]("double", """2.5""", Shape.Single, codecOf[Double])(
    everywhere = (v, json) => types1.doubleEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types1.doubleOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types1.doubleOptional(),
    form = (v, json) => types1.doubleForm(v, v),
    part = (v, json) => types1.doublePart(v),
    text = (v, json) => types1.doubleText(v))

  schemaType[Float]("float", """0.5""", Shape.Single, codecOf[Float])(
    everywhere = (v, json) => types1.floatEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types1.floatOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types1.floatOptional(),
    form = (v, json) => types1.floatForm(v, v),
    part = (v, json) => types1.floatPart(v),
    text = (v, json) => types1.floatText(v))

  schemaType[Double]("decimal", """1.25""", Shape.Single, codecOf[Double])(
    everywhere = (v, json) => types2.decimalEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types2.decimalOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types2.decimalOptional(),
    form = (v, json) => types2.decimalForm(v, v),
    part = (v, json) => types2.decimalPart(v),
    text = (v, json) => types2.decimalText(v))

  schemaType[Boolean]("boolean", """true""", Shape.Single, codecOf[Boolean])(
    everywhere = (v, json) => types2.booleanEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types2.booleanOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types2.booleanOptional(),
    form = (v, json) => types2.booleanForm(v, v),
    part = (v, json) => types2.booleanPart(v),
    text = (v, json) => types2.booleanText(v))

  schemaType[OrderStatus]("enumRef", """"in transit"""", Shape.Single, codecOf[OrderStatus])(
    everywhere = (v, json) => types2.enumRefEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types2.enumRefOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types2.enumRefOptional(),
    form = (v, json) => types2.enumRefForm(v, v),
    part = (v, json) => types2.enumRefPart(v),
    text = (v, json) => types2.enumRefText(v))

  schemaType[String]("enumInline", """"extra large"""", Shape.Single, codecOf[String])(
    everywhere = (v, json) => types2.enumInlineEverywhere(read[EnumInlineEverywhereEnums.PSimple](json), read[EnumInlineEverywhereEnums.PSimpleExploded](json), read[EnumInlineEverywhereEnums.PLabel](json), read[EnumInlineEverywhereEnums.PLabelExploded](json), read[EnumInlineEverywhereEnums.PMatrix](json), read[EnumInlineEverywhereEnums.PMatrixExploded](json), read[EnumInlineEverywhereEnums.QForm](json), read[EnumInlineEverywhereEnums.QFormJoined](json), read[EnumInlineEverywhereEnums.HJoined](json), read[EnumInlineEverywhereEnums.CJoined](json), read[EnumInlineEverywhereEnums.HExploded](json), read[EnumInlineEverywhereEnums.CExploded](json), read[EnumInlineEverywhereEnums.JsonPath](json), read[EnumInlineEverywhereEnums.JsonQuery](json), read[EnumInlineEverywhereEnums.JsonHeader](json), read[EnumInlineEverywhereEnums.JsonCookie](json), v),
    optional = (v, json) => types2.enumInlineOptional(Some(read[EnumInlineOptionalEnums.QForm](json)), Some(read[EnumInlineOptionalEnums.QFormJoined](json)), Some(read[EnumInlineOptionalEnums.HJoined](json)), Some(read[EnumInlineOptionalEnums.CJoined](json)), Some(read[EnumInlineOptionalEnums.HExploded](json)), Some(read[EnumInlineOptionalEnums.CExploded](json)), Some(read[EnumInlineOptionalEnums.JsonQuery](json)), Some(read[EnumInlineOptionalEnums.JsonHeader](json)), Some(read[EnumInlineOptionalEnums.JsonCookie](json)), Some(v)),
    unset = types2.enumInlineOptional(),
    form = (v, json) => types2.enumInlineForm(read[EnumInlineFormEnums.FForm](json), read[EnumInlineFormEnums.FFormJoined](json)),
    part = (v, json) => types2.enumInlinePart(read[EnumInlinePartEnums.Part](json)),
    text = (v, json) => types2.enumInlineText(v))

  schemaType[Priority]("integerEnumRef", """2""", Shape.Single, codecOf[Priority])(
    everywhere = (v, json) => types2.integerEnumRefEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types2.integerEnumRefOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types2.integerEnumRefOptional(),
    form = (v, json) => types2.integerEnumRefForm(v, v),
    part = (v, json) => types2.integerEnumRefPart(v),
    text = (v, json) => types2.integerEnumRefText(v))

  schemaType[Int]("integerEnumInline", """4""", Shape.Single, codecOf[Int])(
    everywhere = (v, json) => types2.integerEnumInlineEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types2.integerEnumInlineOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types2.integerEnumInlineOptional(),
    form = (v, json) => types2.integerEnumInlineForm(v, v),
    part = (v, json) => types2.integerEnumInlinePart(v),
    text = (v, json) => types2.integerEnumInlineText(v))

  schemaType[Scale]("numberEnumRef", """1.5""", Shape.Single, codecOf[Scale])(
    everywhere = (v, json) => types2.numberEnumRefEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types2.numberEnumRefOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types2.numberEnumRefOptional(),
    form = (v, json) => types2.numberEnumRefForm(v, v),
    part = (v, json) => types2.numberEnumRefPart(v),
    text = (v, json) => types2.numberEnumRefText(v))

  schemaType[String]("const", """"v1"""", Shape.Single, codecOf[String])(
    everywhere = (v, json) => types2.constEverywhere(read[ConstEverywhereEnums.PSimple](json), read[ConstEverywhereEnums.PSimpleExploded](json), read[ConstEverywhereEnums.PLabel](json), read[ConstEverywhereEnums.PLabelExploded](json), read[ConstEverywhereEnums.PMatrix](json), read[ConstEverywhereEnums.PMatrixExploded](json), read[ConstEverywhereEnums.QForm](json), read[ConstEverywhereEnums.QFormJoined](json), read[ConstEverywhereEnums.HJoined](json), read[ConstEverywhereEnums.CJoined](json), read[ConstEverywhereEnums.HExploded](json), read[ConstEverywhereEnums.CExploded](json), read[ConstEverywhereEnums.JsonPath](json), read[ConstEverywhereEnums.JsonQuery](json), read[ConstEverywhereEnums.JsonHeader](json), read[ConstEverywhereEnums.JsonCookie](json), v),
    optional = (v, json) => types2.constOptional(Some(read[ConstOptionalEnums.QForm](json)), Some(read[ConstOptionalEnums.QFormJoined](json)), Some(read[ConstOptionalEnums.HJoined](json)), Some(read[ConstOptionalEnums.CJoined](json)), Some(read[ConstOptionalEnums.HExploded](json)), Some(read[ConstOptionalEnums.CExploded](json)), Some(read[ConstOptionalEnums.JsonQuery](json)), Some(read[ConstOptionalEnums.JsonHeader](json)), Some(read[ConstOptionalEnums.JsonCookie](json)), Some(v)),
    unset = types2.constOptional(),
    form = (v, json) => types2.constForm(read[ConstFormEnums.FForm](json), read[ConstFormEnums.FFormJoined](json)),
    part = (v, json) => types2.constPart(read[ConstPartEnums.Part](json)),
    text = (v, json) => types2.constText(v))

  schemaType[String]("alias", """"Ace"""", Shape.Single, codecOf[String])(
    everywhere = (v, json) => types2.aliasEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types2.aliasOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types2.aliasOptional(),
    form = (v, json) => types2.aliasForm(v, v),
    part = (v, json) => types2.aliasPart(v),
    text = (v, json) => types2.aliasText(v))

  schemaType[String]("nullable", """"a note"""", Shape.Single, codecOf[String])(
    everywhere = (v, json) => types2.nullableEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types2.nullableOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types2.nullableOptional(),
    form = (v, json) => types2.nullableForm(v, v),
    part = (v, json) => types2.nullablePart(v),
    text = (v, json) => types2.nullableText(v))

  schemaType[String | Int]("typeArray", """"either"""", Shape.Single, codecOf[String | Int])(
    everywhere = (v, json) => types2.typeArrayEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types2.typeArrayOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types2.typeArrayOptional(),
    form = (v, json) => types2.typeArrayForm(v, v),
    part = (v, json) => types2.typeArrayPart(v),
    text = (v, json) => types2.typeArrayText(v))

  schemaType[String | Int]("primitives", """5""", Shape.Single, codecOf[String | Int])(
    everywhere = (v, json) => types2.primitivesEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types2.primitivesOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types2.primitivesOptional(),
    form = (v, json) => types2.primitivesForm(v, v),
    part = (v, json) => types2.primitivesPart(v),
    text = (v, json) => types2.primitivesText(v))

  schemaType[UUID | LocalDate]("formats", """"2024-01-02"""", Shape.Single, codecOf[UUID | LocalDate])(
    everywhere = (v, json) => types2.formatsEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types2.formatsOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types2.formatsOptional(),
    form = (v, json) => types2.formatsForm(v, v),
    part = (v, json) => types2.formatsPart(v),
    text = (v, json) => types2.formatsText(v))

  schemaType[OrderStatus | Priority]("enums", """"paid"""", Shape.Single, codecOf[OrderStatus | Priority])(
    everywhere = (v, json) => types2.enumsEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types2.enumsOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types2.enumsOptional(),
    form = (v, json) => types2.enumsForm(v, v),
    part = (v, json) => types2.enumsPart(v),
    text = (v, json) => types2.enumsText(v))

  schemaType[String | Seq[String]]("stringOrArray", """"just one"""", Shape.Single, codecOf[String | Seq[String]])(
    everywhere = (v, json) => types2.stringOrArrayEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types2.stringOrArrayOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types2.stringOrArrayOptional(),
    form = (v, json) => types2.stringOrArrayForm(v, v),
    part = (v, json) => types2.stringOrArrayPart(v),
    text = (v, json) => types2.stringOrArrayText(v))

  schemaType[StringOrObjectEverywhereRequest]("stringOrObject", """"nowhere"""", Shape.Single, codecOf[StringOrObjectEverywhereRequest])(
    everywhere = (v, json) => types2.stringOrObjectEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types2.stringOrObjectOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types2.stringOrObjectOptional(),
    form = (v, json) => types2.stringOrObjectForm(v, v),
    part = (v, json) => types2.stringOrObjectPart(v),
    text = (v, json) => types2.stringOrObjectText(v))

  schemaType[Seq[String]]("strings", """["green apple","pear, ripe"]""", Shape.Array, codecOf[Seq[String]])(
    everywhere = (v, json) => types3.stringsEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types3.stringsOptional(v, v, v, v, v, v, v, v, Some(v), Some(v), Some(v), Some(v)),
    unset = types3.stringsOptional(),
    form = (v, json) => types3.stringsForm(v, v, v, v),
    part = (v, json) => types3.stringsPart(v),
    text = null)

  schemaType[Seq[Int]]("integers", """[1,2]""", Shape.Array, codecOf[Seq[Int]])(
    everywhere = (v, json) => types3.integersEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types3.integersOptional(v, v, v, v, v, v, v, v, Some(v), Some(v), Some(v), Some(v)),
    unset = types3.integersOptional(),
    form = (v, json) => types3.integersForm(v, v, v, v),
    part = (v, json) => types3.integersPart(v),
    text = null)

  schemaType[Seq[LocalDate]]("dates", """["2024-01-02","2024-01-03"]""", Shape.Array, codecOf[Seq[LocalDate]])(
    everywhere = (v, json) => types3.datesEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types3.datesOptional(v, v, v, v, v, v, v, v, Some(v), Some(v), Some(v), Some(v)),
    unset = types3.datesOptional(),
    form = (v, json) => types3.datesForm(v, v, v, v),
    part = (v, json) => types3.datesPart(v),
    text = null)

  schemaType[Seq[OrderStatus]]("enumRefs", """["paid","in transit"]""", Shape.Array, codecOf[Seq[OrderStatus]])(
    everywhere = (v, json) => types3.enumRefsEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types3.enumRefsOptional(v, v, v, v, v, v, v, v, Some(v), Some(v), Some(v), Some(v)),
    unset = types3.enumRefsOptional(),
    form = (v, json) => types3.enumRefsForm(v, v, v, v),
    part = (v, json) => types3.enumRefsPart(v),
    text = null)

  schemaType[Seq[EnumInlinesEverywhereEnums.RequestBody]]("enumInlines", """["sms","email"]""", Shape.Array, codecOf[Seq[EnumInlinesEverywhereEnums.RequestBody]])(
    everywhere = (v, json) => types3.enumInlinesEverywhere(read[Seq[EnumInlinesEverywhereEnums.PSimple]](json), read[Seq[EnumInlinesEverywhereEnums.PSimpleExploded]](json), read[Seq[EnumInlinesEverywhereEnums.PLabel]](json), read[Seq[EnumInlinesEverywhereEnums.PLabelExploded]](json), read[Seq[EnumInlinesEverywhereEnums.PMatrix]](json), read[Seq[EnumInlinesEverywhereEnums.PMatrixExploded]](json), read[Seq[EnumInlinesEverywhereEnums.QForm]](json), read[Seq[EnumInlinesEverywhereEnums.QFormJoined]](json), read[Seq[EnumInlinesEverywhereEnums.QSpace]](json), read[Seq[EnumInlinesEverywhereEnums.QPipe]](json), read[Seq[EnumInlinesEverywhereEnums.HJoined]](json), read[Seq[EnumInlinesEverywhereEnums.CJoined]](json), read[Seq[EnumInlinesEverywhereEnums.HExploded]](json), read[Seq[EnumInlinesEverywhereEnums.CExploded]](json), read[Seq[EnumInlinesEverywhereEnums.JsonPath]](json), read[Seq[EnumInlinesEverywhereEnums.JsonQuery]](json), read[Seq[EnumInlinesEverywhereEnums.JsonHeader]](json), read[Seq[EnumInlinesEverywhereEnums.JsonCookie]](json), v),
    optional = (v, json) => types3.enumInlinesOptional(read[Seq[EnumInlinesOptionalEnums.QForm]](json), read[Seq[EnumInlinesOptionalEnums.QFormJoined]](json), read[Seq[EnumInlinesOptionalEnums.QSpace]](json), read[Seq[EnumInlinesOptionalEnums.QPipe]](json), read[Seq[EnumInlinesOptionalEnums.HJoined]](json), read[Seq[EnumInlinesOptionalEnums.CJoined]](json), read[Seq[EnumInlinesOptionalEnums.HExploded]](json), read[Seq[EnumInlinesOptionalEnums.CExploded]](json), Some(read[Seq[EnumInlinesOptionalEnums.JsonQuery]](json)), Some(read[Seq[EnumInlinesOptionalEnums.JsonHeader]](json)), Some(read[Seq[EnumInlinesOptionalEnums.JsonCookie]](json)), Some(read[Seq[EnumInlinesOptionalEnums.RequestBody]](json))),
    unset = types3.enumInlinesOptional(),
    form = (v, json) => types3.enumInlinesForm(read[Seq[EnumInlinesFormEnums.FForm]](json), read[Seq[EnumInlinesFormEnums.FFormJoined]](json), read[Seq[EnumInlinesFormEnums.FSpace]](json), read[Seq[EnumInlinesFormEnums.FPipe]](json)),
    part = (v, json) => types3.enumInlinesPart(read[Seq[EnumInlinesPartEnums.Part]](json)),
    text = null)

  schemaType[Seq[Priority]]("integerEnumRefs", """[1,2]""", Shape.Array, codecOf[Seq[Priority]])(
    everywhere = (v, json) => types3.integerEnumRefsEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types3.integerEnumRefsOptional(v, v, v, v, v, v, v, v, Some(v), Some(v), Some(v), Some(v)),
    unset = types3.integerEnumRefsOptional(),
    form = (v, json) => types3.integerEnumRefsForm(v, v, v, v),
    part = (v, json) => types3.integerEnumRefsPart(v),
    text = null)

  schemaType[Set[String]]("uniqueStrings", """["apple"]""", Shape.Array, codecOf[Set[String]])(
    everywhere = (v, json) => types3.uniqueStringsEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types3.uniqueStringsOptional(v, v, v, v, v, v, v, v, Some(v), Some(v), Some(v), Some(v)),
    unset = types3.uniqueStringsOptional(),
    form = (v, json) => types3.uniqueStringsForm(v, v, v, v),
    part = (v, json) => types3.uniqueStringsPart(v),
    text = null)

  schemaType[Seq[Int]]("arrayAlias", """[7,8]""", Shape.Array, codecOf[Seq[Int]])(
    everywhere = (v, json) => types3.arrayAliasEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types3.arrayAliasOptional(v, v, v, v, v, v, v, v, Some(v), Some(v), Some(v), Some(v)),
    unset = types3.arrayAliasOptional(),
    form = (v, json) => types3.arrayAliasForm(v, v, v, v),
    part = (v, json) => types3.arrayAliasPart(v),
    text = null)

  schemaType[Seq[BigDecimal]]("decimalTexts", """["1.10","2.20"]""", Shape.Array, JsonSupport.deriveStringNumbersCodec[Seq[BigDecimal]])(
    everywhere = (v, json) => types3.decimalTextsEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types3.decimalTextsOptional(v, v, v, v, v, v, v, v, Some(v), Some(v), Some(v), Some(v)),
    unset = types3.decimalTextsOptional(),
    form = (v, json) => types3.decimalTextsForm(v, v, v, v),
    part = (v, json) => types3.decimalTextsPart(v),
    text = null)

  schemaType[Seq[Option[String]]]("nullables", """["apple",null,"pear"]""", Shape.Array, codecOf[Seq[Option[String]]])(
    everywhere = (v, json) => types3.nullablesEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types3.nullablesOptional(v, v, v, v, v, v, v, v, Some(v), Some(v), Some(v), Some(v)),
    unset = types3.nullablesOptional(),
    form = (v, json) => types3.nullablesForm(v, v, v, v),
    part = (v, json) => types3.nullablesPart(v),
    text = null)

  schemaType[Seq[String | Int]]("unions", """["apple",1]""", Shape.Array, codecOf[Seq[String | Int]])(
    everywhere = (v, json) => types3.unionsEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types3.unionsOptional(v, v, v, v, v, v, v, v, Some(v), Some(v), Some(v), Some(v)),
    unset = types3.unionsOptional(),
    form = (v, json) => types3.unionsForm(v, v, v, v),
    part = (v, json) => types3.unionsPart(v),
    text = null)

  schemaType[String | Seq[String]]("arrayOrString", """["apple","ripe plum"]""", Shape.Array, codecOf[String | Seq[String]])(
    everywhere = (v, json) => types3.arrayOrStringEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types3.arrayOrStringOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types3.arrayOrStringOptional(),
    form = (v, json) => types3.arrayOrStringForm(v, v, v, v),
    part = (v, json) => types3.arrayOrStringPart(v),
    text = null)

  schemaType[Map[String, String]]("map", """{"home":"good day"}""", Shape.Object, codecOf[Map[String, String]])(
    everywhere = (v, json) => types3.mapEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types3.mapOptional(v, v, v, v, v, v, v, v, v, Some(v), Some(v), Some(v), Some(v)),
    unset = types3.mapOptional(),
    form = (v, json) => types3.mapForm(v, v, v, v, v),
    part = (v, json) => types3.mapPart(v),
    text = null)

  schemaType[Map[String, Int]]("integerMap", """{"home":3}""", Shape.Object, codecOf[Map[String, Int]])(
    everywhere = (v, json) => types3.integerMapEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types3.integerMapOptional(v, v, v, v, v, v, v, v, v, Some(v), Some(v), Some(v), Some(v)),
    unset = types3.integerMapOptional(),
    form = (v, json) => types3.integerMapForm(v, v, v, v, v),
    part = (v, json) => types3.integerMapPart(v),
    text = null)

  schemaType[Map[String, Option[Int]]]("nullableMap", """{"home":3,"work":null}""", Shape.Object, codecOf[Map[String, Option[Int]]])(
    everywhere = (v, json) => types3.nullableMapEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types3.nullableMapOptional(v, v, v, v, v, v, v, v, v, Some(v), Some(v), Some(v), Some(v)),
    unset = types3.nullableMapOptional(),
    form = (v, json) => types3.nullableMapForm(v, v, v, v, v),
    part = (v, json) => types3.nullableMapPart(v),
    text = null)

  schemaType[Map[String, String]]("mapAlias", """{"work":"good night"}""", Shape.Object, codecOf[Map[String, String]])(
    everywhere = (v, json) => types3.mapAliasEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types3.mapAliasOptional(v, v, v, v, v, v, v, v, v, Some(v), Some(v), Some(v), Some(v)),
    unset = types3.mapAliasOptional(),
    form = (v, json) => types3.mapAliasForm(v, v, v, v, v),
    part = (v, json) => types3.mapAliasPart(v),
    text = null)

  schemaType[Address]("object", """{"number":1,"street":"Elm Street"}""", Shape.Object, codecOf[Address])(
    everywhere = (v, json) => types3.objectEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types3.objectOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types3.objectOptional(),
    form = (v, json) => types3.objectForm(v, v, v, v, v),
    part = (v, json) => types3.objectPart(v),
    text = null)

  schemaType[DeliveryAddress]("allOf", """{"number":1,"street":"Elm","gift":true}""", Shape.Object, codecOf[DeliveryAddress])(
    everywhere = (v, json) => types4.allOfEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types4.allOfOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types4.allOfOptional(),
    form = (v, json) => types4.allOfForm(v, v, v, v, v),
    part = (v, json) => types4.allOfPart(v),
    text = null)

  schemaType[ObjectInlineEverywhereRequest]("objectInline", """{"quantity":9}""", Shape.Object, codecOf[ObjectInlineEverywhereRequest])(
    everywhere = (v, json) => types4.objectInlineEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types4.objectInlineOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types4.objectInlineOptional(),
    form = (v, json) => types4.objectInlineForm(v, v, v, v, v),
    part = (v, json) => types4.objectInlinePart(v),
    text = null)

  schemaType[StringOrObjectEverywhereRequest]("objectOrString", """{"number":1,"street":"Elm"}""", Shape.Object, codecOf[StringOrObjectEverywhereRequest])(
    everywhere = (v, json) => types4.objectOrStringEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, read[ObjectOrStringEverywhereJsonPathParameter](json), read[ObjectOrStringEverywhereJsonQueryParameter](json), read[ObjectOrStringEverywhereJsonHeaderParameter](json), read[ObjectOrStringEverywhereJsonCookieParameter](json), v),
    optional = (v, json) => types4.objectOrStringOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(read[ObjectOrStringOptionalJsonQueryParameter](json)), Some(read[ObjectOrStringOptionalJsonHeaderParameter](json)), Some(read[ObjectOrStringOptionalJsonCookieParameter](json)), Some(v)),
    unset = types4.objectOrStringOptional(),
    form = (v, json) => types4.objectOrStringForm(v, v, v, v, v),
    part = (v, json) => types4.objectOrStringPart(v),
    text = null)

  schemaType[Contact]("objects", """{"type":"person","name":"Ada"}""", Shape.Object, codecOf[Contact])(
    everywhere = (v, json) => types4.objectsEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types4.objectsOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types4.objectsOptional(),
    form = (v, json) => types4.objectsForm(v, v, v, v, v),
    part = (v, json) => types4.objectsPart(v),
    text = null)

  schemaType[AnyOfEverywhereRequest]("anyOf", """{"type":"friend","name":"Ada"}""", Shape.Object, codecOf[AnyOfEverywhereRequest])(
    everywhere = (v, json) => types4.anyOfEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types4.anyOfOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types4.anyOfOptional(),
    form = (v, json) => types4.anyOfForm(v, v, v, v, v),
    part = (v, json) => types4.anyOfPart(v),
    text = null)

  schemaType[OrNullEverywhereRequest]("orNull", """{"number":1}""", Shape.Object, codecOf[OrNullEverywhereRequest])(
    everywhere = (v, json) => types4.orNullEverywhere(v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v),
    optional = (v, json) => types4.orNullOptional(Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v), Some(v)),
    unset = types4.orNullOptional(),
    form = (v, json) => types4.orNullForm(v, v, v, v, v),
    part = (v, json) => types4.orNullPart(v),
    text = null)

  schemaType[Seq[Address]]("objectArray", """[{"number":1,"street":"Elm"},{"number":2}]""", Shape.Nested, codecOf[Seq[Address]])(
    everywhere = (v, json) => types4.objectArrayEverywhere(v, v, v, v, v),
    optional = (v, json) => types4.objectArrayOptional(Some(v), Some(v), Some(v), Some(v)),
    unset = types4.objectArrayOptional(),
    form = null,
    part = (v, json) => types4.objectArrayPart(v),
    text = null)

  schemaType[Seq[Option[Address]]]("nullableObjects", """[{"number":1,"street":"Elm"},null]""", Shape.Nested, codecOf[Seq[Option[Address]]])(
    everywhere = (v, json) => types4.nullableObjectsEverywhere(v, v, v, v, v),
    optional = (v, json) => types4.nullableObjectsOptional(Some(v), Some(v), Some(v), Some(v)),
    unset = types4.nullableObjectsOptional(),
    form = null,
    part = (v, json) => types4.nullableObjectsPart(v),
    text = null)

  schemaType[Seq[Seq[Int]]]("arrays", """[[1],[2,3]]""", Shape.Nested, codecOf[Seq[Seq[Int]]])(
    everywhere = (v, json) => types4.arraysEverywhere(v, v, v, v, v),
    optional = (v, json) => types4.arraysOptional(Some(v), Some(v), Some(v), Some(v)),
    unset = types4.arraysOptional(),
    form = null,
    part = (v, json) => types4.arraysPart(v),
    text = null)

  schemaType[Seq[Contact]]("unionArray", """[{"type":"person","name":"Ada"},{"type":"company","employees":1}]""", Shape.Nested, codecOf[Seq[Contact]])(
    everywhere = (v, json) => types4.unionArrayEverywhere(v, v, v, v, v),
    optional = (v, json) => types4.unionArrayOptional(Some(v), Some(v), Some(v), Some(v)),
    unset = types4.unionArrayOptional(),
    form = null,
    part = (v, json) => types4.unionArrayPart(v),
    text = null)

  schemaType[Map[String, Address]]("objectMap", """{"home":{"number":1}}""", Shape.Nested, codecOf[Map[String, Address]])(
    everywhere = (v, json) => types4.objectMapEverywhere(v, v, v, v, v),
    optional = (v, json) => types4.objectMapOptional(Some(v), Some(v), Some(v), Some(v)),
    unset = types4.objectMapOptional(),
    form = null,
    part = (v, json) => types4.objectMapPart(v),
    text = null)

  schemaType[Map[String, Contact]]("unionMap", """{"home":{"type":"company","employees":1}}""", Shape.Nested, codecOf[Map[String, Contact]])(
    everywhere = (v, json) => types4.unionMapEverywhere(v, v, v, v, v),
    optional = (v, json) => types4.unionMapOptional(Some(v), Some(v), Some(v), Some(v)),
    unset = types4.unionMapOptional(),
    form = null,
    part = (v, json) => types4.unionMapPart(v),
    text = null)

  schemaType[Category]("recursive", """{"id":1,"children":[{"id":2}]}""", Shape.Nested, codecOf[Category])(
    everywhere = (v, json) => types4.recursiveEverywhere(v, v, v, v, v),
    optional = (v, json) => types4.recursiveOptional(Some(v), Some(v), Some(v), Some(v)),
    unset = types4.recursiveOptional(),
    form = null,
    part = (v, json) => types4.recursivePart(v),
    text = null)

  schemaType[io.circe.Json]("freeForm", """{"tags":[1,{"note":null}]}""", Shape.Any, codecOf[io.circe.Json])(
    everywhere = (v, json) => types4.freeFormEverywhere(v, v, v, v, v),
    optional = (v, json) => types4.freeFormOptional(Some(v), Some(v), Some(v), Some(v)),
    unset = types4.freeFormOptional(),
    form = null,
    part = null,
    text = null)

  schemaType[io.circe.Json]("any", """{"tags":[1]}""", Shape.Any, codecOf[io.circe.Json])(
    everywhere = (v, json) => types4.anyEverywhere(v, v, v, v, v),
    optional = (v, json) => types4.anyOptional(Some(v), Some(v), Some(v), Some(v)),
    unset = types4.anyOptional(),
    form = null,
    part = null,
    text = null)

  // ---- in a model ------------------------------------------------------------------------
  inModel[RequiredFields]("required", true)(
    "string" -> """"Café & Bar, 1/2"""",
    "dateTime" -> """"2024-01-02T03:04:05Z"""",
    "date" -> """"2024-01-02"""",
    "uuid" -> """"123e4567-e89b-12d3-a456-426614174000"""",
    "uri" -> """"https://e.com/a?b=c"""",
    "byte" -> """"AQI="""",
    "base64" -> """"AQID"""",
    "email" -> """"a@b.c"""",
    "password" -> """"pass word"""",
    "decimalText" -> """"1.10"""",
    "integer" -> """5""",
    "int32" -> """5""",
    "int64" -> """9000000000""",
    "number" -> """1.5""",
    "double" -> """2.5""",
    "float" -> """0.5""",
    "decimal" -> """1.25""",
    "boolean" -> """true""",
    "enumRef" -> """"in transit"""",
    "enumInline" -> """"extra large"""",
    "integerEnumRef" -> """2""",
    "integerEnumInline" -> """4""",
    "numberEnumRef" -> """1.5""",
    "const" -> """"v1"""",
    "alias" -> """"Ace"""",
    "nullable" -> """"a note"""",
    "typeArray" -> """"either"""",
    "primitives" -> """5""",
    "formats" -> """"2024-01-02"""",
    "enums" -> """"paid"""",
    "stringOrArray" -> """"just one"""",
    "stringOrObject" -> """"nowhere"""",
    "strings" -> """["green apple","pear, ripe"]""",
    "integers" -> """[1,2]""",
    "dates" -> """["2024-01-02","2024-01-03"]""",
    "enumRefs" -> """["paid","in transit"]""",
    "enumInlines" -> """["sms","email"]""",
    "integerEnumRefs" -> """[1,2]""",
    "uniqueStrings" -> """["apple"]""",
    "arrayAlias" -> """[7,8]""",
    "decimalTexts" -> """["1.10","2.20"]""",
    "nullables" -> """["apple",null,"pear"]""",
    "unions" -> """["apple",1]""",
    "arrayOrString" -> """["apple","ripe plum"]""",
    "map" -> """{"home":"good day"}""",
    "integerMap" -> """{"home":3}""",
    "nullableMap" -> """{"home":3,"work":null}""",
    "mapAlias" -> """{"work":"good night"}""",
    "object" -> """{"number":1,"street":"Elm Street"}""",
    "allOf" -> """{"number":1,"street":"Elm","gift":true}""",
    "objectInline" -> """{"quantity":9}""",
    "objectOrString" -> """{"number":1,"street":"Elm"}""",
    "objects" -> """{"type":"person","name":"Ada"}""",
    "anyOf" -> """{"type":"friend","name":"Ada"}""",
    "orNull" -> """{"number":1}""",
    "objectArray" -> """[{"number":1,"street":"Elm"},{"number":2}]""",
    "nullableObjects" -> """[{"number":1,"street":"Elm"},null]""",
    "arrays" -> """[[1],[2,3]]""",
    "unionArray" -> """[{"type":"person","name":"Ada"},{"type":"company","employees":1}]""",
    "objectMap" -> """{"home":{"number":1}}""",
    "unionMap" -> """{"home":{"type":"company","employees":1}}""",
    "recursive" -> """{"id":1,"children":[{"id":2}]}""",
    "freeForm" -> """{"tags":[1,{"note":null}]}""",
    "any" -> """{"tags":[1]}""")
  inModel[OptionalFields]("optional", false)(
    "string" -> """"Café & Bar, 1/2"""",
    "dateTime" -> """"2024-01-02T03:04:05Z"""",
    "date" -> """"2024-01-02"""",
    "uuid" -> """"123e4567-e89b-12d3-a456-426614174000"""",
    "uri" -> """"https://e.com/a?b=c"""",
    "byte" -> """"AQI="""",
    "base64" -> """"AQID"""",
    "email" -> """"a@b.c"""",
    "password" -> """"pass word"""",
    "decimalText" -> """"1.10"""",
    "integer" -> """5""",
    "int32" -> """5""",
    "int64" -> """9000000000""",
    "number" -> """1.5""",
    "double" -> """2.5""",
    "float" -> """0.5""",
    "decimal" -> """1.25""",
    "boolean" -> """true""",
    "enumRef" -> """"in transit"""",
    "enumInline" -> """"extra large"""",
    "integerEnumRef" -> """2""",
    "integerEnumInline" -> """4""",
    "numberEnumRef" -> """1.5""",
    "const" -> """"v1"""",
    "alias" -> """"Ace"""",
    "nullable" -> """"a note"""",
    "typeArray" -> """"either"""",
    "primitives" -> """5""",
    "formats" -> """"2024-01-02"""",
    "enums" -> """"paid"""",
    "stringOrArray" -> """"just one"""",
    "stringOrObject" -> """"nowhere"""",
    "strings" -> """["green apple","pear, ripe"]""",
    "integers" -> """[1,2]""",
    "dates" -> """["2024-01-02","2024-01-03"]""",
    "enumRefs" -> """["paid","in transit"]""",
    "enumInlines" -> """["sms","email"]""",
    "integerEnumRefs" -> """[1,2]""",
    "uniqueStrings" -> """["apple"]""",
    "arrayAlias" -> """[7,8]""",
    "decimalTexts" -> """["1.10","2.20"]""",
    "nullables" -> """["apple",null,"pear"]""",
    "unions" -> """["apple",1]""",
    "arrayOrString" -> """["apple","ripe plum"]""",
    "map" -> """{"home":"good day"}""",
    "integerMap" -> """{"home":3}""",
    "nullableMap" -> """{"home":3,"work":null}""",
    "mapAlias" -> """{"work":"good night"}""",
    "object" -> """{"number":1,"street":"Elm Street"}""",
    "allOf" -> """{"number":1,"street":"Elm","gift":true}""",
    "objectInline" -> """{"quantity":9}""",
    "objectOrString" -> """{"number":1,"street":"Elm"}""",
    "objects" -> """{"type":"person","name":"Ada"}""",
    "anyOf" -> """{"type":"friend","name":"Ada"}""",
    "orNull" -> """{"number":1}""",
    "objectArray" -> """[{"number":1,"street":"Elm"},{"number":2}]""",
    "nullableObjects" -> """[{"number":1,"street":"Elm"},null]""",
    "arrays" -> """[[1],[2,3]]""",
    "unionArray" -> """[{"type":"person","name":"Ada"},{"type":"company","employees":1}]""",
    "objectMap" -> """{"home":{"number":1}}""",
    "unionMap" -> """{"home":{"type":"company","employees":1}}""",
    "recursive" -> """{"id":1,"children":[{"id":2}]}""",
    "freeForm" -> """{"tags":[1,{"note":null}]}""",
    "any" -> """{"tags":[1]}""")
  inModel[ArrayFields]("the items of an array", false)(
    "string" -> """["Café & Bar, 1/2","Café & Bar, 1/2"]""",
    "dateTime" -> """["2024-01-02T03:04:05Z","2024-01-02T03:04:05Z"]""",
    "date" -> """["2024-01-02","2024-01-02"]""",
    "uuid" -> """["123e4567-e89b-12d3-a456-426614174000","123e4567-e89b-12d3-a456-426614174000"]""",
    "uri" -> """["https://e.com/a?b=c","https://e.com/a?b=c"]""",
    "byte" -> """["AQI=","AQI="]""",
    "base64" -> """["AQID","AQID"]""",
    "email" -> """["a@b.c","a@b.c"]""",
    "password" -> """["pass word","pass word"]""",
    "decimalText" -> """["1.10","1.10"]""",
    "integer" -> """[5,5]""",
    "int32" -> """[5,5]""",
    "int64" -> """[9000000000,9000000000]""",
    "number" -> """[1.5,1.5]""",
    "double" -> """[2.5,2.5]""",
    "float" -> """[0.5,0.5]""",
    "decimal" -> """[1.25,1.25]""",
    "boolean" -> """[true,true]""",
    "enumRef" -> """["in transit","in transit"]""",
    "enumInline" -> """["extra large","extra large"]""",
    "integerEnumRef" -> """[2,2]""",
    "integerEnumInline" -> """[4,4]""",
    "numberEnumRef" -> """[1.5,1.5]""",
    "const" -> """["v1","v1"]""",
    "alias" -> """["Ace","Ace"]""",
    "nullable" -> """["a note",null]""",
    "typeArray" -> """["either","either"]""",
    "primitives" -> """[5,5]""",
    "formats" -> """["2024-01-02","2024-01-02"]""",
    "enums" -> """["paid","paid"]""",
    "stringOrArray" -> """["just one","just one"]""",
    "stringOrObject" -> """["nowhere","nowhere"]""",
    "strings" -> """[["green apple","pear, ripe"],["green apple","pear, ripe"]]""",
    "integers" -> """[[1,2],[1,2]]""",
    "dates" -> """[["2024-01-02","2024-01-03"],["2024-01-02","2024-01-03"]]""",
    "enumRefs" -> """[["paid","in transit"],["paid","in transit"]]""",
    "enumInlines" -> """[["sms","email"],["sms","email"]]""",
    "integerEnumRefs" -> """[[1,2],[1,2]]""",
    "uniqueStrings" -> """[["apple"],["apple"]]""",
    "arrayAlias" -> """[[7,8],[7,8]]""",
    "decimalTexts" -> """[["1.10","2.20"],["1.10","2.20"]]""",
    "nullables" -> """[["apple",null,"pear"],["apple",null,"pear"]]""",
    "unions" -> """[["apple",1],["apple",1]]""",
    "arrayOrString" -> """[["apple","ripe plum"],["apple","ripe plum"]]""",
    "map" -> """[{"home":"good day"},{"home":"good day"}]""",
    "integerMap" -> """[{"home":3},{"home":3}]""",
    "nullableMap" -> """[{"home":3,"work":null},{"home":3,"work":null}]""",
    "mapAlias" -> """[{"work":"good night"},{"work":"good night"}]""",
    "object" -> """[{"number":1,"street":"Elm Street"},{"number":1,"street":"Elm Street"}]""",
    "allOf" -> """[{"number":1,"street":"Elm","gift":true},{"number":1,"street":"Elm","gift":true}]""",
    "objectInline" -> """[{"quantity":9},{"quantity":9}]""",
    "objectOrString" -> """[{"number":1,"street":"Elm"},{"number":1,"street":"Elm"}]""",
    "objects" -> """[{"type":"person","name":"Ada"},{"type":"person","name":"Ada"}]""",
    "anyOf" -> """[{"type":"friend","name":"Ada"},{"type":"friend","name":"Ada"}]""",
    "orNull" -> """[{"number":1},{"number":1}]""",
    "objectArray" -> """[[{"number":1,"street":"Elm"},{"number":2}],[{"number":1,"street":"Elm"},{"number":2}]]""",
    "nullableObjects" -> """[[{"number":1,"street":"Elm"},null],[{"number":1,"street":"Elm"},null]]""",
    "arrays" -> """[[[1],[2,3]],[[1],[2,3]]]""",
    "unionArray" -> """[[{"type":"person","name":"Ada"},{"type":"company","employees":1}],[{"type":"person","name":"Ada"},{"type":"company","employees":1}]]""",
    "objectMap" -> """[{"home":{"number":1}},{"home":{"number":1}}]""",
    "unionMap" -> """[{"home":{"type":"company","employees":1}},{"home":{"type":"company","employees":1}}]""",
    "recursive" -> """[{"id":1,"children":[{"id":2}]},{"id":1,"children":[{"id":2}]}]""",
    "freeForm" -> """[{"tags":[1,{"note":null}]},{"tags":[1,{"note":null}]}]""",
    "any" -> """[{"tags":[1]},{"tags":[1]}]""")
  inModel[NestedArrayFields]("the items of arrays in an array", false)(
    "string" -> """[["Café & Bar, 1/2"],[]]""",
    "dateTime" -> """[["2024-01-02T03:04:05Z"],[]]""",
    "date" -> """[["2024-01-02"],[]]""",
    "uuid" -> """[["123e4567-e89b-12d3-a456-426614174000"],[]]""",
    "uri" -> """[["https://e.com/a?b=c"],[]]""",
    "byte" -> """[["AQI="],[]]""",
    "base64" -> """[["AQID"],[]]""",
    "email" -> """[["a@b.c"],[]]""",
    "password" -> """[["pass word"],[]]""",
    "decimalText" -> """[["1.10"],[]]""",
    "integer" -> """[[5],[]]""",
    "int32" -> """[[5],[]]""",
    "int64" -> """[[9000000000],[]]""",
    "number" -> """[[1.5],[]]""",
    "double" -> """[[2.5],[]]""",
    "float" -> """[[0.5],[]]""",
    "decimal" -> """[[1.25],[]]""",
    "boolean" -> """[[true],[]]""",
    "enumRef" -> """[["in transit"],[]]""",
    "enumInline" -> """[["extra large"],[]]""",
    "integerEnumRef" -> """[[2],[]]""",
    "integerEnumInline" -> """[[4],[]]""",
    "numberEnumRef" -> """[[1.5],[]]""",
    "const" -> """[["v1"],[]]""",
    "alias" -> """[["Ace"],[]]""",
    "nullable" -> """[["a note"],[]]""",
    "typeArray" -> """[["either"],[]]""",
    "primitives" -> """[[5],[]]""",
    "formats" -> """[["2024-01-02"],[]]""",
    "enums" -> """[["paid"],[]]""",
    "stringOrArray" -> """[["just one"],[]]""",
    "stringOrObject" -> """[["nowhere"],[]]""",
    "strings" -> """[[["green apple","pear, ripe"]],[]]""",
    "integers" -> """[[[1,2]],[]]""",
    "dates" -> """[[["2024-01-02","2024-01-03"]],[]]""",
    "enumRefs" -> """[[["paid","in transit"]],[]]""",
    "enumInlines" -> """[[["sms","email"]],[]]""",
    "integerEnumRefs" -> """[[[1,2]],[]]""",
    "uniqueStrings" -> """[[["apple"]],[]]""",
    "arrayAlias" -> """[[[7,8]],[]]""",
    "decimalTexts" -> """[[["1.10","2.20"]],[]]""",
    "nullables" -> """[[["apple",null,"pear"]],[]]""",
    "unions" -> """[[["apple",1]],[]]""",
    "arrayOrString" -> """[[["apple","ripe plum"]],[]]""",
    "map" -> """[[{"home":"good day"}],[]]""",
    "integerMap" -> """[[{"home":3}],[]]""",
    "nullableMap" -> """[[{"home":3,"work":null}],[]]""",
    "mapAlias" -> """[[{"work":"good night"}],[]]""",
    "object" -> """[[{"number":1,"street":"Elm Street"}],[]]""",
    "allOf" -> """[[{"number":1,"street":"Elm","gift":true}],[]]""",
    "objectInline" -> """[[{"quantity":9}],[]]""",
    "objectOrString" -> """[[{"number":1,"street":"Elm"}],[]]""",
    "objects" -> """[[{"type":"person","name":"Ada"}],[]]""",
    "anyOf" -> """[[{"type":"friend","name":"Ada"}],[]]""",
    "orNull" -> """[[{"number":1}],[]]""",
    "objectArray" -> """[[[{"number":1,"street":"Elm"},{"number":2}]],[]]""",
    "nullableObjects" -> """[[[{"number":1,"street":"Elm"},null]],[]]""",
    "arrays" -> """[[[[1],[2,3]]],[]]""",
    "unionArray" -> """[[[{"type":"person","name":"Ada"},{"type":"company","employees":1}]],[]]""",
    "objectMap" -> """[[{"home":{"number":1}}],[]]""",
    "unionMap" -> """[[{"home":{"type":"company","employees":1}}],[]]""",
    "recursive" -> """[[{"id":1,"children":[{"id":2}]}],[]]""",
    "freeForm" -> """[[{"tags":[1,{"note":null}]}],[]]""",
    "any" -> """[[{"tags":[1]}],[]]""")
  inModel[MapFields]("the values of a map", false)(
    "string" -> """{"work":"Café & Bar, 1/2"}""",
    "dateTime" -> """{"work":"2024-01-02T03:04:05Z"}""",
    "date" -> """{"work":"2024-01-02"}""",
    "uuid" -> """{"work":"123e4567-e89b-12d3-a456-426614174000"}""",
    "uri" -> """{"work":"https://e.com/a?b=c"}""",
    "byte" -> """{"work":"AQI="}""",
    "base64" -> """{"work":"AQID"}""",
    "email" -> """{"work":"a@b.c"}""",
    "password" -> """{"work":"pass word"}""",
    "decimalText" -> """{"work":"1.10"}""",
    "integer" -> """{"work":5}""",
    "int32" -> """{"work":5}""",
    "int64" -> """{"work":9000000000}""",
    "number" -> """{"work":1.5}""",
    "double" -> """{"work":2.5}""",
    "float" -> """{"work":0.5}""",
    "decimal" -> """{"work":1.25}""",
    "boolean" -> """{"work":true}""",
    "enumRef" -> """{"work":"in transit"}""",
    "enumInline" -> """{"work":"extra large"}""",
    "integerEnumRef" -> """{"work":2}""",
    "integerEnumInline" -> """{"work":4}""",
    "numberEnumRef" -> """{"work":1.5}""",
    "const" -> """{"work":"v1"}""",
    "alias" -> """{"work":"Ace"}""",
    "nullable" -> """{"work":"a note","home":null}""",
    "typeArray" -> """{"work":"either"}""",
    "primitives" -> """{"work":5}""",
    "formats" -> """{"work":"2024-01-02"}""",
    "enums" -> """{"work":"paid"}""",
    "stringOrArray" -> """{"work":"just one"}""",
    "stringOrObject" -> """{"work":"nowhere"}""",
    "strings" -> """{"work":["green apple","pear, ripe"]}""",
    "integers" -> """{"work":[1,2]}""",
    "dates" -> """{"work":["2024-01-02","2024-01-03"]}""",
    "enumRefs" -> """{"work":["paid","in transit"]}""",
    "enumInlines" -> """{"work":["sms","email"]}""",
    "integerEnumRefs" -> """{"work":[1,2]}""",
    "uniqueStrings" -> """{"work":["apple"]}""",
    "arrayAlias" -> """{"work":[7,8]}""",
    "decimalTexts" -> """{"work":["1.10","2.20"]}""",
    "nullables" -> """{"work":["apple",null,"pear"]}""",
    "unions" -> """{"work":["apple",1]}""",
    "arrayOrString" -> """{"work":["apple","ripe plum"]}""",
    "map" -> """{"work":{"home":"good day"}}""",
    "integerMap" -> """{"work":{"home":3}}""",
    "nullableMap" -> """{"work":{"home":3,"work":null}}""",
    "mapAlias" -> """{"work":{"work":"good night"}}""",
    "object" -> """{"work":{"number":1,"street":"Elm Street"}}""",
    "allOf" -> """{"work":{"number":1,"street":"Elm","gift":true}}""",
    "objectInline" -> """{"work":{"quantity":9}}""",
    "objectOrString" -> """{"work":{"number":1,"street":"Elm"}}""",
    "objects" -> """{"work":{"type":"person","name":"Ada"}}""",
    "anyOf" -> """{"work":{"type":"friend","name":"Ada"}}""",
    "orNull" -> """{"work":{"number":1}}""",
    "objectArray" -> """{"work":[{"number":1,"street":"Elm"},{"number":2}]}""",
    "nullableObjects" -> """{"work":[{"number":1,"street":"Elm"},null]}""",
    "arrays" -> """{"work":[[1],[2,3]]}""",
    "unionArray" -> """{"work":[{"type":"person","name":"Ada"},{"type":"company","employees":1}]}""",
    "objectMap" -> """{"work":{"home":{"number":1}}}""",
    "unionMap" -> """{"work":{"home":{"type":"company","employees":1}}}""",
    "recursive" -> """{"work":{"id":1,"children":[{"id":2}]}}""",
    "freeForm" -> """{"work":{"tags":[1,{"note":null}]}}""",
    "any" -> """{"work":{"tags":[1]}}""")
  inModel[CouponOr]("a union with an object", false)(
    "string" -> """"Café & Bar, 1/2"""",
    "dateTime" -> """"2024-01-02T03:04:05Z"""",
    "date" -> """"2024-01-02"""",
    "uuid" -> """"123e4567-e89b-12d3-a456-426614174000"""",
    "uri" -> """"https://e.com/a?b=c"""",
    "byte" -> """"AQI="""",
    "base64" -> """"AQID"""",
    "email" -> """"a@b.c"""",
    "password" -> """"pass word"""",
    "decimalText" -> """"1.10"""",
    "integer" -> """5""",
    "int32" -> """5""",
    "int64" -> """9000000000""",
    "number" -> """1.5""",
    "double" -> """2.5""",
    "float" -> """0.5""",
    "decimal" -> """1.25""",
    "boolean" -> """true""",
    "enumRef" -> """"in transit"""",
    "enumInline" -> """"extra large"""",
    "integerEnumRef" -> """2""",
    "integerEnumInline" -> """4""",
    "numberEnumRef" -> """1.5""",
    "const" -> """"v1"""",
    "alias" -> """"Ace"""",
    "nullable" -> """"a note"""",
    "typeArray" -> """"either"""",
    "primitives" -> """5""",
    "formats" -> """"2024-01-02"""",
    "enums" -> """"paid"""",
    "stringOrArray" -> """"just one"""",
    "stringOrObject" -> """"nowhere"""",
    "strings" -> """["green apple","pear, ripe"]""",
    "integers" -> """[1,2]""",
    "dates" -> """["2024-01-02","2024-01-03"]""",
    "enumRefs" -> """["paid","in transit"]""",
    "enumInlines" -> """["sms","email"]""",
    "integerEnumRefs" -> """[1,2]""",
    "uniqueStrings" -> """["apple"]""",
    "arrayAlias" -> """[7,8]""",
    "decimalTexts" -> """["1.10","2.20"]""",
    "nullables" -> """["apple",null,"pear"]""",
    "unions" -> """["apple",1]""",
    "arrayOrString" -> """["apple","ripe plum"]""",
    "map" -> """{"home":"good day"}""",
    "integerMap" -> """{"home":3}""",
    "nullableMap" -> """{"home":3,"work":null}""",
    "mapAlias" -> """{"work":"good night"}""",
    "object" -> """{"number":1,"street":"Elm Street"}""",
    "allOf" -> """{"number":1,"street":"Elm","gift":true}""",
    "objectInline" -> """{"quantity":9}""",
    "objectOrString" -> """{"number":1,"street":"Elm"}""",
    "objects" -> """{"type":"person","name":"Ada"}""",
    "anyOf" -> """{"type":"friend","name":"Ada"}""",
    "orNull" -> """{"number":1}""",
    "objectArray" -> """[{"number":1,"street":"Elm"},{"number":2}]""",
    "nullableObjects" -> """[{"number":1,"street":"Elm"},null]""",
    "arrays" -> """[[1],[2,3]]""",
    "unionArray" -> """[{"type":"person","name":"Ada"},{"type":"company","employees":1}]""",
    "objectMap" -> """{"home":{"number":1}}""",
    "unionMap" -> """{"home":{"type":"company","employees":1}}""",
    "recursive" -> """{"id":1,"children":[{"id":2}]}""",
    "freeForm" -> """{"tags":[1,{"note":null}]}""")
  inModel[CouponsOr]("a union with an array", false)(
    "string" -> """"Café & Bar, 1/2"""",
    "dateTime" -> """"2024-01-02T03:04:05Z"""",
    "date" -> """"2024-01-02"""",
    "uuid" -> """"123e4567-e89b-12d3-a456-426614174000"""",
    "uri" -> """"https://e.com/a?b=c"""",
    "byte" -> """"AQI="""",
    "base64" -> """"AQID"""",
    "email" -> """"a@b.c"""",
    "password" -> """"pass word"""",
    "decimalText" -> """"1.10"""",
    "integer" -> """5""",
    "int32" -> """5""",
    "int64" -> """9000000000""",
    "number" -> """1.5""",
    "double" -> """2.5""",
    "float" -> """0.5""",
    "decimal" -> """1.25""",
    "boolean" -> """true""",
    "enumRef" -> """"in transit"""",
    "enumInline" -> """"extra large"""",
    "integerEnumRef" -> """2""",
    "integerEnumInline" -> """4""",
    "numberEnumRef" -> """1.5""",
    "const" -> """"v1"""",
    "alias" -> """"Ace"""",
    "nullable" -> """"a note"""",
    "typeArray" -> """"either"""",
    "primitives" -> """5""",
    "formats" -> """"2024-01-02"""",
    "enums" -> """"paid"""",
    "stringOrArray" -> """"just one"""",
    "stringOrObject" -> """"nowhere"""",
    "strings" -> """["green apple","pear, ripe"]""",
    "integers" -> """[1,2]""",
    "dates" -> """["2024-01-02","2024-01-03"]""",
    "enumRefs" -> """["paid","in transit"]""",
    "enumInlines" -> """["sms","email"]""",
    "integerEnumRefs" -> """[1,2]""",
    "uniqueStrings" -> """["apple"]""",
    "arrayAlias" -> """[7,8]""",
    "decimalTexts" -> """["1.10","2.20"]""",
    "nullables" -> """["apple",null,"pear"]""",
    "unions" -> """["apple",1]""",
    "arrayOrString" -> """["apple","ripe plum"]""",
    "map" -> """{"home":"good day"}""",
    "integerMap" -> """{"home":3}""",
    "nullableMap" -> """{"home":3,"work":null}""",
    "mapAlias" -> """{"work":"good night"}""",
    "object" -> """{"number":1,"street":"Elm Street"}""",
    "allOf" -> """{"number":1,"street":"Elm","gift":true}""",
    "objectInline" -> """{"quantity":9}""",
    "objectOrString" -> """{"number":1,"street":"Elm"}""",
    "objects" -> """{"type":"person","name":"Ada"}""",
    "anyOf" -> """{"type":"friend","name":"Ada"}""",
    "orNull" -> """{"number":1}""",
    "objectArray" -> """[{"number":1,"street":"Elm"},{"number":2}]""",
    "nullableObjects" -> """[{"number":1,"street":"Elm"},null]""",
    "arrays" -> """[[1],[2,3]]""",
    "unionArray" -> """[{"type":"person","name":"Ada"},{"type":"company","employees":1}]""",
    "objectMap" -> """{"home":{"number":1}}""",
    "unionMap" -> """{"home":{"type":"company","employees":1}}""",
    "recursive" -> """{"id":1,"children":[{"id":2}]}""",
    "freeForm" -> """{"tags":[1,{"note":null}]}""")

  // ---- what no style can carry ------------------------------------------------------------
  rejected("string") {
    val value: String = null.asInstanceOf[String]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("dateTime") {
    val value: OffsetDateTime = null.asInstanceOf[OffsetDateTime]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("date") {
    val value: LocalDate = null.asInstanceOf[LocalDate]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("uuid") {
    val value: UUID = null.asInstanceOf[UUID]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("uri") {
    val value: URI = null.asInstanceOf[URI]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("byte") {
    val value: Array[Byte] = null.asInstanceOf[Array[Byte]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("base64") {
    val value: Array[Byte] = null.asInstanceOf[Array[Byte]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("email") {
    val value: String = null.asInstanceOf[String]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("password") {
    val value: String = null.asInstanceOf[String]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("decimalText") {
    val value: BigDecimal = null.asInstanceOf[BigDecimal]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("integer") {
    val value: Int = null.asInstanceOf[Int]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("int32") {
    val value: Int = null.asInstanceOf[Int]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("int64") {
    val value: Long = null.asInstanceOf[Long]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("number") {
    val value: Double = null.asInstanceOf[Double]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("double") {
    val value: Double = null.asInstanceOf[Double]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("float") {
    val value: Float = null.asInstanceOf[Float]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("decimal") {
    val value: Double = null.asInstanceOf[Double]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("boolean") {
    val value: Boolean = null.asInstanceOf[Boolean]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("enumRef") {
    val value: OrderStatus = null.asInstanceOf[OrderStatus]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("enumInline") {
    val value: String = null.asInstanceOf[String]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("integerEnumRef") {
    val value: Priority = null.asInstanceOf[Priority]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("integerEnumInline") {
    val value: Int = null.asInstanceOf[Int]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("numberEnumRef") {
    val value: Scale = null.asInstanceOf[Scale]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("const") {
    val value: String = null.asInstanceOf[String]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("alias") {
    val value: String = null.asInstanceOf[String]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("nullable") {
    val value: String = null.asInstanceOf[String]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("typeArray") {
    val value: String | Int = null.asInstanceOf[String | Int]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("primitives") {
    val value: String | Int = null.asInstanceOf[String | Int]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("formats") {
    val value: UUID | LocalDate = null.asInstanceOf[UUID | LocalDate]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("enums") {
    val value: OrderStatus | Priority = null.asInstanceOf[OrderStatus | Priority]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("stringOrArray") {
    val value: String | Seq[String] = null.asInstanceOf[String | Seq[String]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("strings") {
    val value: Seq[String] = null.asInstanceOf[Seq[String]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("integers") {
    val value: Seq[Int] = null.asInstanceOf[Seq[Int]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("dates") {
    val value: Seq[LocalDate] = null.asInstanceOf[Seq[LocalDate]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("enumRefs") {
    val value: Seq[OrderStatus] = null.asInstanceOf[Seq[OrderStatus]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("enumInlines") {
    val value: Seq[EnumInlinesEverywhereEnums.RequestBody] = null.asInstanceOf[Seq[EnumInlinesEverywhereEnums.RequestBody]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("integerEnumRefs") {
    val value: Seq[Priority] = null.asInstanceOf[Seq[Priority]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("uniqueStrings") {
    val value: Set[String] = null.asInstanceOf[Set[String]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("arrayAlias") {
    val value: Seq[Int] = null.asInstanceOf[Seq[Int]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("decimalTexts") {
    val value: Seq[BigDecimal] = null.asInstanceOf[Seq[BigDecimal]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("nullables") {
    val value: Seq[Option[String]] = null.asInstanceOf[Seq[Option[String]]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("unions") {
    val value: Seq[String | Int] = null.asInstanceOf[Seq[String | Int]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("arrayOrString") {
    val value: String | Seq[String] = null.asInstanceOf[String | Seq[String]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""))
  }
  rejected("objectArray") {
    val value: Seq[Address] = null.asInstanceOf[Seq[Address]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.SIMPLE, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.SIMPLE, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.LABEL, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.LABEL, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.MATRIX, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.MATRIX, true)"""),
      typeCheckErrors("""ParamEncoding.header("v", value, true)"""),
      typeCheckErrors("""ParamEncoding.cookie("v", value, true)"""),
      typeCheckErrors("""ParamEncoding.header("v", value, false)"""),
      typeCheckErrors("""ParamEncoding.cookie("v", value, false)"""))
  }
  rejected("nullableObjects") {
    val value: Seq[Option[Address]] = null.asInstanceOf[Seq[Option[Address]]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.SIMPLE, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.SIMPLE, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.LABEL, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.LABEL, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.MATRIX, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.MATRIX, true)"""),
      typeCheckErrors("""ParamEncoding.header("v", value, true)"""),
      typeCheckErrors("""ParamEncoding.cookie("v", value, true)"""),
      typeCheckErrors("""ParamEncoding.header("v", value, false)"""),
      typeCheckErrors("""ParamEncoding.cookie("v", value, false)"""))
  }
  rejected("arrays") {
    val value: Seq[Seq[Int]] = null.asInstanceOf[Seq[Seq[Int]]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.SIMPLE, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.SIMPLE, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.LABEL, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.LABEL, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.MATRIX, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.MATRIX, true)"""),
      typeCheckErrors("""ParamEncoding.header("v", value, true)"""),
      typeCheckErrors("""ParamEncoding.cookie("v", value, true)"""),
      typeCheckErrors("""ParamEncoding.header("v", value, false)"""),
      typeCheckErrors("""ParamEncoding.cookie("v", value, false)"""))
  }
  rejected("unionArray") {
    val value: Seq[Contact] = null.asInstanceOf[Seq[Contact]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.SIMPLE, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.SIMPLE, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.LABEL, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.LABEL, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.MATRIX, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.MATRIX, true)"""),
      typeCheckErrors("""ParamEncoding.header("v", value, true)"""),
      typeCheckErrors("""ParamEncoding.cookie("v", value, true)"""),
      typeCheckErrors("""ParamEncoding.header("v", value, false)"""),
      typeCheckErrors("""ParamEncoding.cookie("v", value, false)"""))
  }
  rejected("objectMap") {
    val value: Map[String, Address] = null.asInstanceOf[Map[String, Address]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.SIMPLE, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.SIMPLE, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.LABEL, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.LABEL, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.MATRIX, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.MATRIX, true)"""),
      typeCheckErrors("""ParamEncoding.header("v", value, true)"""),
      typeCheckErrors("""ParamEncoding.cookie("v", value, true)"""),
      typeCheckErrors("""ParamEncoding.header("v", value, false)"""),
      typeCheckErrors("""ParamEncoding.cookie("v", value, false)"""))
  }
  rejected("unionMap") {
    val value: Map[String, Contact] = null.asInstanceOf[Map[String, Contact]]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.SIMPLE, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.SIMPLE, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.LABEL, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.LABEL, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.MATRIX, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.MATRIX, true)"""),
      typeCheckErrors("""ParamEncoding.header("v", value, true)"""),
      typeCheckErrors("""ParamEncoding.cookie("v", value, true)"""),
      typeCheckErrors("""ParamEncoding.header("v", value, false)"""),
      typeCheckErrors("""ParamEncoding.cookie("v", value, false)"""))
  }
  rejected("recursive") {
    val value: Category = null.asInstanceOf[Category]
    Seq(
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.FORM, true)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.FORM, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.SPACEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.PIPEDELIMITED, false)"""),
      typeCheckErrors("""ParamEncoding.query("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.multipart("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.urlencoded("v", value, FormStyleFormat.DEEPOBJECT, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.SIMPLE, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.SIMPLE, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.LABEL, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.LABEL, true)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.MATRIX, false)"""),
      typeCheckErrors("""ParamEncoding.path("v", value, PathStyleFormat.MATRIX, true)"""),
      typeCheckErrors("""ParamEncoding.header("v", value, true)"""),
      typeCheckErrors("""ParamEncoding.cookie("v", value, true)"""),
      typeCheckErrors("""ParamEncoding.header("v", value, false)"""),
      typeCheckErrors("""ParamEncoding.cookie("v", value, false)"""))
  }
