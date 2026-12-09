package org.openapitools.client

import sttp.client4.*
import org.openapitools.client.api.*
import org.openapitools.client.model.Color

/** The Style Examples table of OpenAPI 3.1.1 and 3.2.0, cell by cell: parameter `color` set to
  * the empty string, "blue", ["blue", "black", "brown"] or {"R": 100, "G": 200, "B": 150}.
  * Each test reads the request the client builds; nothing is sent.
  *
  *  - Query cells are compared exactly as the table writes them, percent-encoded (a space as
  *    `%20`, per RFC 6570). The table's leading `?` (3.1.1) is not part of the value.
  *  - Cookie cells follow 3.2.0's `cookie` rows. Our cookies use the default `form` style, which
  *    also percent-encodes values; these values need no encoding, so both styles give the same.
  *  - 3.0.3 differs in one cell, label/false/array (`.blue.black.brown`); 3.1.1 corrected it to
  *    `.blue,black,brown`, which is what RFC 6570 specifies.
  */
class StyleExamplesSuite extends munit.FunSuite:

  private val api    = StylesApi()
  private val empty  = ""
  private val string = "blue"
  private val array  = Seq("blue", "black", "brown")
  private val obj    = Color(R = 100, G = 200, B = 150)

  /** What follows the operation's fixed path: the serialized path parameter. */
  private def pathValue(r: Request[?], prefix: String): String =
    val s = r.uri.toString
    assert(s.startsWith(s"http://localhost$prefix/"), s)
    s.stripPrefix(s"http://localhost$prefix/")

  private def query(r: Request[?]): String =
    r.uri.toString.split("\\?", 2).lift(1).getOrElse("")

  private def header(r: Request[?]): Option[String] = r.headers.find(_.is("color")).map(_.value)

  private def cookie(r: Request[?]): Option[String] = r.headers.find(_.is("Cookie")).map(_.value)

  private def cell(name: String)(obtained: => Any, expected: Any)(using munit.Location): Unit =
    test(name)(assertEquals(obtained, expected))

  // ---- path: matrix ---------------------------------------------------------------
  cell("matrix  false undefined")(pathValue(api.pathMatrixNoexplodeString(empty), "/path/matrix/false/string"), ";color")
  cell("matrix  false string")(pathValue(api.pathMatrixNoexplodeString(string), "/path/matrix/false/string"), ";color=blue")
  cell("matrix  false array")(pathValue(api.pathMatrixNoexplodeArray(array), "/path/matrix/false/array"), ";color=blue,black,brown")
  cell("matrix  false object")(pathValue(api.pathMatrixNoexplodeObject(obj), "/path/matrix/false/object"), ";color=R,100,G,200,B,150")
  cell("matrix  true  undefined")(pathValue(api.pathMatrixExplodeString(empty), "/path/matrix/true/string"), ";color")
  cell("matrix  true  string")(pathValue(api.pathMatrixExplodeString(string), "/path/matrix/true/string"), ";color=blue")
  cell("matrix  true  array")(pathValue(api.pathMatrixExplodeArray(array), "/path/matrix/true/array"), ";color=blue;color=black;color=brown")
  cell("matrix  true  object")(pathValue(api.pathMatrixExplodeObject(obj), "/path/matrix/true/object"), ";R=100;G=200;B=150")

  // ---- path: label ----------------------------------------------------------------
  cell("label   false undefined")(pathValue(api.pathLabelNoexplodeString(empty), "/path/label/false/string"), ".")
  cell("label   false string")(pathValue(api.pathLabelNoexplodeString(string), "/path/label/false/string"), ".blue")
  cell("label   false array")(pathValue(api.pathLabelNoexplodeArray(array), "/path/label/false/array"), ".blue,black,brown")
  cell("label   false object")(pathValue(api.pathLabelNoexplodeObject(obj), "/path/label/false/object"), ".R,100,G,200,B,150")
  cell("label   true  undefined")(pathValue(api.pathLabelExplodeString(empty), "/path/label/true/string"), ".")
  cell("label   true  string")(pathValue(api.pathLabelExplodeString(string), "/path/label/true/string"), ".blue")
  cell("label   true  array")(pathValue(api.pathLabelExplodeArray(array), "/path/label/true/array"), ".blue.black.brown")
  cell("label   true  object")(pathValue(api.pathLabelExplodeObject(obj), "/path/label/true/object"), ".R=100.G=200.B=150")

  // ---- path: simple ---------------------------------------------------------------
  cell("simple  false undefined (path)")(pathValue(api.pathSimpleNoexplodeString(empty), "/path/simple/false/string"), "")
  cell("simple  false string (path)")(pathValue(api.pathSimpleNoexplodeString(string), "/path/simple/false/string"), "blue")
  cell("simple  false array (path)")(pathValue(api.pathSimpleNoexplodeArray(array), "/path/simple/false/array"), "blue,black,brown")
  cell("simple  false object (path)")(pathValue(api.pathSimpleNoexplodeObject(obj), "/path/simple/false/object"), "R,100,G,200,B,150")
  cell("simple  true  undefined (path)")(pathValue(api.pathSimpleExplodeString(empty), "/path/simple/true/string"), "")
  cell("simple  true  string (path)")(pathValue(api.pathSimpleExplodeString(string), "/path/simple/true/string"), "blue")
  cell("simple  true  array (path)")(pathValue(api.pathSimpleExplodeArray(array), "/path/simple/true/array"), "blue,black,brown")
  cell("simple  true  object (path)")(pathValue(api.pathSimpleExplodeObject(obj), "/path/simple/true/object"), "R=100,G=200,B=150")

  // ---- header: simple -------------------------------------------------------------
  cell("simple  false undefined (header)")(header(api.headerSimpleNoexplodeString(empty)), Some(""))
  cell("simple  false string (header)")(header(api.headerSimpleNoexplodeString(string)), Some("blue"))
  cell("simple  false array (header)")(header(api.headerSimpleNoexplodeArray(array)), Some("blue,black,brown"))
  cell("simple  false object (header)")(header(api.headerSimpleNoexplodeObject(obj)), Some("R,100,G,200,B,150"))
  cell("simple  true  undefined (header)")(header(api.headerSimpleExplodeString(empty)), Some(""))
  cell("simple  true  string (header)")(header(api.headerSimpleExplodeString(string)), Some("blue"))
  cell("simple  true  array (header)")(header(api.headerSimpleExplodeArray(array)), Some("blue,black,brown"))
  cell("simple  true  object (header)")(header(api.headerSimpleExplodeObject(obj)), Some("R=100,G=200,B=150"))

  // ---- query: form ----------------------------------------------------------------
  cell("form    false undefined")(query(api.queryFormNoexplodeString(empty)), "color=")
  cell("form    false string")(query(api.queryFormNoexplodeString(string)), "color=blue")
  cell("form    false array")(query(api.queryFormNoexplodeArray(array)), "color=blue,black,brown")
  cell("form    false object")(query(api.queryFormNoexplodeObject(obj)), "color=R,100,G,200,B,150")
  cell("form    true  undefined")(query(api.queryFormExplodeString(empty)), "color=")
  cell("form    true  string")(query(api.queryFormExplodeString(string)), "color=blue")
  cell("form    true  array")(query(api.queryFormExplodeArray(array)), "color=blue&color=black&color=brown")
  cell("form    true  object")(query(api.queryFormExplodeObject(obj)), "R=100&G=200&B=150")

  // ---- query: spaceDelimited, pipeDelimited, deepObject ---------------------------
  cell("spaceDelimited false array")(query(api.querySpaceDelimitedNoexplodeArray(array)), "color=blue%20black%20brown")
  cell("spaceDelimited false object")(query(api.querySpaceDelimitedNoexplodeObject(obj)), "color=R%20100%20G%20200%20B%20150")
  cell("pipeDelimited  false array")(query(api.queryPipeDelimitedNoexplodeArray(array)), "color=blue%7Cblack%7Cbrown")
  cell("pipeDelimited  false object")(query(api.queryPipeDelimitedNoexplodeObject(obj)), "color=R%7C100%7CG%7C200%7CB%7C150")
  cell("deepObject     true  object")(query(api.queryDeepObjectExplodeObject(obj)), "color%5BR%5D=100&color%5BG%5D=200&color%5BB%5D=150")
  cell("deepObject  default  object")(query(api.queryDeepObjectDefaultObject(obj)), "color%5BR%5D=100&color%5BG%5D=200&color%5BB%5D=150")

  // ---- cookie (3.2.0 `cookie` rows) -----------------------------------------------
  cell("cookie  false undefined")(cookie(api.cookieFormNoexplodeString(empty)), Some("color="))
  cell("cookie  false string")(cookie(api.cookieFormNoexplodeString(string)), Some("color=blue"))
  cell("cookie  false array")(cookie(api.cookieFormNoexplodeArray(array)), Some("color=blue,black,brown"))
  cell("cookie  false object")(cookie(api.cookieFormNoexplodeObject(obj)), Some("color=R,100,G,200,B,150"))
  cell("cookie  true  undefined")(cookie(api.cookieFormExplodeString(empty)), Some("color="))
  cell("cookie  true  string")(cookie(api.cookieFormExplodeString(string)), Some("color=blue"))
  cell("cookie  true  array")(cookie(api.cookieFormExplodeArray(array)), Some("color=blue; color=black; color=brown"))
  cell("cookie  true  object")(cookie(api.cookieFormExplodeObject(obj)), Some("R=100; G=200; B=150"))

  // ---- inline enums (not in the table) ---------------------------------------------
  // An inline enum parameter has its own Scala enum, <Operation>Enums.<Param>, and is sent
  // as its wire value; reserved characters in it are percent-encoded like any other value.
  cell("enum path   simple false")(
    pathValue(api.pathSimpleNoexplodeEnum(PathSimpleNoexplodeEnumEnums.Color.`grey:light`), "/path/simple/false/enum"), "grey%3Alight")
  cell("enum header simple false")(
    header(api.headerSimpleNoexplodeEnum(HeaderSimpleNoexplodeEnumEnums.Color.`grey:light`)), Some("grey:light"))
  cell("enum query  form   true")(
    query(api.queryFormExplodeEnum(QueryFormExplodeEnumEnums.Color.`sky-blue`)), "color=sky-blue")
  cell("enum query  form   true  array")(
    query(api.queryFormExplodeEnumArray(Seq(QueryFormExplodeEnumArrayEnums.Color.`blue`, QueryFormExplodeEnumArrayEnums.Color.`grey:light`))),
    "color=blue&color=grey%3Alight")
  cell("enum query  form   false array")(
    query(api.queryFormNoexplodeEnumArray(Seq(QueryFormNoexplodeEnumArrayEnums.Color.`blue`, QueryFormNoexplodeEnumArrayEnums.Color.`grey:light`))),
    "color=blue,grey%3Alight")
