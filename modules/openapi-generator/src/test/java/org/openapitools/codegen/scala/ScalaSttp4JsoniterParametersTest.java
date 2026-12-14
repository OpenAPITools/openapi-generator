package org.openapitools.codegen.scala;

import io.swagger.parser.OpenAPIParser;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.parser.core.models.ParseOptions;
import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.languages.ScalaSttp4JsoniterClientCodegen;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Collections;
import java.util.Map;

import static org.openapitools.codegen.TestUtils.assertFileContains;
import static org.openapitools.codegen.TestUtils.assertFileNotContains;

/**
 * Parameters in every location are serialized by the {@code ParamEncoding} macros: they derive
 * the encoding at compile time, check it against the location and style, and report every
 * problem at once.
 */
public class ScalaSttp4JsoniterParametersTest {

    /** The parameters under test (OpenAPI 3.1). */
    private static final String SPEC = "src/test/resources/3_1/scala/scala-sttp4-jsoniter/parameters.yaml";

    private Path generate(String spec) throws IOException {
        return generate(spec, Collections.emptyMap());
    }

    private Path generate(String spec, Map<String, Object> properties) throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser().readLocation(spec, null, new ParseOptions()).getOpenAPI();

        ScalaSttp4JsoniterClientCodegen codegen = new ScalaSttp4JsoniterClientCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().putAll(properties);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.API_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.API_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.SUPPORTING_FILES, "true");
        generator.opts(input).generate();

        return output.toPath().resolve("src/main/scala/org/openapitools/client");
    }

    @Test
    public void queryParamsPassTheirStyle() throws IOException {
        Path api = generate(SPEC).resolve("api/DefaultApi.scala");

        assertFileContains(api,
                "import org.openapitools.client.core.ParamEncoding",
                ".addQuerySegments(ParamEncoding.query(\"q\", `q`, ParamStyle.FORM, true))",
                ".addQuerySegments(ParamEncoding.query(\"ids\", ids, ParamStyle.FORM, false))",
                ".addQuerySegments(ParamEncoding.query(\"tags\", tags, ParamStyle.PIPEDELIMITED, false))",
                ".addQuerySegments(ParamEncoding.query(\"status\", status, ParamStyle.FORM, true))",
                ".addQuerySegments(ParamEncoding.query(\"flat\", flat, ParamStyle.FORM, true))",
                ".addQuerySegments(ParamEncoding.query(\"filter\", filter, ParamStyle.DEEPOBJECT, true))");
    }

    @Test
    public void pathHeaderAndCookieParamsUseTheMacro() throws IOException {
        Path api = generate(SPEC).resolve("api/DefaultApi.scala");

        assertFileContains(api,
                "val idPathParam = ParamEncoding.path(\"id\", id, ParamStyle.SIMPLE, false)",
                "val labelsPathParam = ParamEncoding.path(\"labels\", labels, ParamStyle.LABEL, true)",
                ".headers(ParamEncoding.header(\"X-Ids\", xIds, false))",
                ".headers(ParamEncoding.header(\"X-Flat\", xFlat, true))",
                // cookies are sent whether or not the operation has auth methods
                ".addCookies(ParamEncoding.cookie(\"session\", session, true))",
                ".addCookies(ParamEncoding.cookie(\"prefs\", prefs, false))");
    }

    @Test
    public void jsonContentParamsAreSentAsJsonInEveryLocation() throws IOException {
        Path api = generate(SPEC).resolve("api/DefaultApi.scala");

        assertFileContains(api,
                "def jsonContent(where: Flat, filter: Option[Flat] = scala.None, xFilter: Option[Flat] = scala.None, state: Option[Flat] = scala.None, ids: Option[Seq[Int]] = scala.None)",
                ".addQuerySegments(ParamEncoding.queryJson(\"ids\", ids))",
                "val wherePathParam = ParamEncoding.pathJson(where)",
                ".addQuerySegments(ParamEncoding.queryJson(\"filter\", filter))",
                ".headers(ParamEncoding.headerJson(\"X-Filter\", xFilter))",
                // a +json media type counts as JSON too
                ".addCookies(ParamEncoding.cookieJson(\"state\", state))");
    }

    @Test
    public void enumWireValuesAreScalaStringLiterals() throws IOException {
        Path models = generate(SPEC).resolve("model");

        // neither HTML-escaped nor left raw: quotes and backslashes are escaped for Scala
        assertFileContains(models.resolve("Tricky.scala"),
                "case `a&b`",
                "case `say \"hi\"`",
                "case `back\\\\slash`",
                "\"a&b\",",
                "\"say \\\"hi\\\"\",",
                "\"back\\\\slash\",",
                "\"it's\",",
                // a line break or tab is escaped in the name; a backtick cannot be, so it is replaced
                "case `two\\nlines`",
                "case `tab\\there`",
                "case `tick\\u02cbtock`",
                "\"tick`tock\",",
                "\"two\\nlines\",",
                "\"tab\\there\",");
        assertFileContains(models.resolve("TrickyHolder.scala"),
                "case `a&b`",
                "\"say \\\"hi\\\"\",");
        assertFileNotContains(models.resolve("Tricky.scala"), "&amp;", "&quot;", "&#39;");
    }

    @Test
    public void enumUnknownDefaultCaseGivesStringEnumsAFallback() throws IOException {
        Path client = generate(SPEC, Map.of(CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE, "true"));

        assertFileContains(client.resolve("model/Tricky.scala"),
                "case `unknown_default_open_api`",
                "EnumCodec.withUnknownCase(",
                "Tricky.`unknown_default_open_api`,",
                "\"unknown_default_open_api\",");
        assertFileContains(client.resolve("model/TrickyHolder.scala"),
                "case `unknown_default_open_api`",
                "EnumCodec.withUnknownCase(");
        // a parameter is only sent: no fallback case to send by mistake
        Path api = client.resolve("api/DefaultApi.scala");
        assertFileContains(api, "object ListPagesEnums:", "enum Sort:");
        assertFileNotContains(api, "unknown_default_open_api", "withUnknownCase");
    }

    @Test
    public void stringEnumsHaveNoFallbackByDefault() throws IOException {
        Path models = generate(SPEC).resolve("model");

        assertFileNotContains(models.resolve("Tricky.scala"), "unknown_default_open_api", "withUnknownCase");
    }

    @Test
    public void allowReservedIsPassedToTheQueryEncoder() throws IOException {
        Path api = generate(SPEC).resolve("api/DefaultApi.scala");

        assertFileContains(api,
                ".addQuerySegments(ParamEncoding.query(\"cursor\", cursor, ParamStyle.FORM, true, allowReserved = true))",
                ".addQuerySegments(ParamEncoding.query(\"order\", order, ParamStyle.FORM, true))");
    }

    @Test
    public void reservedHeaderNamesAreIgnored() throws IOException {
        Path api = generate(SPEC).resolve("api/DefaultApi.scala");

        // the SPEC: a header parameter named Accept, Content-Type or Authorization SHALL be ignored
        assertFileNotContains(api, "\"Accept\"", "\"authorization\"", "\"Content-Type\"",
                "accept: Option", "authorization: Option", "contentType: Option");
    }

    @Test
    public void formAndMultipartFieldsUseTheMacro() throws IOException {
        Path api = generate(SPEC).resolve("api/DefaultApi.scala");

        // no Encoding Object for these fields: the SPEC's defaults, style=form and explode=true
        assertFileContains(api,
                "ParamEncoding.urlencoded(\"name\", name, ParamStyle.FORM, true)",
                "ParamEncoding.urlencoded(\"values\", values, ParamStyle.FORM, true)",
                "meta.map(value => multipart(\"meta\", ParamEncoding.json(value)).contentType(sttp.model.MediaType.ApplicationJson))");
    }

    @Test
    public void theOldSerializersAreGone() throws IOException {
        Path client = generate(SPEC);

        assertFileNotContains(client.resolve("api/DefaultApi.scala"),
                "FormSerializable", "HeaderSerializable", "PathSerializable", "CookieSerializable");
        assertFileNotContains(client.resolve("core/Helpers.scala"),
                "FormSerializable", "HeaderSerializable", "PathSerializer", "CookieSerializable",
                "type Primitive", "checkFields");
        assertFileContains(client.resolve("core/Helpers.scala"),
                "enum ParamStyle(val specName: String):",
                "case SPACEDELIMITED extends ParamStyle(\"spaceDelimited\")",
                "enum ParamStyle(val specName: String):", "object Helpers:");
    }

    @Test
    public void macroAndRuntimeCoreAreGenerated() throws IOException {
        Path core = generate(SPEC).resolve("core");

        assertFileContains(core.resolve("ParamEncoding.scala"),
                "package org.openapitools.client.core",
                "object ParamEncoding:",
                "inline def query[T]", "inline def multipart[T]", "inline def header[T]",
                "inline def path[T]", "inline def cookie[T]",
                "private final class EncoderDerivation(using val q: Quotes):",
                "        useBuiltInSupport,", "        useImplicitWhenAvailable,", "        handleAsSealed",
                "com.github.plokhotnyuk.jsoniter_scala.macros.named");
        assertFileContains(core.resolve("EnumCodec.scala"),
                "package org.openapitools.client.core",
                "final class EnumCodec[A <: scala.reflect.Enum] private (values: Array[A], unknown: A | Null, wireValues: Seq[String])",
                "def withUnknownCase[A <: scala.reflect.Enum](values: Array[A], unknown: A, wireValues: String*): EnumCodec[A]");
        assertFileContains(core.resolve("ParamValue.scala"),
                "package org.openapitools.client.core",
                "enum ParamValue:",
                "trait ParamEncoder[T]:",
                "def query(", "def header(", "def path(", "def cookie(");
    }

    /** An optional parameter with a default in the SPEC is left out unless given; the server applies the default. */
    @Test
    public void optionalParamsWithASpecDefaultCanBeOmitted() throws IOException {
        Path api = generate(SPEC).resolve("api/DefaultApi.scala");

        assertFileContains(api, "def listPages(limit: Option[Int] = scala.None, order: Option[String] = scala.None, sort: Option[ListPagesEnums.Sort] = scala.None, cursor: Option[String] = scala.None)");
    }

    @Test
    public void wireNamesComeFromTheModel() throws IOException {
        // the macro reads @named, so the key is snake_name, not the Scala field name
        Path flat = generate(SPEC).resolve("model/Flat.scala");

        assertFileContains(flat, "@named(\"snake_name\") snakeName: Option[String]");
    }

    /**
     * The Style Examples table of OpenAPI 3.1.1 / 3.2.0, one operation per cell: each passes its
     * style and explode. The serialized values themselves are tested in
     * samples/client/others/scala-sttp4-jsoniter-style-examples.
     */
    @Test
    public void styleExamplesPassTheirStyleAndExplode() throws IOException {
        Path api = generate("src/test/resources/3_1/scala/scala-sttp4-jsoniter/style-examples.yaml").resolve("api/StylesApi.scala");

        assertFileContains(api,
                "ParamEncoding.path(\"color\", color, ParamStyle.MATRIX, false)",
                "ParamEncoding.path(\"color\", color, ParamStyle.LABEL, true)",
                "ParamEncoding.path(\"color\", color, ParamStyle.SIMPLE, false)",
                ".headers(ParamEncoding.header(\"color\", color, true))",
                ".addQuerySegments(ParamEncoding.query(\"color\", color, ParamStyle.SPACEDELIMITED, false))",
                ".addQuerySegments(ParamEncoding.query(\"color\", color, ParamStyle.PIPEDELIMITED, false))",
                ".addQuerySegments(ParamEncoding.query(\"color\", color, ParamStyle.DEEPOBJECT, true))",
                ".addCookies(ParamEncoding.cookie(\"color\", color, true))",
                ".addCookies(ParamEncoding.cookie(\"color\", color, false))");
    }

    /** An inline enum parameter gets a Scala enum of its own that carries the wire values. */
    @Test
    public void inlineEnumParamsGetTheirOwnEnum() throws IOException {
        Path api = generate("src/test/resources/3_1/enum-wire-value.yaml").resolve("api/DefaultApi.scala");

        assertFileContains(api,
                "def testEnum(status: Option[TestEnumEnums.Status] = scala.None)",
                "object TestEnumEnums:",
                "  enum Status:",
                "    case `in-progress`",
                "given statusCodec: JsonValueCodec[Status] = org.openapitools.client.core.EnumCodec(",
                "      Status.values,",
                "      \"in-progress\",",
                ".addQuerySegments(ParamEncoding.query(\"status\", status, ParamStyle.FORM, true))");
    }

    /** An array of inline enums too; an enum from components keeps its model. */
    @Test
    public void enumArrayParamsAreTyped() throws IOException {
        Path api = generate(SPEC.replace("parameters.yaml", "style-examples.yaml")).resolve("api/StylesApi.scala");
        assertFileContains(api,
                "def queryFormNoexplodeEnumArray(color: Seq[QueryFormNoexplodeEnumArrayEnums.Color])",
                "def pathSimpleNoexplodeEnum(color: PathSimpleNoexplodeEnumEnums.Color)",
                "    case `grey:light`");

        Path refs = generate(SPEC).resolve("api/DefaultApi.scala");
        assertFileContains(refs, "status: Seq[Status]");
        assertFileNotContains(refs, "Enums.Status");
    }

    /**
     * The URL is built from path segments that are already percent-encoded: the SPEC's literal
     * text here, parameter values by ParamEncoding.path, so sttp does not encode them again.
     */
    @Test
    public void pathSegmentsArePercentEncodedOnce() throws IOException {
        Path api = generate(SPEC).resolve("api/DefaultApi.scala");
        assertFileContains(api,
                "ParamEncoding.url(baseUri, \"items\", idPathParam, labelsPathParam)",
                "ParamEncoding.url(baseUri, \"files\", s\"${namePathParam}.${extPathParam}\", \"raw%20$data\", \"\")");
        assertFileNotContains(api, "uri\"$baseUrl");
    }

    /** The base URL is parsed once, by the API, not again for every request. */
    @Test
    public void theBaseUrlIsParsedOnce() throws IOException {
        Path api = generate(SPEC).resolve("api/DefaultApi.scala");
        assertFileContains(api, "private val baseUri = sttp.model.Uri.unsafeParse(baseUrl)");
        assertFileNotContains(api, "ParamEncoding.url(baseUrl");
    }
}
