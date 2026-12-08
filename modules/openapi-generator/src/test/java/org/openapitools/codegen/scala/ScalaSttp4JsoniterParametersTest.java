package org.openapitools.codegen.scala;

import io.swagger.parser.OpenAPIParser;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.parser.core.models.ParseOptions;
import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.languages.ScalaSttp4JsoniterClientCodegen;
import org.testng.annotations.DataProvider;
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

    /** The same parameters written as OpenAPI 3.0.3 and 3.1.0. */
    @DataProvider(name = "parameterSpecs")
    public Object[][] parameterSpecs() {
        return new Object[][]{
                {"src/test/resources/3_0/scala/scala-sttp4-jsoniter/parameters.yaml"},
                {"src/test/resources/3_1/scala/scala-sttp4-jsoniter/parameters.yaml"},
        };
    }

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

    @Test(dataProvider = "parameterSpecs")
    public void queryParamsPassTheirStyle(String spec) throws IOException {
        Path api = generate(spec).resolve("api/DefaultApi.scala");

        assertFileContains(api,
                "import org.openapitools.client.core.ParamEncoding",
                ".addQuerySegments(ParamEncoding.query(\"q\", `q`, FormStyleFormat.FORM, true))",
                ".addQuerySegments(ParamEncoding.query(\"ids\", ids, FormStyleFormat.FORM, false))",
                ".addQuerySegments(ParamEncoding.query(\"tags\", tags, FormStyleFormat.PIPEDELIMITED, false))",
                ".addQuerySegments(ParamEncoding.query(\"status\", status, FormStyleFormat.FORM, true))",
                ".addQuerySegments(ParamEncoding.query(\"flat\", flat, FormStyleFormat.FORM, true))",
                ".addQuerySegments(ParamEncoding.query(\"filter\", filter, FormStyleFormat.DEEPOBJECT, true))");
    }

    @Test(dataProvider = "parameterSpecs")
    public void pathHeaderAndCookieParamsUseTheMacro(String spec) throws IOException {
        Path api = generate(spec).resolve("api/DefaultApi.scala");

        assertFileContains(api,
                "val idPathParam = ParamEncoding.path(\"id\", id, PathStyleFormat.SIMPLE, false)",
                "val labelsPathParam = ParamEncoding.path(\"labels\", labels, PathStyleFormat.LABEL, true)",
                ".headers(ParamEncoding.header(\"X-Ids\", xIds, false))",
                ".headers(ParamEncoding.header(\"X-Flat\", xFlat, true))",
                // cookies are sent whether or not the operation has auth methods
                ".cookies(ParamEncoding.cookie(\"session\", session, true)*)",
                ".cookies(ParamEncoding.cookie(\"prefs\", prefs, false)*)");
    }

    @Test(dataProvider = "parameterSpecs")
    public void jsonContentParamsAreSentAsJsonInEveryLocation(String spec) throws IOException {
        Path api = generate(spec).resolve("api/DefaultApi.scala");

        assertFileContains(api,
                "def jsonContent(where: Flat, filter: Option[Flat] = scala.None, xFilter: Option[Flat] = scala.None, state: Option[Flat] = scala.None, ids: Option[Seq[Int]] = scala.None)",
                ".addQuerySegments(ParamEncoding.queryJson(\"ids\", ids))",
                "val wherePathParam = ParamEncoding.pathJson(where)",
                ".addQuerySegments(ParamEncoding.queryJson(\"filter\", filter))",
                ".headers(ParamEncoding.headerJson(\"X-Filter\", xFilter))",
                // a +json media type counts as JSON too
                ".cookies(ParamEncoding.cookieJson(\"state\", state)*)");
    }

    @Test(dataProvider = "parameterSpecs")
    public void enumWireValuesAreScalaStringLiterals(String spec) throws IOException {
        Path models = generate(spec).resolve("model");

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

    @Test(dataProvider = "parameterSpecs")
    public void enumUnknownDefaultCaseGivesStringEnumsAFallback(String spec) throws IOException {
        Path client = generate(spec, Map.of(CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE, "true"));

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

    @Test(dataProvider = "parameterSpecs")
    public void stringEnumsHaveNoFallbackByDefault(String spec) throws IOException {
        Path models = generate(spec).resolve("model");

        assertFileNotContains(models.resolve("Tricky.scala"), "unknown_default_open_api", "withUnknownCase");
    }

    @Test(dataProvider = "parameterSpecs")
    public void allowReservedIsPassedToTheQueryEncoder(String spec) throws IOException {
        Path api = generate(spec).resolve("api/DefaultApi.scala");

        assertFileContains(api,
                ".addQuerySegments(ParamEncoding.query(\"cursor\", cursor, FormStyleFormat.FORM, true, allowReserved = true))",
                ".addQuerySegments(ParamEncoding.query(\"order\", order, FormStyleFormat.FORM, true))");
    }

    @Test(dataProvider = "parameterSpecs")
    public void reservedHeaderNamesAreIgnored(String spec) throws IOException {
        Path api = generate(spec).resolve("api/DefaultApi.scala");

        // the spec: a header parameter named Accept, Content-Type or Authorization SHALL be ignored
        assertFileNotContains(api, "\"Accept\"", "\"authorization\"", "\"Content-Type\"",
                "accept: Option", "authorization: Option", "contentType: Option");
    }

    @Test(dataProvider = "parameterSpecs")
    public void formAndMultipartFieldsUseTheMacro(String spec) throws IOException {
        Path api = generate(spec).resolve("api/DefaultApi.scala");

        assertFileContains(api,
                "ParamEncoding.form(\"name\", name, FormStyleFormat.FORM, false)",
                "ParamEncoding.form(\"values\", values, FormStyleFormat.FORM, false)",
                "meta.map(value => multipart(\"meta\", ParamEncoding.json(value)).contentType(sttp.model.MediaType.ApplicationJson))");
    }

    @Test(dataProvider = "parameterSpecs")
    public void theOldSerializersAreGone(String spec) throws IOException {
        Path client = generate(spec);

        assertFileNotContains(client.resolve("api/DefaultApi.scala"),
                "FormSerializable", "HeaderSerializable", "PathSerializable", "CookieSerializable");
        assertFileNotContains(client.resolve("core/Helpers.scala"),
                "FormSerializable", "HeaderSerializable", "PathSerializer", "CookieSerializable",
                "type Primitive", "checkFields");
        assertFileContains(client.resolve("core/Helpers.scala"),
                "enum FormStyleFormat:", "enum PathStyleFormat:", "object Helpers:");
    }

    @Test(dataProvider = "parameterSpecs")
    public void macroAndRuntimeCoreAreGenerated(String spec) throws IOException {
        Path core = generate(spec).resolve("core");

        assertFileContains(core.resolve("ParamEncoding.scala"),
                "package org.openapitools.client.core",
                "object ParamEncoding:",
                "inline def query[T]", "inline def form[T]", "inline def header[T]",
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

    /** An optional parameter with a default in the spec is left out unless given; the server applies the default. */
    @Test(dataProvider = "parameterSpecs")
    public void optionalParamsWithASpecDefaultCanBeOmitted(String spec) throws IOException {
        Path api = generate(spec).resolve("api/DefaultApi.scala");

        assertFileContains(api, "def listPages(limit: Option[Int] = scala.None, order: Option[String] = scala.None, sort: Option[ListPagesEnums.Sort] = scala.None, cursor: Option[String] = scala.None)");
    }

    @Test(dataProvider = "parameterSpecs")
    public void wireNamesComeFromTheModel(String spec) throws IOException {
        // the macro reads @named, so the key is snake_name, not the Scala field name
        Path flat = generate(spec).resolve("model/Flat.scala");

        assertFileContains(flat, "@named(\"snake_name\") snakeName: Option[String]");
    }

    /**
     * The Style Examples table of OpenAPI 3.1.1 / 3.2.0, one operation per cell. The 3.0 and 3.1
     * versions of the spec must give the same client; the serialized values themselves are tested
     * in samples/client/others/scala-sttp4-jsoniter-style-examples.
     */
    @Test
    public void styleExamplesGenerateTheSameApiFrom30And31() throws IOException {
        Path api30 = generate("src/test/resources/3_0/scala/scala-sttp4-jsoniter/style-examples.yaml").resolve("api/StylesApi.scala");
        Path api31 = generate("src/test/resources/3_1/scala/scala-sttp4-jsoniter/style-examples.yaml").resolve("api/StylesApi.scala");

        org.testng.Assert.assertEquals(Files.readString(api31), Files.readString(api30));
        assertFileContains(api31,
                "ParamEncoding.path(\"color\", color, PathStyleFormat.MATRIX, false)",
                "ParamEncoding.path(\"color\", color, PathStyleFormat.LABEL, true)",
                "ParamEncoding.path(\"color\", color, PathStyleFormat.SIMPLE, false)",
                ".headers(ParamEncoding.header(\"color\", color, true))",
                ".addQuerySegments(ParamEncoding.query(\"color\", color, FormStyleFormat.SPACEDELIMITED, false))",
                ".addQuerySegments(ParamEncoding.query(\"color\", color, FormStyleFormat.PIPEDELIMITED, false))",
                ".addQuerySegments(ParamEncoding.query(\"color\", color, FormStyleFormat.DEEPOBJECT, true))",
                ".cookies(ParamEncoding.cookie(\"color\", color, true)*)",
                ".cookies(ParamEncoding.cookie(\"color\", color, false)*)");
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
                ".addQuerySegments(ParamEncoding.query(\"status\", status, FormStyleFormat.FORM, true))");
    }

    /** An array of inline enums too; an enum from components keeps its model. */
    @Test(dataProvider = "parameterSpecs")
    public void enumArrayParamsAreTyped(String spec) throws IOException {
        Path api = generate(spec.replace("parameters.yaml", "style-examples.yaml")).resolve("api/StylesApi.scala");
        assertFileContains(api,
                "def queryFormNoexplodeEnumArray(color: Seq[QueryFormNoexplodeEnumArrayEnums.Color])",
                "def pathSimpleNoexplodeEnum(color: PathSimpleNoexplodeEnumEnums.Color)",
                "    case `grey:light`");

        Path refs = generate(spec).resolve("api/DefaultApi.scala");
        assertFileContains(refs, "status: Seq[Status]");
        assertFileNotContains(refs, "Enums.Status");
    }

    /**
     * The URL is built from path segments that are already percent-encoded: the spec's literal
     * text here, parameter values by ParamEncoding.path, so sttp does not encode them again.
     */
    @Test(dataProvider = "parameterSpecs")
    public void pathSegmentsArePercentEncodedOnce(String spec) throws IOException {
        Path api = generate(spec).resolve("api/DefaultApi.scala");
        assertFileContains(api,
                "ParamEncoding.url(baseUrl, \"items\", idPathParam, labelsPathParam)",
                "ParamEncoding.url(baseUrl, \"files\", s\"${namePathParam}.${extPathParam}\", \"raw%20$data\", \"\")");
        assertFileNotContains(api, "uri\"$baseUrl");
    }
}
