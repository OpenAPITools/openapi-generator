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
import java.util.List;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import static org.openapitools.codegen.TestUtils.assertFileContains;
import static org.openapitools.codegen.TestUtils.assertFileNotContains;
import static org.testng.Assert.assertEquals;

/**
 * What the generator writes for features.yaml (OpenAPI 3.1), the spec of the
 * scala-sttp4-jsoniter-features samples, whose tests check the same code at runtime.
 */
public class ScalaSttp4JsoniterFeaturesTest {

    private static final String SPEC = "src/test/resources/3_1/scala/scala-sttp4-jsoniter/features.yaml";

    private Path generate() throws IOException {
        return generate(SPEC);
    }

    /** The codegen of the last generate call, to read what it warned of. */
    private ScalaSttp4JsoniterClientCodegen lastCodegen;

    private Path generate(String spec) throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser().readLocation(spec, null, new ParseOptions()).getOpenAPI();

        ScalaSttp4JsoniterClientCodegen codegen = new ScalaSttp4JsoniterClientCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        lastCodegen = codegen;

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
        // on, as when every file is generated: the webhooks must still not be written
        generator.setGeneratorPropertyDefault(CodegenConstants.WEBHOOKS, "true");
        generator.opts(input).generate();

        return output.toPath().resolve("src/main/scala/org/openapitools/client");
    }

    @Test
    public void webhooksAreNotPartOfTheClient() throws IOException {
        Path client = generate();

        // the webhook has the operations' tag: written, it replaced FeaturesApi
        Path api = client.resolve("api/FeaturesApi.scala");
        assertFileContains(api, "def getThing(", "def upload(", "def sharedPathItem");
        assertFileNotContains(api, "thingChanged", "ThingChanged");
        try (Stream<Path> files = Files.list(client.resolve("api"))) {
            assertEquals(files.map(p -> p.getFileName().toString()).collect(Collectors.toList()),
                    java.util.List.of("FeaturesApi.scala"));
        }
    }

    @Test
    public void pathItemRefsAreResolved() throws IOException {
        assertFileContains(generate().resolve("api/FeaturesApi.scala"),
                "def sharedPathItem(using",
                "ParamEncoding.url(baseUrl, \"shared\")");
    }

    @Test
    public void serverVariablesTakeTheirDefaults() throws IOException {
        assertFileContains(generate().resolve("api/FeaturesApi.scala"), "def apply(baseUrl: String = \"http://localhost/v1\")");
    }

    @Test
    public void readmeTellsWhereAnApiKeyIsSent() throws IOException {
        // the client package is src/main/scala/org/openapitools/client in the project
        Path project = generate().resolve("../../../../../..").normalize();

        assertFileContains(project.resolve("README.md"),
                "- **API key parameter name**: X-API-Key\n    - **Location**: HTTP header",
                "- **API key parameter name**: api_key\n    - **Location**: URL query string",
                "- **API key parameter name**: session\n    - **Location**: HTTP cookie");
    }

    @Test
    public void securityRequirementsAreCheckedAtCompileTime() throws IOException {
        Path api = generate().resolve("api/FeaturesApi.scala");

        assertFileContains(api,
                "def getThing(id: Long)(using Auth <:< org.openapitools.client.core.Authorization.ApiKey)",
                // security: [] needs nothing
                "def publicInfo: sttp.client4.Request");
    }

    /** OpenAPI 3.1 applies an Encoding Object's style and explode to multipart bodies; 3.0 ignores them there. */
    @Test
    public void multipartStylesApplyFrom31() throws IOException {
        String spec = String.join("\n",
                "openapi: 3.1.0",
                "info: {title: styles, version: '1'}",
                "paths:",
                "  /multipart: {post: {tags: [styles], operationId: sendParts, requestBody: {content: {multipart/form-data: {",
                "    schema: {type: object, properties: {",
                "      tags: {type: array, items: {type: string}}, point: {$ref: '#/components/schemas/Point'}}},",
                "    encoding: {tags: {explode: false}, point: {style: deepObject}}}}}, responses: {'204': {description: ok}}}}",
                "  /form: {post: {tags: [styles], operationId: sendForm, requestBody: {content: {application/x-www-form-urlencoded: {",
                "    schema: {type: object, properties: {point: {$ref: '#/components/schemas/Point'}}},",
                "    encoding: {point: {explode: true}}}}}, responses: {'204': {description: ok}}}}",
                "components: {schemas: {Point: {type: object, properties: {x: {type: integer}}}}}");
        Path file = Files.createTempFile("styles", ".yaml");
        file.toFile().deleteOnExit();
        // explode: true on an object, not only on an array or a map
        String explodedField = "ParamEncoding.form(\"point\", point, FormStyleFormat.FORM, true)";

        Files.writeString(file, spec);
        assertFileContains(generate(file.toString()).resolve("api/StylesApi.scala"),
                "ParamEncoding.form(\"tags\", tags, FormStyleFormat.FORM, false).map((name, value) => multipart(name, value))",
                "ParamEncoding.form(\"point\", point, FormStyleFormat.DEEPOBJECT, false).map((name, value) => multipart(name, value))",
                explodedField);

        Files.writeString(file, spec.replace("3.1.0", "3.0.3"));
        assertFileContains(generate(file.toString()).resolve("api/StylesApi.scala"),
                "ParamEncoding.form(\"tags\", tags, FormStyleFormat.FORM, true).map((name, value) => multipart(name, value))",
                "point.map(value => multipart(\"point\", ParamEncoding.json(value)).contentType(sttp.model.MediaType.ApplicationJson))",
                explodedField);
    }

    @Test
    public void bodiesAreSentByMediaType() throws IOException {
        Path api = generate().resolve("api/FeaturesApi.scala");

        assertFileContains(api,
                // text is the body itself, not a JSON string
                "def renameThing(id: Long, body: String)",
                // no schema, or contentMediaType: bytes
                "def echoRaw(body: File)",
                "def uploadThingFile(id: Long, body: File)",
                // a download: the file is not created while the request is built
                ".response(asFile(temporaryDownload()).mapWithMetadata(",
                // an optional body: no Content-Type either when it is None
                ".optionalBody(ref)((request, body) => request.contentType(\"application/json\").body(asJson(body)))",
                // an array or a map too: None is no body, an empty one is [] or {}
                "def optionalArrayBody(ref: Option[Seq[Ref]] = scala.None)",
                ".optionalBody(ref)((request, body) => request.contentType(\"application/json\").body(asJson(body)))",
                "def optionalMapBody(requestBody: Option[Map[String, String]] = scala.None)",
                ".optionalBody(requestBody)((request, body) => request.contentType(\"application/json\").body(asJson(body)))",
                // multipart: contentMediaType is a file, contentEncoding: base64 bytes
                "avatar: Option[File] = scala.None",
                "signature: Option[Array[Byte]] = scala.None",
                "avatar.map(multipartFile(\"avatar\", _))",
                // an array of objects, maps or arrays: a JSON part per item
                "refs.map(item => multipart(\"refs\", ParamEncoding.json(item)).contentType(sttp.model.MediaType.ApplicationJson))",
                "attributes.map(item => multipart(\"attributes\", ParamEncoding.json(item)).contentType(sttp.model.MediaType.ApplicationJson))",
                "grid.map(item => multipart(\"grid\", ParamEncoding.json(item)).contentType(sttp.model.MediaType.ApplicationJson))",
                // of single values: a text part per item; a union of primitives is one too
                "ParamEncoding.form(\"tags\", tags, FormStyleFormat.FORM, true).map((name, value) => multipart(name, value))",
                "ParamEncoding.form(\"code\", code, FormStyleFormat.FORM, true).map((name, value) => multipart(name, value))");
        // a text body is the text, not JSON-encoded
        assertFileContains(api, "      .contentType(\"text/plain\")\n"
                + "      .auth(authConfig, org.openapitools.client.core.ApiKeyLocation.HEADER, \"X-API-Key\")\n"
                + "      .body(body)\n");
        assertFileNotContains(api, ".fileBody(");
    }

    @Test
    public void responsesAreReadByMediaTypeAndStatus() throws IOException {
        Path api = generate().resolve("api/FeaturesApi.scala");

        assertFileContains(api,
                // a schema-less binary response is a download
                "def echoRaw(body: File)(using Auth <:< org.openapitools.client.core.Authorization.ApiKey): sttp.client4.Request[Either[ResponseException[String], File]]",
                // 200 is a Thing and 201 a Ref: only 200 is read as the method's Thing
                ".response(onlyForStatus(code => code == 200, asJson[Thing]))");
    }

    @Test
    public void openApi31TypesHaveAScalaType() throws IOException {
        Path models = generate().resolve("model");

        assertFileContains(models.resolve("Thing.scala"),
                "@named(\"note\") note: Option[String],",
                // a union of primitives is a Scala union, written where it is used
                "@named(\"either\") either: Option[String | Int] = scala.None",
                "@named(\"measure\") measure: Option[Int | Double] = scala.None",
                "@named(\"code\") code: Option[String | Long] = scala.None",
                // of string formats, enums (through references, flattened) and decimals
                "@named(\"stamp\") stamp: Option[OffsetDateTime | Int] = scala.None",
                "@named(\"moment\") moment: Option[String | Status | LocalDate | UUID] = scala.None",
                "@named(\"quote\") quote: Option[BigDecimal | String] = scala.None",
                "@named(\"href\") href: Option[URI | Boolean] = scala.None",
                // branches of one Scala type are that type
                "@named(\"label\") label: Option[String] = scala.None",
                // unless JSON cannot tell its branches apart; type "null" holds nothing to type
                "@named(\"encoded\") encoded: Option[io.circe.Json] = scala.None",
                "@named(\"nothing\") nothing: Option[io.circe.Json] = scala.None",
                // const is an enum of one value
                "@named(\"kind\") kind: Option[ThingEnums.Kind] = scala.None",
                "@stringified @named(\"amount\") amount: Option[BigDecimal] = scala.None",
                "@named(\"type\") `type`: Option[String] = scala.None");
        assertFileNotContains(models.resolve("Thing.scala"), "ModelNull", "ThingStamp");
        // a union has no model file of its own, named (Code) or inline
        assertFileContains(models.resolve("Thing.scala"), "import java.net.URI", "import java.util.UUID",
                "import java.time.LocalDate");
        for (String union : java.util.List.of("Code", "Moment", "Label", "ThingEither", "ThingMeasure",
                "ThingStamp", "PutCodeAltParameter")) {
            org.testng.Assert.assertFalse(Files.exists(models.resolve(union + ".scala")), union);
        }
        assertFileContains(models.resolve("Blob.scala"),
                "@named(\"data\") data: Option[Array[Byte]] = scala.None",
                "@named(\"legacy\") legacy: Option[Array[Byte]] = scala.None");
    }

    @Test
    public void eachUnionTypeHasOneCodec() throws IOException {
        Path jsonSupport = generate().resolve("core/JsonSupport.scala");

        assertFileContains(jsonSupport,
                // in the order a value is tried in, the same in every union, narrowest first: Int
                // before Double, a number before a string, a UUID, a date and an enum case
                // before a string; the fields keep the spec's order (String | Int)
                "given intOrDoubleCodec: JsonValueCodec[Int | Double] = PrimitiveUnionCodec[Int | Double](PrimitiveUnionCodec.int, PrimitiveUnionCodec.double)",
                "given intOrStringCodec: JsonValueCodec[Int | String] = PrimitiveUnionCodec[Int | String](PrimitiveUnionCodec.int, PrimitiveUnionCodec.string)",
                "given longOrStringCodec: JsonValueCodec[Long | String] = PrimitiveUnionCodec[Long | String](PrimitiveUnionCodec.long, PrimitiveUnionCodec.string)",
                "given uuidOrLocalDateOrStatusOrStringCodec: JsonValueCodec[UUID | LocalDate | Status | String] = "
                        + "PrimitiveUnionCodec[UUID | LocalDate | Status | String](PrimitiveUnionCodec.uuid, PrimitiveUnionCodec.localDate, "
                        + "PrimitiveUnionCodec.enumOf[Status](\"Status\", PrimitiveUnionCodec.stringToken), PrimitiveUnionCodec.string)",
                "given booleanOrUriCodec: JsonValueCodec[Boolean | URI] = PrimitiveUnionCodec[Boolean | URI](PrimitiveUnionCodec.boolean, PrimitiveUnionCodec.uri)",
                // the branch types JsonSupport's java.time.* and model imports do not cover
                "import java.net.URI",
                "import java.util.UUID");
        // one codec per union type, however many schemas use it, and no derived one
        assertFileNotContains(jsonSupport, "= deriveJsonCodec[String | Long]", "JsonValueCodec[Code]");
    }

    @Test
    public void unionsAreParametersBodiesAndResponses() throws IOException {
        Path api = generate().resolve("api/FeaturesApi.scala");

        assertFileContains(api,
                "def putCode(code: String | Long, code2: String | Long, alt: Option[String | Int] = scala.None, "
                        + "moment: Option[String | Status | LocalDate | UUID] = scala.None)",
                // what the union's branches need
                "import java.time.LocalDate",
                "import java.util.UUID",
                "import org.openapitools.client.model.Status",
                "ParamEncoding.path(\"code\", code, PathStyleFormat.SIMPLE, false)",
                ".body(asJson(code2))",
                ".response(asJson[String | Long])");
        // neither a union nor the model it was resolved into is imported
        assertFileNotContains(api, "import org.openapitools.client.model.String", "model.Code", "model.PutCodeAltParameter");
    }

    @Test
    public void aOneOfWithObjectsIsNotAUnion() throws IOException {
        Path api = generate("src/test/resources/3_0/echo_api.yaml").resolve("api/FormApi.scala");

        // the form's oneOf of two objects and a $ref keeps the fields of each branch
        assertFileContains(api, "def testFormOneof(form1: Option[String] = scala.None, form2: Option[Int] = scala.None, "
                + "form3: Option[String] = scala.None, form4: Option[Boolean] = scala.None");
    }

    @Test
    public void aRequiredUnionIsNotAnOption() throws IOException {
        Path client = generate("src/test/resources/3_1/scala/scala-sttp4-jsoniter/required-union.yaml");

        assertFileContains(client.resolve("model/T.scala"),
                "@named(\"either\") either: String | Int,",
                // type: [string, integer, "null"]: null is None, the field is still sent
                "@named(\"eitherOrNull\") eitherOrNull: Option[String | Int],",
                "@named(\"optional\") optional: Option[String | Int] = scala.None,",
                "@named(\"optionalOrNull\") optionalOrNull: Option[String | Int] = scala.None,",
                // the same branches in another order: written as listed, the same Scala type
                "@named(\"reversed\") reversed: Option[Int | String] = scala.None");
        // so one codec for both: two would be ambiguous givens
        assertFileContains(client.resolve("core/JsonSupport.scala"), "given tCodec: JsonValueCodec[T] = deriveJsonCodec",
                "given intOrStringCodec: JsonValueCodec[Int | String]");
        assertFileNotContains(client.resolve("core/JsonSupport.scala"), "stringOrIntCodec", "[String | Int]");
    }

    @Test
    public void unionBranchesTheJsonCannotTellApartAreWarnedOf() throws IOException {
        generate("src/test/resources/3_1/scala/scala-sttp4-jsoniter/overlapping-union.yaml");
        List<String> warnings = lastCodegen.getUnionWarnings();

        org.testng.Assert.assertEquals(warnings, List.of(
                "Schema Measure (Float | Double): Float is never read, as Double reads every JSON number first. "
                        + "List one number format, or give the branches different types.",
                "Schema Exact (BigDecimal | Double | Float): Double is never read, as BigDecimal reads every JSON number first. "
                        + "List one number format, or give the branches different types.",
                "Schema Exact (BigDecimal | Double | Float): Float is never read, as BigDecimal reads every JSON number first. "
                        + "List one number format, or give the branches different types.",
                "Schema Address (URI | String): JSON cannot tell a URI from a string: a string that is a valid URI "
                        + "(\"abc\" is one) is read as a URI, and only the others as a String."));
    }

    @Test
    public void bytesAreBase64InJson() throws IOException {
        assertFileContains(generate().resolve("core/AdditionalTypeSerializers.scala"),
                "implicit final lazy val ByteArrayCodec: JsonValueCodec[Array[Byte]]",
                "in.readBase64AsBytes(default)",
                "out.writeBase64Val(x, true)");
    }
}
