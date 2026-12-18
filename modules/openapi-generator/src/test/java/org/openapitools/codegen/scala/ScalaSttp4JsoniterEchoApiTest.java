package org.openapitools.codegen.scala;

import io.swagger.parser.OpenAPIParser;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.parser.core.models.ParseOptions;
import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.languages.ScalaSttp4JsoniterClientCodegen;
import org.testng.annotations.BeforeClass;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;

import static org.openapitools.codegen.TestUtils.assertFileContains;
import static org.openapitools.codegen.TestUtils.assertFileNotContains;

/**
 * Generated code for the shared echo_api.yaml. What it sends is tested against the echo server
 * by samples/client/echo_api/scala-sttp4-jsoniter; these tests pin the generated code.
 */
public class ScalaSttp4JsoniterEchoApiTest {

    private Path client;

    @BeforeClass
    public void generate() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/echo_api.yaml", null, new ParseOptions()).getOpenAPI();

        ScalaSttp4JsoniterClientCodegen codegen = new ScalaSttp4JsoniterClientCodegen();
        codegen.setOutputDir(output.getAbsolutePath());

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

        client = output.toPath().resolve("src/main/scala/org/openapitools/client");
    }

    @Test
    public void enumModelsKeepTheirOwnCodec() {
        // a derived codec in JsonSupport would shadow the companion's and write {"type":"success"}
        assertFileNotContains(client.resolve("core/JsonSupport.scala"), "JsonValueCodec[StringEnumRef]");
        assertFileContains(client.resolve("model/StringEnumRef.scala"),
                "given stringEnumRefCodec: JsonValueCodec[StringEnumRef] = org.openapitools.client.core.EnumCodec(",
                "    StringEnumRef.values,",
                "    \"success\",");
    }

    @Test
    public void enumArrayPropertiesGetACodec() {
        assertFileContains(client.resolve("model/DataQuery.scala"),
                "outcomes: Option[Seq[DataQuery.Outcomes]]",
                "given outcomesCodec: JsonValueCodec[Outcomes] = org.openapitools.client.core.EnumCodec(",
                "      Outcomes.values,",
                "      \"SUCCESS\",");
    }

    /**
     * An optional array defaults to empty, which leaves it out of the request. A JSON one is an
     * Option instead, since an empty one would be sent as `[]`: None leaves it out.
     */
    @Test
    public void optionalArrayParamsDefaultToEmpty() {
        Path query = client.resolve("api/QueryApi.scala");
        assertFileContains(query,
                "def testQueryStyleFormExplodeFalseArrayString(queryObject: Seq[String] = Seq.empty)",
                "jsonSerializedObjectArrayRefStringQuery: Option[Seq[Pet]] = scala.None)");
    }

    /** A request body that is a $ref to an enum model has the model's type, not String. */
    @Test
    public void enumRefBodiesHaveTheEnumType() {
        assertFileContains(client.resolve("api/BodyApi.scala"),
                "def testEchoBodyStringEnum(body: Option[StringEnumRef] = scala.None)");
    }

    /** Content-Type is only sent with a body. */
    @Test
    public void contentTypeIsOnlySentWithABody() {
        assertFileNotContains(client.resolve("api/PathApi.scala"), ".contentType(");
        assertFileContains(client.resolve("api/BodyApi.scala"), ".contentType(\"application/json\")");
    }

    @Test
    public void textPlainStringResponsesAreReadAsText() {
        Path query = client.resolve("api/QueryApi.scala");
        assertFileContains(query, ".response(asString.mapWithMetadata(ResponseAs.deserializeRightWithError(body => Right(body))))");
        assertFileNotContains(query, "asJsonBody[String]");
        // a JSON response is still decoded as JSON
        assertFileContains(client.resolve("api/BodyApi.scala"), "asJsonBody[Pet]");
    }

    @Test
    public void jsonContentQueryParamsAreSentAsJson() {
        assertFileContains(client.resolve("api/QueryApi.scala"),
                ".addQuerySegments(ParamEncoding.queryJson(\"json_serialized_object_ref_string_query\", jsonSerializedObjectRefStringQuery))",
                ".addQuerySegments(ParamEncoding.queryJson(\"json_serialized_object_array_ref_string_query\", jsonSerializedObjectArrayRefStringQuery))");
    }

    @Test
    public void multipartObjectsAreJsonPartsAndFileArraysArePartPerFile() {
        assertFileContains(client.resolve("api/FormApi.scala"),
                "Some(multipart(\"marker\", ParamEncoding.json(marker)).contentType(sttp.model.MediaType.ApplicationJson))");
        assertFileContains(client.resolve("api/BodyApi.scala"),
                "files.map(multipartFile(\"files\", _))",
                "myFile.map(multipartFile(\"my-file\", _))");
    }

    /** format: date-time is RFC 3339, which requires seconds; jsoniter's default writer drops zero seconds. */
    @Test
    public void dateTimesAreWrittenWithSeconds() {
        assertFileContains(client.resolve("core/AdditionalTypeSerializers.scala"),
                "implicit final lazy val OffsetDateTimeCodec: JsonValueCodec[OffsetDateTime]",
                "out.writeVal(DateTimeFormatter.ISO_OFFSET_DATE_TIME.format(x))");
    }
}
