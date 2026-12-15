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

import static org.openapitools.codegen.TestUtils.assertFileContains;
import static org.openapitools.codegen.TestUtils.assertFileNotContains;

/**
 * A required field that is nullable must be present but may be null: it is generated as
 * {@code Option[T]} without a default, decodes null as None and encodes None as null.
 */
public class ScalaSttp4JsoniterRequiredNullableTest {

    /** The schemas under test, written the OpenAPI 3.1 way; the 3.0-only forms are in nullable.yaml. */
    private static final String SPEC = "src/test/resources/3_1/scala/scala-sttp4-jsoniter/required-nullable.yaml";

    private Path generate(String spec) throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser().readLocation(spec, null, new ParseOptions()).getOpenAPI();

        ScalaSttp4JsoniterClientCodegen codegen = new ScalaSttp4JsoniterClientCodegen();
        codegen.setOutputDir(output.getAbsolutePath());

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.SUPPORTING_FILES, "true");
        generator.opts(input).generate();

        return output.toPath().resolve("src/main/scala/org/openapitools/client");
    }

    @Test
    public void requiredNullableFieldsAreOptionWithoutDefault() throws IOException {
        Path thing = generate(SPEC).resolve("model/Thing.scala");

        assertFileContains(thing,
                "@named(\"reqNullable\") reqNullable: Option[String],",
                "@named(\"reqNullableArr\") reqNullableArr: Option[Seq[Int]],",
                "@named(\"reqNullableRef\") reqNullableRef: Option[Inner],",
                "@named(\"reqNullableEnum\") reqNullableEnum: Option[ThingEnums.ReqNullableEnum]");
        assertFileNotContains(thing,
                "reqNullable: Option[String] = scala.None",
                "reqNullable: String");
    }

    @Test
    public void otherFieldsAreUnchanged() throws IOException {
        Path thing = generate(SPEC).resolve("model/Thing.scala");

        assertFileContains(thing,
                "@named(\"reqPlain\") reqPlain: String,",
                "@named(\"optNullable\") optNullable: Option[String] = scala.None,",
                "@named(\"optPlain\") optPlain: Option[String] = scala.None,");
    }

    @Test
    public void inheritedAndComposedRequiredNullableFieldsAreOption() throws IOException {
        Path edge = generate(SPEC).resolve("model/Edge.scala");

        assertFileContains(edge,
                "@named(\"baseNullable\") baseNullable: Option[String],",
                "@named(\"enumRef\") enumRef: Option[NullableColor],",
                "@named(\"nullableMap\") nullableMap: Option[Map[String, Int]]");
    }

    @Test
    public void nullIsNotACaseOfANullableEnum() throws IOException {
        // generation used to fail with a NullPointerException on the null value
        Path nullableColor = generate(SPEC).resolve("model/NullableColor.scala");

        assertFileContains(nullableColor,
                "enum NullableColor:",
                "case `red`",
                "case `green`");
        assertFileNotContains(nullableColor, "`null`", "case null");
    }

    /**
     * {@code nullable: true}, the one feature only OpenAPI 3.0 has, in each place it can appear:
     * the same fields as the 3.1 forms above, and an allOf of a reference, how 3.0 makes one
     * nullable. A null enum value is not a case.
     */
    @Test
    public void openApi30NullableIsOption() throws IOException {
        Path models = generate("src/test/resources/3_0/scala/scala-sttp4-jsoniter/nullable.yaml").resolve("model");

        assertFileContains(models.resolve("Thing.scala"),
                "@named(\"reqNullable\") reqNullable: Option[String],",
                "@named(\"optNullable\") optNullable: Option[String] = scala.None,",
                "@named(\"reqNullableArr\") reqNullableArr: Option[Seq[Int]],",
                "@named(\"reqNullableRef\") reqNullableRef: Option[Inner],",
                "@named(\"reqNullableEnum\") reqNullableEnum: Option[ThingEnums.ReqNullableEnum],",
                "@named(\"allOfRef\") allOfRef: Option[Plain],",
                "@named(\"enumRef\") enumRef: Option[NullableColor],",
                "@named(\"nullableMap\") nullableMap: Option[Map[String, Int]]");
        assertFileContains(models.resolve("NullableColor.scala"), "case `red`", "case `green`");
        assertFileNotContains(models.resolve("NullableColor.scala"), "`null`", "case null");
        assertFileContains(models.resolve("NullableLevel.scala"), "case `1` extends NullableLevel(1)");
        assertFileNotContains(models.resolve("NullableLevel.scala"), "null`", "NullableLevel(null)");
    }

    @Test
    public void openApi31NullFormsAreOption() throws IOException {
        // type ["null", T] and anyOf [ref, {type: "null"}] can only be written in OpenAPI 3.1
        Path edge = generate(SPEC)
                .resolve("model/Edge.scala");

        assertFileContains(edge,
                "@named(\"nullFirst\") nullFirst: Option[String],",
                "@named(\"anyOfNull\") anyOfNull: Option[Plain],");
    }

    @Test
    public void requiredNullRefSiblingIsOption() throws IOException {
        // oneOf [ref, {type: "null"}] can only be written in OpenAPI 3.1
        Path thing = generate(SPEC)
                .resolve("model/Thing.scala");

        assertFileContains(thing, "@named(\"reqRefSibling\") reqRefSibling: Option[Plain]");
    }

    @Test
    public void noneIsEncodedAsNullUnlessTheFieldIsOptional() throws IOException {
        Path jsonSupport = generate(SPEC).resolve("core/JsonSupport.scala");

        assertFileContains(jsonSupport,
                "CodecMakerConfig.withAllowRecursiveTypes(true).withTransientNone(false).withTransientEmpty(false)");
    }

    /** A number sent as a JSON string is read and written as one; a JSON number is not. */
    @Test
    public void stringEncodedNumbersAreStringified() throws IOException {
        Path models = generate(SPEC).resolve("model");
        Path price = models.resolve("Price.scala");

        assertFileContains(price,
                "import com.github.plokhotnyuk.jsoniter_scala.macros.stringified",
                "@stringified @named(\"net\") net: BigDecimal",
                "@stringified @named(\"strnum\") strnum: Option[BigDecimal] = scala.None",
                "@named(\"num\") num: Option[Double] = scala.None",
                "@stringified @named(\"list\") list: Seq[BigDecimal]");
        assertFileNotContains(price, "@stringified @named(\"num\")");
        // a model without one does not import the annotation
        assertFileNotContains(models.resolve("Plain.scala"), "macros.stringified");
    }
}
