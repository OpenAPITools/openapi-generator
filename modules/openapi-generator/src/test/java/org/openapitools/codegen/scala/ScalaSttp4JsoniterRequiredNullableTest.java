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

import static org.openapitools.codegen.TestUtils.assertFileContains;
import static org.openapitools.codegen.TestUtils.assertFileNotContains;

/**
 * A required field that is nullable must be present but may be null: it is generated as
 * {@code Option[T]} without a default, decodes null as None and encodes None as null.
 */
public class ScalaSttp4JsoniterRequiredNullableTest {

    /** The same schemas written as OpenAPI 3.0.3 ({@code nullable: true}) and 3.1.0 (type arrays). */
    @DataProvider(name = "requiredNullableSpecs")
    public Object[][] requiredNullableSpecs() {
        return new Object[][]{
                {"src/test/resources/3_0/scala/scala-sttp4-jsoniter/required-nullable.yaml"},
                {"src/test/resources/3_1/scala/scala-sttp4-jsoniter/required-nullable.yaml"},
        };
    }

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

    @Test(dataProvider = "requiredNullableSpecs")
    public void requiredNullableFieldsAreOptionWithoutDefault(String spec) throws IOException {
        Path thing = generate(spec).resolve("model/Thing.scala");

        assertFileContains(thing,
                "@named(\"reqNullable\") reqNullable: Option[String],",
                "@named(\"reqNullableArr\") reqNullableArr: Option[Seq[Int]],",
                "@named(\"reqNullableRef\") reqNullableRef: Option[Inner],",
                "@named(\"reqNullableEnum\") reqNullableEnum: Option[ThingEnums.ReqNullableEnum]");
        assertFileNotContains(thing,
                "reqNullable: Option[String] = scala.None",
                "reqNullable: String");
    }

    @Test(dataProvider = "requiredNullableSpecs")
    public void otherFieldsAreUnchanged(String spec) throws IOException {
        Path thing = generate(spec).resolve("model/Thing.scala");

        assertFileContains(thing,
                "@named(\"reqPlain\") reqPlain: String,",
                "@named(\"optNullable\") optNullable: Option[String] = scala.None,",
                "@named(\"optPlain\") optPlain: Option[String] = scala.None,");
    }

    @Test(dataProvider = "requiredNullableSpecs")
    public void inheritedAndComposedRequiredNullableFieldsAreOption(String spec) throws IOException {
        Path edge = generate(spec).resolve("model/Edge.scala");

        assertFileContains(edge,
                "@named(\"baseNullable\") baseNullable: Option[String],",
                "@named(\"enumRef\") enumRef: Option[NullableColor],",
                "@named(\"nullableMap\") nullableMap: Option[Map[String, Int]]");
    }

    @Test(dataProvider = "requiredNullableSpecs")
    public void nullIsNotACaseOfANullableEnum(String spec) throws IOException {
        // generation used to fail with a NullPointerException on the null value
        Path nullableColor = generate(spec).resolve("model/NullableColor.scala");

        assertFileContains(nullableColor,
                "enum NullableColor:",
                "case `red`",
                "case `green`");
        assertFileNotContains(nullableColor, "`null`", "case null");
    }

    @Test
    public void nullableAllOfRefIsOption() throws IOException {
        // allOf [ref] with nullable: true is how OpenAPI 3.0 makes a reference nullable
        Path edge = generate("src/test/resources/3_0/scala/scala-sttp4-jsoniter/required-nullable.yaml")
                .resolve("model/Edge.scala");

        assertFileContains(edge, "@named(\"allOfRef\") allOfRef: Option[Plain],");
    }

    @Test
    public void openApi31NullFormsAreOption() throws IOException {
        // type ["null", T] and anyOf [ref, {type: "null"}] can only be written in OpenAPI 3.1
        Path edge = generate("src/test/resources/3_1/scala/scala-sttp4-jsoniter/required-nullable.yaml")
                .resolve("model/Edge.scala");

        assertFileContains(edge,
                "@named(\"nullFirst\") nullFirst: Option[String],",
                "@named(\"anyOfNull\") anyOfNull: Option[Plain],");
    }

    @Test
    public void requiredNullRefSiblingIsOption() throws IOException {
        // oneOf [ref, {type: "null"}] can only be written in OpenAPI 3.1
        Path thing = generate("src/test/resources/3_1/scala/scala-sttp4-jsoniter/required-nullable.yaml")
                .resolve("model/Thing.scala");

        assertFileContains(thing, "@named(\"reqRefSibling\") reqRefSibling: Option[Inner]");
    }

    @Test(dataProvider = "requiredNullableSpecs")
    public void noneIsEncodedAsNullUnlessTheFieldIsOptional(String spec) throws IOException {
        Path jsonSupport = generate(spec).resolve("core/JsonSupport.scala");

        assertFileContains(jsonSupport,
                "CodecMakerConfig.withAllowRecursiveTypes(true).withTransientNone(false).withTransientEmpty(false)");
    }

    /** A number sent as a JSON string is read and written as one; a JSON number is not. */
    @Test(dataProvider = "requiredNullableSpecs")
    public void stringEncodedNumbersAreStringified(String spec) throws IOException {
        Path models = generate(spec).resolve("model");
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
