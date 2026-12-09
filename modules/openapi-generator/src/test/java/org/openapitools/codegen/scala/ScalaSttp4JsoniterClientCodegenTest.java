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
import java.util.Map;

import static org.openapitools.codegen.TestUtils.assertFileContains;
import static org.openapitools.codegen.TestUtils.assertFileNotContains;

public class ScalaSttp4JsoniterClientCodegenTest {

    /** The same schemas written as OpenAPI 3.0.3 and as 3.1.0 (nullable as a type array). */
    @DataProvider(name = "numericEnumSpecs")
    public Object[][] numericEnumSpecs() {
        return new Object[][]{
                {"src/test/resources/3_0/scala/scala-sttp4-jsoniter/numeric-enums.yaml"},
                {"src/test/resources/3_1/scala/scala-sttp4-jsoniter/numeric-enums.yaml"},
        };
    }

    private Path generateModels(String spec) throws IOException {
        return generateModels(spec, Map.of());
    }

    private Path generateModels(String spec, Map<String, Object> options) throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser().readLocation(spec, null, new ParseOptions()).getOpenAPI();

        ScalaSttp4JsoniterClientCodegen codegen = new ScalaSttp4JsoniterClientCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().putAll(options);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.SUPPORTING_FILES, "false");
        generator.opts(input).generate();

        return output.toPath().resolve("src/main/scala/org/openapitools/client/model");
    }

    @Test(dataProvider = "numericEnumSpecs")
    public void numericEnumsAreCodedByValue(String spec) throws IOException {
        Path models = generateModels(spec);

        Path intEnum = models.resolve("IntEnum.scala");
        assertFileContains(intEnum,
                "enum IntEnum(val value: Int):",
                "case `5` extends IntEnum(5)",
                "given intEnumCodec: JsonValueCodec[IntEnum]",
                "val x = in.readInt()",
                "IntEnum.values.find(_.value == x)",
                "out.writeVal(x.value)");
        assertFileNotContains(intEnum, "ordinal");

        assertFileContains(models.resolve("LongEnum.scala"),
                "enum LongEnum(val value: Long):",
                "case `3000000000` extends LongEnum(3000000000L)",
                "val x = in.readLong()");

        assertFileContains(models.resolve("NumEnum.scala"),
                "enum NumEnum(val value: Double):",
                "case `-2` extends NumEnum(-2)",
                "val x = in.readDouble()");

        assertFileContains(models.resolve("FloatEnum.scala"),
                "enum FloatEnum(val value: Float):",
                "case `1.25` extends FloatEnum(1.25f)",
                "val x = in.readFloat()");

        Path holder = models.resolve("Holder.scala");
        assertFileContains(holder,
                "enum I(val value: Int):",
                "case `4` extends I(4)",
                "given iCodec: JsonValueCodec[I]",
                "enum L(val value: Long):",
                "case `3000000000` extends L(3000000000L)",
                "enum D(val value: Double):",
                "enum Ia(val value: Int):",
                "Option[Seq[HolderEnums.Ia]]");
        assertFileNotContains(holder, "ordinal");
    }

    @Test(dataProvider = "numericEnumSpecs")
    public void enumVarNamesAreEscaped(String spec) throws IOException {
        Path models = generateModels(spec);

        assertFileContains(models.resolve("NamedEnum.scala"),
                "case `ONE` extends NamedEnum(1)",
                "case `type` extends NamedEnum(3)");
    }

    @Test(dataProvider = "numericEnumSpecs")
    public void nullIsNotAnEnumCase(String spec) throws IOException {
        Path models = generateModels(spec);

        Path nullableEnum = models.resolve("NullableEnum.scala");
        assertFileContains(nullableEnum,
                "case `1` extends NullableEnum(1)",
                "case `2` extends NullableEnum(2)");
        assertFileNotContains(nullableEnum, "null`", "NullableEnum(null)");
    }

    @Test(dataProvider = "numericEnumSpecs")
    public void numericEnumsFallBackToUnknownDefaultCase(String spec) throws IOException {
        Path models = generateModels(spec,
                Map.of(CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE, "true"));

        assertFileContains(models.resolve("IntEnum.scala"),
                "case `unknown_default_open_api` extends IntEnum(11184809)",
                "IntEnum.values.find(_.value == x).getOrElse(IntEnum.`unknown_default_open_api`)");
        assertFileNotContains(models.resolve("IntEnum.scala"), "decodeError");

        assertFileContains(models.resolve("Holder.scala"),
                "case `unknown_default_open_api` extends L(11184809L)",
                "Ia.values.find(_.value == x).getOrElse(Ia.`unknown_default_open_api`)");
    }

    @Test(dataProvider = "numericEnumSpecs")
    public void stringEnumsKeepTheirCodec(String spec) throws IOException {
        Path models = generateModels(spec);

        Path strEnum = models.resolve("StrEnum.scala");
        assertFileContains(strEnum,
                "enum StrEnum:",
                "case `a`",
                "given strEnumCodec: JsonValueCodec[StrEnum] = org.openapitools.client.core.EnumCodec(",
                "StrEnum.values,",
                "\"a\",");
        assertFileNotContains(strEnum, "val value");

        assertFileContains(models.resolve("Holder.scala"), "enum S:");
    }
}
