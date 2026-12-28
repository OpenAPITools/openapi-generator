package org.openapitools.codegen.kotlin;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;

import static org.openapitools.codegen.TestUtils.assertFileContains;

public class KotlinClientDecimalNumbersTest {

    @Test
    public void writesJsonNumbersWithMoshi() throws IOException {
        Path infrastructure = generate(Map.of("serializationLibrary", "moshi")).resolve("infrastructure");

        assertFileContains(infrastructure.resolve("BigDecimalAdapter.kt"), "fun toJson(writer: JsonWriter, value: BigDecimal?) {", "writer.value(value)");
        assertFileContains(infrastructure.resolve("BigIntegerAdapter.kt"), "fun toJson(writer: JsonWriter, value: BigInteger?) {", "writer.value(value)");
    }

    @Test
    public void writesJsonNumbersWithKotlinxSerialization() throws IOException {
        Path infrastructure = generate(Map.of("serializationLibrary", "kotlinx_serialization")).resolve("infrastructure");

        assertFileContains(infrastructure.resolve("BigDecimalAdapter.kt"), "encoder.encodeJsonElement(JsonUnquotedLiteral(value.toString()))");
        assertFileContains(infrastructure.resolve("BigIntegerAdapter.kt"), "encoder.encodeJsonElement(JsonUnquotedLiteral(value.toString()))");
    }

    private static Path generate(Map<String, Object> properties) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/decimal-numbers.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(properties)
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
