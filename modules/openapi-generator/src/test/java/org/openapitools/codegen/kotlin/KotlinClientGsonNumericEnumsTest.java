package org.openapitools.codegen.kotlin;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;

import static org.openapitools.codegen.TestUtils.assertFileContains;
import static org.openapitools.codegen.TestUtils.assertFileExists;
import static org.openapitools.codegen.TestUtils.assertFileNotContains;

public class KotlinClientGsonNumericEnumsTest {

    private static final String ADAPTER = "@com.google.gson.annotations.JsonAdapter(org.openapitools.client.infrastructure.NumericEnumAdapterFactory::class)";

    @Test
    public void numericEnumsAreWrittenAsNumbers() throws IOException {
        Path client = generate("gson");

        assertFileContains(client.resolve("models/Level.kt"), ADAPTER + "\nenum class Level(val value: kotlin.Int) {");
        assertFileContains(client.resolve("models/Lamp.kt"),
                ADAPTER + " enum class PropertySize(val value: kotlin.Int) {",
                ADAPTER + " enum class Sizes(val value: kotlin.Int) {");
        assertFileExists(client.resolve("infrastructure/NumericEnumAdapterFactory.kt"));
    }

    @Test
    public void textEnumsHaveNoAdapter() throws IOException {
        Path models = generate("gson").resolve("models");

        assertFileNotContains(models.resolve("Color.kt"), ADAPTER);
        assertFileNotContains(models.resolve("Lamp.kt"), ADAPTER + " enum class Text(");
    }

    @Test
    public void ktorSupportsGsonToo() throws IOException {
        assertFileExists(generate("gson", "jvm-ktor").resolve("infrastructure/NumericEnumAdapterFactory.kt"));
    }

    private static Path generate(String serializationLibrary) throws IOException {
        return generate(serializationLibrary, "jvm-okhttp4");
    }

    private static Path generate(String serializationLibrary, String library) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setLibrary(library)
                .setInputSpec("src/test/resources/3_0/kotlin/numeric-enums.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(Map.of("serializationLibrary", serializationLibrary))
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
