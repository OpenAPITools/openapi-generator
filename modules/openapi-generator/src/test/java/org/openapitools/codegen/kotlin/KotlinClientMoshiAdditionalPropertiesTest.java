package org.openapitools.codegen.kotlin;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;

import static org.openapitools.codegen.TestUtils.assertFileContains;
import static org.openapitools.codegen.TestUtils.assertFileNotContains;

public class KotlinClientMoshiAdditionalPropertiesTest {

    @Test
    public void registersAnAdapterForModelsWithDeclaredAndAdditionalProperties() throws IOException {
        Path infrastructure = generate(Map.of("serializationLibrary", "moshi")).resolve("infrastructure");

        assertFileContains(infrastructure.resolve("AdditionalPropertiesAdapterFactory.kt"), "class AdditionalPropertiesAdapterFactory(");
        assertFileContains(infrastructure.resolve("Serializer.kt"),
                ".add(AdditionalPropertiesAdapterFactory(org.openapitools.client.models.Settings::class.java, setOf(\"known\", \"other-name\")))");
        assertFileNotContains(infrastructure.resolve("Serializer.kt"), "models.Plain");
    }

    private static Path generate(Map<String, Object> properties) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/declared-and-additional-properties.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(properties)
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
