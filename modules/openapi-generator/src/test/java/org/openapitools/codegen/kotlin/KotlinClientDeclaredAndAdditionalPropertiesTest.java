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

public class KotlinClientDeclaredAndAdditionalPropertiesTest {

    @Test
    public void gsonHasAnAdapterForDeclaredProperties() throws IOException {
        Path infrastructure = generate("gson").resolve("infrastructure");

        assertFileContains(infrastructure.resolve("Serializer.kt"),
                ".registerTypeAdapterFactory(AdditionalPropertiesAdapterFactory(org.openapitools.client.models.Labels::class.java, listOf(\"id\", \"note\")))");
        assertFileNotContains(infrastructure.resolve("Serializer.kt"), "models.Plain");
        assertFileContains(infrastructure.resolve("AdditionalPropertiesAdapterFactory.kt"), ") : TypeAdapterFactory {");
    }

    @Test
    public void jacksonTreatsTheMapAsAnObject() throws IOException {
        Path models = generate("jackson").resolve("models");

        assertFileContains(models.resolve("Labels.kt"),
                "@com.fasterxml.jackson.annotation.JsonFormat(shape = com.fasterxml.jackson.annotation.JsonFormat.Shape.OBJECT)",
                "@com.fasterxml.jackson.annotation.JsonAnyGetter private fun writeAdditionalProperties(): kotlin.collections.HashMap<String, kotlin.Int> = this",
                "@com.fasterxml.jackson.annotation.JsonAnySetter private fun readAdditionalProperty(name: kotlin.String, value: kotlin.Int?) {");
        assertFileNotContains(models.resolve("Plain.kt"), "JsonAnyGetter", "JsonAutoDetect");
    }

    private static Path generate(String serializationLibrary) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/declared-and-additional-properties.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(Map.of("serializationLibrary", serializationLibrary))
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
