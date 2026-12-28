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

public class KotlinClientGsonRequiredPropertiesTest {

    private static final String REQUIRED = "@field:org.openapitools.client.infrastructure.RequiredProperty";

    @Test
    public void onlyPropertiesThatCannotBeNullAreRequired() throws IOException {
        Path client = generate("gson");

        assertFileContains(client.resolve("models/Order.kt"),
                "@SerializedName(\"id\") " + REQUIRED + " val id: kotlin.Int,",
                "@SerializedName(\"secret\") val secret: kotlin.String,",
                "@SerializedName(\"status\") val status: kotlin.String = \"open\",",
                "@SerializedName(\"comment\") val comment: kotlin.String? = null");
        assertFileNotContains(client.resolve("models/Order.kt"), REQUIRED + " val note");
        assertFileContains(client.resolve("infrastructure/Serializer.kt"), ".registerTypeAdapterFactory(RequiredPropertiesAdapterFactory())");
    }

    @Test
    public void otherSerializersNeedNoAnnotation() throws IOException {
        assertFileNotContains(generate("moshi").resolve("models/Order.kt"), "RequiredProperty");
    }

    @Test
    public void ktorSupportsGsonToo() throws IOException {
        Path infrastructure = generate("gson", "jvm-ktor").resolve("infrastructure");

        assertFileExists(infrastructure.resolve("RequiredPropertiesAdapterFactory.kt"));
        assertFileContains(infrastructure.resolve("ApiClient.kt"), "registerTypeAdapterFactory(RequiredPropertiesAdapterFactory())");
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
                .setInputSpec("src/test/resources/3_0/kotlin/required-properties.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(Map.of("serializationLibrary", serializationLibrary))
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
