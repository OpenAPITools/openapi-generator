package org.openapitools.codegen.kotlin;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;

import static org.openapitools.codegen.TestUtils.assertFileContains;
import static org.openapitools.codegen.TestUtils.assertFileNotContains;

public class KotlinClientRequiredNullableTest {

    @DataProvider
    public static Object[][] annotations() {
        return new Object[][]{
                {"moshi", "@org.openapitools.client.infrastructure.SerializeNull"},
                {"gson", "@com.google.gson.annotations.JsonAdapter(org.openapitools.client.infrastructure.SerializeNullAdapterFactory::class, nullSafe = false)"},
                {"jackson", "@get:com.fasterxml.jackson.annotation.JsonInclude(com.fasterxml.jackson.annotation.JsonInclude.Include.ALWAYS)"}};
    }

    @Test(dataProvider = "annotations")
    public void writesNullOnlyForRequiredNullableProperties(String serializationLibrary, String annotation) throws IOException {
        Path pet = generate(Map.of("serializationLibrary", serializationLibrary)).resolve("models/Pet.kt");

        assertFileContains(pet, annotation + "\n    val owner: kotlin.String?");
        assertFileNotContains(pet, annotation + "\n    val name", annotation + "\n    val nickname");
    }

    @Test
    public void ktorHasTheGsonAdapterThatItsModelsUse() throws IOException {
        Path client = generate(Map.of("library", "jvm-ktor", "serializationLibrary", "gson"));

        assertFileContains(client.resolve("models/Pet.kt"), "SerializeNullAdapterFactory::class");
        assertFileContains(client.resolve("infrastructure/SerializeNull.kt"), "class SerializeNullAdapterFactory");
    }

    @Test
    public void registersTheMoshiAdapter() throws IOException {
        Path serializer = generate(Map.of("serializationLibrary", "moshi")).resolve("infrastructure/Serializer.kt");

        assertFileContains(serializer, ".add(SerializeNullAdapterFactory)");
    }

    private static Path generate(Map<String, Object> properties) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/required-nullable.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(properties)
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
