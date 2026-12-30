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

public class KotlinClientDiscriminatorAdapterTest {

    @DataProvider
    public static Object[][] registrations() {
        return new Object[][]{
                {"moshi", ".add(DiscriminatorAdapterFactory("},
                {"gson", ".registerTypeAdapterFactory(DiscriminatorAdapterFactory("}};
    }

    @Test(dataProvider = "registrations")
    public void registersAnAdapterForEveryDiscriminator(String serializationLibrary, String registration) throws IOException {
        Path infrastructure = generate(Map.of("serializationLibrary", serializationLibrary)).resolve("infrastructure");

        assertFileContains(infrastructure.resolve("DiscriminatorAdapterFactory.kt"), "class DiscriminatorAdapterFactory(");
        assertFileContains(infrastructure.resolve("Serializer.kt"),
                registration + "org.openapitools.client.models.Animal::class.java, \"kind\", mapOf(",
                "\"dog\" to org.openapitools.client.models.Dog::class.java");
    }

    @Test
    public void jacksonKeepsItsAnnotations() throws IOException {
        Path infrastructure = generate(Map.of("serializationLibrary", "jackson")).resolve("infrastructure");

        assertFileNotContains(infrastructure.resolve("Serializer.kt"), "DiscriminatorAdapterFactory");
    }

    private static Path generate(Map<String, Object> properties) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/allof-discriminator-adapter.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(properties)
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
