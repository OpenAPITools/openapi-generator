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

public class KotlinClientKotlinxAllOfDiscriminatorTest {

    @Test
    public void childrenKeepTheDiscriminator() throws IOException {
        Path models = generate("kotlinx_serialization").resolve("models");

        assertFileContains(models.resolve("Dog.kt"), ") : Animal() { @SerialName(value = \"kind\") private val kind: kotlin.String = \"dog\"");
        assertFileContains(models.resolve("Cat.kt"), ") : Animal() { @SerialName(value = \"kind\") private val kind: kotlin.String = \"Cat\"");
    }

    @Test
    public void parentSelectsTheChildByTheDiscriminator() throws IOException {
        Path animal = generate("kotlinx_serialization").resolve("models/Animal.kt");

        assertFileContains(animal, "@Serializable(with = AnimalSerializer::class)", "sealed class Animal {",
                "\"dog\" -> Dog.serializer()", "\"Cat\" -> Cat.serializer()");
        assertFileNotContains(animal, "@JsonClassDiscriminator");
    }

    @Test
    public void otherSerializersAreUnchanged() throws IOException {
        assertFileContains(generate("moshi").resolve("models/Dog.kt"), "override val kind: kotlin.String,");
    }

    private static Path generate(String serializationLibrary) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/allof-discriminator.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(Map.of("serializationLibrary", serializationLibrary))
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
