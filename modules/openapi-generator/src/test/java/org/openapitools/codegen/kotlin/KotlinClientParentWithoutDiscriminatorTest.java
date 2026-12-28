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

public class KotlinClientParentWithoutDiscriminatorTest {

    @Test
    public void dataClassesAreNotExtended() throws IOException {
        Path child = generate("moshi").resolve("models/Child.kt");

        assertFileContains(child, "val id: kotlin.Int,", "val name: kotlin.String? = null");
        assertFileNotContains(child, "override val id", ": Base");
    }

    @Test
    public void parentsWithDiscriminatorAreImplemented() throws IOException {
        Path models = generate("moshi").resolve("models");

        assertFileContains(models.resolve("Pet.kt"), "interface Pet {");
        assertFileContains(models.resolve("Dog.kt"), "override val kind: kotlin.String,", ") : Pet");
    }

    private static Path generate(String serializationLibrary) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/parent-without-discriminator.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(Map.of("serializationLibrary", serializationLibrary))
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
