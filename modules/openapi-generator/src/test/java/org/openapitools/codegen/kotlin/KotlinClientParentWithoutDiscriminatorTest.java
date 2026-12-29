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
    public void dataClassesAreNotExtendedIfTheSpecHasTheExtension() throws IOException {
        Path child = generate(Map.of()).resolve("models/Child.kt");

        assertFileContains(child, "val id: kotlin.Int,", "val name: kotlin.String? = null");
        assertFileNotContains(child, "override val id", ": Base");
    }

    @Test
    public void dataClassesAreNotExtendedIfTheNormalizerAddsTheExtension() throws IOException {
        Path leaf = generate(Map.of("REF_AS_PARENT_IN_ALLOF", "true")).resolve("models/Leaf.kt");

        assertFileContains(leaf, "val id: kotlin.Int,", "val name: kotlin.String? = null");
        assertFileNotContains(leaf, "override val id", ": Root");
    }

    @Test
    public void parentsThatAreMappedToAnInterfaceOfTheUserAreImplemented() throws IOException {
        Path child = generate(Map.of(), Map.of("Base", "com.acme.Base")).resolve("models/Child.kt");

        assertFileContains(child, "override val id: kotlin.Int,", ") : com.acme.Base");
    }

    @Test
    public void parentsWithDiscriminatorAreImplemented() throws IOException {
        Path models = generate(Map.of("REF_AS_PARENT_IN_ALLOF", "true")).resolve("models");

        assertFileContains(models.resolve("Pet.kt"), "interface Pet {");
        assertFileContains(models.resolve("Dog.kt"), "override val kind: kotlin.String,", ") : Pet");
    }

    private static Path generate(Map<String, String> normalizerRules) throws IOException {
        return generate(normalizerRules, Map.of());
    }

    private static Path generate(Map<String, String> normalizerRules, Map<String, String> schemaMappings) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/parent-without-discriminator.yaml")
                .setOutputDir(output.toString())
                .setOpenapiNormalizer(normalizerRules)
                .setSchemaMappings(schemaMappings)
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
