package org.openapitools.codegen.kotlin;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;

import static org.openapitools.codegen.TestUtils.assertFileContains;

public class KotlinClientKotlinxFreeFormTest {

    @Test
    public void valuesWithoutSchemaHaveASerializer() throws IOException {
        Path infrastructure = generate("kotlinx_serialization").resolve("infrastructure");

        assertFileContains(infrastructure.resolve("Serializer.kt"), "contextual(Any::class, AnyAdapter)");
        assertFileContains(infrastructure.resolve("AnyAdapter.kt"), "object AnyAdapter : KSerializer<Any> {");
    }

    private static Path generate(String serializationLibrary) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(Map.of("serializationLibrary", serializationLibrary))
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
