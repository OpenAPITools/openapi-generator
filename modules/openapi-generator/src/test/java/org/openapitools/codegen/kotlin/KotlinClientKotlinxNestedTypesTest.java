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

public class KotlinClientKotlinxNestedTypesTest {

    @Test
    public void nestedTypesWithoutOwnSerializerAreContextual() throws IOException {
        assertFileContains(generate("kotlinx_serialization").resolve("models/Shapes.kt"),
                "val grid: kotlin.collections.List<kotlin.collections.List<@Contextual java.math.BigDecimal>>",
                "val dates: kotlin.collections.Map<kotlin.String, @Contextual java.time.OffsetDateTime>?",
                "val prices: kotlin.collections.Map<kotlin.String, kotlin.collections.List<@Contextual java.math.BigDecimal>>?",
                "val ids: kotlin.collections.List<kotlin.collections.Map<kotlin.String, @Contextual java.util.UUID>>?",
                "val names: kotlin.collections.List<kotlin.collections.List<kotlin.String>>?",
                "val labels: kotlin.collections.Map<kotlin.String, Label>?");
    }

    @Test
    public void mapItselfIsNotContextual() throws IOException {
        // the Kotlin compiler fails for a map that is marked as contextual
        assertFileNotContains(generate("kotlinx_serialization").resolve("models/Shapes.kt"), "@Contextual @SerialName");
    }

    @Test
    public void otherLibrariesAreNotAffected() throws IOException {
        assertFileNotContains(generate("moshi").resolve("models/Shapes.kt"), "@Contextual");
    }

    private static Path generate(String serializationLibrary) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/kotlinx-nested-types.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(Map.of("serializationLibrary", serializationLibrary))
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
