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

public class KotlinClientKotlinxOptionalPropertiesTest {

    @Test
    public void omitsOnlyOptionalPropertiesWithoutAValue() throws IOException {
        Path pet = generate(Map.of("serializationLibrary", "kotlinx_serialization")).resolve("models/Pet.kt");

        assertFileContains(pet,
                "import kotlinx.serialization.EncodeDefault",
                "    @SerialName(value = \"owner\")\n    val owner: kotlin.String?,",
                "    @EncodeDefault(EncodeDefault.Mode.NEVER)\n    @SerialName(value = \"nickname\")\n    val nickname: kotlin.String? = null",
                "    val owner: kotlin.String?,\n\n    @EncodeDefault",
                "    @SerialName(value = \"status\")\n    val status: kotlin.String? = \"new\"");
        assertFileNotContains(pet, "@EncodeDefault(EncodeDefault.Mode.NEVER)\n    @SerialName(value = \"status\")");
    }

    private static Path generate(Map<String, Object> properties) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/optional-properties.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(properties)
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
