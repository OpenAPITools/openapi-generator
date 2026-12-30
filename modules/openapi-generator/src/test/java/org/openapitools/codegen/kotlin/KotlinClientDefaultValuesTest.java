package org.openapitools.codegen.kotlin;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;

import static org.openapitools.codegen.TestUtils.assertFileContains;

public class KotlinClientDefaultValuesTest {

    @Test
    public void defaultsHaveTheTypeOfTheProperty() throws IOException {
        Path client = generate(Map.of());

        assertFileContains(client.resolve("models/Pet.kt"),
                "val id: java.util.UUID? = java.util.UUID.fromString(\"7d3c1b52-0d0e-4b5c-9f43-2a3f7c1f5d11\")",
                "= arrayListOf(java.util.UUID.fromString(\"7d3c1b52-0d0e-4b5c-9f43-2a3f7c1f5d11\"))",
                "val content: kotlin.ByteArray? = byteArrayOf(-119, 80, -1)",
                "val status: Pet.Status? = Status.new");
        assertFileContains(client.resolve("apis/DefaultApi.kt"),
                "owner: java.util.UUID? = java.util.UUID.fromString(\"7d3c1b52-0d0e-4b5c-9f43-2a3f7c1f5d11\")");
    }

    @Test
    public void escapesADollarSign() throws IOException {
        assertFileContains(generate(Map.of()).resolve("models/Pet.kt"),
                "val price: kotlin.String? = \"costs \\$five\"",
                "val path: kotlin.String? = \"C:\\\\\\$temp\"",
                "arrayListOf(\"\\$one\")");
    }

    @Test
    public void parameterDocsUseRawDefaultValues() throws IOException {
        Path api = generate("src/test/resources/3_0/issue_10865_default_values.yaml", Map.of())
                .resolve("apis/DefaultApi.kt");

        assertFileContains(api, "default to 10.0");
    }

    @Test
    public void parameterDocsUseRawUuidDefaultValue() throws IOException {
        Path api = generate(Map.of()).resolve("apis/DefaultApi.kt");

        assertFileContains(api, "default to 7d3c1b52-0d0e-4b5c-9f43-2a3f7c1f5d11");
    }

    private static Path generate(Map<String, Object> properties) throws IOException {
        return generate("src/test/resources/3_0/kotlin/default-values-uuid-byte-dollar.yaml", properties);
    }

    private static Path generate(String inputSpec, Map<String, Object> properties) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec(inputSpec)
                .setOutputDir(output.toString())
                .setAdditionalProperties(properties)
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
