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

public class KotlinOkHttpApiKeyProviderTest {

    @Test
    public void readsApiKeysFromTheProviderOfTheInstance() throws IOException {
        Path client = generate(Map.of()).resolve("infrastructure/ApiClient.kt");

        assertFileContains(client,
                "var apiKeyProvider: (String) -> String? = { name -> apiKey[name] }",
                "apiKeyProvider(\"X-Api-Key\")?.let { key ->",
                "requestConfig.headers[\"X-Api-Key\"] = prefixedKey",
                "apiKeyProvider(\"key\")?.let { key ->",
                "requestConfig.query[\"key\"] = listOf(prefixedKey)",
                "apiKeyProvider(\"SESSION\")?.let { key ->");
        assertFileNotContains(client, "apiKey[\"X-Api-Key\"]", "apiKey[\"key\"]", "apiKey[\"SESSION\"]");
    }

    private static Path generate(Map<String, Object> properties) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/api-key-provider.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(properties)
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
