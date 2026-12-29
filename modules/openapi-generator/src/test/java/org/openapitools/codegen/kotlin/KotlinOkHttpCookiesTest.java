package org.openapitools.codegen.kotlin;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;

import static org.openapitools.codegen.TestUtils.assertFileContains;

public class KotlinOkHttpCookiesTest {

    @Test
    public void sendsCookieParameters() throws IOException {
        Path api = generate(Map.of()).resolve("apis/DefaultApi.kt");

        assertFileContains(api,
                "tracking.let { \"tracking=${parameterToString(it)}\" },",
                "themeId?.let { \"theme-id=${parameterToString(it)}\" }",
                "localVariableHeaders[\"Cookie\"] = localVariableCookies.joinToString(\"; \")");
    }

    @Test
    public void addsAnApiKeyInACookieToTheOtherCookies() throws IOException {
        Path client = generate(Map.of()).resolve("infrastructure/ApiClient.kt");

        assertFileContains(client,
                "apiKeyProvider(\"SESSION\")?.let { key ->",
                "if (requestConfig.usesScheme(\"session\") && cookies.none { it.startsWith(\"SESSION=\") }) {",
                "requestConfig.headers[\"Cookie\"] = (cookies + \"SESSION=$value\").joinToString(\"; \")");
    }

    private static Path generate(Map<String, Object> properties) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/cookies.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(properties)
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
