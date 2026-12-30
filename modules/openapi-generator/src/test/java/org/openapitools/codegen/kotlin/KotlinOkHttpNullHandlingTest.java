package org.openapitools.codegen.kotlin;

import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.KotlinClientCodegen;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static org.assertj.core.api.Assertions.assertThat;

/** Checks that the jvm-okhttp4 client has null checks only where a value can be null, and no not-null assertions. */
public class KotlinOkHttpNullHandlingTest {

    private static final String SPEC = "src/test/resources/3_0/kotlin/okhttp-null-handling.yaml";

    @DataProvider(name = "clientVariants")
    public static Object[][] clientVariants() {
        return new Object[][]{
                {"moshi", false}, {"moshi", true},
                {"gson", false}, {"gson", true},
                {"jackson", false}, {"jackson", true},
                {"kotlinx_serialization", false}, {"kotlinx_serialization", true},
        };
    }

    @Test(dataProvider = "clientVariants")
    public void apiClientHasNoNotNullAssertions(String serializationLibrary, boolean useCoroutines) throws IOException {
        assertThat(generateApiClient(serializationLibrary, useCoroutines)).doesNotContain("!!");
    }

    @Test
    public void apiKeysAreAppliedWithoutRedundantNullHandling() throws IOException {
        String apiClient = generateApiClient("moshi", false);

        assertThat(functionSource(apiClient, "updateAuthParams")).isEqualTo(String.join("\n",
                "fun <T> updateAuthParams(requestConfig: RequestConfig<T>) {",
                "        if (requestConfig.usesScheme(\"headerKey\") && requestConfig.headers[\"X-Api-Key\"].isNullOrEmpty()) {",
                "            apiKeyProvider(\"X-Api-Key\")?.let { key ->",
                "                val prefixedKey = apiKeyPrefix[\"X-Api-Key\"]?.let { prefix -> \"$prefix $key\" } ?: key",
                "                requestConfig.headers[\"X-Api-Key\"] = prefixedKey",
                "            }",
                "        }",
                "        if (requestConfig.usesScheme(\"queryKey\") && requestConfig.query[\"api_key\"].isNullOrEmpty()) {",
                "            apiKeyProvider(\"api_key\")?.let { key ->",
                "                val prefixedKey = apiKeyPrefix[\"api_key\"]?.let { prefix -> \"$prefix $key\" } ?: key",
                "                requestConfig.query[\"api_key\"] = listOf(prefixedKey)",
                "            }",
                "        }",
                "        apiKeyProvider(\"session\")?.let { key ->",
                "            val cookies = requestConfig.headers[\"Cookie\"]?.split(\"; \").orEmpty()",
                "            if (requestConfig.usesScheme(\"cookieKey\") && cookies.none { it.startsWith(\"session=\") }) {",
                "                val value = apiKeyPrefix[\"session\"]?.let { prefix -> \"$prefix $key\" } ?: key",
                "                requestConfig.headers[\"Cookie\"] = (cookies + \"session=$value\").joinToString(\"; \")",
                "            }",
                "        }"));
    }

    @Test
    public void onlyNullablePropertiesOfModelQueryParamsAreNullChecked() throws IOException {
        String requestConfig = functionSource(generateSearchApi(false), "searchRequestConfig");

        assertThat(requestConfig)
                .contains("put(\"term\", listOf(requiredFilter.term.toString()))")
                .contains("put(\"optionalFilter[term]\", listOf(optionalFilter.term.toString()))")
                .doesNotContain("requiredFilter.term != null", "requiredFilter.tags != null")
                .doesNotContain("optionalFilter.term != null", "optionalFilter.tags != null");
        assertThat(requestConfig)
                .contains("if (optionalFilter != null) {")
                .contains("if (requiredFilter.owner != null) {", "if (requiredFilter.limit != null) {")
                .contains("if (optionalFilter.owner != null) {", "if (optionalFilter.limit != null) {");
    }

    private static String generateApiClient(String serializationLibrary, boolean useCoroutines) throws IOException {
        return generate(serializationLibrary, useCoroutines, "infrastructure/ApiClient.kt");
    }

    private static String generateSearchApi(boolean useCoroutines) throws IOException {
        return generate("moshi", useCoroutines, "apis/SearchApi.kt");
    }

    private static String generate(String serializationLibrary, boolean useCoroutines, String file) throws IOException {
        File output = Files.createTempDirectory("kotlin-okhttp-null-handling").toFile().getCanonicalFile();
        output.deleteOnExit();
        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setLibrary("jvm-okhttp4")
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, serializationLibrary)
                .addAdditionalProperty(KotlinClientCodegen.USE_COROUTINES, useCoroutines)
                .setInputSpec(SPEC)
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate();

        Path sources = output.toPath().resolve("src/main/kotlin/org/openapitools/client");
        return Files.readString(sources.resolve(file)).replace("\r\n", "\n");
    }

    private static String functionSource(String source, String functionName) {
        return sourceUpTo(source, Pattern.compile("fun (<T> )?" + functionName + "\\("), "\n    }");
    }

    private static String sourceUpTo(String source, Pattern startPattern, String endMarker) {
        Matcher start = startPattern.matcher(source);
        assertThat(start.find()).as("generated declaration %s", startPattern).isTrue();
        return source.substring(start.start(), source.indexOf(endMarker, start.start()));
    }
}
