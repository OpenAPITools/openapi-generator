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
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * Guards the jvm-okhttp4 client against findings that a formatter cannot fix for the user:
 * leftover TODOs, not-null assertions, unused imports, needless null checks and redundant expressions.
 */
public class KotlinOkHttpClientCodeQualityTest {

    private static final String SPEC = "src/test/resources/3_0/kotlin/okhttp-code-quality.yaml";
    private static final Pattern IMPORT = Pattern.compile("^import (?:\\w+\\.)+(\\w+)$");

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
    public void apiClientHasNoTodoComments(String serializationLibrary, boolean useCoroutines) throws IOException {
        assertThat(generateApiClient(serializationLibrary, useCoroutines)).doesNotContain("TODO");
    }

    @Test(dataProvider = "clientVariants")
    public void apiClientHasNoNotNullAssertions(String serializationLibrary, boolean useCoroutines) throws IOException {
        assertThat(generateApiClient(serializationLibrary, useCoroutines)).doesNotContain("!!");
    }

    @Test(dataProvider = "clientVariants")
    public void apiClientHasNoUnusedImports(String serializationLibrary, boolean useCoroutines) throws IOException {
        assertThat(unusedImports(generateApiClient(serializationLibrary, useCoroutines))).isEmpty();
    }

    @Test
    public void apiKeysAreAppliedWithoutRedundantNullHandling() throws IOException {
        String apiClient = generateApiClient("moshi", false);

        assertThat(functionSource(apiClient, "updateAuthParams")).isEqualTo(String.join("\n",
                "fun <T> updateAuthParams(requestConfig: RequestConfig<T>) {",
                "        if (requestConfig.headers[\"X-Api-Key\"].isNullOrEmpty()) {",
                "            apiKey[\"X-Api-Key\"]?.let { key ->",
                "                val prefixedKey = apiKeyPrefix[\"X-Api-Key\"]?.let { prefix -> \"$prefix $key\" } ?: key",
                "                requestConfig.headers[\"X-Api-Key\"] = prefixedKey",
                "            }",
                "        }",
                "        if (requestConfig.query[\"api_key\"].isNullOrEmpty()) {",
                "            apiKey[\"api_key\"]?.let { key ->",
                "                val prefixedKey = apiKeyPrefix[\"api_key\"]?.let { prefix -> \"$prefix $key\" } ?: key",
                "                requestConfig.query[\"api_key\"] = listOf(prefixedKey)",
                "            }",
                "        }",
                "        apiKey[\"session\"]?.let { key ->",
                "            val cookies = requestConfig.headers[\"Cookie\"]?.split(\"; \").orEmpty()",
                "            if (cookies.none { it.startsWith(\"session=\") }) {",
                "                val value = apiKeyPrefix[\"session\"]?.let { prefix -> \"$prefix $key\" } ?: key",
                "                requestConfig.headers[\"Cookie\"] = (cookies + \"session=$value\").joinToString(\"; \")",
                "            }",
                "        }"));
    }

    @Test
    public void contentTypeOfUnrecognizedBytesFallsBackToOctetStream() throws IOException {
        // URLConnection.guessContentTypeFromStream returns null when it does not recognize the bytes
        assertThat(functionSource(generateApiClient("moshi", false), "guessContentTypeFromByteArray"))
                .contains("val contentType: String? = try {")
                .contains("return contentType ?: OCTET_MEDIA_TYPE");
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

    @Test
    public void inlineEnumToStringHasNoRedundantStringTemplate() throws IOException {
        String searchApi = generateSearchApi(false);

        assertThat(enumSource(searchApi, "SortOrderSearch")).endsWith("override fun toString(): kotlin.String = value");
        assertThat(enumSource(searchApi, "PageSizeSearch")).endsWith("override fun toString(): kotlin.String = value.toString()");
    }

    @Test
    public void unitReturnTypeIsOmittedForBlockBodies() throws IOException {
        assertThat(generateSearchApi(false))
                .contains("fun clearSearch() {")
                .contains("fun clearSearchWithHttpInfo(): ApiResponse<Unit?> {")
                .contains("pageSize: PageSizeSearch? = null): kotlin.String {");
    }

    @Test
    public void unitReturnTypeIsKeptForExpressionBodies() throws IOException {
        assertThat(generateSearchApi(true))
                .contains("suspend fun clearSearch(): Unit = withContext(Dispatchers.IO) {");
    }

    private static String generateApiClient(String serializationLibrary, boolean useCoroutines) throws IOException {
        return generate(serializationLibrary, useCoroutines, "infrastructure/ApiClient.kt");
    }

    private static String generateSearchApi(boolean useCoroutines) throws IOException {
        return generate("moshi", useCoroutines, "apis/SearchApi.kt");
    }

    private static String generate(String serializationLibrary, boolean useCoroutines, String file) throws IOException {
        File output = Files.createTempDirectory("kotlin-okhttp-code-quality").toFile().getCanonicalFile();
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

    private static List<String> unusedImports(String source) {
        String code = source.lines().filter(line -> !line.startsWith("import ")).collect(Collectors.joining("\n"));
        return source.lines()
                .map(IMPORT::matcher)
                .filter(matcher -> matcher.matches() && !isUsed(matcher.group(1), code))
                .map(Matcher::group)
                .collect(Collectors.toList());
    }

    /** An imported type is referenced without qualifier, whereas an imported extension function follows a dot. */
    private static boolean isUsed(String importedName, String code) {
        boolean isType = Character.isUpperCase(importedName.charAt(0));
        return Pattern.compile((isType ? "(?<![\\w.])" : "\\b") + importedName + "\\b").matcher(code).find();
    }

    private static String functionSource(String source, String functionName) {
        return sourceUpTo(source, Pattern.compile("fun (<T> )?" + functionName + "\\("), "\n    }");
    }

    private static String enumSource(String source, String enumName) {
        return sourceUpTo(source, Pattern.compile("enum class " + enumName + "\\("), "\n     }");
    }

    private static String sourceUpTo(String source, Pattern startPattern, String endMarker) {
        Matcher start = startPattern.matcher(source);
        assertThat(start.find()).as("generated declaration %s", startPattern).isTrue();
        return source.substring(start.start(), source.indexOf(endMarker, start.start()));
    }
}
