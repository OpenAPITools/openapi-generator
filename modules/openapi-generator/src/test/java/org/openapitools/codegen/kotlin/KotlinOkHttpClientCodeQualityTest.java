package org.openapitools.codegen.kotlin;

import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.KotlinClientCodegen;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static org.assertj.core.api.Assertions.assertThat;

/** Checks that the jvm-okhttp4 client has no redundant expressions, which a formatter cannot remove for the user. */
public class KotlinOkHttpClientCodeQualityTest {

    private static final String SPEC = "src/test/resources/3_0/kotlin/okhttp-code-quality.yaml";

    @Test
    public void contentTypeOfUnrecognizedBytesFallsBackToOctetStream() throws IOException {
        // URLConnection.guessContentTypeFromStream returns null when it does not recognize the bytes
        assertThat(functionSource(generateApiClient("moshi", false), "guessContentTypeFromByteArray"))
                .contains("val contentType: String? = try {")
                .contains("return contentType ?: OCTET_MEDIA_TYPE");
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
