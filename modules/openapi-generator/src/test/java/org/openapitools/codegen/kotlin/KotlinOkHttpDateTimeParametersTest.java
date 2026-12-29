package org.openapitools.codegen.kotlin;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;

import static org.openapitools.codegen.TestUtils.assertFileContains;

public class KotlinOkHttpDateTimeParametersTest {

    @Test
    public void serializesDatesInEveryLocationLikeASingleQueryParameter() throws IOException {
        Path api = generate(Map.of()).resolve("apis/DefaultApi.kt");

        assertFileContains(api,
                "encodeURIComponent(parseDateToQueryString<java.time.LocalDate>(day))",
                "encodeURIComponent(parseDateToQueryString<java.time.OffsetDateTime>(moment))",
                "localVariableHeaders[\"X-Moment\"] = parseDateToQueryString<java.time.OffsetDateTime>(this)",
                "localVariableHeaders[\"X-Moments\"] = this.joinToString(separator = collectionDelimiter(\"csv\")) { parseDateToQueryString<java.time.OffsetDateTime>(it) }",
                "toMultiValue(moments.toList(), \"multi\") { parseDateToQueryString<java.time.OffsetDateTime>(it) }",
                "toMultiValue(days.toList(), \"multi\") { parseDateToQueryString<java.time.LocalDate>(it) }");
    }

    @Test
    public void leavesOtherParametersUnchanged() throws IOException {
        Path api = generate(Map.of()).resolve("apis/DefaultApi.kt");

        assertFileContains(api,
                "localVariableHeaders[\"X-Text\"] = this.toString()",
                "put(\"names\", toMultiValue(names.toList(), \"multi\"))");
    }

    private static Path generate(Map<String, Object> properties) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/date-time-parameters.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(properties)
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
