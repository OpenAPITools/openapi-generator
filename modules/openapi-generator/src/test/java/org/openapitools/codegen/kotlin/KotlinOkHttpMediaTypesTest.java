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

public class KotlinOkHttpMediaTypesTest {

    @Test
    public void filesAndStringsKeepTheirDeclaredMediaType() throws IOException {
        Path api = generate("moshi").resolve("apis/DefaultApi.kt");

        assertFileContains(api,
                "localVariableHeaders[\"Content-Type\"] = \"image/png\"",
                "localVariableHeaders[\"Accept\"] = \"image/png\"",
                "localVariableHeaders[\"Content-Type\"] = \"text/csv\"",
                "localVariableHeaders[\"Accept\"] = \"text/csv\"");
    }

    @Test
    public void objectsAreStillSentAsJson() throws IOException {
        Path api = generate("moshi").resolve("apis/DefaultApi.kt");

        assertFileContains(api, "localVariableHeaders[\"Content-Type\"] = \"application/json\"");
        assertFileNotContains(api, "application/xml");
    }

    @Test
    public void mediaTypeRangeIsNoContentType() throws IOException {
        assertFileNotContains(generate("moshi").resolve("apis/DefaultApi.kt"), "image/*");
    }

    private static Path generate(String serializationLibrary) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/okhttp-other-media-types.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(Map.of("serializationLibrary", serializationLibrary))
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
