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

public class KotlinOkHttpFormBytesTest {

    @Test
    public void bytesAreSentAsBase64() throws IOException {
        assertFileContains(generate("moshi").resolve("apis/DefaultApi.kt"),
                "PartConfig(body = `data`.let { parameterToString(it) }, headers = mutableMapOf())",
                "PartConfig(body = optionalData?.let { parameterToString(it) }, headers = mutableMapOf(\"Content-Type\" to \"text/plain\"))",
                "PartConfig(body = anything, headers = mutableMapOf(\"Content-Type\" to \"application/json\"), serializer = null)");
    }

    @Test
    public void textHasNoSerializerForBytes() throws IOException {
        assertFileNotContains(generate("kotlinx_serialization").resolve("apis/DefaultApi.kt"), "encodeToString<kotlin.ByteArray>");
    }

    private static Path generate(String serializationLibrary) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/okhttp-form-bytes.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(Map.of("serializationLibrary", serializationLibrary))
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
