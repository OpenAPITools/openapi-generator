package org.openapitools.codegen.kotlin;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;

import static org.openapitools.codegen.TestUtils.assertFileContains;

public class KotlinOkHttpPartContentTypeTest {

    @Test
    public void onlyJsonPartsHaveASerializer() throws IOException {
        assertFileContains(generate("kotlinx_serialization").resolve("apis/DefaultApi.kt"),
                "\"text\" to PartConfig(body = text, headers = mutableMapOf(\"Content-Type\" to \"text/plain\")),",
                "\"tags\" to PartConfig(body = tags, headers = mutableMapOf(\"Content-Type\" to \"text/plain\")),",
                "\"quoted\" to PartConfig(body = quoted, headers = mutableMapOf(\"Content-Type\" to \"application/json\"), "
                        + "serializer = { obj -> Serializer.kotlinxSerializationJson.encodeToString<kotlin.String?>(obj as kotlin.String?) }),");
    }

    private static Path generate(String serializationLibrary) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/okhttp-part-content-types.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(Map.of("serializationLibrary", serializationLibrary))
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
