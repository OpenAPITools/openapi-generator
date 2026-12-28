package org.openapitools.codegen.kotlin;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;

import static org.openapitools.codegen.TestUtils.assertFileContains;

public class KotlinOkHttpFormObjectsTest {

    @Test
    public void objectsInUrlencodedFormsAreJson() throws IOException {
        Path client = generate("kotlinx_serialization");

        assertFileContains(client.resolve("apis/DefaultApi.kt"),
                "\"metadata\" to PartConfig(body = metadata, headers = mutableMapOf(\"Content-Type\" to \"application/json\"), "
                        + "serializer = { obj -> Serializer.kotlinxSerializationJson.encodeToString<FileMetadata?>(obj as FileMetadata?) })");
        assertFileContains(client.resolve("infrastructure/ApiClient.kt"),
                "else -> add(name, serializeFormField(part.body, part))");
    }

    private static Path generate(String serializationLibrary) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/multipart-objects.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(Map.of("serializationLibrary", serializationLibrary))
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
