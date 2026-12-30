package org.openapitools.codegen.kotlin;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;

import static org.openapitools.codegen.TestUtils.assertFileContains;
import static org.openapitools.codegen.TestUtils.assertFileNotContains;

public class KotlinClientByteFormatTest {

    @DataProvider
    public static Object[][] serializationLibraries() {
        return new Object[][]{{"moshi"}, {"gson"}, {"kotlinx_serialization"}};
    }

    @Test(dataProvider = "serializationLibraries")
    public void readsAndWritesBytesAsBase64(String serializationLibrary) throws IOException {
        Path adapter = generate(Map.of("serializationLibrary", serializationLibrary)).resolve("infrastructure/ByteArrayAdapter.kt");

        assertFileContains(adapter, "import java.util.Base64", "Base64.getEncoder().encodeToString(", "Base64.getDecoder().decode(");
        assertFileNotContains(adapter, "= String(data)", "(String(value))", "toByteArray()", "android");
    }

    @Test(dataProvider = "serializationLibraries")
    public void supportsOldAndroidVersions(String serializationLibrary) throws IOException {
        Path adapter = generate(Map.of("serializationLibrary", serializationLibrary, "supportAndroidApiLevel25AndBelow", true))
                .resolve("infrastructure/ByteArrayAdapter.kt");

        assertFileContains(adapter, "import android.util.Base64", "Base64.NO_WRAP");
        assertFileNotContains(adapter, "java.util.Base64");
    }

    @Test
    public void multiplatformKeepsItsOwnSerializer() throws IOException {
        Path output = generate(Map.of("library", "multiplatform", "serializationLibrary", "kotlinx_serialization", "dateLibrary", "kotlinx-datetime")).resolve("../../../../..").normalize();

        assertFileContains(output.resolve("commonMain/kotlin/org/openapitools/client/models/Document.kt"),
                "kotlin.collections.List<@Contextual org.openapitools.client.infrastructure.Base64ByteArray>");
    }

    @Test
    public void usesTheAdapterForKotlinxSerialization() throws IOException {
        Path client = generate(Map.of("serializationLibrary", "kotlinx_serialization"));

        assertFileContains(client.resolve("infrastructure/Serializer.kt"), "contextual(ByteArray::class, ByteArrayAdapter)");
        assertFileContains(client.resolve("models/Document.kt"),
                "@Contextual @SerialName(value = \"content\")",
                "@Contextual @SerialName(value = \"thumbnail\")",
                "val pages: kotlin.collections.List<@Contextual kotlin.ByteArray>",
                "val chapters: kotlin.collections.List<kotlin.collections.List<@Contextual kotlin.ByteArray>>",
                "val attachments: kotlin.collections.Map<kotlin.String, @Contextual kotlin.ByteArray>");
    }

    @Test
    public void ktorHasNoAdapterForKotlinxSerialization() throws IOException {
        Path client = generate(Map.of("library", "jvm-ktor", "serializationLibrary", "kotlinx_serialization"));

        assertFileNotContains(client.resolve("models/Document.kt"), "@Contextual kotlin.ByteArray");
    }

    private static Path generate(Map<String, Object> properties) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/format-byte.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(properties)
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
