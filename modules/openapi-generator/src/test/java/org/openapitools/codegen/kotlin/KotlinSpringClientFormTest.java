package org.openapitools.codegen.kotlin;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;

import static org.openapitools.codegen.TestUtils.assertFileContains;

/**
 * A form body arrives in ApiClient as a map of PartConfig, which Spring cannot write.
 */
public class KotlinSpringClientFormTest {

    @DataProvider(name = "springClients")
    public Object[][] springClients() {
        return new Object[][]{
                {"jvm-spring-restclient", "body(formValues(requestConfig.body))"},
                {"jvm-spring-webclient", "body(BodyInserters.fromFormData(formValues(requestConfig.body)))"},
        };
    }

    @Test(dataProvider = "springClients")
    public void formBodyIsConvertedToFormValues(String library, String formBody) throws IOException {
        Path apiClient = generateApiClient(library);

        assertFileContains(apiClient, "MediaType.APPLICATION_FORM_URLENCODED_VALUE -> {", formBody);
    }

    private static Path generateApiClient(String library) throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setLibrary(library)
                .addAdditionalProperty("serializationLibrary", "jackson")
                .addAdditionalProperty("useSpringBoot3", true)
                .setInputSpec("src/test/resources/3_0/echo_api.yaml")
                .setOutputDir(output.getAbsolutePath());
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        return Paths.get(output.getAbsolutePath(), "src/main/kotlin/org/openapitools/client/infrastructure/ApiClient.kt");
    }
}
