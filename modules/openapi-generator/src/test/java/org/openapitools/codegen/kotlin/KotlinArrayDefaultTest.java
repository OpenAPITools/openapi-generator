package org.openapitools.codegen.kotlin;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;

import static org.openapitools.codegen.TestUtils.assertFileContains;

public class KotlinArrayDefaultTest {

    @DataProvider
    public Object[][] modelsOfGenerators() {
        return new Object[][]{
                {"kotlin", "src/main/kotlin/org/openapitools/client/models"},
                {"kotlin-spring", "src/main/kotlin/org/openapitools/model"},
        };
    }

    /**
     * The parser can return the same object for equal schemas of an OpenAPI 3.1 document, here the items of the array
     * and the string of another model.
     */
    @Test(dataProvider = "modelsOfGenerators")
    public void defaultOfArrayDoesNotChangeOtherSchemas(String generator, String models) throws IOException {
        Path output = generate(generator);

        assertFileContains(output.resolve(models).resolve("Book.kt"), "val tags: kotlin.collections.List<kotlin.String>? = arrayListOf(\"new\",\"used\")");
        assertFileContains(output.resolve(models).resolve("Customer.kt"), "val email: kotlin.String? = null");
    }

    private static Path generate(String generator) throws IOException {
        Path output = Files.createTempDirectory("kotlin-array-default");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName(generator)
                .setInputSpec("src/test/resources/3_1/kotlin/array-default.yaml")
                .setOutputDir(output.toString())
                .toClientOptInput()).generate();
        return output;
    }
}
