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

public class KotlinClientDateDefaultsTest {

    @DataProvider
    public static Object[][] dateLibraries() {
        return new Object[][]{
                {"java8", "java.time.LocalDate.parse(\"2026-01-02\")", "java.time.OffsetDateTime.parse(\"2026-01-02T10:00:00+02:00\")"},
                {"java8-localdatetime", "java.time.LocalDate.parse(\"2026-01-02\")", "java.time.LocalDateTime.parse(\"2026-01-02T10:00:00\")"},
                {"threetenbp", "org.threeten.bp.LocalDate.parse(\"2026-01-02\")", "org.threeten.bp.OffsetDateTime.parse(\"2026-01-02T10:00:00+02:00\")"},
                {"kotlinx-datetime", "kotlinx.datetime.LocalDate.parse(\"2026-01-02\")", "kotlin.time.Instant.parse(\"2026-01-02T10:00:00+02:00\")"},
                {"string", "\"2026-01-02\"", "\"2026-01-02T10:00:00+02:00\""}};
    }

    @Test(dataProvider = "dateLibraries")
    public void generatesDateDefaults(String dateLibrary, String date, String dateTime) throws IOException {
        Path client = generate(Map.of("dateLibrary", dateLibrary));

        assertFileContains(client.resolve("models/Appointment.kt"), "? = " + date + ",", "? = " + dateTime + ",", "= arrayListOf(" + date + ",");
        assertFileContains(client.resolve("apis/DefaultApi.kt"), "? = " + date);
    }

    @Test
    public void propertiesWithoutADefaultStayNull() throws IOException {
        assertFileContains(generate(Map.of()).resolve("models/Appointment.kt"), "val other: java.time.LocalDate? = null");
    }

    private static Path generate(Map<String, Object> properties) throws IOException {
        Path output = Files.createTempDirectory("kotlin-client");
        output.toFile().deleteOnExit();
        new DefaultGenerator(false).opts(new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/kotlin/default-values-dates.yaml")
                .setOutputDir(output.toString())
                .setAdditionalProperties(properties)
                .toClientOptInput()).generate();
        return output.resolve("src/main/kotlin/org/openapitools/client");
    }
}
