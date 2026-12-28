package org.openapitools.codegen.kotlin;

import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.KotlinClientCodegen;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

import static org.assertj.core.api.Assertions.assertThat;

/** Checks that the jvm-okhttp4 client only imports what it uses, whatever options are set. */
public class KotlinOkHttpUnusedImportsTest {

    private static final String SPEC = "src/test/resources/3_0/petstore.yaml";
    private static final Pattern IMPORT = Pattern.compile("^import (?:\\w+\\.)+(\\w+)$");

    @DataProvider(name = "clientVariants")
    public static Object[][] clientVariants() {
        return new Object[][]{
                {"moshi", false}, {"moshi", true},
                {"gson", false}, {"gson", true},
                {"jackson", false}, {"jackson", true},
                {"kotlinx_serialization", false}, {"kotlinx_serialization", true},
        };
    }

    @Test(dataProvider = "clientVariants")
    public void apiClientHasNoUnusedImports(String serializationLibrary, boolean useCoroutines) throws IOException {
        assertThat(unusedImports(generateApiClient(serializationLibrary, useCoroutines))).isEmpty();
    }

    private static String generateApiClient(String serializationLibrary, boolean useCoroutines) throws IOException {
        return generate(serializationLibrary, useCoroutines, "infrastructure/ApiClient.kt");
    }

    private static String generate(String serializationLibrary, boolean useCoroutines, String file) throws IOException {
        File output = Files.createTempDirectory("kotlin-okhttp-unused-imports").toFile().getCanonicalFile();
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

    private static List<String> unusedImports(String source) {
        String code = source.lines().filter(line -> !line.startsWith("import ")).collect(Collectors.joining("\n"));
        return source.lines()
                .map(IMPORT::matcher)
                .filter(matcher -> matcher.matches() && !isUsed(matcher.group(1), code))
                .map(Matcher::group)
                .collect(Collectors.toList());
    }

    /** An imported type is referenced without qualifier, whereas an imported extension function follows a dot. */
    private static boolean isUsed(String importedName, String code) {
        boolean isType = Character.isUpperCase(importedName.charAt(0));
        return Pattern.compile((isType ? "(?<![\\w.])" : "\\b") + importedName + "\\b").matcher(code).find();
    }
}
