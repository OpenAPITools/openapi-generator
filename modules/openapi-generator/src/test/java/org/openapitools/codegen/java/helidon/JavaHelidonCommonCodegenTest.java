/*
 * Copyright 2022, 2024 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 * Copyright (c) 2022, 2024 Oracle and/or its affiliates
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     https://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.openapitools.codegen.java.helidon;

import org.apache.commons.io.file.PathUtils;
import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.AbstractJavaCodegen;
import org.openapitools.codegen.languages.JavaHelidonCommonCodegen;
import org.openapitools.codegen.languages.JavaHelidonServerCodegen;
import org.testng.Assert;
import org.testng.annotations.BeforeMethod;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

public class JavaHelidonCommonCodegenTest {

    private DefaultGenerator mpServerGenerator;
    private DefaultGenerator mpClientGenerator;
    private CodegenConfigurator mpServerConfigurator;
    private CodegenConfigurator mpClientConfigurator;
    private String mpServerOutputDir;
    private String mpClientOutputDir;

    @BeforeMethod
    public void setup() throws IOException {
        File mpServerOutput = Files.createTempDirectory("testMpServer").toFile();
        mpServerOutput.deleteOnExit();
        mpServerOutputDir = mpServerOutput.getAbsolutePath().replace('\\', '/');

        File mpClientOutput = Files.createTempDirectory("testMpClient").toFile();
        mpClientOutputDir = mpClientOutput.getAbsolutePath().replace('\\', '/');

        mpServerConfigurator = new CodegenConfigurator()
                .setGeneratorName("java-helidon-server")
                .setLibrary("mp")
                .setInputSpec("src/test/resources/3_0/helidon/petstore-for-testing.yaml")
                .setOutputDir(mpServerOutputDir);

        mpClientConfigurator = new CodegenConfigurator()
                .setGeneratorName("java-helidon-client")
                .setLibrary("mp")
                .setInputSpec("src/test/resources/3_0/helidon/petstore-for-testing.yaml")
                .setOutputDir(mpClientOutputDir);


        mpServerGenerator = new DefaultGenerator();
        mpClientGenerator = new DefaultGenerator();
    }

    @Test
    public void testOneOfInterfaceInheritedEnumDiscriminator() throws IOException {
        File output = Files.createTempDirectory("testHelidonEnumDisc").toFile();
        output.deleteOnExit();
        String outputDir = output.getAbsolutePath().replace('\\', '/');

        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("java-helidon-client")
                .setLibrary("mp")
                .setInputSpec("src/test/resources/3_0/oneOfDiscriminator.yaml")
                .addAdditionalProperty(AbstractJavaCodegen.USE_ONE_OF_INTERFACES, true)
                .addAdditionalProperty(CodegenConstants.LEGACY_DISCRIMINATOR_BEHAVIOR, false)
                .setOutputDir(outputDir);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.SUPPORTING_FILES, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.opts(configurator.toClientOptInput()).generate();

        // Issue #22541: the inline-enum discriminator inherited from a base schema via allOf must
        // resolve to the enum type in the oneOf interface getter, not String.
        TestUtils.assertFileContains(
                Paths.get(outputDir + "/src/main/java/org/openapitools/client/model/PetResponseEnumDisc.java"),
                "PetTypeEnum getPetType()");
    }

    @Test
    public void testSeBinaryResponses() throws IOException {
        Path output = Files.createTempDirectory("helidonBinaryResponses");
        try {
            CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("java-helidon-server")
                    .setLibrary("se")
                    .setInputSpec("src/test/resources/3_0/helidon/binary-response.yaml")
                    .setOutputDir(output.toString())
                    .addAdditionalProperty(JavaHelidonCommonCodegen.HELIDON_VERSION, "4.2.3")
                    .addAdditionalProperty(JavaHelidonServerCodegen.USE_ABSTRACT_CLASS, true)
                    .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "jackson")
                    .addAdditionalProperty("fullProject", false)
                    .addAdditionalProperty("x-helidon-groupBy", "first-path-segment");
            new DefaultGenerator().opts(configurator.toClientOptInput()).generate();

            Path api = output.resolve("src/main/java/org/openapitools/server/api");
            Path download = api.resolve("BugsService.java");
            String[] streamImports = {
                    "import java.io.InputStream;",
                    "import java.io.IOException;",
                    "import java.io.UncheckedIOException;"
            };
            TestUtils.assertFileContains(download, streamImports);
            TestUtils.assertFileContains(download,
                    "record Response200(InputStream response)",
                    "Builder response(InputStream response)",
                    "try (var output = _serverResponse.outputStream())",
                    "response.transferTo(output);",
                    "catch (IOException e)",
                    "throw new UncheckedIOException(e);",
                    "} else { _serverResponse.send(); }");
            TestUtils.assertFileNotContains(download, "_serverResponse.contentLength(");

            // Response helpers are also generated for non-success status codes.
            TestUtils.assertFileContains(api.resolve("ReportsService.java"), streamImports);
            Path info = api.resolve("InfoService.java");
            TestUtils.assertFileContains(info, "record Response200(String response)", "_serverResponse.send(response);");
            TestUtils.assertFileNotContains(info, streamImports);
        } finally {
            PathUtils.deleteDirectory(output);
        }
    }

    @Test
    public void defaultVersionTest() {
        runServerVersionTest(null, null);
    }

    @Test
    public void customHelidonVersionOnlyTest() {
        runServerVersionTest("3.0.0", null);
    }

    @Test
    void customHelidonMajorVersionOnlyTest() {
        runServerVersionTest("3", null);
    }

    @Test
    public void customParentVersionOnlyTest() {
        runServerVersionTest(null, "3.0.0");
    }

    @Test
    public void bothEqualsVersionTest() {
        runServerVersionTest("3.0.0", "3.0.0");
    }

    @Test
    public void bothNotEqualsVersionTest() {
        IllegalArgumentException e = Assert.expectThrows(IllegalArgumentException.class, () -> runServerVersionTest("1.0.0", "2.0.0"));
        Assert.assertEquals(
                "Both parentVersion and helidonVersion properties were set with different value.",
                e.getMessage());
    }

    @Test
    void customHelidonVersionOnlyClientTest() {
        runClientVersionTest("4", null);
    }

    private void runServerVersionTest(String helidonVersion, String parentVersion) {
        runVersionTest(helidonVersion, parentVersion, mpServerGenerator, mpServerConfigurator, mpServerOutputDir);
    }

    private void runClientVersionTest(String helidonVersion, String parentVersion) {
        runVersionTest(helidonVersion, parentVersion, mpClientGenerator, mpClientConfigurator, mpClientOutputDir);
    }

    private void runVersionTest(String helidonVersion,
                                String parentVersion,
                                DefaultGenerator generator,
                                CodegenConfigurator configurator,
                                String outputDir) {
        Map<String, Object> additionalProperties = new HashMap<>();
        String expected = JavaHelidonCommonCodegen.defaultHelidonVersion();
        if (parentVersion != null) {
            additionalProperties.put(CodegenConstants.PARENT_VERSION, parentVersion);
            expected = JavaHelidonCommonCodegen.chooseVersion(parentVersion);
        }
        if (helidonVersion != null) {
            additionalProperties.put("helidonVersion", helidonVersion);
            expected = JavaHelidonCommonCodegen.chooseVersion(helidonVersion);
        }
        generator.opts(configurator.setAdditionalProperties(additionalProperties)
                .toClientOptInput());
        List<File> files = generator.generate();

        TestUtils.ensureContainsFile(files, Paths.get(outputDir).toFile(), "pom.xml");
        TestUtils.assertFileContains(Paths.get(outputDir + "/pom.xml"),
                String.format(Locale.ROOT, "<version>%s</version>", expected));
    }

}
