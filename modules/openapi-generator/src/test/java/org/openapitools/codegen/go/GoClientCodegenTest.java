/*
 * Copyright 2018 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 * Copyright 2018 SmartBear Software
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

package org.openapitools.codegen.go;

import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.PathItem;
import io.swagger.v3.oas.models.media.ObjectSchema;
import io.swagger.v3.oas.models.media.StringSchema;
import org.apache.commons.io.FileUtils;
import org.openapitools.codegen.*;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.GoClientCodegen;
import org.testng.Assert;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.regex.Pattern;


public class GoClientCodegenTest {

    @Test
    public void testInitialConfigValues() throws Exception {
        final GoClientCodegen codegen = new GoClientCodegen();
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.TRUE);
        Assert.assertTrue(codegen.isHideGenerationTimestamp());
        Assert.assertNull(codegen.additionalProperties().get(GoClientCodegen.MODEL_FILE_FOLDER));
    }

    @Test
    public void testSettersForConfigValues() throws Exception {
        final GoClientCodegen codegen = new GoClientCodegen();
        codegen.setHideGenerationTimestamp(false);
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.FALSE);
        Assert.assertFalse(codegen.isHideGenerationTimestamp());
    }

    @Test
    public void testAdditionalPropertiesPutForConfigValues() throws Exception {
        final GoClientCodegen codegen = new GoClientCodegen();
        codegen.additionalProperties().put(CodegenConstants.HIDE_GENERATION_TIMESTAMP, false);
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.FALSE);
        Assert.assertFalse(codegen.isHideGenerationTimestamp());
    }

    @Test(description = "test example value for body parameter")
    public void bodyParameterTest() {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/2_0/petstore-with-fake-endpoints-models-for-testing.yaml");
        final GoClientCodegen codegen = new GoClientCodegen();
        codegen.setOpenAPI(openAPI);
        final String path = "/fake";
        final Operation p = openAPI.getPaths().get(path).getGet();
        final CodegenOperation op = codegen.fromOperation(path, "post", p, null);
        Assert.assertEquals(op.formParams.size(), 2);
        CodegenParameter bp = op.formParams.get(0);
        Assert.assertFalse(bp.isPrimitiveType);
    }

    @Test(description = "test to ensure the parameter names are unique")
    public void ensureParameterNameUniqueTest() {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/conflictingParameter.yaml");
        final GoClientCodegen codegen = new GoClientCodegen();
        codegen.setOpenAPI(openAPI);
        final String path = "/pet/{id}";
        final Operation p = openAPI.getPaths().get(path).getPost();
        final CodegenOperation op = codegen.fromOperation(path, "post", p, null);
        Assert.assertEquals(op.allParams.size(), 9);
        CodegenParameter cp = op.allParams.get(0);
        Assert.assertEquals(cp.paramName, "id");
        CodegenParameter cp2 = op.allParams.get(1);
        Assert.assertEquals(cp2.paramName, "id2");
        CodegenParameter cp3 = op.allParams.get(2);
        Assert.assertEquals(cp3.paramName, "id3");
        CodegenParameter cp4 = op.allParams.get(3);
        Assert.assertEquals(cp4.paramName, "id4");
        CodegenParameter cp5 = op.allParams.get(4);
        Assert.assertEquals(cp5.paramName, "id5");
    }

    @Test
    public void testFilenames() throws Exception {
        final GoClientCodegen codegen = new GoClientCodegen();

        // Model names are generated from schema / definition names
        Assert.assertEquals(codegen.toModelFilename("Animal"), "model_animal");
        Assert.assertEquals(codegen.toModelFilename("AnimalTest"), "model_animal_test_");
        Assert.assertEquals(codegen.toModelFilename("AnimalFarm"), "model_animal_farm");
        Assert.assertEquals(codegen.toModelFilename("AnimalFarmTest"), "model_animal_farm_test_");
        Assert.assertEquals(codegen.toModelFilename("MobileIos"), "model_mobile_ios_");

        // API names are generated from tag names
        Assert.assertEquals(codegen.toApiFilename("Animal"), "api_animal");
        Assert.assertEquals(codegen.toApiFilename("Animal Test"), "api_animal_test_");
        Assert.assertEquals(codegen.toApiFilename("Animal Farm"), "api_animal_farm");
        Assert.assertEquals(codegen.toApiFilename("Animal Farm Test"), "api_animal_farm_test_");
        Assert.assertEquals(codegen.toApiFilename("Mobile Ios"), "api_mobile_ios_");
    }

    @Test
    public void testPrimitiveTypeInOneOf() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_0/oneOf_primitive.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        System.out.println(files);
        files.forEach(File::deleteOnExit);

        Path modelFile = Paths.get(output + "/model_example.go");
        TestUtils.assertFileContains(modelFile, "Child *Child");
        TestUtils.assertFileContains(modelFile, "Int32 *int32");
        TestUtils.assertFileContains(modelFile, "dst.Int32");
        TestUtils.assertFileNotContains(modelFile, "int32 *int32");
        TestUtils.assertFileNotContains(modelFile, "dst.int32");
    }

    @Test
    public void testJsonContentHeaderUsesJsonSerialization() throws IOException {
        File output = Files.createTempDirectory("go-json-header").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_1/go/json-header-content.yaml")
                .setOutputDir(output.getAbsolutePath());

        List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path api = Paths.get(output.getAbsolutePath(), "api_default.go");
        TestUtils.assertFileContains(api,
                "parameterToJSONHeaderValue(r.xJsonArg)",
                "parameterToJSONHeaderValue(r.xVendorJson)",
                "parameterToJSONHeaderValue(r.xOptionalJson)",
                "localVarHeaderParams[\"X-Json-Arg\"] = jsonHeaderValue",
                "localVarHeaderParams[\"X-Vendor-Json\"] = jsonHeaderValue",
                "parameterAddToHeaderOrQuery(localVarHeaderParams, \"X-Plain-Arg\", r.xPlainArg",
                "parameterAddToHeaderOrQuery(localVarHeaderParams, \"X-Required-Plain\", r.xRequiredPlain");
        TestUtils.assertFileNotContains(api,
                "parameterAddToHeaderOrQuery(localVarHeaderParams, \"X-Json-Arg\", r.xJsonArg",
                "parameterAddToHeaderOrQuery(localVarHeaderParams, \"X-Vendor-Json\", r.xVendorJson");
        TestUtils.assertFileContains(Paths.get(output.getAbsolutePath(), "client.go"),
                "func parameterToJSONHeaderValue(obj interface{}) (string, error)");
    }

    @Test
    public void testJsonContentHeaderIsASCIISafe() throws IOException, InterruptedException {
        File output = Files.createTempDirectory("go-json-header-ascii").toFile();
        output.deleteOnExit();
        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .addAdditionalProperty("packageName", "headerrepro")
                .setInputSpec("src/test/resources/3_1/go/json-header-content.yaml")
                .setOutputDir(output.getAbsolutePath());
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);
        TestUtils.assertFileContains(Paths.get(output.getAbsolutePath(), "client.go"),
                "func parameterToJSONHeaderValue(obj interface{}) (string, error)",
                "utf16.EncodeRune(r)");

        if (!hasGo123OrLater()) {
            return;
        }
        Files.copy(Paths.get("src/test/resources/3_1/go/json-header-ascii_test.go"),
                Paths.get(output.getAbsolutePath(), "json-header-ascii_test.go")).toFile().deleteOnExit();
        Process goTest = new ProcessBuilder("go", "test", "-mod=mod", "-run", "^TestJSONHeaderASCII", ".")
                .directory(output).redirectErrorStream(true).start();
        String goOutput = new String(goTest.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
        Assert.assertEquals(goTest.waitFor(), 0, goOutput);
    }

    @DataProvider
    public Object[][] jsonResponseHeaderVersions() {
        return new Object[][]{
                {"response-header-content", "3.1.0", false},
                {"response-header-content", "3.0.3", true},
                {"response-header-nullable", "3.1.0", false}
        };
    }

    @Test(dataProvider = "jsonResponseHeaderVersions")
    public void testJsonResponseHeaders(String fixture, String version, boolean interfacesAndStructPrefix) throws IOException, InterruptedException {
        File output = Files.createTempDirectory("go-json-response-headers").toFile();
        try {
            Path fixtures = Paths.get("src/test/resources/3_1/go");
            String spec = Files.readString(fixtures.resolve(fixture + ".yaml"));
            if ("3.0.3".equals(version)) {
                spec = spec.replace("openapi: 3.1.0", "openapi: 3.0.3")
                        .replace("type: [string, 'null']", "type: string\n                    nullable: true");
            }
            Path input = output.toPath().resolve("input.yaml");
            Files.writeString(input, spec);
            CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("go")
                    .setInputSpec(input.toString())
                    .addAdditionalProperty("generateInterfaces", interfacesAndStructPrefix)
                    .addAdditionalProperty("structPrefix", interfacesAndStructPrefix)
                    .setOutputDir(output.getAbsolutePath());
            new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
            TestUtils.assertFileNotContains(output.toPath().resolve("api_default.go"),
                    "XPlainHeader(", "XOtherHeader(", "cOnTeNt-TyPe");
            if ("response-header-content".equals(fixture)) {
                TestUtils.assertFileContains(output.toPath().resolve("docs/DefaultAPI.md"), "X-Left\\|Right&#x60;");
                TestUtils.assertFileContains(output.toPath().resolve("api_default.go"), "X-Left|Right`");
            }
            Files.copy(fixtures.resolve(fixture + "_test.go"), output.toPath().resolve(fixture + "_test.go"));
            runResponseHeaderTests(output);
        } finally {
            FileUtils.deleteDirectory(output);
        }
    }

    private boolean hasGo123OrLater() throws InterruptedException {
        try {
            Process goVersion = new ProcessBuilder("go", "version").start();
            if (goVersion.waitFor() != 0) {
                return false;
            }
            Matcher version = Pattern.compile("go(\\d+)\\.(\\d+)")
                    .matcher(new String(goVersion.getInputStream().readAllBytes(), StandardCharsets.UTF_8));
            return version.find() && (Integer.parseInt(version.group(1)) > 1
                    || (Integer.parseInt(version.group(1)) == 1 && Integer.parseInt(version.group(2)) >= 23));
        } catch (IOException ignored) {
            return false;
        }
    }

    private void runResponseHeaderTests(File output) throws IOException, InterruptedException {
        if (!hasGo123OrLater()) {
            throw new org.testng.SkipException("Go 1.23 or later is required");
        }
        Process goTest = new ProcessBuilder("go", "test", "-mod=mod", "-v", "-run", "^TestJSONResponseHeader", ".")
                .directory(output).redirectErrorStream(true).start();
        String goOutput = new String(goTest.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
        Assert.assertEquals(goTest.waitFor(), 0, goOutput);
    }

    @Test
    public void testJsonResponseHeadersWithoutNormalizer() throws IOException, InterruptedException {
        Path output = Files.createTempDirectory("go-response-header-disabled");
        try {
            ClientOptInput input = new CodegenConfigurator().setGeneratorName("go")
                    .setInputSpec("src/test/resources/3_1/go/response-header-nullable.yaml")
                    .addOpenapiNormalizer("DISABLE_ALL", "true")
                    .setOutputDir(output.toString()).toClientOptInput();
            var text = input.getOpenAPI().getComponents().getSchemas().get("Text");
            text.setTypes(new LinkedHashSet<>(List.of("null", "string")));
            new DefaultGenerator().opts(input).generate();
            TestUtils.assertFileContains(output.resolve("api_default.go"),
                    "func ParseReadXAliasHeader(response *http.Response) (*string, bool, error)",
                    "func ParseReadXTypesHeader(response *http.Response) (*string, bool, error)");
            Assert.assertEquals(new ArrayList<>(text.getTypes()), List.of("null", "string"));
            runResponseHeaderTests(output.toFile());
        } finally {
            FileUtils.deleteDirectory(output.toFile());
        }
    }

    @Test
    public void testJsonResponseHeaderTypeMappings() throws IOException, InterruptedException {
        Path output = Files.createTempDirectory("go-response-header-mappings");
        try {
            ClientOptInput input = new CodegenConfigurator().setGeneratorName("go")
                    .setInputSpec("src/test/resources/3_1/go/response-header-content.yaml")
                    .setOutputDir(output.toString())
                    .setGitUserId("example").setGitRepoId("client")
                    .addTypeMapping("HeaderResult", "netip.Addr")
                    .addImportMapping("netip.Addr", "net/netip")
                    .addTypeMapping("DateTime", "datetime.Time")
                    .addImportMapping("datetime.Time", "github.com/example/client/datetime")
                    .toClientOptInput();
            new DefaultGenerator().opts(input).generate();
            Files.writeString(Files.createDirectory(output.resolve("datetime")).resolve("time.go"),
                    "package datetime\ntype Time string\n");
            TestUtils.assertFileContains(output.resolve("api_default.go"),
                    "func ParseGetMetadataXJsonResultHeader(response *http.Response) (*netip.Addr, bool, error)",
                    "func ParseDownloadFileXWhenHeader(response *http.Response) (*datetime.Time, bool, error)");
            runResponseHeaderTests(output.toFile());
        } finally {
            FileUtils.deleteDirectory(output.toFile());
        }
    }

    @Test
    public void testJsonResponseHeaderNames() throws IOException, InterruptedException {
        File output = Files.createTempDirectory("go-response-header-names").toFile();
        try {
            ClientOptInput input = new CodegenConfigurator().setGeneratorName("go")
                    .setInputSpec("src/test/resources/3_1/go/response-header-names.yaml")
                    .setOutputDir(output.getAbsolutePath())
                    .addAdditionalProperty(GoClientCodegen.STRUCT_PREFIX, true)
                    .addTypeMapping("URI", "url.URL")
                    .addImportMapping("url.URL", "net/url")
                    .addOperationIdNameMapping("findFile", "LookupFile")
                    .addNameMapping("X-Result", "ResultID")
                    .addEnumNameMapping("active", "ParseDownloadFileXStateHeader")
                    .addModelNameMapping("Metadata", "ParseDownloadFileXMetaHeader")
                    .toClientOptInput();
            input.getConfig().setSkipSortingOperations(true);
            Map<String, String> names = generateResponseHeaderNames(input, output);

            // Keep the same generator and change only the order of the input.
            OpenAPI spec = input.getOpenAPI();
            reverseEntries(spec.getPaths());
            for (PathItem path : spec.getPaths().values()) {
                Operation op = path.getGet();
                if (op.getTags() != null) {
                    Collections.reverse(op.getTags());
                }
                reverseEntries(op.getResponses());
                op.getResponses().values().forEach(response -> reverseEntries(response.getHeaders()));
            }
            Assert.assertEquals(generateResponseHeaderNames(input, output), names);

            spec.getComponents().addSchemas("Unrelated", new ObjectSchema().addProperty("description", new StringSchema()));
            spec.path("/extra", new PathItem().get(new Operation().operationId("extra")
                    .responses(spec.getPaths().get("/report").getGet().getResponses())));
            Map<String, String> extended = generateResponseHeaderNames(input, output);
            Assert.assertTrue(extended.size() > names.size());
            Assert.assertTrue(extended.entrySet().containsAll(names.entrySet()));

            Assert.assertEquals(names.get("DefaultAPI/ParseReport/204/X-Report-ID"), "ParseParseReportXReportIDHeader");
            Assert.assertEquals(names.get("DefaultAPI/Report/204/X-Report-ID"), "ParseReportXReportIDHeader");
            Assert.assertEquals(names.get("FilesAPI/LookupFile/200/X-Result"), "ParseFilesAPILookupFileResultIDHeader");
            Assert.assertEquals(names.get("ArchiveAPI/LookupFile/200/X-Result"), "ParseArchiveAPILookupFileResultIDHeader");
            String download = "DefaultAPI/DownloadFile/200/";
            Assert.assertEquals(names.get(download + "X-Trace"), "ParseDownloadFileXTraceHeader");
            Assert.assertEquals(names.get(download + "X-Trace-Header"), "ParseDownloadFileXTraceHeaderHeader");
            Assert.assertEquals(names.get(download + "X-Name"), "ParseDownloadFileXNameHeader");
            Assert.assertEquals(names.get(download + "X_Name"), "ParseDownloadFileXNameHeader2");
            Assert.assertEquals(names.get(download + "X-JSON-Result"), "ParseDownloadFileXJSONResultHeader");
            Assert.assertEquals(names.get(download + "X-HTTP-API-ID"), "ParseDownloadFileXHTTPAPIIDHeader");
            Assert.assertEquals(names.get(download + "X-Meta"), "ParseDownloadFileXMetaHeader2");
            Assert.assertEquals(names.get(download + "X-State"), "ParseDownloadFileXStateHeader2");
            Assert.assertEquals(names.get(download + "X-Part-As-Result"), "ParseDownloadFileXPartAsResultHeader2");
            Assert.assertEquals(names.get(download + "X-Ref"), "ParseDownloadFileXRef200Header");
            Assert.assertEquals(names.get("DefaultAPI/DownloadFile/404/X-Ref"), "ParseDownloadFileXRef404Header");
            runResponseHeaderTests(output);
        } finally {
            FileUtils.deleteDirectory(output);
        }
    }

    private static <T> void reverseEntries(Map<String, T> entries) {
        List<String> keys = new ArrayList<>(entries.keySet());
        Collections.reverse(keys);
        keys.forEach(key -> entries.put(key, entries.remove(key)));
    }

    private Map<String, String> generateResponseHeaderNames(ClientOptInput input, File output) throws IOException {
        new DefaultGenerator().opts(input).generate();
        Map<String, String> names = new HashMap<>();
        for (String api : List.of("DefaultAPI", "FilesAPI", "ArchiveAPI")) {
            String operation = null;
            for (String line : Files.readAllLines(output.toPath().resolve("docs/" + api + ".md"))) {
                if (line.startsWith("## ")) {
                    operation = line.substring(3);
                } else if (line.startsWith("`") && line.contains("(response)`")) {
                    String[] columns = line.split("`|</?code>");
                    String identity = api + "/" + operation + "/" + columns[1] + "/" + columns[3];
                    Assert.assertNull(names.putIfAbsent(identity, columns[5].replace("(response)", "")),
                            "Duplicate response header: " + identity);
                }
            }
        }
        return names;
    }

    @Test
    public void testJsonResponseHeaderHelperDoesNotLeakAcrossGenerations() throws IOException {
        GoClientCodegen codegen = new GoClientCodegen();
        File first = Files.createTempDirectory("go-response-header-first").toFile();
        File second = Files.createTempDirectory("go-response-header-second").toFile();
        try {
            ClientOptInput input = new CodegenConfigurator().setGeneratorName("go")
                    .setInputSpec("src/test/resources/3_1/go/response-header-content.yaml")
                    .toClientOptInput().config(codegen);
            codegen.setOutputDir(first.getAbsolutePath());
            new DefaultGenerator().opts(input).generate();
            TestUtils.assertFileContains(first.toPath().resolve("client.go"), "func decodeJSONResponseHeader(");
            input = new CodegenConfigurator().setGeneratorName("go")
                    .setInputSpec("src/test/resources/3_1/go/json-header-content.yaml")
                    .toClientOptInput().config(codegen);
            codegen.setOutputDir(second.getAbsolutePath());
            new DefaultGenerator().opts(input).generate();
            TestUtils.assertFileNotContains(second.toPath().resolve("client.go"), "decodeJSONResponseHeader");
        } finally {
            FileUtils.deleteDirectory(first);
            FileUtils.deleteDirectory(second);
        }
    }

    @Test
    public void testJsonHeaderHelperDoesNotLeakAcrossGenerations() throws IOException {
        GoClientCodegen codegen = new GoClientCodegen();
        File firstOutput = Files.createTempDirectory("go-json-header-first").toFile();
        firstOutput.deleteOnExit();
        ClientOptInput firstInput = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_1/go/json-header-content.yaml")
                .setOutputDir(firstOutput.getAbsolutePath())
                .toClientOptInput()
                .config(codegen);
        codegen.setOutputDir(firstOutput.getAbsolutePath());
        new DefaultGenerator().opts(firstInput).generate().forEach(File::deleteOnExit);
        TestUtils.assertFileContains(Paths.get(firstOutput.getAbsolutePath(), "client.go"),
                "func parameterToJSONHeaderValue(obj interface{}) (string, error)");

        File secondOutput = Files.createTempDirectory("go-json-header-second").toFile();
        secondOutput.deleteOnExit();
        ClientOptInput secondInput = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_0/exploded-object-query-param.yaml")
                .setOutputDir(secondOutput.getAbsolutePath())
                .toClientOptInput()
                .config(codegen);
        codegen.setOutputDir(secondOutput.getAbsolutePath());
        new DefaultGenerator().opts(secondInput).generate().forEach(File::deleteOnExit);
        TestUtils.assertFileNotContains(Paths.get(secondOutput.getAbsolutePath(), "client.go"),
                "parameterToJSONHeaderValue", "\"unicode/utf16\"");
    }

    @Test
    public void testOneOfEnumAndNullablePattern() throws IOException, InterruptedException {
        File output = Files.createTempDirectory("go-oneof-enum-pattern").toFile();
        try {
            CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("go")
                    .setInputSpec("src/test/resources/3_1/go/oneof-enum-pattern.yaml")
                    .setOutputDir(output.getAbsolutePath());
            new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
            TestUtils.assertFileContains(Paths.get(output.getAbsolutePath(), "model_metadata.go"),
                    "valueValidator.Validate", "nullableRegexp");
            TestUtils.assertFileContains(Paths.get(output.getAbsolutePath(), "model_nested_union.go"),
                    "valueValidator.Validate", "nullableRegexp");
            try {
                if (new ProcessBuilder("go", "version").start().waitFor() != 0) {
                    return;
                }
            } catch (IOException ignored) {
                return;
            }
            Files.copy(Paths.get("src/test/resources/3_1/go/oneof-enum-pattern_test.go"),
                    Paths.get(output.getAbsolutePath(), "oneof-enum-pattern_test.go"));
            Process goTest = new ProcessBuilder("go", "test", "-mod=mod", "-run", "^TestOneOf(EnumAndNullablePattern|NestedNullablePattern)$", ".")
                    .directory(output).redirectErrorStream(true).start();
            String goOutput = new String(goTest.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
            Assert.assertEquals(goTest.waitFor(), 0, goOutput);
        } finally {
            FileUtils.deleteDirectory(output);
        }
    }

    @Test
    public void testDiscriminatorNullablePattern() throws IOException, InterruptedException {
        File output = Files.createTempDirectory("go-discriminator-pattern").toFile();
        try {
            CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("go")
                    .setInputSpec("src/test/resources/3_1/go/oneof-enum-pattern.yaml")
                    .setOutputDir(output.getAbsolutePath())
                    .addAdditionalProperty("useOneOfDiscriminatorLookup", true);
            new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
            try {
                if (new ProcessBuilder("go", "version").start().waitFor() != 0) {
                    return;
                }
            } catch (IOException ignored) {
                return;
            }
            Files.copy(Paths.get("src/test/resources/3_1/go/oneof-discriminator-pattern_test.go"),
                    Paths.get(output.getAbsolutePath(), "oneof-discriminator-pattern_test.go"));
            Process goTest = new ProcessBuilder("go", "test", "-mod=mod", "-run", "^TestDiscriminatorNullablePattern$", ".")
                    .directory(output).redirectErrorStream(true).start();
            String goOutput = new String(goTest.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
            Assert.assertEquals(goTest.waitFor(), 0, goOutput);
        } finally {
            FileUtils.deleteDirectory(output);
        }
    }

    @Test
    public void testStringNotEnumValidation() throws IOException, InterruptedException {
        File output = Files.createTempDirectory("go-not-enum").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_1/go/oneof-not-enum.yaml")
                .setOutputDir(output.getAbsolutePath());

        new DefaultGenerator().opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        TestUtils.assertFileNotContains(Paths.get(output.getAbsolutePath(), "model_enum_null_union.go"),
                "nullableRegexp", "valueValidator", "\"regexp\"");
        TestUtils.assertFileContains(Paths.get(output.getAbsolutePath(), "model_enum_null_union.go"),
                "validator.Validate");
        TestUtils.assertFileContains(Paths.get(output.getAbsolutePath(), "model_known.go"),
                "if value != \"known\"",
                "Kind json.RawMessage `json:\"kind\"`",
                "strings.EqualFold(name, requiredProperty)",
                "if raw := fields.Kind; raw != nil",
                "if err := o.validateStringEnumValues(data); err != nil");
        TestUtils.assertFileContains(Paths.get(output.getAbsolutePath(), "model_other.go"),
                "if value == \"known\"",
                "excluded value %v for property %s",
                "strings.EqualFold(name, requiredProperty)",
                "if err := o.validateStringEnumValues(data); err != nil");
        TestUtils.assertFileContains(Paths.get(output.getAbsolutePath(), "model_optional_other.go"),
                "if value == \"known\" || value == \"a\\\"b\"",
                "Kind json.RawMessage `json:\"kind,omitempty\"`",
                "value := _OptionalOther(*o)",
                "func (o *OptionalOther) UnmarshalJSON(data []byte) error",
                "if err := o.validateStringEnumValues(data); err != nil");
        TestUtils.assertFileContains(Paths.get(output.getAbsolutePath(), "model_any_other.go"),
                "var value interface{}",
                "if value == \"known\"");
        TestUtils.assertFileContains(Paths.get(output.getAbsolutePath(), "model_nullable_enum.go"),
                "if raw := fields.Kind; raw != nil",
                "if string(raw) != \"null\" && (value != \"known\")");
        TestUtils.assertFileContains(Paths.get(output.getAbsolutePath(), "model_nullable_excluded_enum.go"),
                "if value == \"known\" || value == nil",
                "if err := o.validateStringEnumValues(data); err != nil");
        TestUtils.assertFileNotContains(Paths.get(output.getAbsolutePath(), "model_nullable_enum_without_null_value.go"),
                "validateStringEnumValues");
        TestUtils.assertFileNotContains(Paths.get(output.getAbsolutePath(), "model_ordinary_enum.go"),
                "validateStringEnumValues", "func (o *OrdinaryEnum) UnmarshalJSON");
        TestUtils.assertFileNotContains(Paths.get(output.getAbsolutePath(), "model_optional_enum_parent.go"),
                "validateStringEnumValues");
        TestUtils.assertFileContains(Paths.get(output.getAbsolutePath(), "model_optional_enum_child.go"),
                "func (o *OptionalEnumChild) validateStringEnumValues(data []byte) error",
                "Kind json.RawMessage `json:\"kind\"`",
                "if value != \"allowed\"",
                "decoded.Kind = o.Kind",
                "o.Kind = decoded.Kind",
                "o.Label = decoded.Label",
                "Dash *string `json:\"dash,omitempty\"`",
                "o.Dash = decoded.Dash");

        File allOfOutput = Files.createTempDirectory("go-inherited-enum").toFile();
        allOfOutput.deleteOnExit();
        final CodegenConfigurator allOfConfigurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_0/go/allof_multiple_ref_and_discriminator.yaml")
                .setOutputDir(allOfOutput.getAbsolutePath());
        new DefaultGenerator().opts(allOfConfigurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        TestUtils.assertFileNotContains(Paths.get(allOfOutput.getAbsolutePath(), "model_final_item.go"),
                "validateStringEnumValues");

        try {
            Process goVersion = new ProcessBuilder("go", "version").start();
            if (goVersion.waitFor() != 0) {
                return;
            }
            Matcher version = Pattern.compile("go(\\d+)\\.(\\d+)")
                    .matcher(new String(goVersion.getInputStream().readAllBytes(), StandardCharsets.UTF_8));
            if (!version.find() || Integer.parseInt(version.group(1)) < 1
                    || (Integer.parseInt(version.group(1)) == 1 && Integer.parseInt(version.group(2)) < 23)) {
                return;
            }
        } catch (IOException ignored) {
            return;
        }
        Files.copy(Paths.get("src/test/resources/3_1/go/oneof-not-enum_test.go"),
                Paths.get(output.getAbsolutePath(), "oneof-not-enum_test.go")).toFile().deleteOnExit();
        Process goTest = new ProcessBuilder("go", "test", "-mod=mod", "-run", "^TestStringEnumScope$", ".")
                .directory(output).redirectErrorStream(true).start();
        String goOutput = new String(goTest.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
        Assert.assertEquals(goTest.waitFor(), 0, goOutput);
    }

    @Test
    public void testNullableStringEnumRefValidation() throws IOException {
        File output = Files.createTempDirectory("go-nullable-enum-ref").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_0/petstore-with-fake-endpoints-models-for-testing-with-http-signature.yaml")
                .setOutputDir(output.getAbsolutePath());

        new DefaultGenerator().opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        Path model = Paths.get(output.getAbsolutePath(), "model_enum_test_.go");
        TestUtils.assertFileNotContains(model, "validateStringEnumValues");
    }

    @Test(description = "Verify form style query parameters explode an object instead of bracketing it")
    public void testExplodedObjectQueryParameter() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_0/exploded-object-query-param.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileContains(Paths.get(output + "/client.go"),
                "keyPrefixForMapEntry = k.String()",
                "if !ok { continue } if entry.Kind() == reflect.Slice {",
                "case reflect.Ptr: if v.IsNil() { return }",
                "styleForElement = \"\"");
        TestUtils.assertFileNotContains(Paths.get(output + "/client.go"),
                "parameterToJSONHeaderValue", "unicode/utf16");

        // the api passes the declared style through
        Path api = Paths.get(output + "/api_default.go");
        TestUtils.assertFileContains(api,
                "parameterAddToHeaderOrQuery(localVarQueryParams, \"filter\", r.filter, \"form\", \"\")",
                "parameterAddToHeaderOrQuery(localVarQueryParams, \"typedFilter\", r.typedFilter, \"form\", \"\")",
                "parameterAddToHeaderOrQuery(localVarQueryParams, \"deepFilter\", r.deepFilter, \"deepObject\", \"\")",
                "parameterAddToHeaderOrQuery(localVarQueryParams, \"flatFilter\", r.flatFilter, \"form\", \"\")");
    }

    @Test
    public void testNullableComposition() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_0/allOf_nullable.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileContains(Paths.get(output + "/model_example.go"), "Child NullableChild");
    }

    @Test
    public void testMultipleRequiredPropertiesHasSameOneOfObject() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_0/petstore-multiple-required-properties-has-same-oneOf-object.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        System.out.println(files);
        files.forEach(File::deleteOnExit);

        Path docFile = Paths.get(output + "/docs/PetAPI.md");
        TestUtils.assertFileContains(docFile, "openapiclient.pet{Cat: openapiclient.NewCat(\"Attr_example\")}, openapiclient.pet{Cat: openapiclient.NewCat(\"Attr_example\")}, openapiclient.pet{Cat: openapiclient.NewCat(\"Attr_example\")}");
    }

    @Test
    public void testStructPrefix() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(GoClientCodegen.STRUCT_PREFIX, true);

        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setAdditionalProperties(properties)
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileContains(Paths.get(output + "/api_pet.go"), "type PetAPIAddPetRequest struct");
    }

    @Test
    public void testEnumUnknownDefaultCaseUsesModelSpecificNamesWhenEnumClassPrefixDisabled() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE, true);
        properties.put(CodegenConstants.ENUM_CLASS_PREFIX, false);

        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setAdditionalProperties(properties)
                .setInputSpec("src/test/resources/3_0/go/enum_unknown_default_case_multiple_models.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path statusA = Paths.get(output + "/model_status_a.go");
        Path statusB = Paths.get(output + "/model_status_b.go");
        TestUtils.assertFileContains(statusA,
                "STATUSA_UNKNOWN_DEFAULT_OPEN_API StatusA = \"unknown_default_open_api\"",
                "*v = STATUSA_UNKNOWN_DEFAULT_OPEN_API");
        TestUtils.assertFileContains(statusB,
                "STATUSB_UNKNOWN_DEFAULT_OPEN_API StatusB = \"unknown_default_open_api\"",
                "*v = STATUSB_UNKNOWN_DEFAULT_OPEN_API");
        TestUtils.assertFileNotContains(statusA, "\n\tUNKNOWN_DEFAULT_OPEN_API StatusA =");
        TestUtils.assertFileNotContains(statusB, "\n\tUNKNOWN_DEFAULT_OPEN_API StatusB =");
    }

    @Test
    public void testAdditionalPropertiesModelFileFolder() throws Exception {
        final GoClientCodegen codegen = new GoClientCodegen();
        codegen.additionalProperties().put(GoClientCodegen.MODEL_FILE_FOLDER, "model_dir");
        codegen.processOpts();

        Assert.assertEquals(codegen.modelFileFolder(), "generated-code/go/model_dir/".replace("/", File.separator));
    }

    @Test
    public void verifyTestFile() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileExists(Paths.get(output + "/test/api_pet_test.go"));
        TestUtils.assertFileContains(Paths.get(output + "/test/api_pet_test.go"),
                "func Test_openapi_PetAPIService(t *testing.T) {");
    }

    @Test
    public void verifyTestImport() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setGitUserId("OpenAPITools")
                .setGitRepoId("openapi-generator")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileExists(Paths.get(output + "/test/api_pet_test.go"));
        TestUtils.assertFileContains(Paths.get(output + "/test/api_pet_test.go"),
                "openapiclient \"github.com/OpenAPITools/openapi-generator\"");
    }

    @Test
    public void verifyFormatErrorMessageInUse() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_0/go/petstore-with-problem-details.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileExists(Paths.get(output + "/api_pet.go"));
        TestUtils.assertFileContains(Paths.get(output + "/api_pet.go"),
                "newErr.error = formatErrorMessage(localVarHTTPResponse.Status, &v)");
    }

    @Test
    public void verifyApiTestWithNullResponse() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setGitUserId("OpenAPITools")
                .setGitRepoId("openapi-generator")
                .setInputSpec("src/test/resources/3_0/go/petstore-with-no-response-body.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileExists(Paths.get(output + "/test/api_pet_test.go"));
        TestUtils.assertFileNotContains(Paths.get(output + "/test/api_pet_test.go"),
                "require.NotNil(t, resp)");
        TestUtils.assertFileNotContains(Paths.get(output + "/test/api_pet_test.go"),
                "resp, httpRes, err := apiClient.PetAPI.PetDelete(context.Background()).Execute()");
        TestUtils.assertFileContains(Paths.get(output + "/test/api_pet_test.go"),
                "httpRes, err := apiClient.PetAPI.PetDelete(context.Background()).Execute()");
    }

    @Test
    public void verifyApiWithAllOfMultipleRefAndDiscriminator() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setGitUserId("OpenAPITools")
                .setGitRepoId("openapi-generator")
                .setInputSpec("src/test/resources/3_0/go/allof_multiple_ref_and_discriminator.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileExists(Paths.get(output + "/model_final_item.go"));
        TestUtils.assertFileContains(Paths.get(output + "/model_final_item.go"),
                "BaseItem");
    }

    @Test
    public void testVendorExtensionGenerateUnmarshalJson() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setGitUserId("OpenAPITools")
                .setGitRepoId("openapi-generator")
                .setInputSpec("src/test/resources/3_0/go/allof_with_unmarshal_json.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileExists(Paths.get(output + "/model_base_item.go"));
        TestUtils.assertFileContains(Paths.get(output + "/model_base_item.go"),
                "func (o *BaseItem) UnmarshalJSON(data []byte) (err error) {");
    }

    @Test
    public void testVendorExtensionSkipGenerateUnmarshalJson() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setGitUserId("OpenAPITools")
                .setGitRepoId("openapi-generator")
                .setInputSpec("src/test/resources/3_0/go/allof_skip_unmarshal_json.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileExists(Paths.get(output + "/model_base_item.go"));
        TestUtils.assertFileNotContains(Paths.get(output + "/model_base_item.go"),
                "func (o *BaseItem) UnmarshalJSON(data []byte) (err error) {");
    }

    @Test
    public void testNoImportsWithoutUnmarshal() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(CodegenConstants.GENERATE_UNMARSHAL_JSON, false);

        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setAdditionalProperties(properties)
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileNotContains(Paths.get(output + "/model_pet.go"), "bytes");
    }

    @Test
    public void testAdditionalPropertiesWithGoMod() throws Exception {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_0/petstore_oas3_test.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        System.out.println(files);
        files.forEach(File::deleteOnExit);

        Path goModFile = Paths.get(output + "/go.mod");
        TestUtils.assertFileExists(goModFile);
        Path goSumFile = Paths.get(output + "/go.sum");
        TestUtils.assertFileExists(goSumFile);
    }

    @Test
    public void testGoModContainsTestifyWithoutOAuth2() throws Exception {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        // echo_api.yaml has no OAuth2 security scheme, so the generated go.mod
        // used to miss the testify dependency required by the generated tests
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_0/echo_api.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileContains(Paths.get(output + "/go.mod"),
                "github.com/stretchr/testify v1.10.0");
        TestUtils.assertFileContains(Paths.get(output + "/go.sum"),
                "github.com/stretchr/testify v1.10.0 h1:Xv5erBjTwe/5IxqUQTdXv5kgmIvbHo3QQyRwhJsOfJA=");
    }

    @Test
    public void testAdditionalPropertiesWithoutGoMod() throws Exception {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_0/petstore_oas3_test.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(GoClientCodegen.WITH_GO_MOD, false);

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        System.out.println(files);
        files.forEach(File::deleteOnExit);

        Path goModFile = Paths.get(output + "/go.mod");
        TestUtils.assertFileNotExists(goModFile);
        Path goSumFile = Paths.get(output + "/go.sum");
        TestUtils.assertFileNotExists(goSumFile);
    }

    @Test
    public void testXmlOptionsBeingUsed() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(GoClientCodegen.STRUCT_PREFIX, true);
        properties.put(GoClientCodegen.WITH_XML, true);

        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setAdditionalProperties(properties)
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileContains(Paths.get(output + "/model_pet.go"), "tags>tag");
    }

    @Test
    public void testArrayDefaultValue() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_1/issue_21077.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);
        Path apiPath = Paths.get(output + "/api_default.go");
        String defaultStringArrayString = "var defaultValue []string = []string{\"test1\", \"test2\"}";
        String defaultEnumArrayString = "var defaultValue []ExampleEnum = []ExampleEnum{\"example1\"}";
        String defaultValueString = "var defaultValue string = \"test3\"";
        TestUtils.assertFileContains(apiPath, defaultStringArrayString);
        TestUtils.assertFileContains(apiPath, defaultEnumArrayString);
        TestUtils.assertFileContains(apiPath, defaultValueString);
    }

    @Test
    public void testEscapingInExamples() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_0/go/petstore-with-special-chars-in-examples.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path docPath = Paths.get(output + "/docs/TestAPI.md");
        // Verify that quotes are properly escaped in parameter examples
        TestUtils.assertFileContains(docPath, "stringWithQuotes := \"John \\\"Johnny\\\" Doe\"");
        // Verify that backslashes are properly escaped in parameter examples
        TestUtils.assertFileContains(docPath, "stringWithBackslash := \"C:\\\\path\\\\to\\\\file\"");
        // Verify that quotes are properly escaped in email parameter examples
        TestUtils.assertFileContains(docPath, "emailWithQuotes := \"test\\\"user@example.com\"");
    }

    @Test(description = "control characters and byte order marks in a pattern are written as escapes, because Go source can't hold them (#25263)")
    public void testControlCharactersInPatternAreEscaped() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_0/go/pattern-with-control-characters.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path model = Paths.get(output + "/model_test_model.go");
        TestUtils.assertFileContains(model,
                "validate:\"regexp=^[^\\\\x00-\\\\x1f\\\\x7f-\\\\x9f]+$\"",
                "validate:\"regexp=^[^\\\\x{feff}]*$\"");
        String content = Files.readString(model);
        Assert.assertFalse(content.codePoints().anyMatch(c -> Character.isISOControl(c) && c != '\n' && c != '\t'),
                "the generated model must not contain control characters other than newlines and tabs");
        Assert.assertFalse(content.contains("\uFEFF"), "the generated model must not contain a byte order mark");
    }

    @Test(description = "generateUnmarshalJSON=false must also suppress the oneOf UnmarshalJSON so the generated code does not reference the validator import that is no longer added (#24053)")
    public void testOneOfUnmarshalJSONHonorsGenerateUnmarshalJSONFlag() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(CodegenConstants.GENERATE_UNMARSHAL_JSON, false);

        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setAdditionalProperties(properties)
                .setInputSpec("src/test/resources/3_0/go/spec-with-oneof-anyof-required.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        // With the flag disabled the validator import is not added, so the oneOf model must not
        // emit UnmarshalJSON (which would reference the missing validator package and fail to compile).
        Path oneOfModel = Paths.get(output + "/model_object.go");
        TestUtils.assertFileNotContains(oneOfModel, "func (dst *Object) UnmarshalJSON");
        TestUtils.assertFileNotContains(oneOfModel, "validator.Validate");
        TestUtils.assertFileNotContains(oneOfModel, "gopkg.in/validator.v2");
    }

    @Test(description = "with the default generateUnmarshalJSON=true the oneOf UnmarshalJSON and the validator import are still generated")
    public void testOneOfUnmarshalJSONGeneratedByDefault() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("go")
                .setInputSpec("src/test/resources/3_0/go/spec-with-oneof-anyof-required.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path oneOfModel = Paths.get(output + "/model_object.go");
        TestUtils.assertFileContains(oneOfModel,
                "func (dst *Object) UnmarshalJSON",
                "validator.Validate",
                "gopkg.in/validator.v2");
    }
}
