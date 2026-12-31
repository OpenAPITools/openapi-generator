package org.openapitools.codegen.typescript.fetch;

import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.PathItem;
import io.swagger.v3.oas.models.media.ArraySchema;
import io.swagger.v3.oas.models.media.MapSchema;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.media.StringSchema;
import java.util.Collections;
import java.util.Locale;
import java.util.stream.Stream;
import org.apache.commons.lang3.StringUtils;
import org.openapitools.codegen.*;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.AbstractTypeScriptClientCodegen;
import org.openapitools.codegen.languages.TypeScriptFetchClientCodegen;
import org.openapitools.codegen.model.ModelsMap;
import org.openapitools.codegen.typescript.TypeScriptGroups;
import org.openapitools.codegen.utils.ModelUtils;
import org.testng.Assert;
import org.testng.SkipException;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.function.Function;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;

@Test(groups = {TypeScriptGroups.TYPESCRIPT, TypeScriptGroups.TYPESCRIPT_FETCH})
public class TypeScriptFetchClientCodegenTest {
    @Test
    public void testJsonContentHeaders() throws IOException {
        File output = Files.createTempDirectory("typescript-fetch-json-header").toFile();
        output.deleteOnExit();
        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec("src/test/resources/3_1/typescript-json-header.yaml")
                .setOutputDir(output.getAbsolutePath());
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        TestUtils.assertFileContains(output.toPath().resolve("runtime.ts"),
                "export function jsonStringifyForHeader(value: unknown): string | undefined", "char.charCodeAt(0)");
        Path api = output.toPath().resolve("apis/DefaultApi.ts");
        TestUtils.assertFileContains(api,
                "if (requestParameters['xOptionalJsonArg'] !== undefined) {",
                "if (jsonHeaderValue !== undefined) {",
                "const jsonHeaderValue = runtime.jsonStringifyForHeader(HeaderArgToJSON(requestParameters['xJsonArg']));",
                "headerParameters['X-Json-Arg'] = jsonHeaderValue;",
                "const jsonHeaderValue = runtime.jsonStringifyForHeader(HeaderArgToJSON(requestParameters['xOptionalJsonArg']));",
                "headerParameters['X-Optional-Json-Arg'] = jsonHeaderValue;",
                "const jsonHeaderValue = runtime.jsonStringifyForHeader(HeaderArgToJSON(requestParameters['xVendorArg']));",
                "headerParameters['X-Vendor-Arg'] = jsonHeaderValue;",
                "const jsonHeaderValue = runtime.jsonStringifyForHeader(HeaderArgToJSON(requestParameters['xReferencedJsonArg']));",
                "headerParameters['X-Referenced-Json-Arg'] = jsonHeaderValue;",
                "headerParameters['X-Plain-Arg'] = String(requestParameters['xPlainArg']);");
        TestUtils.assertFileContains(output.toPath().resolve("models/HeaderArg.ts"),
                "filePath?: string | undefined;",
                "'file_path': value['filePath'],",
                "if (value == null) {",
                "return value;");
        TestUtils.assertFileNotContains(api,
                "headerParameters['X-Json-Arg'] = String(",
                "headerParameters['X-Optional-Json-Arg'] = String(",
                "headerParameters['X-Vendor-Arg'] = String(");
    }

    @Test
    public void testOperationIdStartingWithDigitGivesValidRequestInterfaceName() throws IOException {
        File output = Files.createTempDirectory("typescript-fetch-digit-operation-id").toFile();
        output.deleteOnExit();
        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec("src/test/resources/3_0/petstore-with-fake-endpoints-models-for-testing.yaml")
                .setOutputDir(output.getAbsolutePath());
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        Path api = output.toPath().resolve("apis/AnotherFakeApi.ts");
        TestUtils.assertFileContains(api,
                "export interface _123testSpecialTagsRequest {",
                "async _123testSpecialTags(requestParameters: _123testSpecialTagsRequest,");
        TestUtils.assertFileNotContains(api, "export interface 123");
    }

    @Test
    public void testJsonContentQueryParams() throws IOException {
        Path api = generate(Collections.emptyMap(), JSON_QUERY_PARAMS_SPEC).toPath().resolve("apis/DefaultApi.ts");
        TestUtils.assertFileContains(api,
                "queryParameters['filter'] = JSON.stringify(FilterToJSON(requestParameters['filter']));",
                "queryParameters['inlineFilter'] = JSON.stringify(requestParameters['inlineFilter']);",
                "queryParameters['ids'] = JSON.stringify(requestParameters['ids']);",
                "queryParameters['tags'] = JSON.stringify(Array.from(requestParameters['tags']));",
                "queryParameters['plain'] = requestParameters['plain'];");
        TestUtils.assertFileNotContains(api, "COLLECTION_FORMATS");

        Path withoutRuntimeChecks = generate(Map.of(TypeScriptFetchClientCodegen.WITHOUT_RUNTIME_CHECKS, true), JSON_QUERY_PARAMS_SPEC)
                .toPath().resolve("apis/DefaultApi.ts");
        TestUtils.assertFileContains(withoutRuntimeChecks,
                "queryParameters['filter'] = JSON.stringify(requestParameters['filter']);");
        TestUtils.assertFileNotContains(withoutRuntimeChecks, "FilterToJSON");
    }

    @Test
    public void testJsonHeaderHelperDoesNotLeakAcrossGenerations() throws IOException {
        TypeScriptFetchClientCodegen codegen = new TypeScriptFetchClientCodegen();
        File first = Files.createTempDirectory("typescript-json-header-first").toFile();
        File second = Files.createTempDirectory("typescript-json-header-second").toFile();
        try {
            ClientOptInput firstInput = new CodegenConfigurator().setGeneratorName("typescript-fetch")
                    .setInputSpec("src/test/resources/3_1/typescript-json-header.yaml")
                    .setOutputDir(first.getAbsolutePath()).toClientOptInput().config(codegen);
            codegen.setOutputDir(first.getAbsolutePath());
            new DefaultGenerator().opts(firstInput).generate();
            TestUtils.assertFileContains(first.toPath().resolve("runtime.ts"), "jsonStringifyForHeader");
            // The first spec has no license; avoid an unrelated null licenseName on reuse.
            codegen.additionalProperties().remove(CodegenConstants.LICENSE_NAME);

            ClientOptInput secondInput = new CodegenConfigurator().setGeneratorName("typescript-fetch")
                    .setInputSpec("src/test/resources/3_0/exploded-object-query-param.yaml")
                    .setOutputDir(second.getAbsolutePath()).toClientOptInput().config(codegen);
            codegen.setOutputDir(second.getAbsolutePath());
            new DefaultGenerator().opts(secondInput).generate();
            TestUtils.assertFileNotContains(second.toPath().resolve("runtime.ts"), "jsonStringifyForHeader");
        } finally {
            org.apache.commons.io.FileUtils.deleteDirectory(first);
            org.apache.commons.io.FileUtils.deleteDirectory(second);
        }
    }

    @Test
    public void testJsonHeaderSerializersDoNotLeakAcrossGenerations() throws IOException {
        TypeScriptFetchClientCodegen codegen = new TypeScriptFetchClientCodegen();
        codegen.additionalProperties().put("withoutRuntimeChecks", true);
        File first = Files.createTempDirectory("typescript-header-serializers-first").toFile();
        File second = Files.createTempDirectory("typescript-header-serializers-second").toFile();
        File fresh = Files.createTempDirectory("typescript-header-serializers-fresh").toFile();
        String secondSpec = "src/test/resources/3_0/issue6708-split-by-content-type.yaml";
        try {
            ClientOptInput firstInput = new CodegenConfigurator().setGeneratorName("typescript-fetch")
                    .setInputSpec("src/test/resources/3_1/typescript-json-header.yaml")
                    .setOutputDir(first.getAbsolutePath()).toClientOptInput().config(codegen);
            codegen.setOutputDir(first.getAbsolutePath());
            new DefaultGenerator().opts(firstInput).generate();
            Assert.assertTrue(Files.exists(first.toPath().resolve("models/HeaderArg.ts")));
            codegen.additionalProperties().remove(CodegenConstants.LICENSE_NAME);

            ClientOptInput secondInput = new CodegenConfigurator().setGeneratorName("typescript-fetch")
                    .setInputSpec(secondSpec).setOutputDir(second.getAbsolutePath()).toClientOptInput().config(codegen);
            codegen.setOutputDir(second.getAbsolutePath());
            new DefaultGenerator().opts(secondInput).generate();
            Assert.assertFalse(codegen.additionalProperties().containsKey("jsonHeaderModelSerializers"));
            Assert.assertEquals(codegen.additionalProperties().get("modelSerializersEnabled"), Boolean.FALSE);

            CodegenConfigurator freshConfig = new CodegenConfigurator().setGeneratorName("typescript-fetch")
                    .setInputSpec(secondSpec).setOutputDir(fresh.getAbsolutePath())
                    .addAdditionalProperty("withoutRuntimeChecks", true);
            new DefaultGenerator().opts(freshConfig.toClientOptInput()).generate();
            Assert.assertEquals(Files.exists(second.toPath().resolve("models/Report.ts")),
                    Files.exists(fresh.toPath().resolve("models/Report.ts")));
            TestUtils.assertFileNotContains(fresh.toPath().resolve("apis/ReportApi.ts"), "ReportToJSON");
            TestUtils.assertFileNotContains(second.toPath().resolve("apis/ReportApi.ts"), "ReportToJSON");
            TestUtils.assertFileNotContains(second.toPath().resolve("runtime.ts"), "jsonStringifyForHeader");
        } finally {
            org.apache.commons.io.FileUtils.deleteDirectory(first);
            org.apache.commons.io.FileUtils.deleteDirectory(second);
            org.apache.commons.io.FileUtils.deleteDirectory(fresh);
        }
    }

    @DataProvider(name = "runtimeCheckOptions")
    public Object[][] runtimeCheckOptions() {
        return new Object[][] {{false}, {true}};
    }

    @Test(dataProvider = "runtimeCheckOptions")
    public void testJsonContentHeaderRuntime(boolean withoutRuntimeChecks) throws IOException, InterruptedException {
        try {
            if (new ProcessBuilder("node", "-e", "if (typeof Headers === 'undefined') process.exit(1)").start().waitFor() != 0
                    || new ProcessBuilder("tsc", "--version").start().waitFor() != 0) {
                throw new SkipException("Node.js with Headers and TypeScript compiler are required");
            }
        } catch (IOException ignored) {
            throw new SkipException("Node.js with Headers and TypeScript compiler are required");
        }
        File output = Files.createTempDirectory("typescript-fetch-json-header-runtime").toFile();
        try {
            CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("typescript-fetch")
                    .setInputSpec("src/test/resources/3_1/typescript-json-header.yaml")
                    .setOutputDir(output.getAbsolutePath())
                    .addAdditionalProperty("withoutRuntimeChecks", withoutRuntimeChecks);
            new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
            Process compile = new ProcessBuilder("tsc", "--target", "ES2018", "--module", "commonjs",
                    "--lib", "ES2018,DOM", "--strict", "--outDir", "compiled", "index.ts")
                    .directory(output).redirectErrorStream(true).start();
            String compileOutput = new String(compile.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
            Assert.assertEquals(compile.waitFor(), 0, compileOutput);
            Process test = new ProcessBuilder("node", Paths.get("src/test/resources/3_1/typescript-fetch/json-header-runtime.cjs")
                    .toAbsolutePath().toString(), output.toPath().resolve("compiled").toString())
                    .redirectErrorStream(true).start();
            String testOutput = new String(test.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
            Assert.assertEquals(test.waitFor(), 0, testOutput);
        } finally {
            org.apache.commons.io.FileUtils.deleteDirectory(output);
        }
    }

    @Test
    public void testBasicAuthUsesUtf8Base64Encoding() throws IOException, InterruptedException {
        try {
            if (new ProcessBuilder("node", "-e", "if (typeof btoa === 'undefined' || typeof TextEncoder === 'undefined') process.exit(1)").start().waitFor() != 0
                    || new ProcessBuilder("tsc", "--version").start().waitFor() != 0) {
                throw new SkipException("Node.js with btoa and TextEncoder, and TypeScript compiler are required");
            }
        } catch (IOException ignored) {
            throw new SkipException("Node.js with btoa and TextEncoder, and TypeScript compiler are required");
        }
        File output = Files.createTempDirectory("typescript-fetch-basic-auth-runtime").toFile();
        try {
            CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("typescript-fetch")
                    .setInputSpec("src/test/resources/3_0/petstore-with-fake-endpoints-models-for-testing.yaml")
                    .setOutputDir(output.getAbsolutePath());
            new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
            TestUtils.assertFileContains(output.toPath().resolve("apis/FakeApi.ts"),
                    "headerParameters[\"Authorization\"] = \"Basic \" + runtime.encodeBasicAuth(this.configuration.username || \"\", this.configuration.password || \"\");");
            Process compile = new ProcessBuilder("tsc", "--target", "ES2018", "--module", "commonjs",
                    "--lib", "ES2018,DOM", "--strict", "--noUncheckedIndexedAccess", "--outDir", "compiled", "runtime.ts")
                    .directory(output).redirectErrorStream(true).start();
            String compileOutput = new String(compile.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
            Assert.assertEquals(compile.waitFor(), 0, compileOutput);
            Process test = new ProcessBuilder("node", Paths.get("src/test/resources/3_0/typescript-fetch/basic-auth-runtime.cjs")
                    .toAbsolutePath().toString(), output.toPath().resolve("compiled").toString())
                    .redirectErrorStream(true).start();
            String testOutput = new String(test.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
            Assert.assertEquals(test.waitFor(), 0, testOutput);
        } finally {
            org.apache.commons.io.FileUtils.deleteDirectory(output);
        }
    }

    @Test
    public void testJsonContentHeadersWithoutRuntimeChecks() throws IOException {
        File output = Files.createTempDirectory("typescript-fetch-json-header").toFile();
        output.deleteOnExit();
        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec("src/test/resources/3_1/typescript-json-header.yaml")
                .setOutputDir(output.getAbsolutePath())
                .addAdditionalProperty("withoutRuntimeChecks", true);
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        Path api = output.toPath().resolve("apis/DefaultApi.ts");
        TestUtils.assertFileContains(api,
                "if (requestParameters['xOptionalJsonArg'] !== undefined) {",
                "const jsonHeaderValue = runtime.jsonStringifyForHeader(HeaderArgToJSON(requestParameters['xJsonArg']));",
                "headerParameters['X-Json-Arg'] = jsonHeaderValue;",
                "const jsonHeaderValue = runtime.jsonStringifyForHeader(HeaderArgToJSON(requestParameters['xOptionalJsonArg']));",
                "headerParameters['X-Optional-Json-Arg'] = jsonHeaderValue;",
                "const jsonHeaderValue = runtime.jsonStringifyForHeader(HeaderArgToJSON(requestParameters['xVendorArg']));",
                "headerParameters['X-Vendor-Arg'] = jsonHeaderValue;",
                "const jsonHeaderValue = runtime.jsonStringifyForHeader(HeaderArgToJSON(requestParameters['xReferencedJsonArg']));",
                "headerParameters['X-Referenced-Json-Arg'] = jsonHeaderValue;",
                "headerParameters['X-Plain-Arg'] = String(requestParameters['xPlainArg']);",
                "import { HeaderArgToJSON } from '../models/HeaderArg';");
        TestUtils.assertFileNotContains(api,
                "JSON.stringify(requestParameters['xJsonArg'])",
                "JSON.stringify(requestParameters['xOptionalJsonArg'])");
        TestUtils.assertFileContains(output.toPath().resolve("models/HeaderArg.ts"),
                "'file_path': value['filePath'],");
    }

    @Test
    public void testJsonContentHeaderWebhook() throws IOException {
        File output = Files.createTempDirectory("typescript-fetch-json-header-webhook").toFile();
        output.deleteOnExit();
        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec("src/test/resources/3_1/typescript-json-header-webhook.yaml")
                .setOutputDir(output.getAbsolutePath());
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        Path api = output.toPath().resolve("apis/DefaultApi.ts");
        TestUtils.assertFileContains(api,
                "const jsonHeaderValue = runtime.jsonStringifyForHeader(HeaderArgToJSON(requestParameters['xJsonArg']));",
                "headerParameters['X-Json-Arg'] = jsonHeaderValue;",
                "type HeaderArg,",
                "HeaderArgToJSON,",
                "} from '../models/HeaderArg';");
        TestUtils.assertFileNotContains(api, "type ,");
    }

    @Test
    public void testJsonContentHeaderWebhookWithoutRuntimeChecks() throws IOException {
        File output = Files.createTempDirectory("typescript-fetch-json-header-webhook").toFile();
        output.deleteOnExit();
        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec("src/test/resources/3_1/typescript-json-header-webhook.yaml")
                .setOutputDir(output.getAbsolutePath())
                .addAdditionalProperty("withoutRuntimeChecks", true);
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        Path api = output.toPath().resolve("apis/DefaultApi.ts");
        TestUtils.assertFileContains(api,
                "const jsonHeaderValue = runtime.jsonStringifyForHeader(HeaderArgToJSON(requestParameters['xJsonArg']));",
                "headerParameters['X-Json-Arg'] = jsonHeaderValue;",
                "import { HeaderArgToJSON } from '../models/HeaderArg';");
        TestUtils.assertFileContains(output.toPath().resolve("models/HeaderArg.ts"),
                "'file_path': value['filePath'],");
    }

    @Test
    public void testSnapshotVersion() {
        OpenAPI api = TestUtils.createOpenAPI();
        TypeScriptFetchClientCodegen codegen = new TypeScriptFetchClientCodegen();

        codegen.additionalProperties().put("npmName", "@openapi/typescript-fetch-petstore");
        codegen.additionalProperties().put("snapshot", true);
        codegen.additionalProperties().put("npmVersion", "1.0.0-SNAPSHOT");
        codegen.processOpts();
        codegen.preprocessOpenAPI(api);

        Assert.assertTrue(codegen.getNpmVersion().matches("^1.0.0-SNAPSHOT.[0-9]{12}$"));

        codegen = new TypeScriptFetchClientCodegen();
        codegen.additionalProperties().put("npmName", "@openapi/typescript-fetch-petstore");
        codegen.additionalProperties().put("snapshot", true);
        codegen.additionalProperties().put("npmVersion", "3.0.0-M1");
        codegen.processOpts();
        codegen.preprocessOpenAPI(api);

        Assert.assertTrue(codegen.getNpmVersion().matches("^3.0.0-M1-SNAPSHOT.[0-9]{12}$"));

    }

    @Test
    public void testOptionalResponseImports() {
        TypeScriptFetchClientCodegen codegen = new TypeScriptFetchClientCodegen();
        final OpenAPI openApi = TestUtils.parseFlattenSpec("src/test/resources/3_0/optionalResponse.yaml");
        codegen.setOpenAPI(openApi);
        PathItem path = openApi.getPaths().get("/api/Users/{userId}");
        CodegenOperation operation = codegen.fromOperation("/api/Users/{userId}", "get", path.getGet(), path.getServers());
        Assert.assertEquals(operation.isResponseOptional, true);
    }

    @Test
    public void testModelKeepsSchemaName() {
        Schema<?> schema = new Schema<>().type("object").addProperty("id", new StringSchema());
        OpenAPI api = TestUtils.createOpenAPI();
        api.getComponents().addSchemas("pet_model", schema);
        TypeScriptFetchClientCodegen codegen = new TypeScriptFetchClientCodegen();
        codegen.setOpenAPI(api);

        CodegenModel model = codegen.fromModel("pet_model", schema);

        Assert.assertEquals(model.schemaName, "pet_model");
    }

    @Test
    public void testGrandchildIsRegisteredOnBaseModel() {
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/python/model-attribute-alias.yaml");
        TypeScriptFetchClientCodegen codegen = new TypeScriptFetchClientCodegen();
        codegen.processOpts();
        codegen.setOpenAPI(openAPI);
        Map<String, ModelsMap> models = new HashMap<>();
        for (String name : List.of("MangledBase", "MangledChild", "MangledGrandchild")) {
            CodegenModel model = codegen.fromModel(name, openAPI.getComponents().getSchemas().get(name));
            models.put(name, TestUtils.createCodegenModelWrapper(model));
        }

        codegen.updateAllModels(models);

        CodegenModel base = codegen.getAllModels(models).get("MangledBase");
        assertThat(base.getChildren()).extracting(child -> child.name).contains("MangledGrandchild");
    }

    @Test
    public void testAnyTypeFormParamUsesQualifiedAnyToJSON() throws IOException {
        // A form parameter with no type at all is "any type", not a free-form object. dataType is
        // `any`, so `{{dataType}}ToJSON` renders as a bare `anyToJSON` -- but apis.ts only imports
        // the runtime as `* as runtime`, so that identifier does not exist and the output does not
        // compile. anyToJSON has to be referenced through the runtime namespace, the same way the
        // free-form object case already does.
        final String specPath = "src/test/resources/3_0/typescript-fetch/any-type-form-param.yaml";

        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec(specPath)
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        Generator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path api = Paths.get(output + "/apis/DefaultApi.ts");
        TestUtils.assertFileContains(api, "runtime.anyToJSON(requestParameters['meta'])");
        TestUtils.assertFileNotContains(api, "JSON.stringify(anyToJSON(");
    }

    @Test
    public void testMergesContentTypeVariantsIntoOneMethod() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec("src/test/resources/3_0/issue6708-split-by-content-type.yaml")
                .addGlobalProperty(CodegenConstants.SPLIT_OPERATIONS_BY_CONTENT_TYPE, "true")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        Generator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        Path api = Paths.get(output + "/apis/ReportApi.ts");

        // the split emitted four operations for POST /reports (2 request x 2 response content-types);
        // TypeScript expresses the whole matrix at once, so a single method survives
        TestUtils.assertFileNotContains(api, "createReportWithJsonAsJson", "createReportWithXmlAsPdf");

        // request axis: a union discriminated by contentType, whose value selects the body's type. The
        // content-type declared first is the default one, hence optional.
        TestUtils.assertFileContains(api,
                "runtime.ExclusiveUnion<",
                "| { contentType?: 'application/json'; report?: Report | undefined; }",
                "| { contentType: 'application/xml'; reportXml?: ReportXml | undefined; }");

        // response axis: one overload per content-type, `accept` selecting the return type
        TestUtils.assertFileContains(api,
                "async createReportRaw(requestParameters: CreateReportRequest & { accept?: 'application/json' }",
                "async createReportRaw(requestParameters: CreateReportRequest & { accept: 'application/pdf' }",
                "Promise<runtime.ApiResponse<Receipt | runtime.HttpFile>>");

        // Content-Type is set inside the branch that builds the body, Accept defaults to the response
        // content-type declared first, and deserialisation dispatches on what the server actually returned
        // rather than on the requested accept
        TestUtils.assertFileContains(api,
                "                headerParameters['Content-Type'] = 'application/xml';",
                "                headerParameters['Content-Type'] = 'application/json';",
                "headerParameters['Accept'] = requestParameters.accept ?? 'application/json';",
                "if (responseContentType === 'application/pdf') {");
    }

    @Test
    public void testRequestUnionExcludesTheOtherVariantsBodies() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec("src/test/resources/3_0/issue6708-split-by-content-type-required-body.yaml")
                .addGlobalProperty(CodegenConstants.SPLIT_OPERATIONS_BY_CONTENT_TYPE, "true")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        Generator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        Path api = Paths.get(output + "/apis/ReportApi.ts");

        // runtime.ExclusiveUnion makes the members mutually exclusive, without which an XML body handed to
        // the JSON member is silently sent as JSON. Excess property checking never fires against a union - a
        // key present in any member counts as known - and the checks that do reject most shapes (weak type
        // detection, a missing required property) leave out a member with a required parameter and an
        // optional body, as createDraft has.
        TestUtils.assertFileContains(api,
                "export type CreateDraftRequest = runtime.ExclusiveUnion<",
                "| { contentType?: 'application/json'; projectId: string; report?: Report | undefined; }",
                "| { contentType: 'application/xml'; projectId: string; reportXml?: ReportXml | undefined; }");

        // A required body only exists on one member of the union, so it cannot be guarded before the switch:
        // indexing it there would not type-check, and would narrow the union for everything below.
        TestUtils.assertFileContains(api,
                "                if (requestParameters['reportXml'] == null) {",
                "                if (requestParameters['report'] == null) {");

        String content = Files.readString(api);
        int requestOpts = content.indexOf("async createProjectReportRequestOpts");
        int contentTypeSwitch = content.indexOf("switch (requestParameters.contentType)", requestOpts);
        assertThat(content.substring(requestOpts, contentTypeSwitch))
                .as("the body must not be indexed before the content-type is known")
                .doesNotContain("requestParameters['report']");
    }

    @Test
    public void testEnumParameterFollowsTheMergedOperationName() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec("src/test/resources/3_0/issue6708-split-by-content-type-enum-param.yaml")
                .addGlobalProperty(CodegenConstants.SPLIT_OPERATIONS_BY_CONTENT_TYPE, "true")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        Generator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        // An enum parameter's type is named after its operation, and the enum is declared once. The merge
        // renames the operation, so both sides have to end up on the merged name - the request union
        // references every variant's parameters, not just the surviving one's.
        Path api = Paths.get(output + "/apis/OrderApi.ts");
        TestUtils.assertFileContains(api,
                "| { orderBy?: GetOrdersOrderByEnum | undefined; }",
                "export const GetOrdersOrderByEnum = {");
    }

    @Test
    public void testMergedOperationKeepsTheOptionalResponseBehaviour() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec("src/test/resources/3_0/issue6708-split-by-content-type-optional-response.yaml")
                .addGlobalProperty(CodegenConstants.SPLIT_OPERATIONS_BY_CONTENT_TYPE, "true")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        Generator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        // the operation can answer 204 as well as 200: the unmerged path returns null for the bodyless
        // status instead of parsing an empty body, and the merged one has to do the same
        Path api = Paths.get(output + "/apis/ReportApi.ts");
        TestUtils.assertFileContains(api,
                "async getReport(requestParameters: GetReportRequest & { accept?: 'application/json' }, initOverrides?: RequestInit | runtime.InitOverrideFunction): Promise<Report | null | undefined>;",
                "async getReport(requestParameters: GetReportRequest & { accept: 'application/pdf' }, initOverrides?: RequestInit | runtime.InitOverrideFunction): Promise<runtime.HttpFile | null | undefined>;",
                "switch (response.raw.status) {",
                "            case 204:",
                "                return null;");
    }

    @Test
    public void testRequiredFormParameterIsOnlyEnforcedOnItsOwnContentType() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec("src/test/resources/3_0/issue6708-split-by-content-type-required-form.yaml")
                .addGlobalProperty(CodegenConstants.SPLIT_OPERATIONS_BY_CONTENT_TYPE, "true")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        Generator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        // `file` is required by the multipart variant only: guarded inside its branch of the content-type
        // switch, not before it, where it would throw on a perfectly valid application/json call
        Path api = Paths.get(output + "/apis/FilesApi.ts");
        String content = Files.readString(api);
        int requestOpts = content.indexOf("async convertRequestOpts");
        int contentTypeSwitch = content.indexOf("switch (requestParameters.contentType)", requestOpts);
        assertThat(content.substring(requestOpts, contentTypeSwitch))
                .as("a form parameter must not be enforced before the content-type is known")
                .doesNotContain("requestParameters['file'] == null");

        // multipart was declared first, so its branch is the switch's default case
        int defaultCase = content.indexOf("default: {", contentTypeSwitch);
        TestUtils.assertFileContains(api, "Required parameter \"file\" was null or undefined");
        assertThat(content.indexOf("requestParameters['file'] == null", defaultCase))
                .as("the guard belongs inside the multipart branch")
                .isGreaterThan(defaultCase);
    }

    @Test
    public void testEnumOfADroppedVariantIsStillDeclared() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec("src/test/resources/3_0/issue6708-split-by-content-type-variant-enum.yaml")
                .addGlobalProperty(CodegenConstants.SPLIT_OPERATIONS_BY_CONTENT_TYPE, "true")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        Generator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        // the `mode` enum only exists on the multipart variant, which the merge drops: the union still
        // references its type, so the declaration has to be collected from the dropped variant
        Path api = Paths.get(output + "/apis/FilesApi.ts");
        TestUtils.assertFileContains(api,
                "mode?: ConvertModeEnum | undefined;",
                "export const ConvertModeEnum = {");

        // and declared exactly once, even when several variants share the parameter
        String content = Files.readString(api);
        String declaration = "export const ConvertModeEnum = {";
        assertThat(content.indexOf(declaration)).isEqualTo(content.lastIndexOf(declaration));
    }

    @Test
    public void testMergedOperationNameIsEscapedAgainstImportedModels() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec("src/test/resources/3_0/issue6708-split-by-content-type-name-collision.yaml")
                .addGlobalProperty(CodegenConstants.SPLIT_OPERATIONS_BY_CONTENT_TYPE, "true")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        Generator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        // The spec imports a model named CreateReportRequest into an API whose merged operation is
        // createReport. escapeOperationIds ran on the variants' suffixed names and saw no clash, so the
        // merge has to replay its escape on the merged name - the same one the unsplit path would emit.
        Path api = Paths.get(output + "/apis/ReportApi.ts");
        TestUtils.assertFileContains(api,
                "export type CreateReportOperationRequest = runtime.ExclusiveUnion<",
                "async createReport(requestParameters: CreateReportOperationRequest");
        TestUtils.assertFileNotContains(api,
                "export type CreateReportRequest =",
                "export interface CreateReportRequest");
    }

    @Test
    public void testMergesFormAndMultipartVariants() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec("src/test/resources/3_0/issue6708-split-by-content-type-form.yaml")
                .addGlobalProperty(CodegenConstants.SPLIT_OPERATIONS_BY_CONTENT_TYPE, "true")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        Generator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        Path api = Paths.get(output + "/apis/FilesApi.ts");

        // POST /upload has a single, multipart request content-type and two response content-types: only the
        // response axis is split, and merging it just adds `accept` to the request object.
        TestUtils.assertFileNotContains(api, "uploadAsJson", "uploadAsPdf");

        // Accept is emitted only where the response axis was divided: elsewhere a caller may have pinned
        // one on the Configuration, and an operation-level header silently wins over it.
        TestUtils.assertFileContains(api,
                "headerParameters['Accept'] = requestParameters.accept ?? 'application/json';");
        TestUtils.assertFileContains(api,
                "async upload(requestParameters: UploadRequest & { accept?: 'application/json' }",
                "async upload(requestParameters: UploadRequest & { accept: 'application/pdf' }");

        // POST /convert accepts both application/json and multipart/form-data. A form body is spread over
        // individual parameters rather than gathered in one, so the union member carries them as they are
        // and the body is assembled inside that content-type's branch.
        TestUtils.assertFileNotContains(api, "convertWithJson", "convertWithFormData");
        TestUtils.assertFileContains(api,
                "| { contentType?: 'application/json'; receipt?: Receipt | undefined; }",
                "| { contentType: 'multipart/form-data'; file?: Blob | undefined; }",
                "            case 'multipart/form-data': {",
                "                body = formParams;");

        // Content-Type is set per branch rather than once up front: a multipart body must not set it at all,
        // fetch adds it with the boundary it generates.
        String content = Files.readString(api);
        int convert = content.indexOf("async convertRequestOpts");
        int convertEnd = content.indexOf("async convertRaw", convert);
        String convertOpts = content.substring(convert, convertEnd);
        assertThat(convertOpts).contains("headerParameters['Content-Type'] = 'application/json';");
        assertThat(convertOpts)
                .as("a multipart branch must leave Content-Type to fetch")
                .doesNotContain("headerParameters['Content-Type'] = 'multipart/form-data';");
    }

    @Test
    public void testLeavesOperationsUntouchedWithoutTheGlobalOption() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec("src/test/resources/3_0/issue6708-split-by-content-type.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        Generator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        // opt-in: without the global property nothing is split, so nothing is merged either
        Path api = Paths.get(output + "/apis/ReportApi.ts");
        TestUtils.assertFileContains(api, "export interface CreateReportRequest {");
        TestUtils.assertFileNotContains(api, "contentType?: 'application/json'", "accept?: 'application/json'");
    }

    @Test
    public void testModelsWithoutPaths() throws IOException {
        final String specPath = "src/test/resources/3_1/reusable-components-without-paths.yaml";

        Map<String, Object> properties = new HashMap<>();
        properties.put("supportsES6", true);

        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec(specPath)
                .setAdditionalProperties(properties)
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        Generator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileExists(Paths.get(output + "/index.ts"));
        TestUtils.assertFileExists(Paths.get(output + "/runtime.ts"));
        TestUtils.assertFileExists(Paths.get(output + "/models/Pet.ts"));
        TestUtils.assertFileExists(Paths.get(output + "/models/index.ts"));
    }

    @Test
    public void testDeprecatedParameter() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        Map<String, Object> properties = new HashMap<>();
        // bundle parameters into a request interface so per-parameter JSDoc is emitted
        properties.put("useSingleRequestParameter", true);

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec("src/test/resources/3_0/typescript/deprecated-parameter.yaml")
                .setAdditionalProperties(properties)
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        Generator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        // the deprecated `name` query parameter must carry an @deprecated JSDoc tag in the
        // generated request-parameter interface
        Path file = Paths.get(output + "/apis/DefaultApi.ts");
        TestUtils.assertFileContains(file, "* @deprecated");

        // only the single deprecated parameter is tagged (the operation is not deprecated)
        String content = Files.readString(file);
        Assert.assertEquals(TestUtils.countOccurrences(content, "@deprecated"), 1);
    }

    @Test
    public void testWithoutSnapshotVersion() {
        OpenAPI api = TestUtils.createOpenAPI();
        TypeScriptFetchClientCodegen codegen = new TypeScriptFetchClientCodegen();

        codegen.additionalProperties().put("npmName", "@openapi/typescript-fetch-petstore");
        codegen.additionalProperties().put("snapshot", false);
        codegen.additionalProperties().put("npmVersion", "1.0.0-SNAPSHOT");
        codegen.processOpts();
        codegen.preprocessOpenAPI(api);

        Assert.assertTrue(codegen.getNpmVersion().matches("^1.0.0-SNAPSHOT$"));

        codegen = new TypeScriptFetchClientCodegen();
        codegen.additionalProperties().put("npmName", "@openapi/typescript-fetch-petstore");
        codegen.additionalProperties().put("snapshot", false);
        codegen.additionalProperties().put("npmVersion", "3.0.0-M1");
        codegen.processOpts();
        codegen.preprocessOpenAPI(api);

        Assert.assertTrue(codegen.getNpmVersion().matches("^3.0.0-M1$"));

    }

    @Test
    public void toVarName() {
        TypeScriptFetchClientCodegen codegen = new TypeScriptFetchClientCodegen();
        codegen.processOpts();
        Assert.assertEquals(codegen.toVarName("valid_var"), "validVar");

        codegen = new TypeScriptFetchClientCodegen();
        codegen.additionalProperties().put(CodegenConstants.MODEL_PROPERTY_NAMING, "original");
        codegen.processOpts();
        Assert.assertEquals(codegen.toVarName("valid_var"), "valid_var");
    }
    
    @Test
    public void toVarNameWithAtSign() {
        TypeScriptFetchClientCodegen codegen = new TypeScriptFetchClientCodegen();
        codegen.processOpts();
        Assert.assertEquals(codegen.toVarName("@id"), "atId");

        codegen = new TypeScriptFetchClientCodegen();
        codegen.additionalProperties().put(CodegenConstants.MODEL_PROPERTY_NAMING, "original");
        codegen.processOpts();
        Assert.assertEquals(codegen.toVarName("@id"), "at_id");
    }

    @Test
    public void toEnumVarName() {
        TypeScriptFetchClientCodegen codegen = new TypeScriptFetchClientCodegen();
        codegen.processOpts();
        Assert.assertEquals(codegen.toEnumVarName("", "string"), "Empty");
        Assert.assertEquals(codegen.toEnumVarName("$", "string"), "Dollar");
        Assert.assertEquals(codegen.toEnumVarName("valid_var", "string"), "ValidVar");
        Assert.assertEquals(codegen.toEnumVarName("-valid_var+", "string"), "ValidVar");
        Assert.assertEquals(codegen.toEnumVarName("30valid_+var", "string"), "_30validVar");
        Assert.assertEquals(codegen.toEnumVarName("VALID:var", "string"), "ValidVar");

        codegen = new TypeScriptFetchClientCodegen();
        codegen.additionalProperties().put(CodegenConstants.ENUM_PROPERTY_NAMING, "original");
        codegen.processOpts();
        Assert.assertEquals(codegen.toEnumVarName("", "string"), "empty");
        Assert.assertEquals(codegen.toEnumVarName("$", "string"), "Dollar");
        Assert.assertEquals(codegen.toEnumVarName("valid_var", "string"), "valid_var");
        Assert.assertEquals(codegen.toEnumVarName("-valid_var+", "string"), "valid_var");
        Assert.assertEquals(codegen.toEnumVarName("30valid_+var", "string"), "_30valid_var");
        Assert.assertEquals(codegen.toEnumVarName("VALID:var", "string"), "VALID_var");

        codegen = new TypeScriptFetchClientCodegen();
        codegen.additionalProperties().put(CodegenConstants.ENUM_PROPERTY_NAMING, "UPPERCASE");
        codegen.additionalProperties().put(AbstractTypeScriptClientCodegen.ENUM_PROPERTY_NAMING_REPLACE_SPECIAL_CHAR, "true");
        codegen.processOpts();
        Assert.assertEquals(codegen.toEnumVarName("", "string"), "EMPTY");
        Assert.assertEquals(codegen.toEnumVarName("$", "string"), "DOLLAR");
        Assert.assertEquals(codegen.toEnumVarName("valid_var", "string"), "VALID_VAR");
        Assert.assertEquals(codegen.toEnumVarName("-valid_+var", "string"), "MINUS_VALID_PLUS_VAR");
        Assert.assertEquals(codegen.toEnumVarName("-valid_var+", "string"), "MINUS_VALID_VAR_PLUS");
        Assert.assertEquals(codegen.toEnumVarName("30valid_+var", "string"), "_30VALID_PLUS_VAR");
        Assert.assertEquals(codegen.toEnumVarName("VALID:var", "string"), "VALID_VAR");
    }

    @Test
    public void getTypeDeclarationTest() {
        Schema<?> childSchema = new ArraySchema().items(new StringSchema());

        OpenAPI api = TestUtils.createOpenAPI();
        api.getComponents().addSchemas("Child", childSchema);

        TypeScriptFetchClientCodegen codegen = new TypeScriptFetchClientCodegen();
        codegen.setOpenAPI(api);

        // Cf. issue #4968: Array of Alias of Array
        Schema<?> parentSchema = new ArraySchema().items(
                new Schema().$ref("#/components/schemas/Child")
        );

        ModelUtils.setGenerateAliasAsModel(false);
        Assert.assertEquals(codegen.getTypeDeclaration(parentSchema), "Array<Array<string>>");

        ModelUtils.setGenerateAliasAsModel(true);
        Assert.assertEquals(codegen.getTypeDeclaration(parentSchema), "Array<Child>");

        // Same for Map
        parentSchema = new MapSchema().additionalProperties(new Schema().$ref("#/components/schemas/Child"));

        ModelUtils.setGenerateAliasAsModel(false);
        Assert.assertEquals(codegen.getTypeDeclaration(parentSchema), "{ [key: string]: Array<string>; }");

        ModelUtils.setGenerateAliasAsModel(true);
        Assert.assertEquals(codegen.getTypeDeclaration(parentSchema), "{ [key: string]: Child; }");
    }

    @Test
    public void containsESMTSConfigFileInCaseOfES6AndNPM() {
        TypeScriptFetchClientCodegen codegen = new TypeScriptFetchClientCodegen();

        codegen.additionalProperties().put("npmName", "@openapi/typescript-fetch-petstore");
        codegen.additionalProperties().put("snapshot", false);
        codegen.additionalProperties().put("npmVersion", "1.0.0-SNAPSHOT");
        codegen.additionalProperties().put("supportsES6", true);

        codegen.processOpts();

        assertThat(codegen.supportingFiles()).contains(new SupportingFile("tsconfig.mustache", "", "tsconfig.json"));
        assertThat(codegen.supportingFiles()).contains(new SupportingFile("tsconfig.esm.mustache", "", "tsconfig.esm.json"));
    }

    @Test(description = "Verify file name formatting from model name in PascalCase")
    public void testModelFileNameInPascalCase() {
        final TypeScriptFetchClientCodegen codegen = new TypeScriptFetchClientCodegen();
        codegen.setFileNaming(TypeScriptFetchClientCodegen.PASCAL_CASE);
        Assert.assertEquals("FirstSimpleModel", codegen.toModelFilename("FirstSimpleModel"));
        codegen.setModelNameSuffix("suffix");
        Assert.assertEquals("FirstSimpleModelSuffix", codegen.toModelFilename("FirstSimpleModel"));
        codegen.setModelNamePrefix("prefix");
        Assert.assertEquals("PrefixFirstSimpleModelSuffix", codegen.toModelFilename("FirstSimpleModel"));
    }

    @Test(description = "Verify file name formatting from model name in camelCase")
    public void testModelFileNameInCamelCase() {
        final TypeScriptFetchClientCodegen codegen = new TypeScriptFetchClientCodegen();
        codegen.setFileNaming(TypeScriptFetchClientCodegen.CAMEL_CASE);
        Assert.assertEquals("firstSimpleModel", codegen.toModelFilename("FirstSimpleModel"));
        codegen.setModelNameSuffix("suffix");
        Assert.assertEquals("firstSimpleModelSuffix", codegen.toModelFilename("FirstSimpleModel"));
        codegen.setModelNamePrefix("prefix");
        Assert.assertEquals("prefixFirstSimpleModelSuffix", codegen.toModelFilename("FirstSimpleModel"));
    }

    @Test(description = "Verify file name formatting from model name in kebab-case")
    public void testModelFileNameInKebabCase() {
        final TypeScriptFetchClientCodegen codegen = new TypeScriptFetchClientCodegen();
        codegen.setFileNaming("kebab-case");
        Assert.assertEquals("first-simple-model", codegen.toModelFilename("FirstSimpleModel"));
        codegen.setModelNameSuffix("suffix");
        Assert.assertEquals("first-simple-model-suffix", codegen.toModelFilename("FirstSimpleModel"));
        codegen.setModelNamePrefix("prefix");
        Assert.assertEquals("prefix-first-simple-model-suffix", codegen.toModelFilename("FirstSimpleModel"));
    }

    @Test(description = "Verify file name formatting from api name in PascalCase, camelCase and kebab-case")
    public void testApiFileNameInVariousFormat() {
        final TypeScriptFetchClientCodegen codegen = new TypeScriptFetchClientCodegen();
        codegen.setFileNaming(TypeScriptFetchClientCodegen.PASCAL_CASE);
        String prefix = codegen.getApiNamePrefix() != null ? codegen.getApiNamePrefix() : "";
        String suffix = codegen.getApiNameSuffix() != null ? codegen.getApiNameSuffix() : "";
        Assert.assertEquals(StringUtils.capitalize(prefix + "FirstSimpleController") + StringUtils.capitalize(suffix),
                codegen.toApiFilename("FirstSimpleController"));
        codegen.setFileNaming(TypeScriptFetchClientCodegen.CAMEL_CASE);
        Assert.assertEquals(StringUtils.uncapitalize(prefix + "FirstSimpleController") + StringUtils.capitalize(suffix),
                codegen.toApiFilename("FirstSimpleController"));
        codegen.setFileNaming(TypeScriptFetchClientCodegen.KEBAB_CASE);
        Assert.assertEquals((prefix.isBlank() ? "" : (StringUtils.lowerCase(suffix) + "-")) + "first-simple-controller" + (suffix.isBlank() ? "" : ("-" + StringUtils.lowerCase(suffix))),
                codegen.toApiFilename("FirstSimpleController"));
    }

    @Test(description = "Verify names of files generated in kebab-case and imports with additional model prefix")
    public void testGeneratedFilenamesInPascalCaseWithAdditionalModelPrefix() throws IOException {

        Map<String, Object> properties = new HashMap<>();
        properties.put("fileNaming", TypeScriptFetchClientCodegen.PASCAL_CASE);
        properties.put(CodegenConstants.MODEL_NAME_PREFIX, "SomePrefix");

        File output = generate(properties);

        Path pet = Paths.get(output + "/models/SomePrefixPet.ts");
        TestUtils.assertFileExists(pet);
        TestUtils.assertFileContains(pet, "} from './SomePrefixPetCategory';");
        TestUtils.assertFileExists(Paths.get(output + "/models/SomePrefixPetCategory.ts"));
        TestUtils.assertFileExists(Paths.get(output + "/apis/PetControllerApi.ts"));
    }

    @Test(description = "Verify names of files generated in kebab-case and imports")
    public void testGeneratedFilenamesInKebabCase() throws IOException {

        Map<String, Object> properties = new HashMap<>();
        properties.put("fileNaming", TypeScriptFetchClientCodegen.KEBAB_CASE);
        properties.put(TypeScriptFetchClientCodegen.WITHOUT_RUNTIME_CHECKS, false);

        File output = generate(properties);

        Path pet = Paths.get(output + "/models/pet.ts");
        TestUtils.assertFileExists(pet);
        TestUtils.assertFileContains(pet, "} from './pet-category';");
        TestUtils.assertFileExists(Paths.get(output + "/models/pet-category.ts"));
        Path petApi = Paths.get(output + "/apis/pet-controller-api.ts");
        TestUtils.assertFileExists(petApi);
        TestUtils.assertFileContains(petApi, "} from '../models/pet';");
        TestUtils.assertFileNotContains(petApi, "} from '../models/Pet';");
    }

    @Test(description = "Verify oneOf model imports follow kebab-case file naming")
    public void testOneOfImportsInKebabCase() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put("fileNaming", TypeScriptFetchClientCodegen.KEBAB_CASE);

        File output = generate(properties, "src/test/resources/3_0/typescript-fetch/oneOf.yaml");

        Path testResponse = Paths.get(output + "/models/test-response.ts");
        TestUtils.assertFileContains(testResponse, "} from './test-a';");
        TestUtils.assertFileNotContains(testResponse, "from './TestA';");
        Path testArrayResponse = Paths.get(output + "/models/test-array-response.ts");
        TestUtils.assertFileContains(testArrayResponse, "} from './test-a';", "} from './test-b';");
        Path discriminatorResponse = Paths.get(output + "/models/test-discriminator-response.ts");
        TestUtils.assertFileContains(discriminatorResponse, "} from './option-one';");
    }

    @Test(description = "Verify oneOf model imports follow camelCase file naming")
    public void testOneOfImportsInCamelCase() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put("fileNaming", TypeScriptFetchClientCodegen.CAMEL_CASE);

        File output = generate(properties, "src/test/resources/3_0/typescript-fetch/oneOf.yaml");

        Path testResponse = Paths.get(output + "/models/testResponse.ts");
        TestUtils.assertFileContains(testResponse, "} from './testA';");
        TestUtils.assertFileNotContains(testResponse, "from './TestA';");
        Path discriminatorResponse = Paths.get(output + "/models/testDiscriminatorResponse.ts");
        TestUtils.assertFileContains(discriminatorResponse, "} from './optionOne';");
    }

    @Test(description = "Verify recursive oneOf models do not import themselves")
    public void testRecursiveOneOfHasNoSelfImport() throws IOException {
        File output = generate(new HashMap<>(), "src/test/resources/3_0/typescript-fetch/recursive-oneOf.yaml");

        Path treeNode = Paths.get(output + "/models/TreeNode.ts");
        TestUtils.assertFileContains(treeNode, "} from './Leaf';");
        TestUtils.assertFileNotContains(treeNode, "from './TreeNode';");
    }

    @Test(description = "Verify names of files generated in kebab-case and imports with additional model prefix")
    public void testGeneratedFilenamesInKebabCaseWithAdditionalModelPrefix() throws IOException {

        Map<String, Object> properties = new HashMap<>();
        properties.put("fileNaming", TypeScriptFetchClientCodegen.KEBAB_CASE);
        properties.put(CodegenConstants.MODEL_NAME_PREFIX, "SomePrefix");
        properties.put(TypeScriptFetchClientCodegen.WITHOUT_RUNTIME_CHECKS, false);

        File output = generate(properties);

        Path pet = Paths.get(output + "/models/some-prefix-pet.ts");
        TestUtils.assertFileExists(pet);
        TestUtils.assertFileContains(pet, "} from './some-prefix-pet-category';");
        TestUtils.assertFileExists(Paths.get(output + "/models/some-prefix-pet-category.ts"));
        Path petApi = Paths.get(output + "/apis/pet-controller-api.ts");
        TestUtils.assertFileExists(petApi);
        TestUtils.assertFileContains(petApi, "} from '../models/some-prefix-pet';");
        TestUtils.assertFileNotContains(petApi, "} from '../models/SomePrefixPet';");
    }

    @Test(description = "Verify names of files generated in camelCase and imports")
    public void testGeneratedFilenamesInCamelCase() throws IOException {

        Map<String, Object> properties = new HashMap<>();
        properties.put("fileNaming", TypeScriptFetchClientCodegen.CAMEL_CASE);

        File output = generate(properties);

        Path pet = Paths.get(output + "/models/pet.ts");
        TestUtils.assertFileExists(pet);
        TestUtils.assertFileContains(pet, "} from './petCategory';");
        TestUtils.assertFileExists(Paths.get(output + "/models/petCategory.ts"));
        TestUtils.assertFileExists(Paths.get(output + "/apis/petControllerApi.ts"));
    }

    @Test(description = "Verify names of files generated in camelCase and imports with additional model prefix")
    public void testGeneratedFilenamesInCamelCaseWithAdditionalModelPrefix() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put("fileNaming", TypeScriptFetchClientCodegen.CAMEL_CASE);
        properties.put(CodegenConstants.MODEL_NAME_PREFIX, "SomePrefix");

        File output = generate(properties);

        Path pet = Paths.get(output + "/models/somePrefixPet.ts");
        TestUtils.assertFileExists(pet);
        TestUtils.assertFileContains(pet, "} from './somePrefixPetCategory';");
        TestUtils.assertFileExists(Paths.get(output + "/models/somePrefixPetCategory.ts"));
        TestUtils.assertFileExists(Paths.get(output + "/apis/petControllerApi.ts"));
    }

    @Test(description = "Issue #21295")
    public void givenSchemaIsOneOfAndComposedSchemasArePrimitiveThenReturnStatementsAreCorrect() throws Exception {
        File outputPath = generate(
            Collections.emptyMap(),
            "src/test/resources/bugs/issue_21259.yaml"
        );

        Path exampleModelPath = Paths.get(outputPath + "/models/MyCustomSpeed.ts");
        //FromJSON
        TestUtils.assertFileContains(exampleModelPath, "(typeof json === 'object')");
        TestUtils.assertFileContains(exampleModelPath, "(instanceOfMyNumericValue(json))");
        TestUtils.assertFileContains(exampleModelPath, "(typeof json === 'number' && (json === 10 || json === 20 || json === 30))");
        TestUtils.assertFileContains(exampleModelPath, "(typeof json === 'string' && (json === 'fixed-value-a' || json === 'fixed-value-b' || json === 'fixed-value-c'))");
        TestUtils.assertFileContains(exampleModelPath, "(isNaN(parseDate(json).getTime())");
        TestUtils.assertFileContains(exampleModelPath, "(json.every(item => typeof item === 'number'))");
        TestUtils.assertFileContains(exampleModelPath, "(json.every(item => typeof item === 'string' && (item === 'oneof-array-enum-a' || item === 'oneof-array-enum-b' || item === 'oneof-array-enum-c')))");
        //ToJSON
        TestUtils.assertFileContains(exampleModelPath, "(typeof value === 'object')");
        TestUtils.assertFileContains(exampleModelPath, "(instanceOfMyNumericValue(value))");
        TestUtils.assertFileContains(exampleModelPath, "(typeof value === 'number' && (value === 10 || value === 20 || value === 30))");
        TestUtils.assertFileContains(exampleModelPath, "(typeof value === 'string' && (value === 'fixed-value-a' || value === 'fixed-value-b' || value === 'fixed-value-c'))");
        TestUtils.assertFileContains(exampleModelPath, "(value instanceof Date)");
        TestUtils.assertFileContains(exampleModelPath, "(value.every(item => typeof item === 'number'))");
        TestUtils.assertFileContains(exampleModelPath, "(value.every(item => typeof item === 'string' && (item === 'oneof-array-enum-a' || item === 'oneof-array-enum-b' || item === 'oneof-array-enum-c')))");
    }

    @Test(description = "Issue #21878")
    public void testOneOfWithFreeFormMemberKeepsUnmatchedValues() throws IOException {
        File output = generate(Collections.emptyMap(), "src/test/resources/3_0/typescript-fetch/oneOf.yaml");

        for (String model : List.of("TestFreeFormResponse", "TestMapResponse")) {
            Path path = Paths.get(output + "/models/" + model + ".ts");
            TestUtils.assertFileContains(path,
                    "return TestAFromJSONTyped(json, true);\n        }\n    }\n    return json;",
                    "return TestAToJSON(value as TestA);\n        }\n    }\n    return value;");
            TestUtils.assertFileNotContains(path, "return {}");
        }

        // every member of this union can be checked, so the fallback is unchanged
        TestUtils.assertFileContains(Paths.get(output + "/models/TestResponse.ts"), "return {} as any;", "return {};");
    }

    /**
     * Issue #19909
     * When using oneOf, the Typescript Fetch generator should not import primitive types.
     * Complex types should be imported, when the response has the type itself or the type is part
     * of an array.
     */
    @Test(description = "Verify oneOf model files do not import primitive types")
    public void testOneOfModelsDoNotImportPrimitiveTypes() throws IOException {
        File output = generate(Collections.emptyMap(), "src/test/resources/3_0/typescript-fetch/oneOf.yaml");

        Path testResponse = Paths.get(output + "/models/TestResponse.ts");
        TestUtils.assertFileExists(testResponse);
        TestUtils.assertFileContains(testResponse, "import type { TestA } from './TestA'");
        TestUtils.assertFileContains(testResponse, "import type { TestB } from './TestB'");
        TestUtils.assertFileNotContains(testResponse, "import type { string } from './string'");
        TestUtils.assertFileContains(testResponse, "export type TestResponse = TestA | TestB | string");

        Path testArrayResponse = Paths.get(output + "/models/TestArrayResponse.ts");
        TestUtils.assertFileExists(testArrayResponse);
        TestUtils.assertFileContains(testArrayResponse, "import type { TestA } from './TestA'");
        TestUtils.assertFileContains(testArrayResponse, "import type { TestB } from './TestB'");
        TestUtils.assertFileNotContains(testResponse, "import type { string } from './string'");
        TestUtils.assertFileContains(testArrayResponse, "export type TestArrayResponse = Array<TestA> | Array<TestB> | Array<string>");

        Path testDiscriminatorResponse = Paths.get(output + "/models/TestDiscriminatorResponse.ts");
        TestUtils.assertFileExists(testDiscriminatorResponse);
        TestUtils.assertFileContains(testDiscriminatorResponse, "import type { OptionOne } from './OptionOne'");
        TestUtils.assertFileContains(testDiscriminatorResponse, "import type { OptionTwo } from './OptionTwo'");
        TestUtils.assertFileContains(testDiscriminatorResponse, "export type TestDiscriminatorResponse = { discriminatorField: 'optionOne' } & OptionOne | { discriminatorField: 'optionTwo' } & OptionTwo");
    }

    @DataProvider
    public Object[][] nullableOneOfRuntimeCheckModes() {
        return new Object[][] {{false}, {true}};
    }

    @Test(dataProvider = "nullableOneOfRuntimeCheckModes")
    public void testNullablePrimitiveOneOfTypes(boolean withoutRuntimeChecks) throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(TypeScriptFetchClientCodegen.WITHOUT_RUNTIME_CHECKS, withoutRuntimeChecks);
        File output = generate(properties,
                "src/test/resources/3_0/typescript-fetch/oneof-nullable-primitives.yaml");

        for (String model : List.of("InlineNullableValue", "ReferencedNullableValue")) {
            Path file = Paths.get(output + (withoutRuntimeChecks ? "/models/index.ts" : "/models/" + model + ".ts"));
            TestUtils.assertFileContains(file, "export type " + model + " = null | number | string;");
        }

        // Null must match exactly one branch, rather than none or both branches.
        for (String model : List.of("NonNullableValue", "MultipleNullableValue")) {
            Path file = Paths.get(output + (withoutRuntimeChecks ? "/models/index.ts" : "/models/" + model + ".ts"));
            TestUtils.assertFileContains(file, "export type " + model + " = number | string;");
        }

        Path arrayItems = Paths.get(output + (withoutRuntimeChecks
                ? "/models/index.ts" : "/models/NullableArrayItems.ts"));
        TestUtils.assertFileContains(arrayItems, "export type NullableArrayItems = Array<string | null> | number;");

        Path values = Paths.get(output + (withoutRuntimeChecks ? "/models/index.ts" : "/models/Values.ts"));
        TestUtils.assertFileContains(values, "array: Array<InlineNullableValue>;",
                "map: { [key: string]: InlineNullableValue; };");
    }

    /**
     * Issue #21587
     * When using oneOf, the Typescript Fetch generator should import modelled types except for
     * types built-in primitive types, even those marked with additional properties.
     */
    @Test()
    public void testOneOfModelsImportNonPrimitiveTypes() throws IOException {
        File output = generate(
            Collections.emptyMap(),
            "src/test/resources/3_0/typescript-fetch/issue_21587.yaml"
        );

        Path testResponse = Paths.get(output + "/models/OneOfResponse.ts");
        TestUtils.assertFileExists(testResponse);

        // Primitive built-in types should not be included. This list is based off the type mappings
        // and language specific primitive keywords established in the AbstractTypeScriptClientCodegen
        Stream.of(
            "Set",
            "Array",
            "boolean",
            "string",
            "number",
            "object",
            "any",
            "Date",
            "Error"
        ).forEach(primitiveType ->
            TestUtils.assertFileNotContains(
                testResponse,
                String.format(Locale.ROOT, "import type { %s } from './%s'", primitiveType, primitiveType)
            )
        );
        TestUtils.assertFileContains(testResponse, "import type { OptionOne } from './OptionOne'");
        TestUtils.assertFileContains(testResponse, "import type { OptionTwo } from './OptionTwo'");
        TestUtils.assertFileContains(testResponse, "import type { OptionThree } from './OptionThree'");
    }

    @Test(description = "Verify multipart file arrays use FormData with repeated file fields")
    public void testMultipartFileArrayUsesFormData() throws IOException {
        File output = generate(
            Collections.emptyMap(),
            "src/test/resources/3_0/typescript-fetch/multipart-file-array.yaml"
        );

        Path api = Paths.get(output + "/apis/DefaultApi.ts");
        TestUtils.assertFileExists(api);
        TestUtils.assertFileContains(api, "files: Array<Blob>;");
        TestUtils.assertFileContains(api, "metadata?: string | undefined;");
        TestUtils.assertFileContains(api, "if (canConsumeForm) {");
        TestUtils.assertFileContains(api, "formParams = new FormData();");
        TestUtils.assertFileContains(api, "requestParameters['files'].forEach((element) => {");
        TestUtils.assertFileContains(api, "formParams.append('files', element as any);");
        TestUtils.assertFileNotContains(api, "requestParameters['files']!.join(runtime.COLLECTION_FORMATS[\"csv\"])");

        Path apiDocs = Paths.get(output + "/docs/DefaultApi.md");
        TestUtils.assertFileExists(apiDocs);
        TestUtils.assertFileContains(apiDocs, "files: [new Blob(['example file content'], { type: 'application/octet-stream' })],");
        TestUtils.assertFileContains(apiDocs, "metadata: 'metadata_example',");
        TestUtils.assertFileNotContains(apiDocs, "files: /path/to/file.txt");
        TestUtils.assertFileNotContains(apiDocs, "metadata: metadata_example");
    }

    @Test(description = "Verify multipart bodies without file fields use FormData")
    public void testMultipartWithoutFileUsesFormData() throws IOException {
        File output = generate(
            Collections.emptyMap(),
            "src/test/resources/3_0/typescript-fetch/multipart-without-file.yaml"
        );

        Path api = Paths.get(output + "/apis/DefaultApi.ts");
        TestUtils.assertFileExists(api);
        TestUtils.assertFileContains(api, "{ contentType: 'multipart/form-data' },");
        TestUtils.assertFileContains(api, "if (canConsumeForm) {");
        TestUtils.assertFileNotContains(api, "useForm = false;");
    }

    @Test(description = "Verify instanceOf excludes values from not: enum")
    public void testNotEnumExclusionInTypeGuard() throws IOException {
        File output = generate(Collections.emptyMap(), "src/test/resources/3_1/typescript-fetch/oneof-not-enum.yaml");

        TestUtils.assertFileContains(Paths.get(output + "/models/Known.ts"),
                "if (value['kind'] !== 'known') return false;");
        TestUtils.assertFileContains(Paths.get(output + "/models/Other.ts"),
                "if ((value as Record<string, unknown>)[\"kind\"] === \"known\") return false;");
        TestUtils.assertFileContains(Paths.get(output + "/models/TaggedUnion.ts"),
                "if (instanceOfOther(json)) {");
        TestUtils.assertFileContains(Paths.get(output + "/models/MultipleExcluded.ts"),
                "kind?: string | undefined;",
                "if ((value as Record<string, unknown>)[\"kind\"] === \"known\" || (value as Record<string, unknown>)[\"kind\"] === \"a\\\"b\") return false;");
        TestUtils.assertFileNotContains(Paths.get(output + "/models/MultipleExcluded.ts"),
                "if (!('kind' in value)");
        TestUtils.assertFileContains(Paths.get(output + "/models/SanitizedExcluded.ts"),
                "if ((value as Record<string, unknown>)[\"filePath\"] === \"known\" || (value as Record<string, unknown>)[\"file-path\"] === \"known\") return false;");
        TestUtils.assertFileContains(Paths.get(output + "/models/NullableExcluded.ts"),
                "if ((value as Record<string, unknown>)[\"kind\"] === \"known\" || (value as Record<string, unknown>)[\"kind\"] === null) return false;");
        TestUtils.assertFileContains(Paths.get(output + "/models/MixedExcluded.ts"),
                "if ((value as Record<string, unknown>)[\"kind\"] === \"known\") return false;");
        TestUtils.assertFileNotContains(Paths.get(output + "/models/MixedExcluded.ts"),
                "[\"kind\"] === 42",
                "[\"kind\"] === true");
    }

    @Test(description = "Verify instanceOf checks discriminator value for single-value enums")
    public void testInstanceOfChecksDiscriminatorValue() throws IOException {
        File output = generate(Collections.emptyMap(), "src/test/resources/3_0/typescript-fetch/oneOf.yaml");

        // OptionOne should check discriminator value
        Path optionOne = Paths.get(output + "/models/OptionOne.ts");
        TestUtils.assertFileExists(optionOne);
        TestUtils.assertFileContains(optionOne, "value['discriminatorField'] !== 'optionOne'");

        // OptionTwo should check discriminator value
        Path optionTwo = Paths.get(output + "/models/OptionTwo.ts");
        TestUtils.assertFileExists(optionTwo);
        TestUtils.assertFileContains(optionTwo, "value['discriminatorField'] !== 'optionTwo'");

        // TestA should NOT have a value check (foo is a plain string, not a single-value enum)
        Path testA = Paths.get(output + "/models/TestA.ts");
        TestUtils.assertFileExists(testA);
        TestUtils.assertFileNotContains(testA, "value['foo'] !==");

        // SnakeOptionOne: discriminator_field (snake_case baseName) vs discriminatorField (camelCase name)
        // instanceOf should check both casings for field presence and discriminator value
        // (the value is widened to Record<string, any> to avoid TS2590 on wide models)
        Path snakeOptionOne = Paths.get(output + "/models/SnakeOptionOne.ts");
        TestUtils.assertFileExists(snakeOptionOne);
        TestUtils.assertFileContains(snakeOptionOne, "'discriminatorField' in (value as Record<string, any>)");
        TestUtils.assertFileContains(snakeOptionOne, "'discriminator_field' in (value as Record<string, any>)");
        TestUtils.assertFileContains(snakeOptionOne, "(value as Record<string, any>)['discriminatorField'] !== 'snakeOptionOne'");
        TestUtils.assertFileContains(snakeOptionOne, "(value as Record<string, any>)['discriminator_field'] !== 'snakeOptionOne'");
        // Also verify the non-enum required field checks both casings
        TestUtils.assertFileContains(snakeOptionOne, "'someProperty' in (value as Record<string, any>)");
        TestUtils.assertFileContains(snakeOptionOne, "'some_property' in (value as Record<string, any>)");

        // DashedOptionOne: discriminator-field (dashed baseName) vs discriminatorField (camelCase name)
        Path dashedOptionOne = Paths.get(output + "/models/DashedOptionOne.ts");
        TestUtils.assertFileExists(dashedOptionOne);
        TestUtils.assertFileContains(dashedOptionOne, "'discriminatorField' in (value as Record<string, any>)");
        TestUtils.assertFileContains(dashedOptionOne, "'discriminator-field' in (value as Record<string, any>)");
        TestUtils.assertFileContains(dashedOptionOne, "(value as Record<string, any>)['discriminatorField'] !== 'dashedOptionOne'");
        TestUtils.assertFileContains(dashedOptionOne, "(value as Record<string, any>)['discriminator-field'] !== 'dashedOptionOne'");
        TestUtils.assertFileContains(dashedOptionOne, "'someProperty' in (value as Record<string, any>)");
        TestUtils.assertFileContains(dashedOptionOne, "'some-property' in (value as Record<string, any>)");

        // Numeric singleton enum: value check must NOT quote the literal
        Path numericModel = Paths.get(output + "/models/NumericSingletonEnumModel.ts");
        TestUtils.assertFileExists(numericModel);
        TestUtils.assertFileContains(numericModel, "value['kind'] !== 42");
        TestUtils.assertFileNotContains(numericModel, "value['kind'] !== '42'");

        // ToJSONTyped of discriminated oneOf must emit the wire-format discriminator key
        // (propertyBaseName), not the camelCase TS property name
        Path dashedDiscriminatorResponse = Paths.get(output + "/models/TestDashedDiscriminatorResponse.ts");
        TestUtils.assertFileExists(dashedDiscriminatorResponse);
        TestUtils.assertFileContains(dashedDiscriminatorResponse, "{ 'discriminator-field': 'dashedOptionOne' }");
        TestUtils.assertFileContains(dashedDiscriminatorResponse, "{ 'discriminator-field': 'dashedOptionTwo' }");

        Path snakeDiscriminatorResponse = Paths.get(output + "/models/TestSnakeCaseDiscriminatorResponse.ts");
        TestUtils.assertFileExists(snakeDiscriminatorResponse);
        TestUtils.assertFileContains(snakeDiscriminatorResponse, "{ 'discriminator_field': 'snakeOptionOne' }");
        TestUtils.assertFileContains(snakeDiscriminatorResponse, "{ 'discriminator_field': 'snakeOptionTwo' }");
    }

    @Test(description = "Verify validationAttributes works with withoutRuntimeChecks=true")
    public void testValidationAttributesWithWithoutRuntimeChecks() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(TypeScriptFetchClientCodegen.VALIDATION_ATTRIBUTES, true);
        properties.put(TypeScriptFetchClientCodegen.WITHOUT_RUNTIME_CHECKS, true);

        File output = generate(properties, "src/test/resources/3_0/typescript-fetch/validation-attributes.yaml");

        Path modelsIndex = Paths.get(output + "/models/index.ts");
        TestUtils.assertFileExists(modelsIndex);
        TestUtils.assertFileContains(modelsIndex, "PetPropertyValidationAttributesMap");
        TestUtils.assertFileContains(modelsIndex, "[property: string]:");
    }

    @Test(description = "Verify pattern is not HTML-escaped in validationAttributes")
    public void testValidationAttributesPatternIsNotHtmlEscaped() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(TypeScriptFetchClientCodegen.VALIDATION_ATTRIBUTES, true);
        properties.put(TypeScriptFetchClientCodegen.WITHOUT_RUNTIME_CHECKS, true);

        File output = generate(properties, "src/test/resources/3_0/typescript-fetch/validation-attributes.yaml");

        Path modelsIndex = Paths.get(output + "/models/index.ts");
        TestUtils.assertFileNotContains(modelsIndex, "pattern: '/^[a-z&amp;]+$/'");
        TestUtils.assertFileContains(modelsIndex, "pattern: '/^[a-z&]+$/'");
    }

    @Test(description = "Verify withRequestOptsInInterface=true (default) includes RequestOpts in interface")
    public void testRequestOptsInInterfaceByDefault() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(TypeScriptFetchClientCodegen.WITH_INTERFACES, true);

        File output = generate(properties);

        Path apiFile = Paths.get(output + "/apis/PetControllerApi.ts");
        TestUtils.assertFileExists(apiFile);

        // Read file content and split into interface and class sections
        String content = new String(Files.readAllBytes(apiFile), StandardCharsets.UTF_8);
        int interfaceStart = content.indexOf("export interface PetControllerApiInterface");
        int classStart = content.indexOf("export class PetControllerApi");
        String interfaceSection = content.substring(interfaceStart, classStart);

        // Interface should contain RequestOpts methods
        assertThat(interfaceSection).contains("addPetRequestOpts(");

        // Class should also contain RequestOpts methods
        String classSection = content.substring(classStart);
        assertThat(classSection).contains("async addPetRequestOpts(");
    }

    @Test(description = "Verify withRequestOptsInInterface=false excludes RequestOpts from interface but keeps them on class")
    public void testRequestOptsNotInInterfaceWhenDisabled() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(TypeScriptFetchClientCodegen.WITH_INTERFACES, true);
        properties.put(TypeScriptFetchClientCodegen.WITH_REQUEST_OPTS_IN_INTERFACE, false);

        File output = generate(properties);

        Path apiFile = Paths.get(output + "/apis/PetControllerApi.ts");
        TestUtils.assertFileExists(apiFile);

        // Read file content and split into interface and class sections
        String content = new String(Files.readAllBytes(apiFile), StandardCharsets.UTF_8);
        int interfaceStart = content.indexOf("export interface PetControllerApiInterface");
        int classStart = content.indexOf("export class PetControllerApi");
        String interfaceSection = content.substring(interfaceStart, classStart);

        // Interface should NOT contain RequestOpts methods
        assertThat(interfaceSection).doesNotContain("RequestOpts");

        // Class should still contain RequestOpts methods
        String classSection = content.substring(classStart);
        assertThat(classSection).contains("async addPetRequestOpts(");
    }

    /**
     * When a oneOf variant uses allOf to reference another oneOf (nested discriminated unions),
     * the child model must be generated as a type alias with intersection rather than an
     * interface with extends, because TypeScript does not allow interfaces to extend union types.
     */
    @Test(description = "Verify nested oneOf generates type alias instead of interface extends")
    public void testNestedOneOfGeneratesTypeAliasForOneOfParent() throws IOException {
        File output = generate(
            Collections.emptyMap(),
            "src/test/resources/3_0/typescript-fetch/nested-oneOf.yaml"
        );

        // OuterComposed's parent is Inner (a oneOf union type), so it must use
        // "type OuterComposed = Inner & { ... }" instead of "interface OuterComposed extends Inner"
        Path outerComposed = Paths.get(output + "/models/OuterComposed.ts");
        TestUtils.assertFileExists(outerComposed);
        TestUtils.assertFileContains(outerComposed, "export type OuterComposed = Inner & {");
        TestUtils.assertFileNotContains(outerComposed, "export interface OuterComposed extends Inner");

        // Inner should still be a proper oneOf union type with discriminator dispatch
        Path inner = Paths.get(output + "/models/Inner.ts");
        TestUtils.assertFileExists(inner);
        TestUtils.assertFileContains(inner, "export type Inner = { innerDiscriminator: 'a' } & InnerA | { innerDiscriminator: 'b' } & InnerB");
        TestUtils.assertFileContains(inner, "switch (json['innerDiscriminator'])");

        // Outer should dispatch on outerDiscriminator, including the composed variant
        Path outer = Paths.get(output + "/models/Outer.ts");
        TestUtils.assertFileExists(outer);
        TestUtils.assertFileContains(outer, "switch (json['outerDiscriminator'])");
        TestUtils.assertFileContains(outer, "case 'composed':");

        // Regular models (not extending a oneOf parent) should still use interface
        Path outerPlain = Paths.get(output + "/models/OuterPlain.ts");
        TestUtils.assertFileExists(outerPlain);
        TestUtils.assertFileContains(outerPlain, "export interface OuterPlain {");
    }

    @Test(description = "instanceOf guard must not emit scalar enum comparison for array-typed enum properties")
    public void testInstanceOfArrayEnumNoScalarComparison() throws Exception {
        File output = generate(
            Collections.emptyMap(),
            "src/test/resources/3_0/typescript-fetch/array_of_single_value_enum.json"
        );

        Path modelPath = Paths.get(output + "/models/TestSchema.ts");
        // Must NOT emit a scalar !== comparison for an array-typed enum property
        TestUtils.assertFileNotContains(modelPath, "value['types'] !== 'boatbooker_activities'");
        TestUtils.assertFileNotContains(modelPath, "value['types'] !== boatbooker_activities");
        // Must still check for presence of the field
        TestUtils.assertFileContains(modelPath, "'types' in value");
    }

    @Test(description = "Optional nullable fields should deserialize to null, not undefined (fix #5670)")
    public void testOptionalNullableFieldDeserializesToNull() throws Exception {
        File output = generate(
            Collections.emptyMap(),
            "src/test/resources/3_0/typescript-fetch/nullable_property.json"
        );

        Path modelPath = Paths.get(output + "/models/TestSchema.ts");
        // Optional nullable field: when API returns null, FromJSON should produce null not undefined
        TestUtils.assertFileContains(modelPath, "json['nullable_property'] === undefined ? undefined : json['nullable_property'] === null ? null :");
        // Required non-nullable field: still uses undefined path
        TestUtils.assertFileNotContains(modelPath, "json['required_property'] === undefined ? undefined : json['required_property'] === null ? null :");
    }

    @Test(description = "Required nullable bodies should reject undefined but accept null (fix #23493)")
    public void testRequiredNullableBodyRejectsOnlyUndefined() throws Exception {
        File output = generate(
            Collections.emptyMap(),
            "src/test/resources/3_0/typescript-fetch/issue_23493.yaml"
        );

        Path apiPath = Paths.get(output + "/apis/DefaultApi.ts");
        TestUtils.assertFileContains(apiPath,
                "if (requestParameters['body'] === undefined)",
                "Required parameter \"body\" was undefined when calling nullableBody().",
                "body: boolean | null;",
                "body: requestParameters['body'] as any");
        TestUtils.assertFileContains(apiPath,
                "if (requestParameters['body'] == null)",
                "Required parameter \"body\" was null or undefined when calling nonNullableBody().");
        TestUtils.assertFileContains(apiPath,
                "if (requestParameters['requiredNullableQuery'] == null)",
                "Required parameter \"requiredNullableQuery\" was null or undefined when calling nullableBody().");
    }

    @Test(description = "Verify Omit uses the camelCase property name instead of the baseName for readOnly fields")
    public void testIssue23380_OmitUsesCorrectPropertyName() throws Exception {
        File output = generate(
            Collections.emptyMap(),
            "src/test/resources/3_0/typescript-fetch/issue_23380.yaml"
        );

        Path modelPath = Paths.get(output + "/models/Mission.ts");
        TestUtils.assertFileExists(modelPath);
        // Ensure Omit uses camelCase names like 'singleCar' and 'taskName' instead of snake_case 'single_car' and 'TaskName'
        TestUtils.assertFileContains(modelPath, "export function MissionToJSONTyped(value?: Omit<Mission, 'id'|'taskName'|'singleCar'> | null, ignoreDiscriminator: boolean = false): any {");
    }

    @Test(description = "Verify Omit uses the camelCase property name instead of the baseName for readOnly fields in API requests")
    public void testIssue19572_OmitUsesCorrectPropertyNameInApi() throws Exception {
        File output = generate(
                Collections.emptyMap(),
                "src/test/resources/3_0/typescript-fetch/issue_19572.yaml"
        );

        // The request omits required readOnly fields using their TypeScript property names.
        String requestType = "Omit<FinancingOption, 'id'|'createdAt'|'updatedAt'|'foo'|'bar'>";
        TestUtils.assertFileContains(output.toPath().resolve("apis/DefaultApi.ts"),
                "export interface FinancingOptionCreateRequest {",
                "financingOption?: " + requestType + " | undefined;",
                "FinancingOptionToJSON(requestParameters['financingOption'])");
        TestUtils.assertFileContains(output.toPath().resolve("models/FinancingOption.ts"),
                "readonly createdAt: Date;",
                "export function FinancingOptionToJSON(value?: " + requestType + " | null): any {",
                "export function FinancingOptionToJSONTyped(value?: " + requestType + " | null, ignoreDiscriminator: boolean = false): any {");
    }

    @Test(description = "Verify required date and date-time properties are null-guarded on serialization and deserialization")
    public void testRequiredDatesAreNullGuarded() throws Exception {
        File output = generate(
                Collections.emptyMap(),
                "src/test/resources/3_0/typescript-fetch/required-date.yaml"
        );

        Path modelPath = Paths.get(output + "/models/Event.ts");
        TestUtils.assertFileExists(modelPath);

        TestUtils.assertFileContains(modelPath,
                "'requiredDate': (json['requiredDate'] == null ? json['requiredDate'] : parseDate(json['requiredDate'])),");
        TestUtils.assertFileContains(modelPath,
                "'requiredDateTime': (json['requiredDateTime'] == null ? json['requiredDateTime'] : parseDateTime(json['requiredDateTime'])),");
        TestUtils.assertFileContains(modelPath,
                "'requiredNullableDate': (json['requiredNullableDate'] == null ? null : parseDate(json['requiredNullableDate'])),");
        TestUtils.assertFileContains(modelPath,
                "'requiredNullableDateTime': (json['requiredNullableDateTime'] == null ? null : parseDateTime(json['requiredNullableDateTime'])),");
        TestUtils.assertFileContains(modelPath,
                "'optionalDate': json['optionalDate'] == null ? undefined : (parseDate(json['optionalDate'])),");
        TestUtils.assertFileContains(modelPath,
                "'optionalDateTime': json['optionalDateTime'] == null ? undefined : (parseDateTime(json['optionalDateTime'])),");

        TestUtils.assertFileContains(modelPath,
                "'requiredDate': value['requiredDate'] == null ? value['requiredDate'] : serializeDate(value['requiredDate']),");
        TestUtils.assertFileContains(modelPath,
                "'requiredDateTime': value['requiredDateTime'] == null ? value['requiredDateTime'] : serializeDateTime(value['requiredDateTime']),");
        TestUtils.assertFileContains(modelPath,
                "'requiredNullableDate': value['requiredNullableDate'] == null ? value['requiredNullableDate'] : serializeDate(value['requiredNullableDate']),");
        TestUtils.assertFileContains(modelPath,
                "'optionalDateTime': value['optionalDateTime'] == null ? value['optionalDateTime'] : serializeDateTime(value['optionalDateTime']),");
    }

    @Test(description = "Verify required Temporal date and date-time properties are null-guarded on serialization and deserialization")
    public void testRequiredTemporalInstancesAreNullGuarded() throws Exception {
        Map<String, Object> properties = new HashMap<>();
        properties.put("dateLibrary", "temporal");
        File output = generate(
                properties,
                "src/test/resources/3_0/typescript-fetch/required-date.yaml"
        );

        Path modelPath = Paths.get(output + "/models/Event.ts");
        TestUtils.assertFileExists(modelPath);

        TestUtils.assertFileContains(modelPath,
                "'requiredDate': (json['requiredDate'] == null ? json['requiredDate'] : parseDate(json['requiredDate'])),");
        TestUtils.assertFileContains(modelPath,
                "'requiredDateTime': (json['requiredDateTime'] == null ? json['requiredDateTime'] : parseDateTime(json['requiredDateTime'])),");
        TestUtils.assertFileContains(modelPath,
                "'requiredNullableDate': (json['requiredNullableDate'] == null ? null : parseDate(json['requiredNullableDate'])),");
        TestUtils.assertFileContains(modelPath,
                "'requiredNullableDateTime': (json['requiredNullableDateTime'] == null ? null : parseDateTime(json['requiredNullableDateTime'])),");
        TestUtils.assertFileContains(modelPath,
                "'optionalDate': json['optionalDate'] == null ? undefined : (parseDate(json['optionalDate'])),");
        TestUtils.assertFileContains(modelPath,
                "'optionalDateTime': json['optionalDateTime'] == null ? undefined : (parseDateTime(json['optionalDateTime'])),");

        TestUtils.assertFileContains(modelPath,
                "'requiredDate': value['requiredDate'] == null ? value['requiredDate'] : serializeDate(value['requiredDate']),");
        TestUtils.assertFileContains(modelPath,
                "'requiredDateTime': value['requiredDateTime'] == null ? value['requiredDateTime'] : serializeDateTime(value['requiredDateTime']),");
        TestUtils.assertFileContains(modelPath,
                "'requiredNullableDate': value['requiredNullableDate'] == null ? value['requiredNullableDate'] : serializeDate(value['requiredNullableDate']),");
        TestUtils.assertFileContains(modelPath,
                "'optionalDateTime': value['optionalDateTime'] == null ? value['optionalDateTime'] : serializeDateTime(value['optionalDateTime']),");
    }

    private static File generate(
        Map<String, Object> properties
    ) throws IOException {
        return generate(
            properties,
            "src/test/resources/3_0/typescript-fetch/example-for-file-naming-option.yaml"
        );
    }

    @Test(description = "Verify dateLibrary=date (the default) maps date and date-time to Date and converts them through the runtime helpers")
    public void testDateLibraryDateIsTheDefault() throws IOException {
        File output = generate(new HashMap<>(), DATE_HANDLING_SPEC);

        Path event = Paths.get(output + "/models/Event.ts");
        TestUtils.assertFileContains(event, "startsOn: Date;");
        TestUtils.assertFileContains(event, "createdAt?: Date | undefined;");
        TestUtils.assertFileContains(event, "'startsOn': (json['startsOn'] == null ? json['startsOn'] : parseDate(json['startsOn']))");
        TestUtils.assertFileContains(event, "'createdAt': json['createdAt'] == null ? undefined : (parseDateTime(json['createdAt']))");
        TestUtils.assertFileContains(event, "'startsOn': value['startsOn'] == null ? value['startsOn'] : serializeDate(value['startsOn'])");

        Path runtime = Paths.get(output + "/runtime.ts");
        TestUtils.assertFileContains(runtime, "export function parseDate(");
        TestUtils.assertFileContains(runtime, "export function parseDateTime(");

        // A model without a date must not import the helpers it cannot use.
        Path venue = Paths.get(output + "/models/Venue.ts");
        TestUtils.assertFileContains(venue, "import { mapValues } from '../runtime';");
    }

    @Test(description = "Verify dateLibrary=temporal maps date and date-time to PlainDate and Instant and converts them through the runtime helpers")
    public void testDateLibraryTemporal() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put("dateLibrary", "temporal");
        File output = generate(properties, DATE_HANDLING_SPEC);

        Path event = Paths.get(output + "/models/Event.ts");
        TestUtils.assertFileContains(event, "startsOn: Temporal.PlainDate;");
        TestUtils.assertFileContains(event, "createdAt?: Temporal.Instant | undefined;");
        TestUtils.assertFileContains(event, "'startsOn': (json['startsOn'] == null ? json['startsOn'] : parseDate(json['startsOn']))");
        TestUtils.assertFileContains(event, "'createdAt': json['createdAt'] == null ? undefined : (parseDateTime(json['createdAt']))");
        TestUtils.assertFileContains(event, "'startsOn': value['startsOn'] == null ? value['startsOn'] : serializeDate(value['startsOn'])");

        Path runtime = Paths.get(output + "/runtime.ts");
        TestUtils.assertFileContains(runtime, "export function parseDate(value: Temporal.PlainDate");
        TestUtils.assertFileContains(runtime, "export function parseDateTime(value: Temporal.Instant");

        // A model without a date must not import the helpers it cannot use.
        Path venue = Paths.get(output + "/models/Venue.ts");
        TestUtils.assertFileContains(venue, "import { mapValues } from '../runtime';");
    }

    @Test(description = "Verify dateLibrary=string leaves date values untouched as strings")
    public void testDateLibraryString() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(TypeScriptFetchClientCodegen.DATE_LIBRARY, TypeScriptFetchClientCodegen.DATE_LIBRARY_STRING);

        File output = generate(properties, DATE_HANDLING_SPEC);

        Path event = Paths.get(output + "/models/Event.ts");
        TestUtils.assertFileContains(event, "startsOn: string;");
        TestUtils.assertFileContains(event, "createdAt?: string | undefined;");
        TestUtils.assertFileContains(event, "'startsOn': json['startsOn'],");
        TestUtils.assertFileNotContains(event, "parseDate");
        TestUtils.assertFileNotContains(event, "serializeDate");

        // Only the helper querystring needs is emitted.
        Path runtime = Paths.get(output + "/runtime.ts");
        TestUtils.assertFileNotContains(runtime, "export function parseDate(");
        TestUtils.assertFileNotContains(runtime, "export function parseDateTime(");
        TestUtils.assertFileNotContains(runtime, "export function serializeDate(");
        TestUtils.assertFileContains(runtime, "export function serializeDateTime(");
    }

    @Test(description = "Verify date responses, and containers of dates, are converted to the type the method returns")
    public void testDateResponsesAreConverted() throws IOException {
        for (String library : Arrays.asList("date", "temporal")) {
            Map<String, Object> properties = new HashMap<>();
            properties.put(TypeScriptFetchClientCodegen.DATE_LIBRARY, library);
            Path api = generate(properties, DATE_HANDLING_SPEC).toPath().resolve("apis/DefaultApi.ts");

            String date = "date".equals(library) ? "Date" : "Temporal.PlainDate";
            String dateTime = "date".equals(library) ? "Date" : "Temporal.Instant";
            TestUtils.assertFileContains(api,
                    "new runtime.JSONApiResponse<" + date + ">(response, (jsonValue) => jsonValue == null ? jsonValue : runtime.parseDate(jsonValue));",
                    "new runtime.JSONApiResponse<" + dateTime + ">(response, (jsonValue) => jsonValue == null ? jsonValue : runtime.parseDateTime(jsonValue));",
                    "new runtime.JSONApiResponse<any>(response, (jsonValue) => jsonValue == null ? jsonValue : "
                            + "jsonValue.map((jsonValue: any) => jsonValue == null ? jsonValue : runtime.parseDate(jsonValue)));",
                    "new runtime.JSONApiResponse(response, (jsonValue) => jsonValue == null ? jsonValue : "
                            + "new Set(jsonValue.map((jsonValue: any) => jsonValue == null ? jsonValue : runtime.parseDate(jsonValue))));",
                    "new runtime.JSONApiResponse<any>(response, (jsonValue) => jsonValue == null ? jsonValue : "
                            + "runtime.mapValues(jsonValue, (jsonValue: any) => jsonValue == null ? jsonValue : "
                            + "new Set(jsonValue.map((jsonValue: any) => jsonValue == null ? jsonValue : runtime.parseDateTime(jsonValue)))));");
        }
    }

    @Test(description = "Verify date responses are converted per content-type when the operation is split")
    public void testDateResponseVariantsAreConverted() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();
        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec(DATE_HANDLING_SPEC)
                .addGlobalProperty(CodegenConstants.SPLIT_OPERATIONS_BY_CONTENT_TYPE, "true")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        TestUtils.assertFileContains(output.toPath().resolve("apis/DefaultApi.ts"),
                "return new runtime.JSONApiResponse<any>(response, (jsonValue) => jsonValue == null ? jsonValue : "
                        + "jsonValue.map((jsonValue: any) => jsonValue == null ? jsonValue : runtime.parseDate(jsonValue))) as any;",
                "return new runtime.JSONApiResponse<string>(response) as any;");
    }

    @Test(description = "Verify date responses are returned as they are when dates are mapped to strings")
    public void testDateResponsesAreNotConvertedToStrings() throws IOException {
        for (String option : Arrays.asList(TypeScriptFetchClientCodegen.DATE_LIBRARY, TypeScriptFetchClientCodegen.WITHOUT_RUNTIME_CHECKS)) {
            Map<String, Object> properties = new HashMap<>();
            properties.put(option, TypeScriptFetchClientCodegen.DATE_LIBRARY.equals(option) ? "string" : "true");
            Path api = generate(properties, DATE_HANDLING_SPEC).toPath().resolve("apis/DefaultApi.ts");

            TestUtils.assertFileContains(api, "new runtime.JSONApiResponse<string>(response);", "new runtime.JSONApiResponse<any>(response);");
            TestUtils.assertFileNotContains(api, "parseDate");
        }
    }

    @Test(description = "Verify oneOf date and date-time branches use their mapped runtime type, for scalars and arrays")
    public void testOneOfDateStrings() throws IOException {
        for (String library : Arrays.asList("string", "date", "temporal")) {
            Map<String, Object> properties = new HashMap<>();
            properties.put(TypeScriptFetchClientCodegen.DATE_LIBRARY, library);
            File output = generate(properties, "src/test/resources/3_0/typescript-fetch/oneof-date-strings.yaml");

            for (String model : Arrays.asList("DateChoice", "DateTimeChoice", "DateArrayChoice", "DateTimeArrayChoice")) {
                Path path = output.toPath().resolve("models/" + model + ".ts");
                boolean array = model.contains("Array");
                boolean dateTime = model.startsWith("DateTime");
                if ("string".equals(library)) {
                    TestUtils.assertFileContains(path,
                            array ? "json.every(item => typeof item === 'string')" : "typeof json === 'string'",
                            array ? "value.every(item => typeof item === 'string')" : "typeof value === 'string'",
                            "return json;", "return value;");
                    TestUtils.assertFileNotContains(path, "parseDate", "serializeDate", "instanceof Date", "Temporal.");
                } else {
                    String runtimeType = "date".equals(library) ? "Date"
                            : dateTime ? "Temporal.Instant" : "Temporal.PlainDate";
                    TestUtils.assertFileContains(path,
                            (array ? "item" : "value") + " instanceof " + runtimeType,
                            dateTime ? "parseDateTime(" : "parseDate(",
                            dateTime ? "serializeDateTime(" : "serializeDate(");
                    TestUtils.assertFileNotContains(path, "typeof value === 'string'", "typeof item === 'string'");
                }
            }
        }
    }

    @Test(description = "Primitive oneOf and anyOf checks retain their schema order")
    public void testPrimitiveUnionCheckOrder() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(TypeScriptFetchClientCodegen.DATE_LIBRARY, TypeScriptFetchClientCodegen.DATE_LIBRARY_DATE);
        properties.put(TypeScriptFetchClientCodegen.GENERATE_ANY_OF_AS_UNION, true);
        File output = generate(properties, "src/test/resources/3_0/typescript-fetch/oneof-date-strings.yaml");

        for (String model : Arrays.asList("DateArrayChoice", "NumberFirstArrayChoice",
                "DateFirstAnyOfArray", "NumberFirstAnyOfArray")) {
            String content = Files.readString(output.toPath().resolve("models/" + model + ".ts"));
            boolean dateFirst = model.startsWith("Date");
            String dateCheck = "json.every(item => !(isNaN(parseDate(item).getTime())))";
            String numberCheck = "json.every(item => typeof item === 'number')";
            String dateToJsonCheck = "value.every(item => item instanceof Date)";
            String numberToJsonCheck = "value.every(item => typeof item === 'number')";
            assertThat(content).contains(dateCheck, numberCheck, dateToJsonCheck, numberToJsonCheck);
            assertThat(content.indexOf(dateCheck) < content.indexOf(numberCheck)).isEqualTo(dateFirst);
            assertThat(content.indexOf(dateToJsonCheck) < content.indexOf(numberToJsonCheck)).isEqualTo(dateFirst);
        }
    }

    @Test(description = "Verify withoutRuntimeChecks forces dateLibrary=string, since there is no model code left to convert with")
    public void testDateLibraryDateFallsBackToStringWithoutRuntimeChecks() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(TypeScriptFetchClientCodegen.WITHOUT_RUNTIME_CHECKS, true);
        properties.put(TypeScriptFetchClientCodegen.DATE_LIBRARY, TypeScriptFetchClientCodegen.DATE_LIBRARY_DATE);

        File output = generate(properties, DATE_HANDLING_SPEC);

        Path modelsIndex = Paths.get(output + "/models/index.ts");
        TestUtils.assertFileContains(modelsIndex, "startsOn: string;");
        TestUtils.assertFileNotContains(modelsIndex, "startsOn: Date;");
    }

    @Test(description = "Verify format: date is serialized as a calendar date in every parameter location, not as a date-time")
    public void testDateFormatIsSerializedAsACalendarDate() throws IOException {
        File output = generate(new HashMap<>(), DATE_HANDLING_SPEC);

        Path api = Paths.get(output + "/apis/DefaultApi.ts");
        TestUtils.assertFileContains(api, "urlPath.replace('{onDate}', encodeURIComponent(runtime.serializeDate(requestParameters['onDate'])))");
        TestUtils.assertFileContains(api, "queryParameters['from'] = runtime.serializeDate(requestParameters['from'] as any)");
        TestUtils.assertFileContains(api, "formParams.append('startsOn', runtime.serializeDate(requestParameters['startsOn'] as any))");
        // date-time keeps the full timestamp.
        TestUtils.assertFileContains(api, "queryParameters['updatedSince'] = runtime.serializeDateTime(requestParameters['updatedSince'] as any)");
        TestUtils.assertFileContains(api, "formParams.append('createdAt', runtime.serializeDateTime(requestParameters['createdAt'] as any))");
    }

    @Test(description = "Verify a form style, exploded map query parameter goes on the wire one entry per parameter")
    public void testExplodedObjectQueryParameter() throws IOException {
        File output = generate(new HashMap<>(), "src/test/resources/3_0/exploded-object-query-param.yaml");
        Path api = Paths.get(output + "/apis/DefaultApi.ts");

        // form style with explode - the default - puts every entry on the wire under its own
        // property name. A free-form object is isMap but not isContainer, so it used to fall
        // through to a whole-object assignment and end up bracketed by the runtime.
        TestUtils.assertFileContains(api,
                "for (let key of Object.keys(requestParameters['filter'])) {",
                "const value = (requestParameters['filter'] as any)[key];");
        TestUtils.assertFileNotContains(api, "queryParameters['filter'] = requestParameters['filter'];");

        // a declared map behaves the same way
        TestUtils.assertFileContains(api,
                "for (let key of Object.keys(requestParameters['typedFilter'])) {",
                "const value = (requestParameters['typedFilter'] as any)[key];");

        // pins the emitted loop: a null or undefined entry is skipped, and the entry is defined rather than assigned so a key named __proto__ survives
        TestUtils.assertFileContains(api, "if (value != null) { Object.defineProperty(queryParameters, key, { value, enumerable: true, writable: true, configurable: true }); }");

        // deepObject nests under the parameter name, which the runtime does for a whole object
        TestUtils.assertFileContains(api, "queryParameters['deepFilter'] = requestParameters['deepFilter'];");
        TestUtils.assertFileNotContains(api, "Object.keys(requestParameters['deepFilter'])");

        // without explode the object stays a single parameter
        TestUtils.assertFileContains(api, "queryParameters['flatFilter'] = requestParameters['flatFilter'];");
        TestUtils.assertFileNotContains(api, "Object.keys(requestParameters['flatFilter'])");
    }

    private static final String ANY_OF_SPEC = "src/test/resources/3_0/typescript-fetch/anyOf.yaml";

    @Test(description = "Verify anyOf stays one interface merging all members' properties by default")
    public void testAnyOfIsMergedInterfaceByDefault() throws IOException {
        File output = generate(new HashMap<>(), ANY_OF_SPEC);

        Path petData = Paths.get(output + "/models/PetData.ts");
        TestUtils.assertFileContains(petData, "export interface PetData {");
        TestUtils.assertFileContains(petData, "meowCount: number;");
        TestUtils.assertFileContains(petData, "barkCount: number;");
        TestUtils.assertFileNotContains(petData, "export type PetData =");
    }

    @DataProvider
    public Object[][] anyOfUnionRuntimeCheckModes() {
        return new Object[][] {{false}, {true}};
    }

    @Test(dataProvider = "anyOfUnionRuntimeCheckModes", description = "Verify generateAnyOfAsUnion generates anyOf schemas as union types")
    public void testGenerateAnyOfAsUnion(boolean withoutRuntimeChecks) throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(TypeScriptFetchClientCodegen.GENERATE_ANY_OF_AS_UNION, true);
        properties.put(TypeScriptFetchClientCodegen.WITHOUT_RUNTIME_CHECKS, withoutRuntimeChecks);
        File output = generate(properties, ANY_OF_SPEC);

        // without runtime checks all types are declared in models/index.ts
        Function<String, Path> modelFile = name ->
                withoutRuntimeChecks ? Paths.get(output + "/models/index.ts") : Paths.get(output + "/models/" + name + ".ts");

        // top-level anyOf of refs, and the anyOf hoisted from an inline property
        TestUtils.assertFileContains(modelFile.apply("PetData"), "export type PetData = Cat | Dog;");
        TestUtils.assertFileContains(modelFile.apply("CreatePetData"), "export type CreatePetData = Cat | Dog;");
        // inline anyOf of primitives on a property (#19155)
        TestUtils.assertFileContains(modelFile.apply("CreatePetContent"), "export type CreatePetContent = number | string;");
        // model, array and primitive members
        TestUtils.assertFileContains(modelFile.apply("MixedPet"), "export type MixedPet = Array<Dog> | Cat | string;");
        // null is valid when at least one branch is nullable (for oneOf: exactly one)
        TestUtils.assertFileContains(modelFile.apply("NullableValue"), "export type NullableValue = null | number | string;");
        TestUtils.assertFileContains(modelFile.apply("MultipleNullableValue"), "export type MultipleNullableValue = null | number | string;");
        // open enum: TypeScript reduces `Color | string` to `string`, so editors lose the enum values.
        // Pins the current output until the enum members are kept (e.g. `Color | (string & {})`).
        TestUtils.assertFileContains(modelFile.apply("ColorOrString"), "export type ColorOrString = Color | string;");

        if (!withoutRuntimeChecks) {
            Path petData = Paths.get(output + "/models/PetData.ts");
            TestUtils.assertFileNotContains(petData, "export interface PetData");
            TestUtils.assertFileContains(petData, "import type { Cat } from './Cat';");
            TestUtils.assertFileContains(petData, "if (instanceOfCat(json)) {");
            // a value matching several members keeps the fields of all of them
            TestUtils.assertFileContains(petData, "anyOfResult = { ...anyOfResult, ...CatFromJSONTyped(json, true) };");
            TestUtils.assertFileContains(petData, "anyOfResult = { ...anyOfResult, ...DogFromJSONTyped(json, true) };");
            TestUtils.assertFileContains(petData, "anyOfResult = { ...anyOfResult, ...CatToJSON(value as Cat) };");
            TestUtils.assertFileContains(petData, "anyOfResult = { ...anyOfResult, ...DogToJSON(value as Dog) };");
            TestUtils.assertFileNotContains(petData, "return CatToJSON(value as Cat);");
            TestUtils.assertFileContains(Paths.get(output + "/models/CreatePetContent.ts"), "if (typeof json === 'number') {");
        }
    }

    @DataProvider
    public Object[][] anyOfAsUnionOptionValues() {
        return new Object[][] {{false}, {true}};
    }

    @Test(dataProvider = "anyOfAsUnionOptionValues", description = "Verify oneOf still returns the first matching member, also when generateAnyOfAsUnion is on")
    public void testOneOfKeepsFirstMatchWithAnyOfUnionOption(boolean anyOfAsUnion) throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(TypeScriptFetchClientCodegen.GENERATE_ANY_OF_AS_UNION, anyOfAsUnion);
        File output = generate(properties, "src/test/resources/3_0/typescript-fetch/oneOf.yaml");

        Path testResponse = Paths.get(output + "/models/TestResponse.ts");
        TestUtils.assertFileContains(testResponse, "return TestAFromJSONTyped(json, true);");
        TestUtils.assertFileNotContains(testResponse, "anyOfResult");

        // the model checks only run for objects, so the declared primitive check is reachable
        TestUtils.assertFileContains(testResponse, "if (typeof json === 'object') {");
        TestUtils.assertFileContains(testResponse, "if (typeof json === 'string') {");
        TestUtils.assertFileContains(testResponse, "if (typeof value === 'object') {");
        TestUtils.assertFileContains(testResponse, "if (typeof value === 'string') {");

        // null items must not reach the instanceOf checks of array members
        Path testArrayResponse = Paths.get(output + "/models/TestArrayResponse.ts");
        TestUtils.assertFileContains(testArrayResponse, "json.every(item => item !== null && typeof item === 'object')");
        TestUtils.assertFileContains(testArrayResponse, "value.every(item => item !== null && typeof item === 'object')");
        TestUtils.assertFileNotContains(testArrayResponse, "every(item => typeof item === 'object')");
    }

    @Test(dataProvider = "anyOfUnionRuntimeCheckModes", description = "Verify an anyOf declaring its own properties stays an interface with generateAnyOfAsUnion")
    public void testAnyOfWithOwnPropertiesStaysInterface(boolean withoutRuntimeChecks) throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(TypeScriptFetchClientCodegen.GENERATE_ANY_OF_AS_UNION, true);
        properties.put(TypeScriptFetchClientCodegen.WITHOUT_RUNTIME_CHECKS, withoutRuntimeChecks);
        File output = generate(properties, ANY_OF_SPEC);

        Path model = withoutRuntimeChecks ? Paths.get(output + "/models/index.ts") : Paths.get(output + "/models/AnyOfWithProperties.ts");
        TestUtils.assertFileContains(model, "export interface AnyOfWithProperties {");
        TestUtils.assertFileContains(model, "label: string;");
        TestUtils.assertFileNotContains(model, "export type AnyOfWithProperties =");

        // the same holds for an anyOf combined with allOf or oneOf, or declaring required or additionalProperties
        for (String name : List.of("AnyOfWithAllOf", "AnyOfWithOneOf", "AnyOfWithRequired", "AnyOfWithAdditionalProperties")) {
            Path other = withoutRuntimeChecks ? Paths.get(output + "/models/index.ts") : Paths.get(output + "/models/" + name + ".ts");
            TestUtils.assertFileContains(other, "export interface " + name + " {");
            TestUtils.assertFileNotContains(other, "export type " + name + " =");
        }
    }

    @Test(description = "Verify a oneOf of a model and a date-time reaches the date parsing, and an enum member is checked by value")
    public void testOneOfModelWithDateTimeAndEnumMembers() throws IOException {
        File output = generate(new HashMap<>(), ANY_OF_SPEC);

        String dateTime = Files.readString(Paths.get(output + "/models/OneOfModelAndDateTime.ts"), StandardCharsets.UTF_8);
        // the parse and serialize branches come after the object block, and no primitive is passed through before them
        assertThat(dateTime.indexOf("if (typeof json === 'object') {")).isGreaterThan(-1)
                .isLessThan(dateTime.indexOf("parseDateTime(json)"));
        assertThat(dateTime.indexOf("if (typeof value === 'object') {")).isGreaterThan(-1)
                .isLessThan(dateTime.indexOf("value instanceof Date"));
        assertThat(dateTime).doesNotContain("typeof json !== 'object'").doesNotContain("typeof value !== 'object'");

        // the instanceOf check of an enum takes the primitive value, so it must not be inside the object block
        String enumUnion = Files.readString(Paths.get(output + "/models/OneOfModelAndEnum.ts"), StandardCharsets.UTF_8);
        assertThat(enumUnion).contains("if (instanceOfColor(json)) {").contains("if (instanceOfColor(value)) {");
        assertThat(enumUnion.indexOf("if (instanceOfColor(json)) {")).isGreaterThan(enumUnion.indexOf("if (instanceOfCat(json)) {"));
        assertThat(enumUnion).doesNotContain("typeof json !== 'object'").doesNotContain("typeof value !== 'object'");
    }

    @Test(description = "Verify an anyOf with a discriminator keeps the discriminator switch and does not merge members")
    public void testGenerateAnyOfAsUnionWithDiscriminator() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(TypeScriptFetchClientCodegen.GENERATE_ANY_OF_AS_UNION, true);
        File output = generate(properties, ANY_OF_SPEC);

        Path model = Paths.get(output + "/models/DiscriminatedPet.ts");
        TestUtils.assertFileContains(model, "export type DiscriminatedPet = { kind: 'cat' } & Cat | { kind: 'dog' } & Dog;");
        TestUtils.assertFileContains(model, "switch (json['kind']) {");
        TestUtils.assertFileNotContains(model, "anyOfResult");
    }

    @Test(description = "Verify an anyOf mixing a model, an array and a primitive merges only the object member")
    public void testGenerateAnyOfAsUnionWithMixedMembers() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(TypeScriptFetchClientCodegen.GENERATE_ANY_OF_AS_UNION, true);
        File output = generate(properties, ANY_OF_SPEC);

        Path model = Paths.get(output + "/models/MixedPet.ts");
        TestUtils.assertFileContains(model, "export type MixedPet = Array<Dog> | Cat | string;");
        TestUtils.assertFileContains(model, "anyOfResult = { ...anyOfResult, ...CatFromJSONTyped(json, true) };");
        TestUtils.assertFileContains(model, "return json.map(value => DogFromJSONTyped(value, true));");
        TestUtils.assertFileContains(model, "if (typeof json === 'string') {");
        TestUtils.assertFileContains(model, "return value.map(value => DogToJSON(value as Dog));");
        TestUtils.assertFileContains(model, "if (typeof value === 'string') {");
        // the model checks only run for objects, so the primitive checks are reachable
        TestUtils.assertFileContains(model, "if (typeof json === 'object') {");
        TestUtils.assertFileContains(model, "if (typeof value === 'object') {");
        // null items must not reach instanceOfDog
        TestUtils.assertFileContains(model, "json.every(item => item !== null && typeof item === 'object')");
        TestUtils.assertFileContains(model, "value.every(item => item !== null && typeof item === 'object')");
    }

    @Test(description = "Issue #21520: use the file reader when the selected response is binary")
    public void testBinaryResponseSelection() throws IOException {
        File output = generate(Collections.emptyMap(), "src/test/resources/3_0/javascript/binary-responses.yaml");
        String api = Files.readString(output.toPath().resolve("apis/DefaultApi.ts"));

        assertThat(rawMethod(api, "defaultBinary"))
                .contains("return new runtime.BlobApiResponse(response);")
                .contains("Promise<runtime.ApiResponse<runtime.HttpFile>>");
        assertThat(rawMethod(api, "jsonWithBinaryDefault")).contains("return new runtime.JSONApiResponse(");
        // The 200 JSON response takes precedence over the 206 binary response.
        assertThat(rawMethod(api, "mixedResponse")).contains("return new runtime.JSONApiResponse(");
    }

    @Test(description = "Plain text numbers use the numeric reader, including split response variants")
    public void testPlainTextNumbers() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();
        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec("src/test/resources/3_0/typescript-fetch/text-responses.yaml")
                .addGlobalProperty(CodegenConstants.SPLIT_OPERATIONS_BY_CONTENT_TYPE, "true")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);

        String api = Files.readString(output.toPath().resolve("apis/DefaultApi.ts"));
        int create = api.indexOf("async createItemRaw(");
        int code = api.indexOf("async getCodeRaw(");
        int price = api.indexOf("async getPriceRaw(");
        assertThat(api.substring(create, code))
                .contains("new runtime.JSONApiResponse<number>(response)", "new runtime.NumberApiResponse(response)");
        assertThat(api.substring(code, price))
                .contains("new runtime.TextApiResponse(response)").doesNotContain("NumberApiResponse");
        assertThat(api.substring(price))
                .contains("new runtime.NumberApiResponse(response)", "new runtime.JSONApiResponse<string>(response)");
        // Compatible with tsc --strict --noUncheckedIndexedAccess
        assertThat(api)
                .contains(".split(';')[0]?.trim().toLowerCase()")
                .doesNotContain(".split(';')[0].trim()");
        assertThat(new TypeScriptFetchClientCodegen().reservedWords()).contains("NumberApiResponse");
    }

    @Test(description = "Numeric text validation works without ES6 and respects withoutRuntimeChecks")
    public void testPlainTextNumberValidation() throws IOException {
        String spec = "src/test/resources/3_0/typescript-fetch/text-responses.yaml";
        Map<String, Object> properties = new HashMap<>();
        // CLI options arrive as strings. An explicit "false" must behave like the default.
        properties.put(TypeScriptFetchClientCodegen.WITHOUT_RUNTIME_CHECKS, "false");
        File checked = generate(properties, spec);
        Path runtime = checked.toPath().resolve("runtime.ts");
        TestUtils.assertFileContains(runtime, "!isFinite(value)");
        TestUtils.assertFileNotContains(runtime, "Number.isFinite(");

        properties.put(TypeScriptFetchClientCodegen.WITHOUT_RUNTIME_CHECKS, "true");
        File unchecked = generate(properties, spec);
        Path uncheckedRuntime = unchecked.toPath().resolve("runtime.ts");
        TestUtils.assertFileContains(uncheckedRuntime, "Number(text)");
        TestUtils.assertFileNotContains(uncheckedRuntime, "isFinite(value)", "Expected a number in the text/plain response");
        // This spec has no models, so an empty type import from models/index would not compile.
        TestUtils.assertFileNotContains(unchecked.toPath().resolve("apis/DefaultApi.ts"), "../models/index");
    }

    @Test(description = "Generated runtime.ts declares fetch types without DOM-only names")
    public void testRuntimeDeclaresFetchTypesWithoutDomNames() throws IOException {
        Path spec = Files.createTempFile("typescript-fetch-node-fetch", ".json");
        spec.toFile().deleteOnExit();
        // Same minimal document as OpenAPITools/openapi-generator#25244.
        Files.writeString(spec, String.join("\n",
                "{",
                "  \"openapi\": \"3.0.3\",",
                "  \"info\": { \"title\": \"Reproduction\", \"version\": \"1.0.0\" },",
                "  \"paths\": {",
                "    \"/ping\": {",
                "      \"get\": {",
                "        \"operationId\": \"ping\",",
                "        \"responses\": {",
                "          \"204\": { \"description\": \"No content\" }",
                "        }",
                "      }",
                "    }",
                "  }",
                "}",
                ""));

        Map<String, Object> properties = new HashMap<>();
        properties.put("supportsES6", true);
        File output = generate(properties, spec.toAbsolutePath().toString());

        Path runtime = Paths.get(output.getPath(), "runtime.ts");
        // These names exist only in the DOM lib. Node's fetch types do not declare them.
        TestUtils.assertFileNotContains(runtime,
                "WindowOrWorkerGlobalScope",
                "RequestCredentials");
        TestUtils.assertFileContains(runtime,
                "export type FetchCredentials = NonNullable<RequestInit['credentials']>;",
                "export type FetchAPI = { fetch(input: string | URL | Request, init?: RequestInit): Promise<Response> }['fetch'];",
                "credentials?: FetchCredentials;",
                "get credentials(): FetchCredentials | undefined {");
    }

    @Test(description = "Verify FetchError compiles with noImplicitOverride when lib includes es2022 Error.cause")
    public void testFetchErrorCauseIsNotParameterProperty() throws IOException {
        File output = generate(new HashMap<>(), "src/test/resources/3_0/petstore.yaml");

        Path runtime = Paths.get(output + "/runtime.ts");
        TestUtils.assertFileContains(runtime, "constructor(cause: Error, msg?: string) {", "this.cause = cause;", "export interface FetchError {\n    cause: Error;\n}");
        TestUtils.assertFileNotContains(runtime, "constructor(public cause: Error");
    }

    @Test(description = "Verify enum values of an anyOf parameter are not imported as models")
    public void testAnyOfEnumParameterDoesNotImportLiterals() throws IOException {
        File output = generate(new HashMap<>(), "src/test/resources/3_0/typescript-fetch/issue_22682.yaml");
        Path api = Paths.get(output + "/apis/DefaultApi.ts");

        TestUtils.assertFileContains(api, "combined: TestApiCombinedEnum;", "numbers?: TestApiNumbersEnum | undefined;");
        TestUtils.assertFileNotContains(api, "from '../models/");
    }

    @Test(description = "Verify a model next to a literal in a union is still imported")
    public void testLiteralUnionMembersAreNotImported() {
        class Codegen extends TypeScriptFetchClientCodegen {
            boolean imports(String type) {
                return needToImport(type);
            }
        }
        Codegen codegen = new Codegen();

        Assert.assertFalse(codegen.imports("'a' | 'b'"));
        Assert.assertFalse(codegen.imports("1 | -2"));
        Assert.assertTrue(codegen.imports("Foo | 'a'"));
        Assert.assertTrue(codegen.imports("Foo"));
    }

    @Test(description = "Verify models inside nested arrays and maps are converted from and to JSON")
    public void testNestedContainersOfModels() throws IOException {
        File output = generate(new HashMap<>(), "src/test/resources/3_0/typescript-fetch/nested-containers.yaml");
        Path model = Paths.get(output + "/models/FooResponse.ts");

        TestUtils.assertFileContains(model,
                "'mapOfArrays': json['mapOfArrays'] == null ? undefined : (mapValues(json['mapOfArrays'], (v0: any) => v0 == null ? v0 : (v0 as Array<any>).map(BarFromJSON))),",
                "'requiredMapOfArrays': (json['requiredMapOfArrays'] == null ? null : mapValues(json['requiredMapOfArrays'], (v0: any) => v0 == null ? v0 : (v0 as Array<any>).map(BarFromJSON))),",
                "'arrayOfArrays': json['arrayOfArrays'] == null ? undefined : ((json['arrayOfArrays'] as Array<any>).map((v0: any) => v0 == null ? v0 : (v0 as Array<any>).map(BarFromJSON))),",
                "'arrayOfMaps': json['arrayOfMaps'] == null ? undefined : ((json['arrayOfMaps'] as Array<any>).map((v0: any) => v0 == null ? v0 : mapValues(v0, BarFromJSON))),",
                "'mapOfMaps': json['mapOfMaps'] == null ? undefined : (mapValues(json['mapOfMaps'], (v0: any) => v0 == null ? v0 : mapValues(v0, BarFromJSON))),");
        TestUtils.assertFileContains(model,
                "'mapOfArrays': value['mapOfArrays'] == null ? undefined : (mapValues(value['mapOfArrays'], (v0: any) => v0 == null ? v0 : (v0 as Array<any>).map(BarToJSON))),",
                "'requiredMapOfArrays': (value['requiredMapOfArrays'] == null ? null : mapValues(value['requiredMapOfArrays'], (v0: any) => v0 == null ? v0 : (v0 as Array<any>).map(BarToJSON))),",
                "'arrayOfArrays': value['arrayOfArrays'] == null ? undefined : ((value['arrayOfArrays'] as Array<any>).map((v0: any) => v0 == null ? v0 : (v0 as Array<any>).map(BarToJSON))),",
                "'arrayOfMaps': value['arrayOfMaps'] == null ? undefined : ((value['arrayOfMaps'] as Array<any>).map((v0: any) => v0 == null ? v0 : mapValues(v0, BarToJSON))),",
                "'mapOfMaps': value['mapOfMaps'] == null ? undefined : (mapValues(value['mapOfMaps'], (v0: any) => v0 == null ? v0 : mapValues(v0, BarToJSON))),");
        // an enum leaf goes through its FromJSON/ToJSON, as in a plain array of enums
        TestUtils.assertFileContains(model,
                "'mapOfArraysOfColors': json['mapOfArraysOfColors'] == null ? undefined : (mapValues(json['mapOfArraysOfColors'], (v0: any) => v0 == null ? v0 : (v0 as Array<any>).map(ColorFromJSON))),",
                "'mapOfArraysOfColors': value['mapOfArraysOfColors'] == null ? undefined : (mapValues(value['mapOfArraysOfColors'], (v0: any) => v0 == null ? v0 : (v0 as Array<any>).map(ColorToJSON))),");
        // a nested container of primitives is still copied as is
        TestUtils.assertFileContains(model,
                "'mapOfArraysOfStrings': json['mapOfArraysOfStrings'] == null ? undefined : json['mapOfArraysOfStrings'],",
                "'mapOfArraysOfStrings': value['mapOfArraysOfStrings'],");
    }

    @Test(description = "Verify array alias models convert their model items with generateAliasAsModel")
    public void testArrayAliasModelConvertsItems() throws IOException {
        try {
            Map<String, Object> properties = new HashMap<>();
            properties.put(CodegenConstants.GENERATE_ALIAS_AS_MODEL, true);
            File output = generate(properties, "src/test/resources/3_0/typescript-fetch/issue_17533.yaml");

            Path carList = Paths.get(output + "/models/CarList.ts");
            TestUtils.assertFileContains(carList,
                    "return (json as Array<any>).map(CarFromJSON);",
                    "return (value as Array<any>).map(CarToJSON);");
            // primitive items are still returned as is
            Path names = Paths.get(output + "/models/Names.ts");
            TestUtils.assertFileNotContains(names, ".map(");
        } finally {
            ModelUtils.setGenerateAliasAsModel(false);
        }
    }

    @Test(description = "A request parameter that is a set should be converted to an array before it can be mapped to JSON")
    public void testSetRequestParameterIsConvertedToArray() throws Exception {
        File output = generate(
                Collections.emptyMap(),
                "src/test/resources/3_1/issue_24887.yaml"
        );

        Path modelPath = Paths.get(output + "/apis/DefaultApi.ts");
        TestUtils.assertFileContains(modelPath,
                "body: RequiredTestObjectToJSON(requestParameters['requiredTestObject']),",
                "body: RequiredNullableTestObjectToJSON(requestParameters['requiredNullableTestObject']),",
                "body: OptionalTestObjectToJSON(requestParameters['optionalTestObject']),",
                "body: OptionalNullableTestObjectToJSON(requestParameters['optionalNullableTestObject']),",
                "body: requestParameters['requiredArrayTestObject']!.map(RequiredArrayTestObjectToJSON),",
                "body: requestParameters['optionalArrayTestObject'] === undefined ? undefined : requestParameters['optionalArrayTestObject']!.map(OptionalArrayTestObjectToJSON),",
                "body: requestParameters['requiredNullableArrayTestObject'] === null ? null : requestParameters['requiredNullableArrayTestObject']!.map(RequiredNullableArrayTestObjectToJSON),",
                "body: requestParameters['optionalNullableArrayTestObject'] === undefined || requestParameters['optionalNullableArrayTestObject'] === null ? requestParameters['optionalNullableArrayTestObject'] : requestParameters['optionalNullableArrayTestObject']!.map(OptionalNullableArrayTestObjectToJSON),",
                "body: Array.from(requestParameters['requiredSetTestObject'])!.map(RequiredSetTestObjectToJSON),",
                "body: requestParameters['optionalSetTestObject'] === undefined ? undefined : Array.from(requestParameters['optionalSetTestObject'])!.map(OptionalSetTestObjectToJSON),",
                "body: requestParameters['requiredNullableSetTestObject'] === null ? null : Array.from(requestParameters['requiredNullableSetTestObject'])!.map(RequiredNullableSetTestObjectToJSON),",
                "body: requestParameters['optionalNullableSetTestObject'] === undefined || requestParameters['optionalNullableSetTestObject'] === null ? requestParameters['optionalNullableSetTestObject'] : Array.from(requestParameters['optionalNullableSetTestObject'])!.map(OptionalNullableSetTestObjectToJSON)",
                "body: requestParameters['requestBody'],",
                "body: requestParameters['requestBody'] === null ? null : requestParameters['requestBody'],",
                "body: requestParameters['requestBody'] === undefined ? undefined : requestParameters['requestBody'],",
                "body: requestParameters['requestBody'] === undefined || requestParameters['requestBody'] === null ? requestParameters['requestBody'] : requestParameters['requestBody'],",
                "body: Array.from(requestParameters['requestBody'])",
                "body: requestParameters['requestBody'] === null ? null : Array.from(requestParameters['requestBody']),",
                "body: requestParameters['requestBody'] === undefined ? undefined : Array.from(requestParameters['requestBody']),",
                "body: requestParameters['requestBody'] === undefined || requestParameters['requestBody'] === null ? requestParameters['requestBody'] : Array.from(requestParameters['requestBody']),"
                );
    }

    private static final String DATE_HANDLING_SPEC = "src/test/resources/3_0/typescript-fetch/date-handling.yaml";
    private static final String JSON_QUERY_PARAMS_SPEC = "src/test/resources/3_0/typescript-fetch/json-query-params.yaml";

    private static final String UNIQUE_ITEMS_RESPONSE_SPEC = "src/test/resources/3_0/typescript-fetch/unique-items-response.yaml";

    @Test(description = "Issue #24888: unique-item array of primitives in a response body must be wrapped into a Set")
    public void testUniquePrimitiveArrayResponseIsWrappedIntoSet() throws IOException {
        String content = generateUniqueItemsApi(false, false, false);

        // the spec from the issue: the 200 response is a $ref to components.responses
        assertThat(rawMethod(content, "uniquePrimitiveResponseBody"))
                .contains("Promise<runtime.ApiResponse<Set<string>>>")
                .contains("return new runtime.JSONApiResponse(response, (jsonValue) => new Set(jsonValue));");
        assertThat(rawMethod(content, "uniqueModelResponseBody"))
                .contains("Promise<runtime.ApiResponse<Set<Item>>>")
                .contains("return new runtime.JSONApiResponse(response, (jsonValue) => new Set(jsonValue.map(ItemFromJSON)));");
        // not split by content-type: returns the first one, a Set of primitives
        assertThat(rawMethod(content, "uniqueResponseVariants"))
                .contains("Promise<runtime.ApiResponse<Set<string>>>")
                .contains("return new runtime.JSONApiResponse(response, (jsonValue) => new Set(jsonValue));");
        // only the 400 response has unique items: the method returns a plain array
        assertThat(rawMethod(content, "uniqueErrorResponse"))
                .contains("Promise<runtime.ApiResponse<Array<string>>>")
                .contains("return new runtime.JSONApiResponse<any>(response);")
                .doesNotContain("new Set(");
    }

    @Test(description = "Issue #24888: unique-item array responses must be wrapped into a Set without runtime checks too")
    public void testUniqueArrayResponseIsWrappedIntoSetWithoutRuntimeChecks() throws IOException {
        String content = generateUniqueItemsApi(true, false, false);

        // without runtime checks the model branch used to emit `JSONApiResponse(response));`, which does not compile
        assertThat(content).doesNotContain("JSONApiResponse(response))");
        assertThat(rawMethod(content, "uniquePrimitiveResponseBody"))
                .contains("Promise<runtime.ApiResponse<Set<string>>>")
                .contains("return new runtime.JSONApiResponse(response, (jsonValue) => new Set(jsonValue));");
        assertThat(rawMethod(content, "uniqueModelResponseBody"))
                .contains("Promise<runtime.ApiResponse<Set<Item>>>")
                .contains("return new runtime.JSONApiResponse(response, (jsonValue) => new Set(jsonValue));");
        assertThat(rawMethod(content, "uniqueResponseVariants"))
                .contains("return new runtime.JSONApiResponse(response, (jsonValue) => new Set(jsonValue));");
        assertThat(rawMethod(content, "uniqueErrorResponse"))
                .contains("Promise<runtime.ApiResponse<Array<string>>>")
                .doesNotContain("new Set(");
    }

    @Test(description = "Issue #24888: unique-item array responses must be wrapped into a Set in merged content-type variants")
    public void testUniqueArrayResponseVariantsAreWrappedIntoSet() throws IOException {
        String content = generateUniqueItemsApi(false, true, false);

        // application/json and application/xml declare different schemas, so the operation goes through
        // apisResponseVariantValue.mustache, one branch per content-type
        assertThat(content)
                .contains("UniqueResponseVariantsRequest & { accept?: 'application/json' }, initOverrides?: RequestInit | runtime.InitOverrideFunction): Promise<runtime.ApiResponse<Set<string>>>;")
                .contains("UniqueResponseVariantsRequest & { accept: 'application/xml' }, initOverrides?: RequestInit | runtime.InitOverrideFunction): Promise<runtime.ApiResponse<Set<Item>>>;")
                .contains("return new runtime.JSONApiResponse(response, (jsonValue) => new Set(jsonValue)) as any;")
                .contains("return new runtime.JSONApiResponse(response, (jsonValue) => new Set(jsonValue.map(ItemFromJSON))) as any;")
                .doesNotContain("return new runtime.JSONApiResponse<any>(response) as any;");
    }

    @Test(description = "Issue #24888: merged content-type variants must be wrapped into a Set without runtime checks too")
    public void testUniqueArrayResponseVariantsAreWrappedIntoSetWithoutRuntimeChecks() throws IOException {
        String content = generateUniqueItemsApi(true, true, false);

        assertThat(content)
                .contains("UniqueResponseVariantsRequest & { accept?: 'application/json' }, initOverrides?: RequestInit | runtime.InitOverrideFunction): Promise<runtime.ApiResponse<Set<string>>>;")
                .contains("UniqueResponseVariantsRequest & { accept: 'application/xml' }, initOverrides?: RequestInit | runtime.InitOverrideFunction): Promise<runtime.ApiResponse<Set<Item>>>;")
                .doesNotContain("JSONApiResponse(response)) as any;")
                .doesNotContain("return new runtime.JSONApiResponse<any>(response) as any;");
        // one per content-type variant
        assertThat(StringUtils.countMatches(content,
                "return new runtime.JSONApiResponse(response, (jsonValue) => new Set(jsonValue)) as any;")).isEqualTo(2);
    }

    @DataProvider(name = "uniqueItemsModes")
    public static Object[][] uniqueItemsModes() {
        return new Object[][]{{false, false}, {true, false}, {false, true}, {true, true}};
    }

    @Test(dataProvider = "uniqueItemsModes",
            description = "Issue #24888: with --type-mappings set=Array the methods return arrays, so nothing is wrapped into a Set")
    public void testUniqueArrayResponseIsNotWrappedIntoSetWhenSetIsMappedToArray(boolean withoutRuntimeChecks,
                                                                               boolean splitByContentType) throws IOException {
        String content = generateUniqueItemsApi(withoutRuntimeChecks, splitByContentType, true);

        assertThat(rawMethod(content, "uniquePrimitiveResponseBody")).contains("Promise<runtime.ApiResponse<Array<string>>>");
        assertThat(rawMethod(content, "uniqueModelResponseBody")).contains("Promise<runtime.ApiResponse<Array<Item>>>");
        assertThat(content)
                .doesNotContain("Set<")
                .doesNotContain("new Set(");
    }

    /**
     * Generates {@code unique-items-response.yaml} and returns its {@code DefaultApi.ts}.
     */
    private static String generateUniqueItemsApi(boolean withoutRuntimeChecks, boolean splitByContentType,
                                                 boolean setAsArray) throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec(UNIQUE_ITEMS_RESPONSE_SPEC)
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));
        if (withoutRuntimeChecks) {
            configurator.addAdditionalProperty("withoutRuntimeChecks", true);
        }
        if (splitByContentType) {
            configurator.addGlobalProperty(CodegenConstants.SPLIT_OPERATIONS_BY_CONTENT_TYPE, "true");
        }
        if (setAsArray) {
            configurator.addTypeMapping("set", "Array");
        }

        new DefaultGenerator().opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);
        return Files.readString(output.toPath().resolve("apis/DefaultApi.ts"));
    }

    /**
     * The body of the generated {@code <operationId>Raw} method, from its (last) signature to its closing brace,
     * so that an assertion applies to that operation only.
     */
    private static String rawMethod(String content, String operationId) {
        String signature = "async " + operationId + "Raw(";
        int start = content.lastIndexOf(signature);
        assertThat(start).as(operationId + "Raw is generated").isNotNegative();
        return content.substring(start, content.indexOf("\n    }", start));
    }

    @Test
    public void testMapRequestBodySerializesModelValues() throws IOException {
        Path spec = Files.createTempFile("ts-fetch-map-request-body", ".yaml");
        spec.toFile().deleteOnExit();
        Files.writeString(spec,
                "openapi: 3.0.3\n" +
                "info:\n" +
                "  title: Map Request Body\n" +
                "  version: 1.0.0\n" +
                "paths:\n" +
                "  /pets/required:\n" +
                "    post:\n" +
                "      operationId: upsertPetsRequired\n" +
                "      requestBody:\n" +
                "        required: true\n" +
                "        content:\n" +
                "          application/json:\n" +
                "            schema:\n" +
                "              type: object\n" +
                "              additionalProperties:\n" +
                "                $ref: '#/components/schemas/Pet'\n" +
                "      responses:\n" +
                "        '200': { description: ok }\n" +
                "  /pets/optional:\n" +
                "    post:\n" +
                "      operationId: upsertPetsOptional\n" +
                "      requestBody:\n" +
                "        required: false\n" +
                "        content:\n" +
                "          application/json:\n" +
                "            schema:\n" +
                "              type: object\n" +
                "              additionalProperties:\n" +
                "                $ref: '#/components/schemas/Pet'\n" +
                "      responses:\n" +
                "        '200': { description: ok }\n" +
                "  /pets/required-nullable:\n" +
                "    post:\n" +
                "      operationId: upsertPetsRequiredNullable\n" +
                "      requestBody:\n" +
                "        required: true\n" +
                "        content:\n" +
                "          application/json:\n" +
                "            schema:\n" +
                "              type: object\n" +
                "              nullable: true\n" +
                "              additionalProperties:\n" +
                "                $ref: '#/components/schemas/Pet'\n" +
                "      responses:\n" +
                "        '200': { description: ok }\n" +
                "  /pets/optional-nullable:\n" +
                "    post:\n" +
                "      operationId: upsertPetsOptionalNullable\n" +
                "      requestBody:\n" +
                "        required: false\n" +
                "        content:\n" +
                "          application/json:\n" +
                "            schema:\n" +
                "              type: object\n" +
                "              nullable: true\n" +
                "              additionalProperties:\n" +
                "                $ref: '#/components/schemas/Pet'\n" +
                "      responses:\n" +
                "        '200': { description: ok }\n" +
                "  /statuses:\n" +
                "    post:\n" +
                "      operationId: upsertStatuses\n" +
                "      requestBody:\n" +
                "        required: true\n" +
                "        content:\n" +
                "          application/json:\n" +
                "            schema:\n" +
                "              type: object\n" +
                "              additionalProperties:\n" +
                "                $ref: '#/components/schemas/Status'\n" +
                "      responses:\n" +
                "        '200': { description: ok }\n" +
                "  /primitives:\n" +
                "    post:\n" +
                "      operationId: upsertPrimitives\n" +
                "      requestBody:\n" +
                "        required: true\n" +
                "        content:\n" +
                "          application/json:\n" +
                "            schema:\n" +
                "              type: object\n" +
                "              additionalProperties:\n" +
                "                type: string\n" +
                "      responses:\n" +
                "        '200': { description: ok }\n" +
                "  /freeform:\n" +
                "    post:\n" +
                "      operationId: upsertFreeform\n" +
                "      requestBody:\n" +
                "        required: true\n" +
                "        content:\n" +
                "          application/json:\n" +
                "            schema:\n" +
                "              type: object\n" +
                "              additionalProperties:\n" +
                "                type: object\n" +
                "      responses:\n" +
                "        '200': { description: ok }\n" +
                "  /nested:\n" +
                "    post:\n" +
                "      operationId: upsertNested\n" +
                "      requestBody:\n" +
                "        required: true\n" +
                "        content:\n" +
                "          application/json:\n" +
                "            schema:\n" +
                "              type: object\n" +
                "              additionalProperties:\n" +
                "                type: array\n" +
                "                items:\n" +
                "                  $ref: '#/components/schemas/Pet'\n" +
                "      responses:\n" +
                "        '200': { description: ok }\n" +
                "components:\n" +
                "  schemas:\n" +
                "    Pet:\n" +
                "      type: object\n" +
                "      properties:\n" +
                "        pet_name:\n" +
                "          type: string\n" +
                "    Status:\n" +
                "      type: string\n" +
                "      enum: [active, inactive]\n",
                StandardCharsets.UTF_8);

        File output = generate(Collections.emptyMap(), spec.toAbsolutePath().toString());
        String api = Files.readString(output.toPath().resolve("apis/DefaultApi.ts"));

        assertThat(api)
                .contains("PetToJSON,")
                .contains("StatusToJSON,")
                .contains("body: runtime.mapValues(requestParameters['requestBody'], PetToJSON),")
                .contains("body: requestParameters['requestBody'] === undefined ? undefined : runtime.mapValues(requestParameters['requestBody'], PetToJSON),")
                .contains("body: requestParameters['requestBody'] === null ? null : runtime.mapValues(requestParameters['requestBody'], PetToJSON),")
                .contains("body: requestParameters['requestBody'] === undefined || requestParameters['requestBody'] === null ? requestParameters['requestBody'] : runtime.mapValues(requestParameters['requestBody'], PetToJSON),")
                .contains("body: runtime.mapValues(requestParameters['requestBody'], StatusToJSON),")
                .doesNotContain("objectToJSON")
                .doesNotContain("Array<Pet>ToJSON");

        File withoutChecks = generate(Map.of(TypeScriptFetchClientCodegen.WITHOUT_RUNTIME_CHECKS, true),
                spec.toAbsolutePath().toString());
        String apiWithoutChecks = Files.readString(withoutChecks.toPath().resolve("apis/DefaultApi.ts"));
        assertThat(apiWithoutChecks)
                .doesNotContain("runtime.mapValues(")
                .doesNotContain("PetToJSON");
    }

    private static File generate(
        Map<String, Object> properties,
        String inputSpec
    ) throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-fetch")
                .setInputSpec(inputSpec)
                .setAdditionalProperties(properties)
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        Generator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);
        return output;
    }
}
