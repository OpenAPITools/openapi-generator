package org.openapitools.codegen.typescript;

import com.google.common.collect.Sets;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.PathItem;
import io.swagger.v3.oas.models.media.*;
import org.openapitools.codegen.*;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.TypeScriptClientCodegen;
import org.openapitools.codegen.model.ModelMap;
import org.openapitools.codegen.model.ModelsMap;
import org.openapitools.codegen.utils.ModelUtils;
import org.testng.Assert;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Collections;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;

@Test(groups = {TypeScriptGroups.TYPESCRIPT})
public class TypeScriptClientCodegenTest {
    @Test
    public void getTypeDeclarationTest() {
        Schema<?> childSchema = new ArraySchema().items(new StringSchema());

        OpenAPI api = TestUtils.createOpenAPI();
        api.getComponents().addSchemas("Child", childSchema);

        TypeScriptClientCodegen codegen = new TypeScriptClientCodegen();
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
    public void testComposedSchemasImportTypesIndividually() {
        final TypeScriptClientCodegen codegen = new TypeScriptClientCodegen();
        final OpenAPI openApi = TestUtils.parseFlattenSpec("src/test/resources/3_0/composed-schemas.yaml");
        codegen.setOpenAPI(openApi);
        PathItem path = openApi.getPaths().get("/pets");
        CodegenOperation operation = codegen.fromOperation("/pets", "patch", path.getPatch(), path.getServers());
        // TODO revise the commented test below as oneOf is no longer defined inline
        //but instead defined using $ref with the new inline model resolver in 6.x
        //Assert.assertEquals(operation.imports, Sets.newHashSet("Cat", "Dog"));
        Assert.assertEquals(operation.imports, Sets.newHashSet("PetsPatchRequest"));

    }

    @Test
    public void testArrayWithUniqueItems() {
        final Schema uniqueArray = new ArraySchema()
                .items(new StringSchema())
                .uniqueItems(true);
        final Schema model = new ObjectSchema()
                .description("an object has an array with uniqueItems")
                .addProperty("uniqueArray", uniqueArray)
                .addRequiredItem("uniqueArray");

        final DefaultCodegen codegen = new TypeScriptClientCodegen();
        final OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", model);
        codegen.setOpenAPI(openAPI);

        final CodegenModel codegenModel = codegen.fromModel("sample", model);

        Assert.assertFalse(codegenModel.imports.contains("Set"));
    }

    @Test
    public void testWithAdditionalProperties() {
        final Schema inner = new ObjectSchema();
        inner.setAdditionalProperties(true);

        final Schema root = new ObjectSchema()
                .addProperty("inner", inner);

        final DefaultCodegen codegen = new TypeScriptClientCodegen();
        final OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", root);
        codegen.setOpenAPI(openAPI);

        try {
            // TypeScriptClientCodegen can generate codes without throwing exception.
            codegen.fromModel("sample", root);
        } catch (Exception e) {
            Assert.fail("Exception was thrown.");
        }
    }

    @Test
    public void defaultModelImportTest() {
        final DefaultCodegen codegen = new TypeScriptClientCodegen();

        final CodegenModel cm = new CodegenModel();
        cm.setImports(Collections.singleton("ApiResponse"));
        final ModelsMap models = new ModelsMap();
        final ModelMap model = new ModelMap();
        model.setModel(cm);
        models.setModels(Collections.singletonList(model));

        final ModelsMap processedModels = codegen.postProcessModels(models);
        final List<Map<String, String>> tsImports = (List<Map<String, String>>) processedModels.getModels().get(0).get("tsImports");
        Assert.assertEquals(tsImports.get(0).get("filename"), "../models/ApiResponse");
        Assert.assertEquals(tsImports.get(0).get("classname"), "ApiResponse");
    }

    @Test
    public void modelImportWithMappingTest() {
        final DefaultCodegen codegen = new TypeScriptClientCodegen();
        final String mappedName = "@namespace/dir/response";
        codegen.importMapping().put("ApiResponse", mappedName);

        final CodegenModel cm = new CodegenModel();
        cm.setImports(Collections.singleton("ApiResponse"));
        final ModelsMap models = new ModelsMap();
        final ModelMap model = new ModelMap();
        model.setModel(cm);
        models.setModels(Collections.singletonList(model));

        final ModelsMap processedModels = codegen.postProcessModels(models);
        final List<Map<String, String>> tsImports = (List<Map<String, String>>) processedModels.getModels().get(0).get("tsImports");
        Assert.assertEquals(tsImports.get(0).get("filename"), mappedName);
        Assert.assertEquals(tsImports.get(0).get("classname"), "ApiResponse");
    }

    @Test
    public void testNameMappingsUseTheOriginalName() {
        final TypeScriptClientCodegen codegen = new TypeScriptClientCodegen();
        codegen.nameMapping().put("$id", "schemaId");
        codegen.parameterNameMapping().put("$filter", "filterExpression");

        // sanitizing turns "$id" into "id", so the mapping has to be looked up first
        Assert.assertEquals(codegen.toVarName("$id"), "schemaId");
        Assert.assertEquals(codegen.toVarName("id"), "id");
        Assert.assertEquals(codegen.toParamName("$filter"), "filterExpression");
        Assert.assertEquals(codegen.toParamName("filter"), "filter");
    }

    @Test
    public void testCompilePattern() {
        final DefaultCodegen codegen = new TypeScriptClientCodegen();
        final StringSchema prop = new StringSchema();
        prop.setPattern("[A-Z]{3}");
        final Schema root = new ObjectSchema().addProperty("stringPattern", prop);
        final OpenAPI openApi = TestUtils.createOpenAPIWithOneSchema("sample", root);
        codegen.setOpenAPI(openApi);

        try {
            final CodegenModel model = codegen.fromModel("sample", root);
            Assert.assertEquals(model.getAllVars().get(0).getPattern(), "/[A-Z]{3}/");
        } catch (Exception ex) {
            Assert.fail("Exception was thrown.");
        }
    }

    @Test
    public void arrayItemsCanBeNullable() throws Exception {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/array-nullable-items.yaml");
        final DefaultCodegen codegen = new TypeScriptClientCodegen();
        codegen.setOpenAPI(openAPI);
        final ArraySchema schema = (ArraySchema) openAPI.getComponents().getSchemas().get("ArrayWithNullableItemsModel")
                .getProperties()
                .get("foo");
        Assert.assertEquals(codegen.getTypeDeclaration(schema), "Array<string | null>");
    }

    @Test
    public void testAdditionalPropertiesPutForConfigValues() throws Exception {
        String licenseName = "Apache 2.0";

        TypeScriptClientCodegen codegen = new TypeScriptClientCodegen();
        codegen.additionalProperties().put(CodegenConstants.LICENSE_NAME, licenseName);
        codegen.processOpts();

        OpenAPI openAPI = TestUtils.createOpenAPI();
        codegen.preprocessOpenAPI(openAPI);

        Assert.assertEquals(codegen.getLicenseName(), licenseName);
    }

    @Test
    public void testForAllSanitizedEnum() throws Exception {
        final File output = Files.createTempDirectory("typescriptnodeclient_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript")
                .setInputSpec("src/test/resources/bugs/typescript_enum_var_name_all_sanitized.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        final DefaultGenerator generator = new DefaultGenerator();
        final List<File> files = generator.opts(clientOptInput).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileContains(
                Paths.get(output + "/models/Greeting.ts"),
                "export enum Greeting {\n" +
                        "    _こんにちは = 'こんにちは',\n" +
                        "    _你好 = '你好',\n" +
                        "    _안녕하세요 = '안녕하세요',\n" +
                        "    STRING = '!@#%',\n" +
                        "    STRING2 = '^&*\uD83C\uDF63'",
                "}"
        );
    }

    @Test
    public void testDeprecatedOperation() throws Exception {
        final File output = Files.createTempDirectory("typescriptnodeclient_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript")
                .setInputSpec("src/test/resources/3_0/typescript/deprecated-operation.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        final DefaultGenerator generator = new DefaultGenerator();
        final List<File> files = generator.opts(clientOptInput).generate();
        files.forEach(File::deleteOnExit);

        // verify operation is deprecated
        Path file = Paths.get(output + "/apis/DefaultApi.ts");
        TestUtils.assertFileContains(
                file,
                "* @deprecated"
        );

        String content = Files.readString(file);
        assertEquals(1, TestUtils.countOccurrences(content, "@deprecated"));
    }

    @Test
    public void testDeprecatedParameter() throws Exception {
        final File output = Files.createTempDirectory("typescriptnodeclient_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript")
                .setInputSpec("src/test/resources/3_0/typescript/deprecated-parameter.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        final DefaultGenerator generator = new DefaultGenerator();
        final List<File> files = generator.opts(clientOptInput).generate();
        files.forEach(File::deleteOnExit);

        // verify parameter is deprecated parameter
        Path file = Paths.get(output + "/apis/DefaultApi.ts");
        TestUtils.assertFileContains(
                file,
                "* @param name name of pet  (@deprecated)"
        );

        String content = Files.readString(file);
        assertEquals(1, TestUtils.countOccurrences(content, "@deprecated"));
    }

    @Test
    public void testDeprecatedAttribute() throws Exception {
        final File output = Files.createTempDirectory("typescriptnodeclient_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript")
                .setInputSpec("src/test/resources/3_0/typescript/deprecated-attribute.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        final DefaultGenerator generator = new DefaultGenerator();
        final List<File> files = generator.opts(clientOptInput).generate();
        files.forEach(File::deleteOnExit);

        // verify operation is deprecated
        Path file = Paths.get(output + "/models/PetUpdateRequest.ts");
        TestUtils.assertFileContains(
                file,
                "* @deprecated"
        );

        String content = Files.readString(file);
        assertEquals(1, TestUtils.countOccurrences(content, "@deprecated"));
    }

    @Test(description = "Issue #18506 - multipart file arrays must use repeated form fields")
    public void testMultipartFileArrayUsesRepeatedFormFields() throws IOException {
        TestUtils.assertFileContains(generateMultipartFileArray("node"),
                "files.forEach((element) => {",
                "localVarFormParams.append('files', new Blob([element.data]), element.name);");
        TestUtils.assertFileContains(generateMultipartFileArray("browser"),
                "files.forEach((element) => {",
                "localVarFormParams.append('files', element, element.name);");
    }

    @Test(description = "undici sends only its own FormData as multipart, form-data package is stringified")
    public void testNodeMultipartUsesUndiciFormData() throws IOException {
        final Path api = generateMultipartFileArray("node");
        TestUtils.assertFileContains(api,
                "import { FormData } from 'undici';",
                "localVarFormParams.append('file', new Blob([file.data]), file.name);");
        final Path output = api.getParent().getParent();
        TestUtils.assertFileContains(output.resolve("http/http.ts"), "import { type Dispatcher, type FormData } from 'undici';");
        TestUtils.assertFileContains(output.resolve("http/isomorphic-fetch.ts"),
                "binary: () => resp.arrayBuffer().then((data: ArrayBuffer) => Buffer.from(data)),");
        for (String file : List.of("apis/MultipartApi.ts", "http/http.ts", "package.json")) {
            TestUtils.assertFileNotContains(output.resolve(file), "\"form-data\"");
        }
    }

    private static Path generateMultipartFileArray(String platform) throws IOException {
        final File output = Files.createTempDirectory("typescript_file_array_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript")
                .setInputSpec("src/test/resources/3_0/form-multipart-binary-array.yaml")
                .addAdditionalProperty("platform", platform)
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        final Path api = output.toPath().resolve("apis/MultipartApi.ts");
        TestUtils.assertFileNotContains(api, "files.join(");
        return api;
    }

    @Test
    public void testCircularOneOfGeneratesImports() throws Exception {
        final File output = Files.createTempDirectory("typescriptclient_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript")
                .setInputSpec("src/test/resources/bugs/issue_23286.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        final DefaultGenerator generator = new DefaultGenerator();
        final List<File> files = generator.opts(clientOptInput).generate();
        files.forEach(File::deleteOnExit);

        // model with a circular oneOf branch (Array<Repro>) must import Repro
        TestUtils.assertFileContains(
                Paths.get(output + "/models/ReproContent.ts"),
                "import { Repro } from '../models/Repro';",
                "export type ReproContent = Array<Repro> | string;"
        );

        configurator.setGeneratorName("typescript-redux-query");
        generator.opts(configurator.toClientOptInput()).generate().forEach(File::deleteOnExit);
        TestUtils.assertFileContains(Paths.get(output + "/src/models/ReproContent.ts"),
                "Repro,", "export type ReproContent = Array<Repro> | string;");
    }

    @Test(description = "Verify useErasableSyntax config parameter generates erasable code")
    public void testUseErasableSyntaxConfig() throws IOException {
        boolean[] options = {true, false};
        for (boolean useErasableSyntax : options) {
            final File output = Files.createTempDirectory("typescriptnodeclient_").toFile();
            output.deleteOnExit();

            final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript")
                .setInputSpec("src/test/resources/3_0/composed-schemas.yaml")
                .addAdditionalProperty("useErasableSyntax", useErasableSyntax)
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

            final ClientOptInput clientOptInput = configurator.toClientOptInput();
            final DefaultGenerator generator = new DefaultGenerator();
            final List<File> files = generator.opts(clientOptInput).generate();
            files.forEach(File::deleteOnExit);

            Path serverConfigurationPath = Paths.get(output + "/apis/baseapi.ts");
            TestUtils.assertFileExists(serverConfigurationPath);
            if (useErasableSyntax) {
                TestUtils.assertFileContains(serverConfigurationPath, "this.configuration = config;"); // Check for erasable syntax
            } else {
                TestUtils.assertFileNotContains(serverConfigurationPath, "this.configuration = config;"); // Check for non-erasable syntax
            }
        }
    }

    @Test(description = "Issue #9816 - a binary request body must be sent as is")
    public void testBinaryRequestBodyIsNotSerialized() throws IOException {
        final Path node = generateBinaryRequestBody("node");
        TestUtils.assertFileContains(node.resolve("http/http.ts"),
                "export type RequestBody = undefined | string | FormData | URLSearchParams | Buffer;");
        TestUtils.assertFileContains(node.resolve("apis/DefaultApi.ts"),
                "requestContext.setHeaderParam(\"Content-Type\", \"application/octet-stream\");",
                "requestContext.setBody(body.data);",
                "requestContext.setHeaderParam(\"Content-Type\", \"image/png\");",
                "requestContext.setBody(body?.data);");
        TestUtils.assertFileNotContains(node.resolve("apis/DefaultApi.ts"), "ObjectSerializer.stringify(");

        final Path browser = generateBinaryRequestBody("browser");
        TestUtils.assertFileContains(browser.resolve("http/http.ts"),
                "export type RequestBody = undefined | string | FormData | URLSearchParams | Blob;");
        TestUtils.assertFileContains(browser.resolve("apis/DefaultApi.ts"),
                "requestContext.setHeaderParam(\"Content-Type\", \"application/octet-stream\");\n        requestContext.setBody(body);",
                "requestContext.setHeaderParam(\"Content-Type\", \"image/png\");\n        requestContext.setBody(body);");
        TestUtils.assertFileNotContains(browser.resolve("apis/DefaultApi.ts"), "ObjectSerializer.stringify(");
    }

    private static Path generateBinaryRequestBody(String platform) throws IOException {
        final File output = Files.createTempDirectory("typescript_binary_body_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript")
                .setInputSpec("src/test/resources/3_0/typescript/binary-request-body.yaml")
                .addAdditionalProperty("platform", platform)
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);
        return output.toPath();
    }
}
