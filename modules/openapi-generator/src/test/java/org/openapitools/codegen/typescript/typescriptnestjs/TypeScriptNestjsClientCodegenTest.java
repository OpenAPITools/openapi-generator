package org.openapitools.codegen.typescript.typescriptnestjs;

import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.PathItem;
import io.swagger.v3.oas.models.media.ComposedSchema;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.responses.ApiResponse;
import io.swagger.v3.oas.models.responses.ApiResponses;
import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.openapitools.codegen.CodegenOperation;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.TypeScriptNestjsClientCodegen;
import org.openapitools.codegen.typescript.TypeScriptGroups;
import org.testng.Assert;
import org.testng.annotations.Test;

import static org.assertj.core.api.Assertions.assertThat;

@Test(groups = {TypeScriptGroups.TYPESCRIPT, TypeScriptGroups.TYPESCRIPT_NESTJS})
public class TypeScriptNestjsClientCodegenTest {
    @Test
    public void testModelFileSuffix() {
        TypeScriptNestjsClientCodegen codegen = new TypeScriptNestjsClientCodegen();
        codegen.additionalProperties().put("modelFileSuffix", "MySuffix");
        codegen.additionalProperties().put("modelSuffix", "MySuffix");
        codegen.processOpts();

        Assert.assertEquals("testNameMySuffix", codegen.toModelFilename("testName"));
    }

    @Test
    public void testOperationIdParser() {
        OpenAPI openAPI = TestUtils.createOpenAPI();
        Operation operation1 = new Operation().operationId("123_test_@#$%_special_tags").responses(new ApiResponses().addApiResponse("201", new ApiResponse().description("OK")));
        openAPI.path("another-fake/dummy/", new PathItem().get(operation1));
        final TypeScriptNestjsClientCodegen codegen = new TypeScriptNestjsClientCodegen();
        codegen.setOpenAPI(openAPI);

        CodegenOperation co1 = codegen.fromOperation("/another-fake/dummy/", "get", operation1, null);
        org.testng.Assert.assertEquals(co1.operationId, "_123testSpecialTags");

    }

    @Test
    public void testSnapshotVersion() {
        OpenAPI openAPI = TestUtils.createOpenAPI();

        TypeScriptNestjsClientCodegen codegen = new TypeScriptNestjsClientCodegen();
        codegen.additionalProperties().put("npmName", "@openapi/typescript-nestjs-petstore");
        codegen.additionalProperties().put("snapshot", true);
        codegen.additionalProperties().put("npmVersion", "1.0.0-SNAPSHOT");
        codegen.processOpts();
        codegen.preprocessOpenAPI(openAPI);

        Assert.assertTrue(codegen.getNpmVersion().matches("^1.0.0-SNAPSHOT.[0-9]{12}$"));

        codegen = new TypeScriptNestjsClientCodegen();
        codegen.additionalProperties().put("npmName", "@openapi/typescript-nestjs-petstore");
        codegen.additionalProperties().put("snapshot", true);
        codegen.additionalProperties().put("npmVersion", "3.0.0-M1");
        codegen.processOpts();
        codegen.preprocessOpenAPI(openAPI);

        Assert.assertTrue(codegen.getNpmVersion().matches("^3.0.0-M1-SNAPSHOT.[0-9]{12}$"));

    }

    @Test
    public void testWithoutSnapshotVersion() {
        OpenAPI openAPI = TestUtils.createOpenAPI();

        TypeScriptNestjsClientCodegen codegen = new TypeScriptNestjsClientCodegen();
        codegen.additionalProperties().put("npmName", "@openapi/typescript-nestjs-petstore");
        codegen.additionalProperties().put("snapshot", false);
        codegen.additionalProperties().put("npmVersion", "1.0.0-SNAPSHOT");
        codegen.processOpts();
        codegen.preprocessOpenAPI(openAPI);

        Assert.assertTrue(codegen.getNpmVersion().matches("^1.0.0-SNAPSHOT$"));

        codegen = new TypeScriptNestjsClientCodegen();
        codegen.additionalProperties().put("npmName", "@openapi/typescript-nestjs-petstore");
        codegen.additionalProperties().put("snapshot", false);
        codegen.additionalProperties().put("npmVersion", "3.0.0-M1");
        codegen.processOpts();
        codegen.preprocessOpenAPI(openAPI);

        Assert.assertTrue(codegen.getNpmVersion().matches("^3.0.0-M1$"));

    }

    @Test
    public void testRemovePrefixSuffix() {
        TypeScriptNestjsClientCodegen codegen = new TypeScriptNestjsClientCodegen();

        // simple noop test
        Assert.assertEquals("TestName", codegen.removeModelPrefixSuffix("TestName"));

        codegen.setModelNamePrefix("abc");
        codegen.setModelNameSuffix("def");
        codegen.additionalProperties().put("modelSuffix", "Ghi");
        codegen.processOpts();

        Assert.assertEquals("TestName", codegen.removeModelPrefixSuffix("TestName"));
        Assert.assertEquals("TestName", codegen.removeModelPrefixSuffix("TestNameGhi"));
        Assert.assertEquals("TestNameghi", codegen.removeModelPrefixSuffix("TestNameghi"));
        Assert.assertEquals("abcTestName", codegen.removeModelPrefixSuffix("abcTestName"));
        Assert.assertEquals("TestName", codegen.removeModelPrefixSuffix("AbcTestName"));
        Assert.assertEquals("AbcTestName", codegen.removeModelPrefixSuffix("AbcAbcTestName"));
        Assert.assertEquals("TestName", codegen.removeModelPrefixSuffix("TestNameDef"));
        Assert.assertEquals("TestNamedef", codegen.removeModelPrefixSuffix("TestNamedef"));
        Assert.assertEquals("TestNamedefghi", codegen.removeModelPrefixSuffix("TestNamedefghi"));
        Assert.assertEquals("TestNameDefghi", codegen.removeModelPrefixSuffix("TestNameDefghi"));
        Assert.assertEquals("TestName", codegen.removeModelPrefixSuffix("TestNameDefGhi"));
    }

    @Test
    public void testSchema() {
        TypeScriptNestjsClientCodegen codegen = new TypeScriptNestjsClientCodegen();

        ComposedSchema composedSchema = new ComposedSchema();

        Schema<Object> schema1 = new Schema<>();
        schema1.set$ref("SchemaOne");
        Schema<Object> schema2 = new Schema<>();
        schema2.set$ref("SchemaTwo");
        Schema<Object> schema3 = new Schema<>();
        schema3.set$ref("SchemaThree");

        composedSchema.addAnyOfItem(schema1);
        composedSchema.addAnyOfItem(schema2);
        composedSchema.addAnyOfItem(schema3);

        String schemaType = codegen.getSchemaType(composedSchema);
        Assert.assertEquals(schemaType, "SchemaOne | SchemaTwo | SchemaThree");
    }

    @Test
    public void testPathPropertyName() throws IOException {
        String inputSpec = "src/test/resources/3_0/typescript-nestjs/runtime-tests.yaml";
        // the placeholder has the name from the spec, the value is read from the sanitized parameter name
        String[] expected = {
                "const localVarPath = `/tokens/{access_token}`",
                ".replace('{access_token}', encodeURIComponent(String(accessToken)));"};

        TestUtils.assertFileContains(generate("nestjs-path-axios", inputSpec).resolve("api/default.service.ts"), expected);
        TestUtils.assertFileContains(generate("nestjs-path-http-client", inputSpec,
                TypeScriptNestjsClientCodegen.HTTP_CLIENT, TypeScriptNestjsClientCodegen.HTTP_CLIENT_NEST).resolve("api/default.service.ts"), expected);
    }

    @Test
    public void testUniqueItemsArraysAreJoined() throws IOException {
        String inputSpec = "src/test/resources/3_0/typescript-nestjs/runtime-tests.yaml";
        // an array with uniqueItems is a Set, and a Set has no join()
        String[] expected = {
                "queryParameters.append('ids', Array.from(ids).join(COLLECTION_FORMATS['csv']));",
                "headers['X-Scopes'] = Array.from(xScopes).join(COLLECTION_FORMATS['csv']);",
                "formParams.append('labels', Array.from(labels).join(COLLECTION_FORMATS['csv']));"};

        TestUtils.assertFileContains(generate("nestjs-unique-items-axios", inputSpec).resolve("api/default.service.ts"), expected);
        TestUtils.assertFileContains(generate("nestjs-unique-items-http-client", inputSpec,
                TypeScriptNestjsClientCodegen.HTTP_CLIENT, TypeScriptNestjsClientCodegen.HTTP_CLIENT_NEST).resolve("api/default.service.ts"), expected);
    }

    @Test
    public void testBooleanOptionsPassedAsStrings() throws IOException {
        // --additional-properties and gradle configOptions pass boolean options as strings
        for (Object option : new Object[]{null, false, "false", true, "true"}) {
            boolean enabled = Boolean.parseBoolean(String.valueOf(option));
            String label = option == null ? "unset" : option + " (" + option.getClass().getSimpleName() + ")";

            File output = Files.createTempDirectory("nestjs-boolean-options").toFile();
            output.deleteOnExit();
            CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("typescript-nestjs")
                    .setInputSpec("src/test/resources/3_0/form-multipart-binary-array.yaml")
                    .setOutputDir(output.getAbsolutePath());
            if (option != null) {
                configurator.addAdditionalProperty(TypeScriptNestjsClientCodegen.WITH_INTERFACES, option);
                configurator.addAdditionalProperty(TypeScriptNestjsClientCodegen.USE_SINGLE_REQUEST_PARAMETER, option);
            }
            new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
            String service = Files.readString(output.toPath().resolve("api/multipart.service.ts"));
            assertThat(output.toPath().resolve("api/multipart.serviceInterface.ts").toFile().exists())
                    .as("interface file, withInterfaces=" + label).isEqualTo(enabled);
            assertThat(service.contains("implements MultipartServiceInterface"))
                    .as("implements clause, withInterfaces=" + label).isEqualTo(enabled);
            assertThat(service.contains("export interface MultipartServiceMultipartArrayRequest"))
                    .as("useSingleRequestParameter=" + label).isEqualTo(enabled);

            output = Files.createTempDirectory("nestjs-tagged-unions").toFile();
            output.deleteOnExit();
            configurator = new CodegenConfigurator()
                    .setGeneratorName("typescript-nestjs")
                    .setInputSpec("src/test/resources/3_0/typescript-angular/composed-schemas.yaml")
                    .setOutputDir(output.getAbsolutePath());
            if (option != null) {
                configurator.addAdditionalProperty(TypeScriptNestjsClientCodegen.TAGGED_UNIONS, option);
            }
            new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
            String model = Files.readString(output.toPath().resolve("model/catInherited.ts"));
            assertThat(model.contains("export interface CatInherited extends PetWithSimpleDiscriminator"))
                    .as("plain interface, taggedUnions=" + label).isEqualTo(!enabled);
        }
    }

    @Test
    public void testTypeOnlyImports() throws IOException {
        // interfaces and type aliases have to be imported with "import type",
        // a plain import of them fails with TS1484 when verbatimModuleSyntax is enabled
        File output = Files.createTempDirectory("nestjs-type-only-imports").toFile();
        output.deleteOnExit();
        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-nestjs")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath())
                .addAdditionalProperty(TypeScriptNestjsClientCodegen.WITH_INTERFACES, true);
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        Path root = output.toPath();

        TestUtils.assertFileContains(root.resolve("api.module.ts"),
                "import { Module, Global } from '@nestjs/common';",
                "import type { DynamicModule, Provider } from '@nestjs/common';",
                "import type { AsyncConfiguration, ConfigurationFactory } from './configuration';");
        TestUtils.assertFileContains(root.resolve("api/pet.service.ts"),
                "import type { ApiResponse } from '../model/apiResponse';",
                "import type { Pet } from '../model/pet';",
                "import type { PetServiceInterface } from './pet.serviceInterface';");
        TestUtils.assertFileContains(root.resolve("api/pet.serviceInterface.ts"),
                "import type { Observable } from 'rxjs';",
                "import type { Pet } from '../model/pet';",
                "import type { Configuration } from '../configuration';");
        TestUtils.assertFileContains(root.resolve("model/pet.ts"),
                "import type { Category } from './category';",
                "import type { Tag } from './tag';");

        // HttpService and Configuration are constructor parameters of decorated classes.
        // Nest resolves them from the emitted decorator metadata, so they have to stay value imports.
        TestUtils.assertFileContains(root.resolve("api.module.ts"),
                "import { HttpModule } from '@nestjs/axios';",
                "import { Configuration } from './configuration';");
        TestUtils.assertFileContains(root.resolve("api/pet.service.ts"),
                "import { HttpService } from '@nestjs/axios';",
                "import { Configuration } from '../configuration';");
        for (String file : new String[]{"api.module.ts", "api/pet.service.ts"}) {
            TestUtils.assertFileNotContains(root.resolve(file),
                    "import type { HttpService }",
                    "import type { Configuration }");
        }

        output = Files.createTempDirectory("nestjs-type-only-imports-v6").toFile();
        output.deleteOnExit();
        configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-nestjs")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath())
                .addAdditionalProperty(TypeScriptNestjsClientCodegen.NEST_VERSION, "6.0.0");
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        root = output.toPath();

        TestUtils.assertFileContains(root.resolve("configuration.ts"),
                "import type { HttpService } from '@nestjs/common';",
                "import type { ModuleMetadata, Type } from '@nestjs/common/interfaces';");
        TestUtils.assertFileContains(root.resolve("api.module.ts"),
                "import { HttpModule, Module, Global } from '@nestjs/common';",
                "import type { DynamicModule, Provider } from '@nestjs/common';");
        TestUtils.assertFileContains(root.resolve("api/pet.service.ts"),
                "import { HttpService, Injectable, Optional } from '@nestjs/common';");
    }

    @Test
    public void testImportFileExtension() throws IOException {
        // an ES module that is compiled with "module: nodenext" needs the file extension in every relative import
        for (String httpClient : new String[]{TypeScriptNestjsClientCodegen.HTTP_CLIENT_AXIOS, TypeScriptNestjsClientCodegen.HTTP_CLIENT_NEST}) {
            Path root = generate("nestjs-import-file-extension", "src/test/resources/3_0/petstore.yaml",
                    TypeScriptNestjsClientCodegen.HTTP_CLIENT, httpClient,
                    TypeScriptNestjsClientCodegen.WITH_INTERFACES, true,
                    TypeScriptNestjsClientCodegen.USE_SINGLE_REQUEST_PARAMETER, true,
                    TypeScriptNestjsClientCodegen.IMPORT_FILE_EXTENSION_SWITCH, ".js");

            TestUtils.assertFileContains(root.resolve("index.ts"),
                    "export * from './api/api.js';",
                    "export * from './model/models.js';",
                    "export * from './api.module.js';");
            TestUtils.assertFileContains(root.resolve("api.module.ts"),
                    "import { Configuration } from './configuration.js';",
                    "import { PetService } from './api/pet.service.js';");
            TestUtils.assertFileContains(root.resolve("api/pet.service.ts"),
                    "import type { Pet } from '../model/pet.js';",
                    "import type { PetServiceInterface } from './pet.serviceInterface.js';",
                    // the import of a package stays as it is
                    "import { Injectable, Optional } from '@nestjs/common';");
            TestUtils.assertFileContains(root.resolve("model/pet.ts"),
                    "import type { Category } from './category.js';");

            // no other relative import or re-export is left without the extension
            List<Path> files;
            try (Stream<Path> paths = Files.walk(root)) {
                files = paths.filter(path -> path.toString().endsWith(".ts")).collect(Collectors.toList());
            }
            for (Path file : files) {
                assertThat(Files.readAllLines(file))
                        .as(file.toString())
                        .filteredOn(line -> line.contains(" from '."))
                        .allMatch(line -> line.matches(".* from '\\.[^']*\\.js';?"));
            }
        }
    }

    @Test
    public void testOneOfModelImportsItsMembersByFile() throws IOException {
        // the model directory has no index file, so every member is imported from its own file
        for (String extension : new String[]{"", ".js"}) {
            Path root = generate("nestjs-one-of", "src/test/resources/3_0/typescript-nestjs/one-of.yaml",
                    TypeScriptNestjsClientCodegen.IMPORT_FILE_EXTENSION_SWITCH, extension);

            TestUtils.assertFileContains(root.resolve("model/pet.ts"),
                    "import type { Cat } from './cat" + extension + "';",
                    "import type { Dog } from './dog" + extension + "';",
                    "export type Pet = Cat | Dog;");
            // an enum is imported like any other model
            TestUtils.assertFileContains(root.resolve("model/petSize.ts"),
                    "import type { Size } from './size" + extension + "';",
                    "export type PetSize = Size | number;");
            // primitive types need no import
            TestUtils.assertFileContains(root.resolve("model/petId.ts"),
                    "export type PetId = number | string;");
            TestUtils.assertFileNotContains(root.resolve("model/petId.ts"),
                    "import ");

            for (String file : new String[]{"model/pet.ts", "model/petSize.ts", "model/petId.ts"}) {
                TestUtils.assertFileNotContains(root.resolve(file), "from './'");
            }
        }
    }

    @Test
    public void testRenamedModelFileIsNamedAfterTheModel() throws IOException {
        // Record is a TypeScript utility type and an identifier can't start with a digit, so both models
        // get the prefix "Model": the file has to be named like the model, the imports are built from its name
        for (String httpClient : new String[]{TypeScriptNestjsClientCodegen.HTTP_CLIENT_AXIOS, TypeScriptNestjsClientCodegen.HTTP_CLIENT_NEST}) {
            Path root = generate("nestjs-renamed-models", "src/test/resources/3_0/typescript-nestjs/renamed-models.yaml",
                    TypeScriptNestjsClientCodegen.HTTP_CLIENT, httpClient);

            TestUtils.assertFileContains(root.resolve("model/modelRecord.ts"),
                    "export interface ModelRecord {",
                    "import type { Model3DScan } from './model3DScan';");
            TestUtils.assertFileContains(root.resolve("model/model3DScan.ts"),
                    "export interface Model3DScan {");
            TestUtils.assertFileContains(root.resolve("model/shelf.ts"),
                    "import type { ModelRecord } from './modelRecord';");
            TestUtils.assertFileContains(root.resolve("model/models.ts"),
                    "export * from './modelRecord';",
                    "export * from './model3DScan';");
            TestUtils.assertFileContains(root.resolve("api/default.service.ts"),
                    "import type { ModelRecord } from '../model/modelRecord';",
                    "import type { Model3DScan } from '../model/model3DScan';");
        }
    }

    @Test
    public void testMappedModelFileIsNamedAfterTheModel() throws IOException {
        // modelNameMappings renames the model, the schema keeps its name
        for (String httpClient : new String[]{TypeScriptNestjsClientCodegen.HTTP_CLIENT_AXIOS, TypeScriptNestjsClientCodegen.HTTP_CLIENT_NEST}) {
            File output = Files.createTempDirectory("nestjs-mapped-model").toFile();
            output.deleteOnExit();
            CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("typescript-nestjs")
                    .setInputSpec("src/test/resources/3_0/typescript-nestjs/renamed-models.yaml")
                    .setOutputDir(output.getAbsolutePath())
                    .addModelNameMapping("Shelf", "Rack")
                    .addAdditionalProperty(TypeScriptNestjsClientCodegen.HTTP_CLIENT, httpClient);
            new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
            Path root = output.toPath();

            TestUtils.assertFileContains(root.resolve("model/rack.ts"),
                    "export interface Rack {");
            TestUtils.assertFileContains(root.resolve("model/modelRecord.ts"),
                    "import type { Rack } from './rack';");
            TestUtils.assertFileContains(root.resolve("api/default.service.ts"),
                    "import type { Rack } from '../model/rack';");
        }
    }

    @Test
    public void testNumberedInlineModelFileIsNamedAfterTheModel() throws IOException {
        // the second inline member is the schema Overlap_oneOf_1 and the model OverlapOneOf1,
        // in kebab-case the two give different file names
        Path root = generate("nestjs-numbered-inline-model", "src/test/resources/3_0/issue_25711.yaml",
                TypeScriptNestjsClientCodegen.FILE_NAMING, "kebab-case");

        TestUtils.assertFileContains(root.resolve("model/overlap-one-of1.ts"),
                "export interface OverlapOneOf1 {");
        TestUtils.assertFileContains(root.resolve("model/overlap.ts"),
                "import type { OverlapOneOf1 } from './overlap-one-of1';");
    }

    @Test
    public void testHttpClientOption() throws IOException {
        Path root = generate("nestjs-http-client", "src/test/resources/3_0/petstore.yaml",
                TypeScriptNestjsClientCodegen.HTTP_CLIENT, TypeScriptNestjsClientCodegen.HTTP_CLIENT_NEST,
                TypeScriptNestjsClientCodegen.NPM_NAME, "@openapitools/typescript-nestjs-petstore");

        TestUtils.assertFileContains(root.resolve("api.module.ts"),
                "import { HttpClientModule } from '@nestjs/http-client';",
                "imports:      [ HttpClientModule.register() ],");
        TestUtils.assertFileContains(root.resolve("configuration.ts"),
                "import type { HttpClient } from '@nestjs/http-client';",
                "httpClient?: HttpClient | undefined;");
        // HttpClient is a constructor parameter of a decorated class, so it has to stay a value import
        TestUtils.assertFileContains(root.resolve("api/pet.service.ts"),
                "import { HttpClient as NestHttpClient } from '@nestjs/http-client';",
                "import type { HttpHeadersInit as NestHttpHeadersInit, HttpRequestOptions as NestHttpRequestOptions, HttpResponse as NestHttpResponse } from '@nestjs/http-client';",
                "constructor(httpClient: NestHttpClient, @Optional() configuration: Configuration) {",
                "public async getPetById(petId: number, getPetByIdOpts?: { config?: Omit<NestHttpRequestOptions, 'responseType'> }): Promise<NestHttpResponse<Pet>> {",
                "const localVarPath = `/pet/{petId}`",
                ".replace('{petId}', encodeURIComponent(String(petId)));",
                "return this.httpClient.get<Pet>(`${this.basePath}${localVarPath}`, {",
                // an operation without a response schema
                "public async deletePet(petId: number, apiKey?: string, deletePetOpts?: { config?: Omit<NestHttpRequestOptions, 'responseType'> }): Promise<NestHttpResponse<void>> {",
                "return this.httpClient.delete<void>(",
                "if (['', '.', '..'].includes(String(petId))) {",
                "query: queryParameters,",
                "headers: this.mergeHeaders(headers, getPetByIdOpts?.config?.headers),",
                // an override is moved behind the header the method has set, so that it wins in any case
                "delete merged[key];\n            merged[key] = value;");
        TestUtils.assertFileContains(root.resolve("package.json"),
                "\"@nestjs/common\": \"^12.0.0\",",
                "\"@nestjs/http-client\": \"^1.0.0\",");
        for (String file : new String[]{"api.module.ts", "configuration.ts", "api/pet.service.ts", "package.json"}) {
            TestUtils.assertFileNotContains(root.resolve(file),
                    "axios", "HttpService", "HttpModule", "Observable", "withCredentials");
        }
    }

    @Test
    public void testHttpClientOptionWithInterfacesAndSingleRequestParameter() throws IOException {
        Path root = generate("nestjs-http-client-echo", "src/test/resources/3_0/echo_api.yaml",
                TypeScriptNestjsClientCodegen.HTTP_CLIENT, TypeScriptNestjsClientCodegen.HTTP_CLIENT_NEST,
                TypeScriptNestjsClientCodegen.WITH_INTERFACES, true,
                TypeScriptNestjsClientCodegen.USE_SINGLE_REQUEST_PARAMETER, true);

        String operation = "testsPathStringPathStringIntegerPathIntegerEnumNonrefStringPathEnumRefStringPath";
        String request = "PathServiceT" + operation.substring(1) + "Request";
        String signature = operation + "(requestParameters: " + request + ", "
                + operation + "Opts?: { config?: Omit<NestHttpRequestOptions, 'responseType'> }): Promise<NestHttpResponse<string>>";
        TestUtils.assertFileContains(root.resolve("api/path.service.ts"),
                "import type { PathServiceInterface } from './path.serviceInterface';",
                "export class PathService implements PathServiceInterface {",
                "public async " + signature + " {");
        TestUtils.assertFileContains(root.resolve("api/path.serviceInterface.ts"),
                "import type { HttpRequestOptions as NestHttpRequestOptions, HttpResponse as NestHttpResponse } from '@nestjs/http-client';",
                "import type { " + request + " } from './path.service';",
                signature + ";");

        // the client reads a file response as an ArrayBuffer, the request options cannot change that
        String fileSignature = "testBinaryGif(testBinaryGifOpts?: { config?: Omit<NestHttpRequestOptions, 'responseType'> }): Promise<NestHttpResponse<ArrayBuffer>>";
        TestUtils.assertFileContains(root.resolve("api/body.service.ts"),
                "public async " + fileSignature + " {",
                "return this.httpClient.post(`${this.basePath}${localVarPath}`, {\n"
                        + "            ...testBinaryGifOpts?.config,\n"
                        + "            responseType: 'arrayBuffer',\n");
        TestUtils.assertFileContains(root.resolve("api/body.serviceInterface.ts"),
                fileSignature + ";");

        // a model is always serialized by the client, a binary body is sent as it is unless the content type is JSON
        TestUtils.assertFileContains(root.resolve("api/body.service.ts"),
                "return this.httpClient.post<Pet>(`${this.basePath}${localVarPath}`, {\n"
                        + "            json: pet,\n",
                "? { body: <any>body }\n"
                        + "                : { json: body }),");

        // only a path parameter can change the endpoint of a request
        TestUtils.assertFileContains(root.resolve("api/path.service.ts"),
                "if (['', '.', '..'].includes(String(pathString))) {",
                "throw new Error('Path parameter pathString was empty, \".\" or \"..\" when calling " + operation + ".');");
        TestUtils.assertFileNotContains(root.resolve("api/body.service.ts"),
                "Path parameter");
    }

    @Test
    public void testHttpClientOptionSendsQueryApiKeyWithoutQueryParams() throws IOException {
        Path root = generate("nestjs-http-client-query-key",
                "src/test/resources/3_0/petstore-with-fake-endpoints-models-for-testing.yaml",
                TypeScriptNestjsClientCodegen.HTTP_CLIENT, TypeScriptNestjsClientCodegen.HTTP_CLIENT_NEST);

        // testClassname has an API key in the query and no query parameter of its own
        TestUtils.assertFileContains(root.resolve("api/fakeClassnameTags123.service.ts"),
                "const queryParameters = new URLSearchParams();",
                "queryParameters.append('api_key_query', this.configuration.apiKeys[\"api_key_query\"]);",
                "return this.httpClient.patch<Client>(`${this.basePath}${localVarPath}`, {\n"
                        + "            query: queryParameters,\n");
    }

    @Test
    public void testHttpClientOptionSendsDeleteBodyAndKeepsModelNames() throws IOException {
        Path root = generate("nestjs-http-client-delete", "src/test/resources/3_0/typescript-nestjs/http-client.yaml",
                TypeScriptNestjsClientCodegen.HTTP_CLIENT, TypeScriptNestjsClientCodegen.HTTP_CLIENT_NEST,
                TypeScriptNestjsClientCodegen.WITH_INTERFACES, true);

        // the schemas have the names of what the service imports from the client, the aliases leave these names to the models
        String signature = "deleteItems(requestBody: Array<string>, "
                + "deleteItemsOpts?: { config?: Omit<NestHttpRequestOptions, 'responseType'> }): Promise<NestHttpResponse<HttpResponse>>";
        TestUtils.assertFileContains(root.resolve("api/items.service.ts"),
                "import { HttpClient as NestHttpClient } from '@nestjs/http-client';",
                "import type { HttpHeadersInit as NestHttpHeadersInit, HttpRequestOptions as NestHttpRequestOptions, HttpResponse as NestHttpResponse } from '@nestjs/http-client';",
                "import type { HttpClient } from '../model/httpClient';",
                "import type { HttpHeadersInit } from '../model/httpHeadersInit';",
                "import type { HttpRequestOptions } from '../model/httpRequestOptions';",
                "import type { HttpResponse } from '../model/httpResponse';",
                "public async " + signature + " {",
                "return this.httpClient.delete<HttpResponse>(`${this.basePath}${localVarPath}`, {\n"
                        + "            json: requestBody,\n");
        TestUtils.assertFileNotContains(root.resolve("api/items.service.ts"),
                ", HttpResponse } from '@nestjs/http-client';");
        TestUtils.assertFileContains(root.resolve("api/items.serviceInterface.ts"),
                "import type { HttpRequestOptions as NestHttpRequestOptions, HttpResponse as NestHttpResponse } from '@nestjs/http-client';",
                "import type { HttpResponse } from '../model/httpResponse';",
                signature + ";");

        // the model Headers has an enum, so the name stands for a value as well
        TestUtils.assertFileContains(root.resolve("api/items.service.ts"),
                "import type { Headers } from '../model/headers';",
                "if (overrides instanceof globalThis.Headers) {");
    }

    @Test
    public void testHttpClientOptionAppliesAccessTokenLast() throws IOException {
        Path root = generate("nestjs-http-client-auth", "src/test/resources/3_0/typescript-nestjs/http-client.yaml",
                TypeScriptNestjsClientCodegen.HTTP_CLIENT, TypeScriptNestjsClientCodegen.HTTP_CLIENT_NEST);

        // deleteItems lists bearer before basic, the access token wins anyway, as in the axios mode
        TestUtils.assertFileContains(root.resolve("api/items.service.ts"),
                "// authentication (basic) required\n"
                        + "        if (this.configuration.username || this.configuration.password) {\n"
                        + "            headers['Authorization'] = 'Basic ' + btoa((this.configuration.username || '') + ':' + (this.configuration.password || ''));\n"
                        + "        }\n"
                        + "\n"
                        + "        // authentication (bearer) required\n"
                        + "        if (this.configuration.accessToken) {\n");
    }

    @Test
    public void testHttpClientOptionConvertsOnlyDatesInQuery() throws IOException {
        Path root = generate("nestjs-http-client-date", "src/test/resources/3_0/echo_api.yaml",
                TypeScriptNestjsClientCodegen.HTTP_CLIENT, TypeScriptNestjsClientCodegen.HTTP_CLIENT_NEST);

        // the parameter is a string by default, and a string has no toISOString()
        TestUtils.assertFileContains(root.resolve("api/query.service.ts"),
                "(<any>datetimeQuery) instanceof Date ? (<any>datetimeQuery).toISOString() : <any>datetimeQuery");
    }

    @Test
    public void testHttpClientOptionRequiresNest11() {
        TypeScriptNestjsClientCodegen codegen = new TypeScriptNestjsClientCodegen();
        codegen.additionalProperties().put(TypeScriptNestjsClientCodegen.HTTP_CLIENT, TypeScriptNestjsClientCodegen.HTTP_CLIENT_NEST);
        codegen.additionalProperties().put(TypeScriptNestjsClientCodegen.NEST_VERSION, "10.0.0");
        assertThat(Assert.expectThrows(IllegalArgumentException.class, codegen::processOpts))
                .hasMessage("Invalid nestVersion '10.0.0'. httpClient=http-client requires NestJS 11 or later");

        for (String nestVersion : new String[]{"11.0.0", "12.0.0"}) {
            codegen = new TypeScriptNestjsClientCodegen();
            codegen.additionalProperties().put(TypeScriptNestjsClientCodegen.HTTP_CLIENT, TypeScriptNestjsClientCodegen.HTTP_CLIENT_NEST);
            codegen.additionalProperties().put(TypeScriptNestjsClientCodegen.NEST_VERSION, nestVersion);
            codegen.processOpts();
            Assert.assertEquals(codegen.additionalProperties().get(TypeScriptNestjsClientCodegen.NEST_VERSION).toString(), nestVersion);
        }

        // without a nestVersion the current major version is used
        codegen = new TypeScriptNestjsClientCodegen();
        codegen.additionalProperties().put(TypeScriptNestjsClientCodegen.HTTP_CLIENT, TypeScriptNestjsClientCodegen.HTTP_CLIENT_NEST);
        codegen.processOpts();
        Assert.assertEquals(codegen.additionalProperties().get(TypeScriptNestjsClientCodegen.NEST_VERSION).toString(), "12.0.0");
        Assert.assertEquals(codegen.additionalProperties().get("useNestHttpClient"), Boolean.TRUE);

        codegen = new TypeScriptNestjsClientCodegen();
        codegen.processOpts();
        Assert.assertEquals(codegen.additionalProperties().get(TypeScriptNestjsClientCodegen.NEST_VERSION).toString(), "8.0.0");
        Assert.assertEquals(codegen.additionalProperties().get("useNestHttpClient"), Boolean.FALSE);
    }

    @Test
    public void testInvalidHttpClientOption() {
        TypeScriptNestjsClientCodegen codegen = new TypeScriptNestjsClientCodegen();
        codegen.additionalProperties().put(TypeScriptNestjsClientCodegen.HTTP_CLIENT, "fetch");
        assertThat(Assert.expectThrows(IllegalArgumentException.class, codegen::processOpts))
                .hasMessage("Invalid httpClient 'fetch'. Must be 'axios' or 'http-client'");
    }

    private Path generate(String name, String inputSpec, Object... additionalProperties) throws IOException {
        File output = Files.createTempDirectory(name).toFile();
        output.deleteOnExit();
        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-nestjs")
                .setInputSpec(inputSpec)
                .setOutputDir(output.getAbsolutePath());
        for (int i = 0; i < additionalProperties.length; i += 2) {
            configurator.addAdditionalProperty((String) additionalProperties[i], additionalProperties[i + 1]);
        }
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        return output.toPath();
    }

    @Test(description = "Issue #18506 - multipart file arrays must use repeated form fields")
    public void testMultipartFileArrayUsesRepeatedFormFields() throws IOException {
        final File output = Files.createTempDirectory("typescript_nestjs_file_array_").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-nestjs")
                .setInputSpec("src/test/resources/3_0/form-multipart-binary-array.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        final String api = Files.readString(output.toPath().resolve("api/multipart.service.ts"));
        final String operation = api.substring(api.indexOf("public multipartArray("), api.indexOf("public multipartExtraAnnotation("));
        assertThat(operation)
                .contains("files.forEach((element) => {", "formParams.append('files', <any>element);")
                .doesNotContain("files.join(");
    }
}
