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
import java.util.Arrays;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;
import java.util.stream.Collectors;
import org.openapitools.codegen.CodegenOperation;
import org.openapitools.codegen.CodegenParameter;
import org.openapitools.codegen.CodegenSecurity;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.TypeScriptNestjsClientCodegen;
import org.openapitools.codegen.model.OperationMap;
import org.openapitools.codegen.model.OperationsMap;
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
    public void testPathPropertyName() {
        TypeScriptNestjsClientCodegen codegen = new TypeScriptNestjsClientCodegen();

        CodegenOperation codegenOperation = new CodegenOperation();

        CodegenParameter pathParam1 = createPathParam("pathParam1", "path_param1");
        CodegenParameter pathParam2 = createPathParam("pathParam2", "pathParam2");

        codegenOperation.httpMethod = "GET";
        codegenOperation.path = "test/{path_param1}/{pathParam2}";
        codegenOperation.allParams.addAll(Arrays.asList(pathParam1, pathParam2));
        codegenOperation.pathParams.addAll(Arrays.asList(pathParam1, pathParam2));

        OperationMap operations = new OperationMap();
        operations.setOperation(codegenOperation);
        operations.setClassname("TestService");

        OperationsMap objs = new OperationsMap();
        objs.setOperation(operations);
        objs.setImports(List.of());

        var res = codegen.postProcessOperationsWithModels(objs, Collections.emptyList());

        Assert.assertEquals(res.getOperations().getOperation().get(0).path,
            "test/${encodeURIComponent(String(pathParam1))}/${encodeURIComponent(String(pathParam2))}");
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
                "import { HttpModule, HttpService } from '@nestjs/axios';",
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
                "import { HttpService, HttpModule, Module, Global } from '@nestjs/common';",
                "import type { DynamicModule, Provider } from '@nestjs/common';");
        TestUtils.assertFileContains(root.resolve("api/pet.service.ts"),
                "import { HttpService, Injectable, Optional } from '@nestjs/common';");
    }

    @Test
    public void testOnlyUsedCodeIsGenerated() throws IOException {
        // a service must only contain what its operations read, everything else fails
        // with TS6133 when noUnusedLocals or noUnusedParameters is enabled
        File output = Files.createTempDirectory("nestjs-unused-code").toFile();
        output.deleteOnExit();
        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("typescript-nestjs")
                .setInputSpec("src/test/resources/3_0/typescript-nestjs/unused-code.yaml")
                .setOutputDir(output.getAbsolutePath())
                .addAdditionalProperty(TypeScriptNestjsClientCodegen.WITH_INTERFACES, true);
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        Path root = output.toPath();

        String rxjsWithFrom = "import { Observable, from, of, switchMap } from 'rxjs';";
        String rxjsWithoutFrom = "import { Observable, of, switchMap } from 'rxjs';";
        String collectionFormats = "import { COLLECTION_FORMATS } from '../variables';";

        // no body and no form, an api key, a query array that is sent as one entry per element
        Path plain = root.resolve("api/plain.service.ts");
        TestUtils.assertFileContains(plain, rxjsWithoutFrom);
        TestUtils.assertFileNotContains(plain, "consumes", "canConsumeForm", "COLLECTION_FORMATS");

        // a body reads the content types, OAuth resolves an access token, the query array is joined
        Path body = root.resolve("api/body.service.ts");
        TestUtils.assertFileContains(body, rxjsWithFrom, collectionFormats,
                "const consumes: string[] = [",
                "this.configuration.selectHeaderContentType(consumes);");
        TestUtils.assertFileNotContains(body, "canConsumeForm");

        // a form without a file never reads the content types
        Path form = root.resolve("api/form.service.ts");
        TestUtils.assertFileContains(form, rxjsWithoutFrom,
                "let formParams: { append(param: string, value: any): void; };");
        TestUtils.assertFileNotContains(form, "consumes", "canConsumeForm", "COLLECTION_FORMATS");
        // the service has one form on a POST and one on a GET. A GET has no body to pass the form in,
        // so only the POST declares and reads convertFormParamsToString
        String formService = Files.readString(form);
        assertThat(TestUtils.countOccurrences(formService, "let formParams: ")).isEqualTo(2);
        assertThat(TestUtils.countOccurrences(formService, "let convertFormParamsToString = false;")).isEqualTo(1);
        assertThat(TestUtils.countOccurrences(formService, "convertFormParamsToString \\? ")).isEqualTo(1);

        // a form with a file reads the content types to pick FormData, a bearer token is an access token,
        // the header array is joined. The service has a second form without a file, which must not add
        // the lines a second time.
        Path file = root.resolve("api/file.service.ts");
        TestUtils.assertFileContains(file, rxjsWithFrom, collectionFormats, "useForm = canConsumeForm;");
        String fileService = Files.readString(file);
        assertThat(TestUtils.countOccurrences(fileService, "let formParams: ")).isEqualTo(2);
        assertThat(TestUtils.countOccurrences(fileService, "const consumes: ")).isEqualTo(1);
        assertThat(TestUtils.countOccurrences(fileService, "const canConsumeForm = ")).isEqualTo(1);
        assertThat(TestUtils.countOccurrences(fileService, "private canConsumeForm\\(")).isEqualTo(1);

        // only the models of the parameters and of the returned response are imported, the service
        // and its interface never name the model of an error response
        for (String suffix : new String[]{".service.ts", ".serviceInterface.ts"}) {
            TestUtils.assertFileContains(root.resolve("api/plain" + suffix),
                    "import type { Plain } from '../model/plain';");
            TestUtils.assertFileNotContains(root.resolve("api/plain" + suffix), "PlainError");
            TestUtils.assertFileContains(root.resolve("api/body" + suffix),
                    "import type { BodyRequest } from '../model/bodyRequest';");
            TestUtils.assertFileContains(root.resolve("api/containers" + suffix),
                    "import type { ListItem } from '../model/listItem';",
                    "import type { MapItem } from '../model/mapItem';",
                    "Array<ListItem>",
                    "{ [key: string]: MapItem; }");
            TestUtils.assertFileNotContains(root.resolve("api/containers" + suffix), "ContainerError");
        }
        // the error models themselves are still generated
        assertThat(root.resolve("model/plainError.ts")).exists();
        assertThat(root.resolve("model/containerError.ts")).exists();

        // none of this relies on suppressing a compiler error
        for (String service : new String[]{"plain", "body", "form", "file", "containers"}) {
            for (String suffix : new String[]{".service.ts", ".serviceInterface.ts"}) {
                TestUtils.assertFileNotContains(root.resolve("api/" + service + suffix),
                        "@ts-ignore", "@ts-expect-error", "@ts-nocheck");
            }
        }

        // Nest injects the constructor parameter of the module by its type, and the leading
        // underscore exempts a parameter that is never read from noUnusedParameters
        TestUtils.assertFileContains(root.resolve("api.module.ts"),
                "constructor( _httpService: HttpService) { }");
    }

    @Test
    public void testUsageFlagsMirrorTemplate() {
        // each flag has to be set exactly when api.service.mustache reads the code it guards

        // the content types: read for a body and for a form with a file, not for a form without one
        CodegenOperation noBody = createOperation();
        CodegenOperation body = createOperation();
        body.bodyParam = createParam("Pet");
        CodegenOperation form = createOperation();
        form.formParams.add(createParam("string"));
        CodegenOperation fileForm = createOperation();
        CodegenParameter file = createParam("Blob");
        file.isFile = true;
        fileForm.formParams.addAll(Arrays.asList(createParam("string"), file));

        assertThat(postProcess(List.of(), noBody, body))
                .containsEntry("hasSomeFormParams", false)
                .containsEntry("hasSomeFileFormParams", false);
        assertThat(postProcess(List.of(), noBody, body, form))
                .containsEntry("hasSomeFormParams", true)
                .containsEntry("hasSomeFileFormParams", false);
        assertThat(postProcess(List.of(), noBody, body, form, fileForm))
                .containsEntry("hasSomeFormParams", true)
                .containsEntry("hasSomeFileFormParams", true);
        assertThat(noBody.vendorExtensions)
                .containsEntry("x-uses-consumes", false)
                .containsEntry("x-has-file-form-params", false);
        assertThat(body.vendorExtensions)
                .containsEntry("x-uses-consumes", true)
                .containsEntry("x-has-file-form-params", false);
        assertThat(form.vendorExtensions)
                .containsEntry("x-uses-consumes", false)
                .containsEntry("x-has-file-form-params", false);
        assertThat(fileForm.vendorExtensions)
                .containsEntry("x-uses-consumes", true)
                .containsEntry("x-has-file-form-params", true);

        // COLLECTION_FORMATS: every header array, and the query and form arrays that are joined
        // instead of being sent as one entry per element
        String collectionFormats = "hasSomeCollectionFormatParams";
        assertThat(serviceFlag(collectionFormats, op -> { }))
                .as("no parameters").isEqualTo(false);
        assertThat(serviceFlag(collectionFormats, op -> op.queryParams.add(createParam("string"))))
                .as("query parameter that is not an array").isEqualTo(false);
        assertThat(serviceFlag(collectionFormats, op -> op.queryParams.add(createArrayParam(true))))
                .as("query array, multi").isEqualTo(false);
        assertThat(serviceFlag(collectionFormats, op -> op.queryParams.add(createArrayParam(false))))
                .as("query array, csv").isEqualTo(true);
        assertThat(serviceFlag(collectionFormats, op -> op.headerParams.add(createParam("string"))))
                .as("header parameter that is not an array").isEqualTo(false);
        assertThat(serviceFlag(collectionFormats, op -> op.headerParams.add(createArrayParam(false))))
                .as("header array").isEqualTo(true);
        assertThat(serviceFlag(collectionFormats, op -> op.formParams.add(createArrayParam(true))))
                .as("form array, multi").isEqualTo(false);
        assertThat(serviceFlag(collectionFormats, op -> op.formParams.add(createArrayParam(false))))
                .as("form array, csv").isEqualTo(true);
        assertThat(serviceFlag(collectionFormats, op -> op.pathParams.add(createArrayParam(false))))
                .as("path array").isEqualTo(false);

        // rxjs from: only a bearer token and OAuth resolve an access token
        CodegenSecurity apiKey = new CodegenSecurity();
        apiKey.isApiKey = true;
        CodegenSecurity basic = new CodegenSecurity();
        basic.isBasic = true;
        basic.isBasicBasic = true;
        basic.isBasicBearer = false;
        CodegenSecurity bearer = new CodegenSecurity();
        bearer.isBasic = true;
        bearer.isBasicBasic = false;
        bearer.isBasicBearer = true;
        CodegenSecurity oauth = new CodegenSecurity();
        oauth.isOAuth = true;

        String accessToken = "hasSomeAccessTokenAuth";
        assertThat(serviceFlag(accessToken, op -> { }))
                .as("no security at all, authMethods is null").isEqualTo(false);
        assertThat(serviceFlag(accessToken, op -> op.authMethods = List.of(apiKey, basic)))
                .as("api key and basic").isEqualTo(false);
        assertThat(serviceFlag(accessToken, op -> op.authMethods = List.of(bearer)))
                .as("bearer").isEqualTo(true);
        assertThat(serviceFlag(accessToken, op -> op.authMethods = List.of(oauth)))
                .as("OAuth").isEqualTo(true);
        assertThat(serviceFlag(accessToken, op -> op.authMethods = List.of(apiKey, bearer)))
                .as("api key and bearer").isEqualTo(true);
    }

    @Test
    public void testImportsOnlyHoldReferencedModels() {
        // api.service.mustache and apiInterface.mustache name a model only through the return type and
        // the types of the parameters, so the import of any other model would never be read
        CodegenOperation operation = createOperation();
        operation.returnType = "Array<Pet>";
        CodegenParameter map = createParam("{ [key: string]: Order; }");
        CodegenParameter union = createParam("Cat | Dog");
        CodegenParameter cookie = createParam("Session");
        operation.allParams.addAll(Arrays.asList(map, union, cookie));
        operation.queryParams.addAll(Arrays.asList(map, union));
        operation.cookieParams.add(cookie);

        CodegenOperation other = createOperation();
        other.returnType = "UserDto";
        CodegenParameter header = createParam("Array<Array<Tag>>");
        other.allParams.add(header);
        other.headerParams.add(header);

        OperationsMap res = postProcess(Arrays.asList(
                // only the model of an error response
                createImport("ApiError"),
                createImport("Cat"),
                createImport("Dog"),
                createImport("Order"),
                createImport("Pet"),
                // Pet is referenced, but a name is only a match as a whole
                createImport("PetDto"),
                createImport("Session"),
                createImport("Tag"),
                // UserDto is referenced, but a name is only a match as a whole
                createImport("User"),
                createImport("UserDto")), operation, other);

        assertThat(res.getImports().stream().map(im -> im.get("classname")).collect(Collectors.toList()))
                .containsExactly("Cat", "Dog", "Order", "Pet", "Session", "Tag", "UserDto");
        assertThat(res.getImports()).allSatisfy(im -> assertThat(im).containsEntry("filename", im.get("import")));
        assertThat(res).containsEntry("hasImport", true);

        // operations that name no model leave nothing to import
        res = postProcess(List.of(createImport("ApiError")), createOperation());

        assertThat(res.getImports()).isEmpty();
        assertThat(res).doesNotContainKey("hasImport");
    }

    private CodegenParameter createPathParam(String paramName, String baseName) {
        CodegenParameter codegenParameter = new CodegenParameter();
        codegenParameter.paramName = paramName;
        codegenParameter.baseName = baseName;
        codegenParameter.dataType = "String";
        codegenParameter.isPathParam = true;
        return codegenParameter;
    }

    private CodegenOperation createOperation() {
        CodegenOperation codegenOperation = new CodegenOperation();
        codegenOperation.httpMethod = "GET";
        codegenOperation.path = "test";
        return codegenOperation;
    }

    private CodegenParameter createParam(String dataType) {
        CodegenParameter codegenParameter = new CodegenParameter();
        codegenParameter.paramName = "param";
        codegenParameter.baseName = "param";
        codegenParameter.dataType = dataType;
        return codegenParameter;
    }

    private CodegenParameter createArrayParam(boolean isCollectionFormatMulti) {
        CodegenParameter codegenParameter = createParam("Array<string>");
        codegenParameter.isArray = true;
        codegenParameter.isCollectionFormatMulti = isCollectionFormatMulti;
        return codegenParameter;
    }

    private Map<String, String> createImport(String classname) {
        Map<String, String> im = new LinkedHashMap<>();
        im.put("import", "model/" + classname);
        im.put("classname", classname);
        return im;
    }

    /**
     * Runs the operations of one service through the generator, the way DefaultGenerator hands them over.
     */
    private OperationsMap postProcess(List<Map<String, String>> imports, CodegenOperation... codegenOperations) {
        OperationMap operations = new OperationMap();
        operations.setOperation(Arrays.asList(codegenOperations));
        operations.setClassname("TestService");

        OperationsMap objs = new OperationsMap();
        objs.setOperation(operations);
        objs.setImports(imports);
        if (!imports.isEmpty()) {
            objs.put("hasImport", true);
        }

        return new TypeScriptNestjsClientCodegen().postProcessOperationsWithModels(objs, Collections.emptyList());
    }

    /**
     * Returns a flag of a service that has an operation without anything and the given one.
     */
    private Object serviceFlag(String flag, Consumer<CodegenOperation> setUp) {
        CodegenOperation codegenOperation = createOperation();
        setUp.accept(codegenOperation);
        return postProcess(List.of(), createOperation(), codegenOperation).get(flag);
    }

}
