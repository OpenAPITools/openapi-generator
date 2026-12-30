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

package org.openapitools.codegen.kotlin;

import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.media.*;
import org.antlr.v4.runtime.CharStreams;
import org.antlr.v4.runtime.CommonTokenStream;
import org.antlr.v4.runtime.tree.ParseTree;
import org.antlr.v4.runtime.tree.ParseTreeWalker;
import org.openapitools.codegen.*;
import org.openapitools.codegen.antlr4.KotlinLexer;
import org.openapitools.codegen.antlr4.KotlinParser;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.KotlinClientCodegen;
import org.openapitools.codegen.testutils.ConfigAssert;
import org.testng.Assert;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

import static org.openapitools.codegen.CodegenConstants.*;
import static org.openapitools.codegen.languages.KotlinClientCodegen.*;

@SuppressWarnings("static-method")
public class KotlinClientCodegenModelTest {

    private static final String KOTLIN_GENERATOR = "kotlin";

    private Schema<?> getArrayTestSchema() {
        return new ObjectSchema()
                .description("a sample model")
                .addProperties("id", new IntegerSchema().format("int64"))
                .addProperties("examples", new ArraySchema().items(new StringSchema()))
                .addRequiredItem("id");
    }

    private Schema<?> getSimpleSchema() {
        return new ObjectSchema()
                .description("a sample model")
                .addProperties("id", new IntegerSchema().format("int64"))
                .addProperties("name", new StringSchema())
                .addProperties("createdAt", new DateTimeSchema())
                .addRequiredItem("id")
                .addRequiredItem("name");
    }

    private Schema<?> getMapSchema() {
        return new ObjectSchema()
                .description("a sample model")
                .addProperties("mapping", new MapSchema()
                        .additionalProperties(new StringSchema()));
    }

    private Schema<?> getComplexSchema() {
        return new ObjectSchema()
                .description("a sample model")
                .addProperties("child", new ObjectSchema().$ref("#/components/schemas/Child"));
    }

    @Test(description = "convert a simple model")
    public void simpleModelTest() {
        final Schema<?> schema = getSimpleSchema();
        final DefaultCodegen codegen = new KotlinClientCodegen();
        codegen.processOpts();

        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", schema);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("sample", schema);

        Assert.assertEquals(cm.name, "sample");
        Assert.assertEquals(cm.classname, "Sample");
        Assert.assertEquals(cm.description, "a sample model");
        Assert.assertEquals(cm.vars.size(), 3);

        final CodegenProperty property1 = cm.vars.get(0);
        Assert.assertEquals(property1.baseName, "id");
        Assert.assertEquals(property1.dataType, "kotlin.Long");
        Assert.assertEquals(property1.name, "id");
        Assert.assertEquals(property1.defaultValue, null);
        Assert.assertEquals(property1.baseType, "kotlin.Long");
        Assert.assertTrue(property1.required);
        Assert.assertTrue(property1.isPrimitiveType);
        Assert.assertFalse(property1.isContainer);

        final CodegenProperty property2 = cm.vars.get(1);
        Assert.assertEquals(property2.baseName, "name");
        Assert.assertEquals(property2.dataType, "kotlin.String");
        Assert.assertEquals(property2.name, "name");
        Assert.assertEquals(property2.defaultValue, null);
        Assert.assertEquals(property2.baseType, "kotlin.String");
        Assert.assertTrue(property2.required);
        Assert.assertTrue(property2.isPrimitiveType);
        Assert.assertFalse(property2.isContainer);

        final CodegenProperty property3 = cm.vars.get(2);
        Assert.assertEquals(property3.baseName, "createdAt");
        Assert.assertEquals(property3.dataType, "java.time.OffsetDateTime");
        Assert.assertEquals(property3.name, "createdAt");
        Assert.assertEquals(property3.defaultValue, null);
        Assert.assertEquals(property3.baseType, "java.time.OffsetDateTime");
        Assert.assertFalse(property3.required);
        Assert.assertFalse(property3.isContainer);
    }

    @Test(description = "convert a simple model: threetenbp")
    public void selectDateLibraryAsThreetenbp() {
        final Schema<?> schema = getSimpleSchema();
        final KotlinClientCodegen codegen = new KotlinClientCodegen();
        codegen.setDateLibrary(KotlinClientCodegen.DateLibrary.THREETENBP.value);
        codegen.processOpts();

        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", schema);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("sample", schema);

        final CodegenProperty property3 = cm.vars.get(2);
        Assert.assertEquals(property3.baseName, "createdAt");
        Assert.assertEquals(property3.dataType, "org.threeten.bp.OffsetDateTime");
        Assert.assertEquals(property3.name, "createdAt");
        Assert.assertEquals(property3.defaultValue, null);
        Assert.assertEquals(property3.baseType, "org.threeten.bp.OffsetDateTime");
        Assert.assertFalse(property3.required);
        Assert.assertFalse(property3.isContainer);
    }

    @Test(description = "convert a simple model: threetenbp-localdatetime")
    public void selectDateLibraryAsThreetenbpLocalDateTime() {
        final Schema<?> schema = getSimpleSchema();
        final KotlinClientCodegen codegen = new KotlinClientCodegen();
        String value = KotlinClientCodegen.DateLibrary.THREETENBP_LOCALDATETIME.value;
        Assert.assertEquals(value, "threetenbp-localdatetime");
        codegen.setDateLibrary(KotlinClientCodegen.DateLibrary.THREETENBP_LOCALDATETIME.value);
        codegen.processOpts();

        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", schema);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("sample", schema);

        final CodegenProperty property3 = cm.vars.get(2);
        Assert.assertEquals(property3.baseName, "createdAt");
        Assert.assertEquals(property3.dataType, "org.threeten.bp.LocalDateTime");
        Assert.assertEquals(property3.name, "createdAt");
        Assert.assertEquals(property3.defaultValue, null);
        Assert.assertEquals(property3.baseType, "org.threeten.bp.LocalDateTime");
        Assert.assertFalse(property3.required);
        Assert.assertFalse(property3.isContainer);
    }

    @Test(description = "convert a simple model: date string")
    public void selectDateLibraryAsString() {
        final Schema<?> schema = getSimpleSchema();
        final KotlinClientCodegen codegen = new KotlinClientCodegen();
        codegen.setDateLibrary(KotlinClientCodegen.DateLibrary.STRING.value);
        codegen.processOpts();

        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", schema);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("sample", schema);

        final CodegenProperty property3 = cm.vars.get(2);
        Assert.assertEquals(property3.baseName, "createdAt");
        Assert.assertEquals(property3.dataType, "kotlin.String");
        Assert.assertEquals(property3.name, "createdAt");
        Assert.assertEquals(property3.defaultValue, null);
        Assert.assertEquals(property3.baseType, "kotlin.String");
        Assert.assertFalse(property3.required);
        Assert.assertFalse(property3.isContainer);
    }

    @Test(description = "convert a simple model: date java8")
    public void selectDateLibraryAsJava8() {
        final Schema<?> schema = getSimpleSchema();
        final KotlinClientCodegen codegen = new KotlinClientCodegen();
        codegen.setDateLibrary(KotlinClientCodegen.DateLibrary.JAVA8.value);
        codegen.processOpts();

        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", schema);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("sample", schema);

        final CodegenProperty property3 = cm.vars.get(2);
        Assert.assertEquals(property3.baseName, "createdAt");
        Assert.assertEquals(property3.dataType, "java.time.OffsetDateTime");
        Assert.assertEquals(property3.name, "createdAt");
        Assert.assertEquals(property3.defaultValue, null);
        Assert.assertEquals(property3.baseType, "java.time.OffsetDateTime");
        Assert.assertFalse(property3.required);
        Assert.assertFalse(property3.isContainer);
    }

    @Test(description = "convert a simple model: date java8-localdatetime")
    public void selectDateLibraryAsJava8LocalDateTime() {
        final Schema<?> schema = getSimpleSchema();
        final KotlinClientCodegen codegen = new KotlinClientCodegen();
        String value = KotlinClientCodegen.DateLibrary.JAVA8_LOCALDATETIME.value;
        Assert.assertEquals(value, "java8-localdatetime");
        codegen.setDateLibrary(KotlinClientCodegen.DateLibrary.JAVA8_LOCALDATETIME.value);
        codegen.processOpts();

        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", schema);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("sample", schema);

        final CodegenProperty property3 = cm.vars.get(2);
        Assert.assertEquals(property3.baseName, "createdAt");
        Assert.assertEquals(property3.dataType, "java.time.LocalDateTime");
        Assert.assertEquals(property3.name, "createdAt");
        Assert.assertEquals(property3.defaultValue, null);
        Assert.assertEquals(property3.baseType, "java.time.LocalDateTime");
        Assert.assertFalse(property3.required);
        Assert.assertFalse(property3.isContainer);
    }

    @Test(description = "convert a model with array property to default kotlin.Array")
    public void arrayPropertyTest() {
        final Schema<?> model = getArrayTestSchema();

        final DefaultCodegen codegen = new KotlinClientCodegen();
        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", model);
        codegen.setOpenAPI(openAPI);
        final CodegenModel generated = codegen.fromModel("sample", model);

        Assert.assertEquals(generated.name, "sample");
        Assert.assertEquals(generated.classname, "Sample");
        Assert.assertEquals(generated.description, "a sample model");
        Assert.assertEquals(generated.vars.size(), 2);

        final CodegenProperty property = generated.vars.get(1);
        Assert.assertEquals(property.baseName, "examples");
        Assert.assertEquals(property.getter, "getExamples");
        Assert.assertEquals(property.setter, "setExamples");
        Assert.assertEquals(property.dataType, "kotlin.Array<kotlin.String>");
        Assert.assertEquals(property.name, "examples");
        Assert.assertEquals(property.defaultValue, null);
        Assert.assertEquals(property.baseType, "kotlin.Array");
        Assert.assertEquals(property.containerType, "array");
        Assert.assertFalse(property.required);
        Assert.assertTrue(property.isContainer);
    }

    @Test(description = "convert a model with array property to a kotlin.collections.List")
    public void listPropertyTest() {
        final Schema<?> model = getArrayTestSchema();

        final KotlinClientCodegen codegen = new KotlinClientCodegen();
        codegen.setCollectionType(KotlinClientCodegen.CollectionType.LIST.value);
        codegen.processOpts();
        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", model);
        codegen.setOpenAPI(openAPI);
        final CodegenModel generated = codegen.fromModel("sample", model);

        Assert.assertEquals(generated.name, "sample");
        Assert.assertEquals(generated.classname, "Sample");
        Assert.assertEquals(generated.description, "a sample model");
        Assert.assertEquals(generated.vars.size(), 2);

        final CodegenProperty property = generated.vars.get(1);
        Assert.assertEquals(property.baseName, "examples");
        Assert.assertEquals(property.getter, "getExamples");
        Assert.assertEquals(property.setter, "setExamples");
        Assert.assertEquals(property.dataType, "kotlin.collections.List<kotlin.String>");
        Assert.assertEquals(property.name, "examples");
        Assert.assertEquals(property.defaultValue, null);
        Assert.assertEquals(property.baseType, "kotlin.collections.List");
        Assert.assertEquals(property.containerType, "array");
        Assert.assertFalse(property.required);
        Assert.assertTrue(property.isContainer);
    }

    @Test(description = "Issue #25471: preserve nullability of items in nested arrays")
    public void nestedNullableArrayItemsPreserveNullability() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .addAdditionalProperty("collectionType", "list")
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "kotlinx_serialization")
                .setInputSpec("src/test/resources/bugs/kotlin/issue_25471_nested_nullable.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        new DefaultGenerator()
                .opts(configurator.toClientOptInput())
                .generate();

        Path boardModel = modelPath(output, "Board");

        TestUtils.assertFileContains(boardModel,
            "val column: kotlin.collections.List<Note?>",
            "val grid: kotlin.collections.List<@Contextual kotlin.collections.List<Note?>>"
        );
    }

    @Test(description = "convert a model with a map property")
    public void mapPropertyTest() {
        final Schema<?> schema = getMapSchema();
        final DefaultCodegen codegen = new KotlinClientCodegen();
        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", schema);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("sample", schema);

        Assert.assertEquals(cm.name, "sample");
        Assert.assertEquals(cm.classname, "Sample");
        Assert.assertEquals(cm.description, "a sample model");
        Assert.assertEquals(cm.vars.size(), 1);

        final CodegenProperty property1 = cm.vars.get(0);
        Assert.assertEquals(property1.baseName, "mapping");
        Assert.assertEquals(property1.dataType, "kotlin.collections.Map<kotlin.String, kotlin.String>");
        Assert.assertEquals(property1.name, "mapping");
        Assert.assertEquals(property1.baseType, "kotlin.collections.Map");
        Assert.assertEquals(property1.containerType, "map");
        Assert.assertFalse(property1.required);
        Assert.assertTrue(property1.isContainer);
        Assert.assertTrue(property1.isPrimitiveType);
    }

    @Test(description = "convert a model with complex property")
    public void complexPropertyTest() {
        final Schema<?> schema = getComplexSchema();
        final DefaultCodegen codegen = new KotlinClientCodegen();
        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", schema);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("sample", schema);

        Assert.assertEquals(cm.name, "sample");
        Assert.assertEquals(cm.classname, "Sample");
        Assert.assertEquals(cm.description, "a sample model");
        Assert.assertEquals(cm.vars.size(), 1);

        final CodegenProperty property1 = cm.vars.get(0);
        Assert.assertEquals(property1.baseName, "child");
        Assert.assertEquals(property1.dataType, "Child");
        Assert.assertEquals(property1.name, "child");
        Assert.assertEquals(property1.baseType, "Child");
        Assert.assertFalse(property1.required);
        Assert.assertFalse(property1.isContainer);
    }

    @DataProvider(name = "modelNames")
    public static Object[][] modelNames() {
        return new Object[][]{
                {"TestNs.TestClass", new ModelNameTest("TestNs.TestClass", "TestNsTestClass")},
                {"$", new ModelNameTest("$", "Dollar")},
                {"for", new ModelNameTest("`for`", "For")},
                {"One<Two", new ModelNameTest("One<Two", "OneLessThanTwo")},
                {"One-Two", new ModelNameTest("One-Two", "OneTwo")},
                {"this is a test", new ModelNameTest("this is a test", "ThisIsATest")}
        };
    }

    @Test(dataProvider = "modelNames", description = "sanitize model names")
    public void sanitizeModelNames(final String name, final ModelNameTest testCase) {
        final Schema<?> schema = getComplexSchema();
        final DefaultCodegen codegen = new KotlinClientCodegen();
        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema(name, schema);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel(name, schema);

        Assert.assertEquals(cm.name, testCase.expectedName);
        Assert.assertEquals(cm.classname, testCase.expectedClassName);
    }

    @Test
    public void testNativeClientExplodedQueryParamObject() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(CodegenConstants.API_PACKAGE, "xyz.abcdef.api");

        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setLibrary("jvm-retrofit2")
                .setAdditionalProperties(properties)
                .setInputSpec("src/test/resources/3_0/issue4808.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(clientOptInput).generate();

        Assert.assertEquals(files.size(), 34);
        TestUtils.assertFileContains(Paths.get(output + "/src/main/kotlin/xyz/abcdef/api/DefaultApi.kt"),
                "fun getSomeValue(@Query(\"since\") since: kotlin.String? = null, @Query(\"sinceBuild\") sinceBuild: kotlin.String? = null, @Query(\"maxBuilds\") maxBuilds: kotlin.Int? = null, @Query(\"maxWaitSecs\") maxWaitSecs: kotlin.Int? = null)"
        );
    }

    @Test
    public void testOmitGradleWrapperDoesNotGenerateWrapper() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        String path = output.getAbsolutePath();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setInputSpec("src/test/resources/3_0/ping.yaml")
                .addAdditionalProperty("omitGradleWrapper", true)
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));
        DefaultGenerator generator = new DefaultGenerator();

        generator.opts(configurator.toClientOptInput()).generate();

        TestUtils.assertFileNotExists(Paths.get(path, "gradlew"));
        TestUtils.assertFileNotExists(Paths.get(path, "gradlew.bat"));
        TestUtils.assertFileNotExists(Paths.get(path, "gradle", "wrapper", "gradle-wrapper.properties"));
        TestUtils.assertFileNotExists(Paths.get(path, "gradle", "wrapper", "gradle-wrapper.jar"));
    }

    @Test
    public void testFailOnUnknownPropertiesAdditionalProperty() {
        final KotlinClientCodegen codegen = new KotlinClientCodegen();

        // Default case, nothing provided
        codegen.processOpts();

        ConfigAssert configAssert = new ConfigAssert(codegen.additionalProperties());
        // Default to false
        configAssert.assertValue(KotlinClientCodegen.FAIL_ON_UNKNOWN_PROPERTIES, codegen::isFailOnUnknownProperties, Boolean.FALSE);

        // Provide true
        codegen.additionalProperties().put(KotlinClientCodegen.FAIL_ON_UNKNOWN_PROPERTIES, true);
        codegen.processOpts();

        // Should be true
        configAssert.assertValue(KotlinClientCodegen.FAIL_ON_UNKNOWN_PROPERTIES, codegen::isFailOnUnknownProperties, Boolean.TRUE);

        // Provide false
        codegen.additionalProperties().put(KotlinClientCodegen.FAIL_ON_UNKNOWN_PROPERTIES, false);
        codegen.processOpts();

        // Should be false
        configAssert.assertValue(KotlinClientCodegen.FAIL_ON_UNKNOWN_PROPERTIES, codegen::isFailOnUnknownProperties, Boolean.FALSE);
    }

    @Test
    public void testBooleanAdditionalProperties() {
        final KotlinClientCodegen codegen = new KotlinClientCodegen();

        // Default to false
        codegen.additionalProperties().put(KotlinClientCodegen.USE_COROUTINES, "false");
        codegen.additionalProperties().put(KotlinClientCodegen.USE_RX_JAVA3, "false");
        codegen.additionalProperties().put(KotlinClientCodegen.OMIT_GRADLE_WRAPPER, "false");
        codegen.additionalProperties().put(KotlinClientCodegen.USE_SPRING_BOOT3, "false");
        codegen.additionalProperties().put(KotlinClientCodegen.MAP_FILE_BINARY_TO_BYTE_ARRAY, "false");
        codegen.additionalProperties().put(KotlinClientCodegen.GENERATE_ONEOF_ANYOF_WRAPPERS, "false");
        codegen.additionalProperties().put(KotlinClientCodegen.FAIL_ON_UNKNOWN_PROPERTIES, "false");

        codegen.processOpts();

        // Should be false
        Assert.assertFalse((Boolean) codegen.additionalProperties().get(KotlinClientCodegen.USE_COROUTINES));
        Assert.assertFalse((Boolean) codegen.additionalProperties().get(KotlinClientCodegen.USE_RX_JAVA3));
        Assert.assertFalse((Boolean) codegen.additionalProperties().get(KotlinClientCodegen.OMIT_GRADLE_WRAPPER));
        Assert.assertFalse((Boolean) codegen.additionalProperties().get(KotlinClientCodegen.USE_SPRING_BOOT3));
        Assert.assertFalse((Boolean) codegen.additionalProperties().get(KotlinClientCodegen.MAP_FILE_BINARY_TO_BYTE_ARRAY));
        Assert.assertFalse((Boolean) codegen.additionalProperties().get(KotlinClientCodegen.GENERATE_ONEOF_ANYOF_WRAPPERS));
        Assert.assertFalse((Boolean) codegen.additionalProperties().get(KotlinClientCodegen.FAIL_ON_UNKNOWN_PROPERTIES));

        // Default to true
        codegen.additionalProperties().put(KotlinClientCodegen.USE_COROUTINES, "true"); // these are exclusive
        codegen.additionalProperties().remove(KotlinClientCodegen.USE_RX_JAVA3); // these are exclusive
        codegen.additionalProperties().put(KotlinClientCodegen.OMIT_GRADLE_WRAPPER, "true");
        codegen.additionalProperties().put(KotlinClientCodegen.USE_SPRING_BOOT3, "true");
        codegen.additionalProperties().put(KotlinClientCodegen.MAP_FILE_BINARY_TO_BYTE_ARRAY, "true");
        codegen.additionalProperties().put(KotlinClientCodegen.GENERATE_ONEOF_ANYOF_WRAPPERS, "true");
        codegen.additionalProperties().put(KotlinClientCodegen.FAIL_ON_UNKNOWN_PROPERTIES, "true");

        codegen.processOpts();

        // Should be true
        Assert.assertTrue((Boolean) codegen.additionalProperties().get(KotlinClientCodegen.USE_COROUTINES));
        Assert.assertTrue((Boolean) codegen.additionalProperties().get(KotlinClientCodegen.OMIT_GRADLE_WRAPPER));
        Assert.assertTrue((Boolean) codegen.additionalProperties().get(KotlinClientCodegen.USE_SPRING_BOOT3));
        Assert.assertTrue((Boolean) codegen.additionalProperties().get(KotlinClientCodegen.MAP_FILE_BINARY_TO_BYTE_ARRAY));
        Assert.assertTrue((Boolean) codegen.additionalProperties().get(KotlinClientCodegen.GENERATE_ONEOF_ANYOF_WRAPPERS));
        Assert.assertTrue((Boolean) codegen.additionalProperties().get(KotlinClientCodegen.FAIL_ON_UNKNOWN_PROPERTIES));
    }

    @DataProvider(name = "gsonClientLibraries")
    public Object[][] pathResponses() {
        return new Object[][]{
                {ClientLibrary.JVM_KTOR},
                {ClientLibrary.JVM_OKHTTP4},
                {ClientLibrary.JVM_RETROFIT2},
                {ClientLibrary.MULTIPLATFORM},
                {ClientLibrary.JVM_VOLLEY},
                {ClientLibrary.JVM_VERTX}
        };
    }

    @Test(dataProvider = "gsonClientLibraries")
    public void testLocalVariablesUseSanitizedDataTypeNamesForOneOfProperty_19942(ClientLibrary clientLibrary) throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        String path = output.getAbsolutePath();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setLibrary(clientLibrary.getLibraryName())
                .setInputSpec("src/test/resources/3_0/issue_19942.json")
                .addAdditionalProperty("omitGradleWrapper", true)
                .addAdditionalProperty("serializationLibrary", "gson")
                .addAdditionalProperty("dateLibrary", "kotlinx-datetime")
                .addAdditionalProperty("useSpringBoot3", "true")
                .addAdditionalProperty("generateOneOfAnyOfWrappers", true)
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));
        DefaultGenerator generator = new DefaultGenerator();

        generator.opts(configurator.toClientOptInput()).generate();

        TestUtils.assertFileNotContains(Paths.get(path + "/src/" + clientLibrary.getSourceRoot() + "/org/openapitools/client/models/ObjectWithComplexOneOfId.kt"),
                "val adapterkotlin.String", "val adapterjava.math.BigDecimal");
    }

    @Test(dataProvider = "gsonClientLibraries")
    public void testLocalVariablesUseSanitizedDataTypeNamesForAnyOfProperty_19942(ClientLibrary clientLibrary) throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        String path = output.getAbsolutePath();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setLibrary(clientLibrary.getLibraryName())
                .setInputSpec("src/test/resources/3_0/issue_19942.json")
                .addAdditionalProperty("omitGradleWrapper", true)
                .addAdditionalProperty("serializationLibrary", "gson")
                .addAdditionalProperty("dateLibrary", "kotlinx-datetime")
                .addAdditionalProperty("useSpringBoot3", "true")
                .addAdditionalProperty("generateOneOfAnyOfWrappers", true)
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));
        DefaultGenerator generator = new DefaultGenerator();

        generator.opts(configurator.toClientOptInput()).generate();

        TestUtils.assertFileNotContains(Paths.get(path + "/src/" + clientLibrary.getSourceRoot() + "/org/openapitools/client/models/ObjectWithComplexAnyOfId.kt"),
                "val adapterkotlin.String", "val adapterjava.math.BigDecimal");
    }

    @Test(description = "gson anyOf/oneOf wrappers for [number, string] compile")
    public void testGsonAnyOfOneOfNumberStringWrappersCompile() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setLibrary(ClientLibrary.JVM_RETROFIT2.getLibraryName())
                .setInputSpec("src/test/resources/3_0/kotlin/issue25452-anyof-oneof-number.yaml")
                .addAdditionalProperty("omitGradleWrapper", true)
                .addAdditionalProperty("serializationLibrary", "gson")
                .addAdditionalProperty("generateOneOfAnyOfWrappers", true)
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        List<File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate();

        Path modelsDir = modelPath(output, "AnyOfValue").getParent();
        List<String> sources = files.stream()
                .filter(file -> file.toPath().startsWith(modelsDir) && file.getName().endsWith(".kt"))
                .map(File::getAbsolutePath)
                .collect(java.util.stream.Collectors.toList());
        Assert.assertFalse(sources.isEmpty(), "no model sources generated");

        ClassLoader compiled = KotlinTestUtils.buildModule(sources, getClass().getClassLoader());
        try {
            compiled.loadClass("org.openapitools.client.models.AnyOfValue");
            compiled.loadClass("org.openapitools.client.models.OneOfValue");
        } catch (ClassNotFoundException e) {
            Assert.fail("compiled wrapper class not found", e);
        }
    }

    @Test(description = "Issue #20960")
    private void givenSchemaObjectPropertyNameContainsDollarSignWhenGenerateThenDollarSignIsProperlyEscapedInAnnotation() throws Exception {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        KotlinClientCodegen codegen = new KotlinClientCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        Map<String, Object> properties = new HashMap<>();
//        properties.put(CodegenConstants.LIBRARY, ClientLibrary.JVM_KTOR);
        properties.put(CodegenConstants.ENUM_PROPERTY_NAMING, CodegenConstants.ENUM_PROPERTY_NAMING_TYPE.UPPERCASE.toString());
        properties.put(SERIALIZATION_LIBRARY, KotlinClientCodegen.SERIALIZATION_LIBRARY_TYPE.gson.toString());
        properties.put(GENERATE_ONEOF_ANYOF_WRAPPERS, true);
        properties.put(API_PACKAGE, "com.toasttab.service.scim.api");
        properties.put(MODEL_PACKAGE, "com.toasttab.service.scim.models");
        properties.put(PACKAGE_NAME, "com.toasttab.service.scim");
        codegen.additionalProperties().putAll(properties);

        new DefaultGenerator().opts(new ClientOptInput()
                        .openAPI(TestUtils.parseSpec("src/test/resources/3_1/issue_20960.yaml"))
                        .config(codegen))
                .generate();

        String outputPath = output.getAbsolutePath() + "/src/main/kotlin/com/toasttab/service/scim";
        Path baseGroupModel = Paths.get(outputPath + "/models/BaseGroupMembersInner.kt");
        String baseGroupModelContent = Files.readString(baseGroupModel);
        KotlinLexer kotlinLexer = new KotlinLexer(CharStreams.fromString(baseGroupModelContent));
        KotlinTestUtils.SyntaxErrorListener syntaxErrorListener = new KotlinTestUtils.SyntaxErrorListener();
        kotlinLexer.addErrorListener(syntaxErrorListener);
        CommonTokenStream commonTokenStream = new CommonTokenStream(kotlinLexer);
        KotlinParser kotlinParser = new KotlinParser(commonTokenStream);
        kotlinParser.addErrorListener(syntaxErrorListener);
        ParseTree parseTree = kotlinParser.kotlinFile();
        ParseTreeWalker parseTreeWalker = new ParseTreeWalker();
        KotlinTestUtils.CustomKotlinParseListener customKotlinParseListener = new KotlinTestUtils.CustomKotlinParseListener();
        parseTreeWalker.walk(customKotlinParseListener, parseTree);
        Assert.assertEquals(syntaxErrorListener.getSyntaxErrorCount(), 0);
        Assert.assertEquals(customKotlinParseListener.getStringReferenceCount(), 0);
    }

    @Test(description = "add override on reference specialisation")
    public void polymorphicReferenceOverrides() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();
//        File output = Paths.get("/Users/sylvain_maillard/workspaces/openapi-generator/modules/openapi-generator/target/test").toFile();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setInputSpec("src/test/resources/3_1/issue_22216.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(clientOptInput).generate();

        Assert.assertEquals(files.size(), 39);

        final Path carFile = Paths.get(output + "/src/main/kotlin/org/openapitools/client/models/Car.kt");
        final Path vehicleFile = Paths.get(output + "/src/main/kotlin/org/openapitools/client/models/Vehicle.kt");
        // file should contain override keyword for inherited properties ref
        TestUtils.assertFileContains(carFile, "override val requiredProperty: kotlin.String,");
        TestUtils.assertFileContains(carFile, "override val optionalProperty: kotlin.String? = null");
        // file should not contain override keyword for own properties
        TestUtils.assertFileNotContains(carFile, "override val color: kotlin.String? = null");
    }

    @Test(description = "generate polymorphic kotlinx_serialization model")
    public void polymorphicKotlinxSerialization() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setLibrary("jvm-retrofit2")
                .setAdditionalProperties(new HashMap<>() {{
                    put(CodegenConstants.SERIALIZATION_LIBRARY, "kotlinx_serialization");
                    put(CodegenConstants.MODEL_PACKAGE, "xyz.abcdef.model");
                }})
                .setInputSpec("src/test/resources/3_0/kotlin/polymorphism.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(clientOptInput).generate();

        Assert.assertEquals(files.size(), 37); // including AnyAdapter.kt

        final Path animalKt = Paths.get(output + "/src/main/kotlin/xyz/abcdef/model/Animal.kt");
        // base doesn't contain discriminator
        TestUtils.assertFileNotContains(animalKt, "val discriminator");
        // base is sealed class
        TestUtils.assertFileContains(animalKt, "sealed class Animal");
        // base properties are abstract
        TestUtils.assertFileContains(animalKt, "abstract val id");
        TestUtils.assertFileContains(animalKt, "abstract val optionalProperty");
        // base has extra imports
        TestUtils.assertFileContains(animalKt, "import kotlinx.serialization.ExperimentalSerializationApi");
        TestUtils.assertFileContains(animalKt, "import kotlinx.serialization.json.JsonClassDiscriminator");

        final Path birdKt = Paths.get(output + "/src/main/kotlin/xyz/abcdef/model/Bird.kt");
        // derived doesn't contain disciminator
        TestUtils.assertFileNotContains(birdKt, "val discriminator");
        // derived has serial name set to mapping key
        TestUtils.assertFileContains(birdKt, "@SerialName(value = \"BIRD\")");
    }

    @Test(description = "generate oneOf wrapper with primitive types using kotlinx_serialization")
    public void oneOfPrimitiveKotlinxSerialization() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setLibrary("jvm-retrofit2")
                .setAdditionalProperties(new HashMap<>() {{
                    put(CodegenConstants.SERIALIZATION_LIBRARY, "kotlinx_serialization");
                    put("generateOneOfAnyOfWrappers", true);
                }})
                .setInputSpec("src/test/resources/3_0/issue_19942.json")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(clientOptInput).generate();

        final Path oneOfModelKt = Paths.get(output + "/src/main/kotlin/org/openapitools/client/models/ObjectWithComplexOneOfId.kt");
        // generates sealed interface (not data class)
        TestUtils.assertFileContains(oneOfModelKt, "sealed interface ObjectWithComplexOneOfId");
        // has value class variants
        TestUtils.assertFileContains(oneOfModelKt, "value class StringValue(val value: kotlin.String) : ObjectWithComplexOneOfId");
        // has a custom KSerializer
        TestUtils.assertFileContains(oneOfModelKt, "object ObjectWithComplexOneOfIdSerializer : KSerializer<ObjectWithComplexOneOfId>");
        // serializer handles primitive types via value class pattern
        TestUtils.assertFileContains(oneOfModelKt, "is ObjectWithComplexOneOfId.StringValue -> jsonEncoder.encodeString(value.value)");
        // deserializer uses type guards
        TestUtils.assertFileContains(oneOfModelKt, "jsonElement is JsonPrimitive && jsonElement.isString");
        // parent model references the oneOf wrapper type
        final Path parentModelKt = Paths.get(output + "/src/main/kotlin/org/openapitools/client/models/ObjectWithComplexOneOf.kt");
        TestUtils.assertFileContains(parentModelKt, "val id: ObjectWithComplexOneOfId?");
    }

    @Test(description = "generate anyOf wrapper with primitive types using kotlinx_serialization")
    public void anyOfPrimitiveKotlinxSerialization() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setLibrary("jvm-retrofit2")
                .setAdditionalProperties(new HashMap<>() {{
                    put(CodegenConstants.SERIALIZATION_LIBRARY, "kotlinx_serialization");
                    put("generateOneOfAnyOfWrappers", true);
                }})
                .setInputSpec("src/test/resources/3_0/issue_19942.json")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(clientOptInput).generate();

        final Path anyOfModelKt = Paths.get(output + "/src/main/kotlin/org/openapitools/client/models/ObjectWithComplexAnyOfId.kt");
        // generates sealed interface (not data class)
        TestUtils.assertFileContains(anyOfModelKt, "sealed interface ObjectWithComplexAnyOfId");
        // has value class variants
        TestUtils.assertFileContains(anyOfModelKt, "value class StringValue(val value: kotlin.String) : ObjectWithComplexAnyOfId");
        // has a custom KSerializer
        TestUtils.assertFileContains(anyOfModelKt, "object ObjectWithComplexAnyOfIdSerializer : KSerializer<ObjectWithComplexAnyOfId>");
        // serializer handles primitive types via value class pattern
        TestUtils.assertFileContains(anyOfModelKt, "is ObjectWithComplexAnyOfId.StringValue -> jsonEncoder.encodeString(value.value)");
        // deserializer uses type guards
        TestUtils.assertFileContains(anyOfModelKt, "jsonElement is JsonPrimitive && jsonElement.isString");
        // parent model references the anyOf wrapper type
        final Path parentModelKt = Paths.get(output + "/src/main/kotlin/org/openapitools/client/models/ObjectWithComplexAnyOf.kt");
        TestUtils.assertFileContains(parentModelKt, "val id: ObjectWithComplexAnyOfId?");
    }

    @Test(description = "generate oneOf/anyOf wrappers with explicit API mode using kotlinx_serialization")
    public void oneOfAnyOfKotlinxSerializationExplicitApi() throws IOException {
        File output = generateKotlinxOneOfAnyOf(new HashMap<>() {{ put(KotlinClientCodegen.EXPLICIT_API, true); }});
        // value class nested inside sealed interface: public is valid, internal is not
        TestUtils.assertFileContains(modelPath(output, "ObjectWithComplexOneOfId"),
                "public value class StringValue(public val value: kotlin.String) : ObjectWithComplexOneOfId");
        TestUtils.assertFileContains(modelPath(output, "ObjectWithComplexAnyOfId"),
                "public value class StringValue(public val value: kotlin.String) : ObjectWithComplexAnyOfId");
    }

    @Test(description = "generate oneOf/anyOf wrappers with non-public API mode using kotlinx_serialization")
    public void oneOfAnyOfKotlinxSerializationNonPublicApi() throws IOException {
        File output = generateKotlinxOneOfAnyOf(new HashMap<>() {{ put(CodegenConstants.NON_PUBLIC_API, true); }});
        // Kotlin doesn't allow internal subclasses of internal interfaces, make sure subclasses are generated correctly
        TestUtils.assertFileContains(modelPath(output, "ObjectWithComplexOneOfId"),
                "internal sealed interface ObjectWithComplexOneOfId");
        TestUtils.assertFileNotContains(modelPath(output, "ObjectWithComplexOneOfId"),
                "internal value class StringValue");
        TestUtils.assertFileContains(modelPath(output, "ObjectWithComplexOneOfId"),
                "value class StringValue(internal val value: kotlin.String) : ObjectWithComplexOneOfId");
        TestUtils.assertFileContains(modelPath(output, "ObjectWithComplexAnyOfId"),
                "internal sealed interface ObjectWithComplexAnyOfId");
        TestUtils.assertFileNotContains(modelPath(output, "ObjectWithComplexAnyOfId"),
                "internal value class StringValue");
        TestUtils.assertFileContains(modelPath(output, "ObjectWithComplexAnyOfId"),
                "value class StringValue(internal val value: kotlin.String) : ObjectWithComplexAnyOfId");
    }

    private File generateKotlinxOneOfAnyOf(Map<String, Object> extraProps) throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();
        Map<String, Object> props = new HashMap<>();
        props.put(CodegenConstants.SERIALIZATION_LIBRARY, "kotlinx_serialization");
        props.put(GENERATE_ONEOF_ANYOF_WRAPPERS, true);
        props.putAll(extraProps);
        new DefaultGenerator()
                .opts(new CodegenConfigurator()
                        .setGeneratorName(KOTLIN_GENERATOR)
                        .setLibrary("jvm-retrofit2")
                        .setAdditionalProperties(props)
                        .setInputSpec("src/test/resources/3_0/issue_19942.json")
                        .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                        .toClientOptInput())
                .generate();
        return output;
    }

    private static Path modelPath(File output, String modelName) {
        return Paths.get(output + "/src/main/kotlin/org/openapitools/client/models/" + modelName + ".kt");
    }

    @Test(description = "generate polymorphic jackson model")
    public void polymorphicJacksonSerialization() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setLibrary("jvm-okhttp4")
                .setAdditionalProperties(new HashMap<>() {{
                    put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
                    put(CodegenConstants.MODEL_PACKAGE, "xyz.abcdef.model");
                }})
                .setInputSpec("src/test/resources/3_0/kotlin/polymorphism.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(clientOptInput).generate();

        Assert.assertEquals(files.size(), 28);

        final Path animalKt = Paths.get(output + "/src/main/kotlin/xyz/abcdef/model/Animal.kt");
        // base has extra jackson imports
        TestUtils.assertFileContains(animalKt, "import com.fasterxml.jackson.annotation.JsonIgnoreProperties");
        TestUtils.assertFileContains(animalKt, "import com.fasterxml.jackson.annotation.JsonSubTypes");
        TestUtils.assertFileContains(animalKt, "import com.fasterxml.jackson.annotation.JsonTypeInfo");
        // and these are being used
        TestUtils.assertFileContains(animalKt, "@JsonIgnoreProperties");
        TestUtils.assertFileContains(animalKt, "@JsonSubTypes");
        TestUtils.assertFileContains(animalKt, "@JsonTypeInfo");
        // base is interface
        TestUtils.assertFileContains(animalKt, "interface Animal");
        // base properties are present
        TestUtils.assertFileContains(animalKt, "val id");
        TestUtils.assertFileContains(animalKt, "val optionalProperty");
        // base array with unique items = false is correctly handled as List
        TestUtils.assertFileContains(animalKt, "val stringArray: kotlin.collections.List<kotlin.String>");
        // base array with unique items = true is correctly handled as Set
        TestUtils.assertFileContains(animalKt, "val stringSet: kotlin.collections.Set<kotlin.String>");
        // base doesn't contain discriminator
        TestUtils.assertFileNotContains(animalKt, "val discriminator");

        final Path birdKt = Paths.get(output + "/src/main/kotlin/xyz/abcdef/model/Bird.kt");
        // derived has serial name set to mapping key
        TestUtils.assertFileContains(birdKt, "data class Bird");
        // derived properties are overridden
        TestUtils.assertFileContains(birdKt, "override val id");
        TestUtils.assertFileContains(birdKt, "override val optionalProperty");
        // derived array with unique items = false is correctly handled as List and with override
        TestUtils.assertFileContains(birdKt, "override val stringArray: kotlin.collections.List<kotlin.String>");
        // derived array with unique items = true is correctly handled as Set and with override
        TestUtils.assertFileContains(birdKt, "override val stringSet: kotlin.collections.Set<kotlin.String>");
        // derived doesn't contain disciminator
        TestUtils.assertFileNotContains(birdKt, "val discriminator");
    }

  @Test
  public void testIntArrayToEnum() throws IOException {
      File output = Files.createTempDirectory("test").toFile();
      output.deleteOnExit();

      final CodegenConfigurator configurator = new CodegenConfigurator()
              .setGeneratorName(KOTLIN_GENERATOR)
              .setLibrary("jvm-ktor")
              .setAdditionalProperties(new HashMap<>() {{
                put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
                put(CodegenConstants.MODEL_PACKAGE, "model");
                put(ENUM_PROPERTY_NAMING, "UPPERCASE");
              }})
              .setInputSpec("src/test/resources/3_0/kotlin/issue15204-int-array-enum.yaml")
              .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

      final ClientOptInput clientOptInput = configurator.toClientOptInput();
      DefaultGenerator generator = new DefaultGenerator();

      generator.opts(clientOptInput).generate();

      final Path modelKt = Paths.get(output + "/src/main/kotlin/model/ModelWithIntArrayEnum.kt");

      TestUtils.assertFileContains(modelKt, "enum class DaysOfWeek(@get:JsonValue val value: kotlin.Int)");
  }

  @Test
  public void testBooleanConstEnumUsesBooleanLiteral() throws IOException {
      File output = Files.createTempDirectory("test").toFile();
      output.deleteOnExit();

      final CodegenConfigurator configurator = new CodegenConfigurator()
              .setGeneratorName(KOTLIN_GENERATOR)
              .setLibrary("jvm-ktor")
              .setAdditionalProperties(new HashMap<>() {{
                put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
                put(CodegenConstants.MODEL_PACKAGE, "model");
                put(ENUM_PROPERTY_NAMING, "original");
              }})
              .setInputSpec("src/test/resources/3_1/kotlin/issue23550-boolean-const.yaml")
              .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

      final ClientOptInput clientOptInput = configurator.toClientOptInput();
      DefaultGenerator generator = new DefaultGenerator();

      generator.opts(clientOptInput).generate();

      final Path modelKt = Paths.get(output + "/src/main/kotlin/model/ExceptionState.kt");

      TestUtils.assertFileContains(modelKt,
              "enum class ExceptionPeriodIsClosed(@get:JsonValue val value: kotlin.Boolean)",
              "@JsonProperty(value = \"true\")",
              "`true`(true);");
      TestUtils.assertFileNotContains(modelKt, "`true`(\"true\")");
  }

  @Test
  public void testJacksonEnumsUseJsonCreator() throws IOException {
      File output = Files.createTempDirectory("test").toFile();
      output.deleteOnExit();

      final CodegenConfigurator configurator = new CodegenConfigurator()
              .setGeneratorName(KOTLIN_GENERATOR)
              .setLibrary("jvm-retrofit2")
              .setAdditionalProperties(new HashMap<>() {{
                put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
                put(CodegenConstants.MODEL_PACKAGE, "model");
              }})
              .setInputSpec("src/test/resources/3_0/kotlin/issue22534-kotlin-numeric-enum.yaml")
              .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

      final ClientOptInput clientOptInput = configurator.toClientOptInput();
      DefaultGenerator generator = new DefaultGenerator();

      generator.opts(clientOptInput).generate();

      final Path enumKt = Paths.get(output + "/src/main/kotlin/model/ExampleNumericEnum.kt");

      TestUtils.assertFileContains(enumKt, "@get:JsonValue");
      TestUtils.assertFileContains(enumKt, "@JsonCreator");
  }

  @Test
  public void testJacksonNestedEnumsUseJsonValue() throws IOException {
      File output = Files.createTempDirectory("test").toFile();
      output.deleteOnExit();

      final CodegenConfigurator configurator = new CodegenConfigurator()
              .setGeneratorName(KOTLIN_GENERATOR)
              .setLibrary("jvm-retrofit2")
              .setAdditionalProperties(new HashMap<>() {{
                put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
                put(CodegenConstants.MODEL_PACKAGE, "model");
              }})
              .setInputSpec("src/test/resources/3_0/kotlin/issue23886-kotlin-nested-numeric-enum.yaml")
              .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

      final ClientOptInput clientOptInput = configurator.toClientOptInput();
      DefaultGenerator generator = new DefaultGenerator();

      generator.opts(clientOptInput).generate();

      final Path modelKt = Paths.get(output + "/src/main/kotlin/model/ExampleModel.kt");

      // Without @get:JsonValue, Jackson serializes the Int-valued nested enum by its name instead
      // of its numeric value. The import must be present so the generated code compiles.
      TestUtils.assertFileContains(modelKt, "import com.fasterxml.jackson.annotation.JsonValue");
      TestUtils.assertFileContains(modelKt, "enum class Source(@get:JsonValue val value: kotlin.Int)");
  }

  @Test
  public void testJacksonEnumsThrowForUnknownValue() throws IOException {
      File output = Files.createTempDirectory("test").toFile();
      output.deleteOnExit();

      final CodegenConfigurator configurator = new CodegenConfigurator()
              .setGeneratorName(KOTLIN_GENERATOR)
              .setLibrary("jvm-retrofit2")
              .setAdditionalProperties(new HashMap<>() {{
                put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
                put(CodegenConstants.MODEL_PACKAGE, "model");
              }})
              .setInputSpec("src/test/resources/3_0/kotlin/issue22534-kotlin-numeric-enum.yaml")
              .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

      final ClientOptInput clientOptInput = configurator.toClientOptInput();
      DefaultGenerator generator = new DefaultGenerator();

      generator.opts(clientOptInput).generate();

      final Path enumKt = Paths.get(output + "/src/main/kotlin/model/ExampleNumericEnum.kt");

      // Verify that the decode function throws IllegalArgumentException for unknown values
      TestUtils.assertFileContains(enumKt, "throw IllegalArgumentException(\"Unknown ExampleNumericEnum value: $data\")");
  }

  @Test
  public void testJacksonEnumsExposeDecodeOrNullHelper() throws IOException {
      File output = Files.createTempDirectory("test").toFile();
      output.deleteOnExit();

      final CodegenConfigurator configurator = new CodegenConfigurator()
              .setGeneratorName(KOTLIN_GENERATOR)
              .setLibrary("jvm-retrofit2")
              .setAdditionalProperties(new HashMap<>() {{
                put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
                put(CodegenConstants.MODEL_PACKAGE, "model");
              }})
              .setInputSpec("src/test/resources/3_0/kotlin/issue22534-kotlin-numeric-enum.yaml")
              .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

      final ClientOptInput clientOptInput = configurator.toClientOptInput();
      DefaultGenerator generator = new DefaultGenerator();

      generator.opts(clientOptInput).generate();

      final Path enumKt = Paths.get(output + "/src/main/kotlin/model/ExampleNumericEnum.kt");

      // decodeOrNull should always be generated alongside decode in the Jackson branch
      // and must return null for unknown values without throwing.
      TestUtils.assertFileContains(enumKt, "fun decodeOrNull(data: kotlin.Any?): ExampleNumericEnum?");
      // decodeOrNull should not be annotated with @JsonCreator — only decode is the Jackson entry point.
      // Verify by checking @JsonCreator appears exactly once in the file.
      String content = new String(java.nio.file.Files.readAllBytes(enumKt), java.nio.charset.StandardCharsets.UTF_8);
      int jsonCreatorCount = content.split("@JsonCreator", -1).length - 1;
      Assert.assertEquals(jsonCreatorCount, 1,
              "Expected exactly one @JsonCreator annotation in the generated enum, found " + jsonCreatorCount);
  }

  @Test
  public void testMoshiEnumUnknownDefaultCaseAdaptersAreNullSafe() throws IOException {
      File output = Files.createTempDirectory("test").toFile();
      output.deleteOnExit();

      final CodegenConfigurator configurator = new CodegenConfigurator()
              .setGeneratorName(KOTLIN_GENERATOR)
              .setLibrary("jvm-okhttp4")
              .setAdditionalProperties(new HashMap<>() {{
                put(CodegenConstants.SERIALIZATION_LIBRARY, "moshi");
                put(CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE, "true");
              }})
              .setInputSpec("src/test/resources/3_0/enum.yaml")
              .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

      final ClientOptInput clientOptInput = configurator.toClientOptInput();
      DefaultGenerator generator = new DefaultGenerator();

      generator.opts(clientOptInput).generate();

      final Path helperKt = Paths.get(output + "/src/main/kotlin/org/openapitools/client/infrastructure/SerializerHelper.kt");

      // EnumJsonAdapter is not null-safe, so every registered fallback adapter must be wrapped
      TestUtils.assertFileContains(helperKt, ".nullSafe())");
      TestUtils.assertFileNotContains(helperKt, "unknown_default_open_api))");
  }

  private Path generateMoshiNumericEnumInfrastructure(boolean enumUnknownDefaultCase) throws IOException {
      File output = Files.createTempDirectory("test").toFile();
      output.deleteOnExit();

      final CodegenConfigurator configurator = new CodegenConfigurator()
              .setGeneratorName(KOTLIN_GENERATOR)
              .setInputSpec("src/test/resources/3_0/kotlin/issue8458-moshi-numeric-enum.yaml")
              .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
              .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "moshi")
              .addAdditionalProperty(CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE, enumUnknownDefaultCase);
      new DefaultGenerator().opts(configurator.toClientOptInput()).generate();

      return Paths.get(output.getAbsolutePath(), "src/main/kotlin/org/openapitools/client/infrastructure");
  }

  @Test
  public void testMoshiNumericEnumsUseNumericEnumAdapter() throws IOException {
      final Path infrastructure = generateMoshiNumericEnumInfrastructure(false);
      final Path serializerKt = infrastructure.resolve("Serializer.kt");
      final String models = "org.openapitools.client.models.";

      // Moshi's built-in enum adapter only reads and writes JSON strings
      TestUtils.assertFileExists(infrastructure.resolve("NumericEnumAdapter.kt"));
      for (String numericEnum : List.of("Priority", "Ticket.Status", "Ticket.Code", "Ticket.Rate", "Ticket.Flags")) {
          TestUtils.assertFileContains(serializerKt,
                  ".add(" + models + numericEnum + "::class.java, NumericEnumAdapter(" + models + numericEnum + ".entries) { it.value })");
      }
      // string enums stay on moshi's adapter
      TestUtils.assertFileNotContains(serializerKt, "Color", "Ticket.Kind", "Ticket.Labels");
  }

  @Test
  public void testMoshiNumericEnumsWithUnknownDefaultCase() throws IOException {
      final Path infrastructure = generateMoshiNumericEnumInfrastructure(true);
      final Path helperKt = infrastructure.resolve("SerializerHelper.kt");
      final String models = "org.openapitools.client.models.";

      for (String numericEnum : List.of("Priority", "Ticket.Status", "Ticket.Code", "Ticket.Rate", "Ticket.Flags")) {
          TestUtils.assertFileContains(helperKt,
                  ".add(" + models + numericEnum + "::class.java, NumericEnumAdapter(" + models + numericEnum + ".entries, " + models + numericEnum + ".");
          TestUtils.assertFileNotContains(helperKt, "EnumJsonAdapter.create(" + models + numericEnum + "::class.java)");
      }
      for (String stringEnum : List.of("Color", "Ticket.Kind", "Ticket.Labels")) {
          TestUtils.assertFileContains(helperKt, "EnumJsonAdapter.create(" + models + stringEnum + "::class.java)");
      }
      TestUtils.assertFileNotContains(infrastructure.resolve("Serializer.kt"), "NumericEnumAdapter");
  }

  @Test
  public void testJacksonEnumsWithUnknownDefaultCase() throws IOException {
      File output = Files.createTempDirectory("test").toFile();
      output.deleteOnExit();

      final CodegenConfigurator configurator = new CodegenConfigurator()
              .setGeneratorName(KOTLIN_GENERATOR)
              .setLibrary("jvm-retrofit2")
              .setAdditionalProperties(new HashMap<>() {{
                put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
                put(CodegenConstants.MODEL_PACKAGE, "model");
                put(CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE, "true");
              }})
              .setInputSpec("src/test/resources/3_0/kotlin/issue22534-kotlin-numeric-enum.yaml")
              .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

      final ClientOptInput clientOptInput = configurator.toClientOptInput();
      DefaultGenerator generator = new DefaultGenerator();

      generator.opts(clientOptInput).generate();

      final Path enumKt = Paths.get(output + "/src/main/kotlin/model/ExampleNumericEnum.kt");

      // With enumUnknownDefaultCase=true, should return the default value instead of throwing
      TestUtils.assertFileContains(enumKt, "@JsonEnumDefaultValue");
      // Should NOT contain throw for unknown values when enumUnknownDefaultCase is enabled
      TestUtils.assertFileNotContains(enumKt, "throw IllegalArgumentException(\"Unknown ExampleNumericEnum value");
  }

    @Test
    public void testMultiplatformInlineEnumDropsUnknownDefaultCase() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setLibrary("multiplatform")
                .setAdditionalProperties(new HashMap<>() {{
                    put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
                    put(CodegenConstants.MODEL_PACKAGE, "model");
                    put("dateLibrary", "kotlinx-datetime");
                    put(ENUM_UNKNOWN_DEFAULT_CASE, "true");
                }})
                .setInputSpec("src/test/resources/3_0/kotlin/multiplatform-inline-query-enum.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();

        generator.opts(clientOptInput).generate();

        final Path definedEnumKt = Paths.get(output + "/src/commonMain/kotlin/model/ApiError.kt");
        final Path definedOperationHeaderEnumKt = Paths.get(output + "/src/commonMain/kotlin/model/AllowFoo.kt");
        final Path definedOperationQueryEnumKt = Paths.get(output + "/src/commonMain/kotlin/model/AllowFooYn.kt");
        final Path definedOperationPathEnumKt = Paths.get(output + "/src/commonMain/kotlin/model/AllowFooPath.kt");
        final Path apiKt = Paths.get(output + "/src/commonMain/kotlin/org/openapitools/client/apis/DefaultApi.kt");

        TestUtils.assertFileContains(definedEnumKt, "@SerialName(value = \"100\") ERROR(100),");
        TestUtils.assertFileContains(definedEnumKt, "@SerialName(value = \"11184809\") unknown_default_open_api(11184809);");
        TestUtils.assertFileContains(definedOperationHeaderEnumKt, "ALLOW(\"1\"),");
        TestUtils.assertFileContains(definedOperationHeaderEnumKt, "unknown_default_open_api(\"unknown_default_open_api\");");
        TestUtils.assertFileContains(definedOperationQueryEnumKt, "NOPE(\"n\"),");
        TestUtils.assertFileContains(definedOperationQueryEnumKt, "unknown_default_open_api(\"unknown_default_open_api\");");
        TestUtils.assertFileContains(definedOperationPathEnumKt, "ONE(\"1\"),");
        TestUtils.assertFileContains(definedOperationPathEnumKt, "unknown_default_open_api(\"unknown_default_open_api\");");
        // The enumUnknownDefaultCase should be omitted for inline header parameters
        TestUtils.assertFileContains(apiKt, "DISALLOW(\"0\"),");
        TestUtils.assertFileContains(apiKt, "ALLOW(\"1\");");
        // The enumUnknownDefaultCase should be omitted for inline query parameters
        TestUtils.assertFileContains(apiKt, "YEP(\"y\"),");
        TestUtils.assertFileContains(apiKt, "NOPE(\"n\");");
        // The enumUnknownDefaultCase should be omitted for inline path parameters
        TestUtils.assertFileContains(apiKt, "ZERO(\"0\"),");
        TestUtils.assertFileContains(apiKt, "ONE(\"1\");");
    }

    @Test
    public void testMultiplatformEnumWithCustomVariableNamesOverridesToString() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setLibrary("multiplatform")
                .setAdditionalProperties(new HashMap<>() {{
                    put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
                    put(CodegenConstants.MODEL_PACKAGE, "model");
                    put("dateLibrary", "kotlinx-datetime");
                }})
                .setInputSpec("src/test/resources/3_0/kotlin/multiplatform-inline-query-enum.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();

        generator.opts(clientOptInput).generate();

        final Path definedEnumKt = Paths.get(output + "/src/commonMain/kotlin/model/ApiError.kt");
        final Path inlineEnumKt = Paths.get(output + "/src/commonMain/kotlin/model/AllowFoo.kt");
        final Path headerEnumKt = Paths.get(output + "/src/commonMain/kotlin/org/openapitools/client/apis/DefaultApi.kt");

        TestUtils.assertFileContains(definedEnumKt, "override fun toString(): kotlin.String = value.toString()");
        TestUtils.assertFileContains(definedEnumKt, "@SerialName(value = \"100\") ERROR(100);");
        TestUtils.assertFileContains(inlineEnumKt, "override fun toString(): kotlin.String = value");
        TestUtils.assertFileContains(inlineEnumKt, "ALLOW(\"1\");");
        TestUtils.assertFileContains(headerEnumKt, "override fun toString(): kotlin.String = value");
        TestUtils.assertFileContains(headerEnumKt, "ALLOW(\"1\");");
    }

    @Test(description = "convert an empty model to object")
    public void emptyModelKotlinxSerializationTest() throws IOException {
        final Schema<?> schema = new ObjectSchema()
                .description("an empty model");
        final DefaultCodegen codegen = new KotlinClientCodegen();
        codegen.processOpts();

        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("EmptyModel", schema);
        codegen.setOpenAPI(openAPI);

        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setAdditionalProperties(new HashMap<>() {{
                    put(CodegenConstants.MODEL_PACKAGE, "model");
                    put(GENERATE_ONEOF_ANYOF_WRAPPERS, false);
                    put(SERIALIZATION_LIBRARY, "kotlinx_serialization");
                }})
                .setInputSpec("src/test/resources/3_0/kotlin/empty-model.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(clientOptInput).generate();

        final Path modelKt = Paths.get(output + "/src/main/kotlin/model/EmptyModel.kt");
        TestUtils.assertFileNotContains(modelKt, "data class EmptyModel");
    }

    @Test
    public void testCompanionObjectAdditionalProperty() {
        final KotlinClientCodegen codegen = new KotlinClientCodegen();

        // Default case, nothing provided
        codegen.processOpts();

        ConfigAssert configAssert = new ConfigAssert(codegen.additionalProperties());
        // Default to false
        configAssert.assertValue(COMPANION_OBJECT, codegen::getCompanionObject, Boolean.FALSE);

        // Provide true
        codegen.additionalProperties().put(COMPANION_OBJECT, true);
        codegen.processOpts();

        // Should be true
        configAssert.assertValue(COMPANION_OBJECT, codegen::getCompanionObject, Boolean.TRUE);

        // Provide false
        codegen.additionalProperties().put(COMPANION_OBJECT, false);
        codegen.processOpts();

        // Should be false
        configAssert.assertValue(COMPANION_OBJECT, codegen::getCompanionObject, Boolean.FALSE);
    }

    @Test
    public void testCompanionObjectGeneratesCompanionInModel() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .addAdditionalProperty(COMPANION_OBJECT, true)
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate();

        Path petModel = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/models/Pet.kt");
        TestUtils.assertFileContains(petModel, "companion object { }");
    }

    @Test(description = "nameMappings: @param:JsonProperty must use the original JSON field name for deserialization")
    public void paramJsonPropertyAnnotationWithNameMappings() throws IOException {
        // When a property is renamed via nameMappings, @param:JsonProperty must carry the
        // original JSON field name so Jackson can deserialize from the correct JSON key.
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setInputSpec("src/test/resources/3_0/kotlin/param-json-property.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "jackson")
                .addNameMapping("snake_case_value", "mappedValue");

        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate();

        Path itemModel = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/models/Item.kt");
        // @param:JsonProperty must reference the original JSON key, not the mapped Kotlin name
        TestUtils.assertFileContains(itemModel,
                "@param:JsonProperty(\"snake_case_value\")\n    @get:JsonProperty(\"snake_case_value\")\n    val mappedValue");
    }

    @Test(description = "auto-renamed digit-starting property: @param:JsonProperty must use the original JSON field name")
    public void paramJsonPropertyAnnotationWithDigitStartingPropertyName() throws IOException {
        // When a property name starts with a digit, the Kotlin codegen wraps it in backticks
        // (e.g. "2nd_field" -> `2ndField`). @param:JsonProperty must still carry the original
        // JSON field name so that Jackson can deserialize it correctly.
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setInputSpec("src/test/resources/3_0/kotlin/param-json-property.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");

        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate();

        Path itemModel = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/models/Item.kt");
        // @param:JsonProperty must reference the original JSON key even when the property
        // is auto-renamed to a backtick-escaped identifier
        TestUtils.assertFileContains(itemModel,
                "@param:JsonProperty(\"2nd_field\")\n    @get:JsonProperty(\"2nd_field\")\n    val `2ndField`");
    }

    @Test(description = "useJackson3 requires serializationLibrary=jackson")
    public void shouldRefuseJackson3WithoutJacksonSerialization() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "moshi")
                .addAdditionalProperty(KotlinClientCodegen.USE_JACKSON_3, true);

        DefaultGenerator generator = new DefaultGenerator();
        Assert.assertThrows(IllegalArgumentException.class,
                () -> generator.opts(configurator.toClientOptInput()).generate());
    }

    @Test(description = "useJackson3 is incompatible with openApiNullable")
    public void shouldRefuseOpenApiNullableWithJackson3() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "jackson")
                .addAdditionalProperty(KotlinClientCodegen.USE_JACKSON_3, true)
                .addAdditionalProperty("openApiNullable", true);

        DefaultGenerator generator = new DefaultGenerator();
        Assert.assertThrows(IllegalArgumentException.class,
                () -> generator.opts(configurator.toClientOptInput()).generate());
    }

    @Test(description = "useJackson3 is only wired up for jvm-okhttp4, jvm-spring-restclient and jvm-spring-webclient so far")
    public void shouldRefuseJackson3WithUnsupportedLibrary() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setLibrary("jvm-retrofit2")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "jackson")
                .addAdditionalProperty(KotlinClientCodegen.USE_JACKSON_3, true);

        DefaultGenerator generator = new DefaultGenerator();
        Assert.assertThrows(IllegalArgumentException.class,
                () -> generator.opts(configurator.toClientOptInput()).generate());
    }

    @Test(description = "useJackson3 switches the serializer and generated model imports to the tools.jackson package")
    public void shouldGenerateJackson3Imports() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "jackson")
                .addAdditionalProperty(KotlinClientCodegen.USE_JACKSON_3, true);

        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate();

        Path petModel = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/models/Pet.kt");
        // annotations stay on com.fasterxml.jackson.annotation - that package didn't move in Jackson 3
        TestUtils.assertFileContains(petModel, "import com.fasterxml.jackson.annotation.JsonProperty");

        Path serializerPath = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/infrastructure/Serializer.kt");
        TestUtils.assertFileContains(serializerPath, "import tools.jackson.databind.json.JsonMapper");
        TestUtils.assertFileContains(serializerPath, "import tools.jackson.module.kotlin.jsonMapper");
        TestUtils.assertFileNotContains(serializerPath, "com.fasterxml.jackson.databind");
    }

    @Test(description = "useJackson3 swaps the Jackson 2 Gradle dependencies for their Jackson 3 equivalents")
    public void shouldGenerateBuildGradleWithJackson3Deps() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "jackson")
                .addAdditionalProperty(KotlinClientCodegen.USE_JACKSON_3, true);

        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate();

        Path buildGradlePath = Paths.get(output.getAbsolutePath() + "/build.gradle");
        TestUtils.assertFileContains(buildGradlePath, "tools.jackson.module:jackson-module-kotlin");
        TestUtils.assertFileNotContains(buildGradlePath, "jackson-datatype-jsr310");
        TestUtils.assertFileNotContains(buildGradlePath, "com.fasterxml.jackson.module");
    }

    @Test(description = "useSpringBoot4 auto-enables useJackson3 for jvm-spring-restclient")
    public void shouldAutoEnableJackson3WithSpringBoot4() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setLibrary("jvm-spring-restclient")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "jackson")
                .addAdditionalProperty(KotlinClientCodegen.USE_SPRING_BOOT4, true);

        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate();

        Path apiPath = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/apis/PetApi.kt");
        TestUtils.assertFileContains(apiPath, "JacksonJsonHttpMessageConverter");
        TestUtils.assertFileNotContains(apiPath, "MappingJackson2HttpMessageConverter");

        Path buildGradlePath = Paths.get(output.getAbsolutePath() + "/build.gradle");
        TestUtils.assertFileContains(buildGradlePath, "spring_boot_version = \"4.2.1\"");
        TestUtils.assertFileContains(buildGradlePath, "tools.jackson.module:jackson-module-kotlin");
    }

    @Test(description = "regression test: useSpringBoot4=false must not silently enable Jackson 3 "
            + "(the additionalProperties key merely being *present* is not the same as it being true)")
    public void shouldNotEnableJackson3WhenSpringBoot4ExplicitlyFalse() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setLibrary("jvm-spring-restclient")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "jackson")
                .addAdditionalProperty(KotlinClientCodegen.USE_SPRING_BOOT3, true)
                .addAdditionalProperty(KotlinClientCodegen.USE_SPRING_BOOT4, false);

        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate();

        Path apiPath = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/apis/PetApi.kt");
        TestUtils.assertFileContains(apiPath, "MappingJackson2HttpMessageConverter");
        TestUtils.assertFileNotContains(apiPath, "JacksonJsonHttpMessageConverter");

        Path serializerPath = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/infrastructure/Serializer.kt");
        TestUtils.assertFileContains(serializerPath, "import com.fasterxml.jackson.databind.ObjectMapper");
        TestUtils.assertFileNotContains(serializerPath, "tools.jackson");
    }

    @Test(description = "regression test for #24842: an explicit useJackson3=false must be honored with useSpringBoot4 "
            + "on jvm-spring-restclient instead of being overridden to Jackson 3")
    public void shouldRespectExplicitJackson3FalseWithSpringBoot4() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setLibrary("jvm-spring-restclient")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "jackson")
                .addAdditionalProperty(KotlinClientCodegen.USE_SPRING_BOOT4, true)
                .addAdditionalProperty(KotlinClientCodegen.USE_JACKSON_3, false);

        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate();

        Path apiPath = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/apis/PetApi.kt");
        TestUtils.assertFileContains(apiPath, "MappingJackson2HttpMessageConverter");
        TestUtils.assertFileNotContains(apiPath, "JacksonJsonHttpMessageConverter");

        Path serializerPath = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/infrastructure/Serializer.kt");
        TestUtils.assertFileContains(serializerPath, "import com.fasterxml.jackson.databind.ObjectMapper");
        TestUtils.assertFileNotContains(serializerPath, "tools.jackson");

        Path buildGradlePath = Paths.get(output.getAbsolutePath() + "/build.gradle");
        TestUtils.assertFileContains(buildGradlePath, "spring_boot_version = \"4.2.1\"");
        TestUtils.assertFileContains(buildGradlePath, "com.fasterxml.jackson.module:jackson-module-kotlin");
        TestUtils.assertFileNotContains(buildGradlePath, "tools.jackson.module:jackson-module-kotlin");
    }

    @Test(description = "regression test: useJackson3=true with useSpringBoot3 (not 4) on jvm-spring-restclient "
            + "must be refused, since JacksonJsonHttpMessageConverter doesn't exist before Spring Framework 7 / "
            + "Spring Boot 4 and would otherwise generate code that fails to compile against Spring Boot 3")
    public void shouldRefuseJackson3WithSpringBoot3OnRestClient() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setLibrary("jvm-spring-restclient")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "jackson")
                .addAdditionalProperty(KotlinClientCodegen.USE_SPRING_BOOT3, true)
                .addAdditionalProperty(KotlinClientCodegen.USE_JACKSON_3, true);

        DefaultGenerator generator = new DefaultGenerator();
        Assert.assertThrows(IllegalArgumentException.class,
                () -> generator.opts(configurator.toClientOptInput()).generate());
    }

    @Test(description = "jvm-spring-restclient still requires Spring Boot 3 or 4")
    public void shouldRefuseSpringRestClientWithoutSpringBoot3Or4() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setLibrary("jvm-spring-restclient")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");

        DefaultGenerator generator = new DefaultGenerator();
        Assert.assertThrows(RuntimeException.class,
                () -> generator.opts(configurator.toClientOptInput()).generate());
    }

    private File generateWebClient(Map<String, Object> properties) throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setLibrary("jvm-spring-webclient")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
        properties.forEach(configurator::addAdditionalProperty);

        new DefaultGenerator().opts(configurator.toClientOptInput()).generate();
        return output;
    }

    @Test(description = "useSpringBoot4 auto-enables useJackson3 for jvm-spring-webclient")
    public void shouldAutoEnableJackson3WithSpringBoot4OnWebClient() throws IOException {
        File output = generateWebClient(Map.of(KotlinClientCodegen.USE_SPRING_BOOT4, true));

        Path apiPath = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/apis/PetApi.kt");
        TestUtils.assertFileContains(apiPath, "JacksonJsonDecoder", "JacksonJsonEncoder",
                "jacksonJsonEncoder(JacksonJsonEncoder(", "jacksonJsonDecoder(JacksonJsonDecoder(");
        TestUtils.assertFileNotContains(apiPath, "Jackson2JsonDecoder", "Jackson2JsonEncoder");

        Path serializerPath = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/infrastructure/Serializer.kt");
        TestUtils.assertFileContains(serializerPath, "import tools.jackson");
        TestUtils.assertFileNotContains(serializerPath, "com.fasterxml.jackson.databind");

        Path buildGradlePath = Paths.get(output.getAbsolutePath() + "/build.gradle");
        TestUtils.assertFileContains(buildGradlePath, "spring_boot_version = \"4.2.1\"",
                "tools.jackson.module:jackson-module-kotlin", "JavaLanguageVersion.of(17)");
        TestUtils.assertFileNotContains(buildGradlePath, "com.fasterxml.jackson.module:jackson-module-kotlin");
    }

    @Test(description = "an explicit useJackson3=false is honored with useSpringBoot4 on jvm-spring-webclient")
    public void shouldRespectExplicitJackson3FalseWithSpringBoot4OnWebClient() throws IOException {
        File output = generateWebClient(Map.of(
                KotlinClientCodegen.USE_SPRING_BOOT4, true,
                KotlinClientCodegen.USE_JACKSON_3, false));

        Path apiPath = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/apis/PetApi.kt");
        TestUtils.assertFileContains(apiPath, "Jackson2JsonDecoder", "Jackson2JsonEncoder");
        TestUtils.assertFileNotContains(apiPath, "JacksonJsonDecoder", "JacksonJsonEncoder");

        Path serializerPath = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/infrastructure/Serializer.kt");
        TestUtils.assertFileContains(serializerPath, "import com.fasterxml.jackson.databind.ObjectMapper");
        TestUtils.assertFileNotContains(serializerPath, "tools.jackson");

        Path buildGradlePath = Paths.get(output.getAbsolutePath() + "/build.gradle");
        TestUtils.assertFileContains(buildGradlePath, "com.fasterxml.jackson.module:jackson-module-kotlin",
                "JavaLanguageVersion.of(17)");
        TestUtils.assertFileNotContains(buildGradlePath, "tools.jackson.module:jackson-module-kotlin");
    }

    @Test(description = "regression test: useSpringBoot4=false must not silently enable Jackson 3 on jvm-spring-webclient "
            + "(the additionalProperties key merely being *present* is not the same as it being true)")
    public void shouldNotEnableJackson3WhenSpringBoot4ExplicitlyFalseOnWebClient() throws IOException {
        File output = generateWebClient(Map.of(
                KotlinClientCodegen.USE_SPRING_BOOT3, true,
                KotlinClientCodegen.USE_SPRING_BOOT4, false));

        Path apiPath = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/apis/PetApi.kt");
        TestUtils.assertFileContains(apiPath, "Jackson2JsonDecoder", "Jackson2JsonEncoder");
        TestUtils.assertFileNotContains(apiPath, "JacksonJsonDecoder", "JacksonJsonEncoder");

        Path serializerPath = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/infrastructure/Serializer.kt");
        TestUtils.assertFileContains(serializerPath, "import com.fasterxml.jackson.databind.ObjectMapper");
        TestUtils.assertFileNotContains(serializerPath, "tools.jackson");
    }

    @Test(description = "useJackson3=true without useSpringBoot4 must be refused on jvm-spring-webclient")
    public void shouldRefuseJackson3WithoutSpringBoot4OnWebClient() {
        Assert.assertThrows(IllegalArgumentException.class,
                () -> generateWebClient(Map.of(KotlinClientCodegen.USE_JACKSON_3, true)));
        Assert.assertThrows(IllegalArgumentException.class,
                () -> generateWebClient(Map.of(
                        KotlinClientCodegen.USE_SPRING_BOOT3, true,
                        KotlinClientCodegen.USE_JACKSON_3, true)));
    }

    @Test(description = "jvm-spring-webclient with useSpringBoot3 keeps generating Jackson 2 code")
    public void shouldKeepJackson2WithSpringBoot3OnWebClient() throws IOException {
        File output = generateWebClient(Map.of(KotlinClientCodegen.USE_SPRING_BOOT3, true));

        Path apiPath = Paths.get(output.getAbsolutePath() + "/src/main/kotlin/org/openapitools/client/apis/PetApi.kt");
        TestUtils.assertFileContains(apiPath, "Jackson2JsonDecoder", "Jackson2JsonEncoder");
        TestUtils.assertFileNotContains(apiPath, "JacksonJsonDecoder", "JacksonJsonEncoder");

        Path buildGradlePath = Paths.get(output.getAbsolutePath() + "/build.gradle");
        TestUtils.assertFileContains(buildGradlePath, "JavaLanguageVersion.of(17)");
        TestUtils.assertFileNotContains(buildGradlePath, "tools.jackson");
    }

    private static class ModelNameTest {
        private final String expectedName;
        private final String expectedClassName;

        private ModelNameTest(String nameAndClass) {
            this.expectedName = nameAndClass;
            this.expectedClassName = nameAndClass;
        }

        private ModelNameTest(String expectedName, String expectedClassName) {
            this.expectedName = expectedName;
            this.expectedClassName = expectedClassName;
        }
    }

    // ===== typeInfoDefaultImpls / x-jackson-default-impl tests for kotlin-client =====

    @Test
    public void testXJacksonDefaultImplOnDiscriminatorSchemaEmitsDefaultImpl() throws IOException {
        // x-jackson-default-impl on a discriminator-based oneOf schema should produce
        // defaultImpl = Apple::class in the @JsonTypeInfo annotation on the Fruit sealed class.
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/spring/jackson-default-impl.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");

        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate();

        Path fruitModel = Paths.get(output.getAbsolutePath(),
                "src/main/kotlin/org/openapitools/client/models/Fruit.kt");
        TestUtils.assertFileContains(fruitModel, "defaultImpl = Apple::class");
    }

    @Test
    public void testTypeInfoDefaultImplsConfigOptionEmitsDefaultImpl() throws IOException {
        // typeInfoDefaultImpls config option should produce defaultImpl = Banana::class
        // on the Fruit sealed class, overriding the x-jackson-default-impl: Apple in the spec.
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/spring/jackson-default-impl.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "jackson")
                .addAdditionalProperty(CodegenConstants.TYPE_INFO_DEFAULT_IMPLS, Map.of("Fruit", "Banana"));

        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate();

        Path fruitModel = Paths.get(output.getAbsolutePath(),
                "src/main/kotlin/org/openapitools/client/models/Fruit.kt");
        TestUtils.assertFileContains(fruitModel, "defaultImpl = Banana::class");
        TestUtils.assertFileNotContains(fruitModel, "defaultImpl = Apple::class");
    }

    @Test
    public void testNoDefaultImplWhenNeitherSourceIsSet() throws IOException {
        // When neither typeInfoDefaultImpls nor x-jackson-default-impl is set,
        // the @JsonTypeInfo annotation must not include defaultImpl.
        // Uses a spec with discriminator-based oneOf so @JsonTypeInfo is actually generated,
        // making the negative assertion on defaultImpl meaningful.
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("kotlin")
                .setInputSpec("src/test/resources/3_0/oneof_polymorphism_and_inheritance.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");

        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate();

        // The oneOf interface code path must be exercised (at least one @JsonTypeInfo emitted)...
        File modelsDir = Paths.get(output.getAbsolutePath(),
                "src/main/kotlin/org/openapitools/client/models").toFile();
        Assert.assertTrue(modelsDir.exists(), "Expected generated models directory");
        boolean sawJsonTypeInfo = false;
        for (File modelFile : modelsDir.listFiles()) {
            String content = Files.readString(modelFile.toPath());
            if (content.contains("@JsonTypeInfo")) {
                sawJsonTypeInfo = true;
            }
            // ...but no model may include defaultImpl since neither source is set.
            Assert.assertFalse(content.contains("defaultImpl"),
                    "Expected no 'defaultImpl' in " + modelFile.getName() + " but found it");
        }
        Assert.assertTrue(sawJsonTypeInfo,
                "Expected at least one generated model with @JsonTypeInfo to exercise the code path");
    }

    /**
     * AbstractKotlinCodegen calls cliOptions.clear(), so an option inherited from DefaultCodegen stays
     * functional while vanishing from config-help and docs/generators/kotlin.md. That is how
     * enumUnknownDefaultCase went undocumented for years; this guards the re-registration.
     */
    @Test
    public void testEnumUnknownDefaultCaseIsRegisteredAsCliOption() {
        CliOption option = new KotlinClientCodegen().cliOptions().stream()
                .filter(o -> CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE.equals(o.getOpt()))
                .findFirst()
                .orElse(null);

        Assert.assertNotNull(option, CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE + " is not registered");
        Assert.assertEquals(option.getDefault(), "false");
        Assert.assertEquals(option.getEnum().keySet(), Set.of("true", "false"));
    }

    @Test(description = "Issues #25452 and #25587: number and integer branches in kotlinx_serialization oneOf/anyOf wrappers are written as JSON numbers, also when mapped to kotlin.Double and kotlin.Long")
    public void oneOfAnyOfKotlinxSerializationUnformattedNumber() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        new DefaultGenerator()
                .opts(new CodegenConfigurator()
                        .setGeneratorName(KOTLIN_GENERATOR)
                        .setLibrary("jvm-retrofit2")
                        .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "kotlinx_serialization")
                        .addAdditionalProperty(GENERATE_ONEOF_ANYOF_WRAPPERS, true)
                        .setInputSpec("src/test/resources/3_0/kotlin/issue25452-anyof-oneof-number.yaml")
                        .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                        .toClientOptInput())
                .generate();

        for (String model : new String[]{"AnyOfValue", "OneOfValue"}) {
            // kotlinx.serialization has no serializer for java.math.BigDecimal, so this call cannot compile
            TestUtils.assertFileNotContains(modelPath(output, model), "java.math.BigDecimal.serializer()");
            TestUtils.assertFileContains(modelPath(output, model),
                    "is " + model + ".BigDecimalValue -> jsonEncoder.encodeJsonElement(JsonUnquotedLiteral(value.value.toPlainString()))");
            // the number is a JsonPrimitive and a plain Json has no BigDecimal serializer, so it is read from the content
            TestUtils.assertFileNotContains(modelPath(output, model), "decodeFromJsonElement<java.math.BigDecimal>");
            TestUtils.assertFileContains(modelPath(output, model),
                    "if (jsonElement is JsonPrimitive && !jsonElement.isString) { try { return " + model
                            + ".BigDecimalValue(jsonElement.content.toBigDecimal())");
        }

        File mappedOutput = Files.createTempDirectory("test").toFile();
        mappedOutput.deleteOnExit();

        new DefaultGenerator()
                .opts(new CodegenConfigurator()
                        .setGeneratorName(KOTLIN_GENERATOR)
                        .setLibrary("jvm-retrofit2")
                        .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "kotlinx_serialization")
                        .addAdditionalProperty(GENERATE_ONEOF_ANYOF_WRAPPERS, true)
                        .addTypeMapping("integer", "kotlin.Long")
                        .addTypeMapping("number", "kotlin.Double")
                        .setInputSpec("src/test/resources/3_0/kotlin/issue25452-anyof-oneof-number.yaml")
                        .setOutputDir(mappedOutput.getAbsolutePath().replace("\\", "/"))
                        .toClientOptInput())
                .generate();

        for (String model : new String[]{"AnyOfValue", "OneOfValue"}) {
            TestUtils.assertFileContains(modelPath(mappedOutput, model),
                    "is " + model + ".DoubleValue -> jsonEncoder.encodeJsonElement(JsonPrimitive(value.value))");
        }
        for (String model : new String[]{"AnyOfInteger", "OneOfInteger"}) {
            TestUtils.assertFileContains(modelPath(mappedOutput, model),
                    "is " + model + ".LongValue -> jsonEncoder.encodeJsonElement(JsonPrimitive(value.value))");
            TestUtils.assertFileNotContains(modelPath(mappedOutput, model),
                    "is " + model + ".StringValue -> jsonEncoder.encodeJsonElement");
        }

        File multiplatformOutput = Files.createTempDirectory("test").toFile();
        multiplatformOutput.deleteOnExit();

        new DefaultGenerator()
                .opts(new CodegenConfigurator()
                        .setGeneratorName(KOTLIN_GENERATOR)
                        .setLibrary("multiplatform")
                        .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "kotlinx_serialization")
                        .addAdditionalProperty(GENERATE_ONEOF_ANYOF_WRAPPERS, true)
                        .addAdditionalProperty("dateLibrary", "kotlinx-datetime")
                        .addTypeMapping("integer", "kotlin.Long")
                        .setInputSpec("src/test/resources/3_0/kotlin/issue25452-anyof-oneof-number.yaml")
                        .setOutputDir(multiplatformOutput.getAbsolutePath().replace("\\", "/"))
                        .toClientOptInput())
                .generate();

        Path multiplatformModels = Paths.get(multiplatformOutput + "/src/commonMain/kotlin/org/openapitools/client/models");
        for (String model : new String[]{"AnyOfValue", "OneOfValue"}) {
            TestUtils.assertFileContains(multiplatformModels.resolve(model + ".kt"),
                    "is kotlin.Double -> jsonEncoder.encodeJsonElement(JsonPrimitive(instance))");
        }
        for (String model : new String[]{"AnyOfInteger", "OneOfInteger"}) {
            TestUtils.assertFileContains(multiplatformModels.resolve(model + ".kt"),
                    "is kotlin.Long -> jsonEncoder.encodeJsonElement(JsonPrimitive(instance))");
            TestUtils.assertFileNotContains(multiplatformModels.resolve(model + ".kt"),
                    "is kotlin.String -> jsonEncoder.encodeJsonElement");
        }
    }

    private Path generateKotlinxInlineNumericEnumModels(boolean serializableModel) throws IOException {
        return generateKotlinxInlineNumericEnumModels(serializableModel, Map.of());
    }

    private Path generateKotlinxInlineNumericEnumModels(boolean serializableModel, Map<String, String> typeMappings) throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setInputSpec("src/test/resources/3_0/kotlin/issue25459-kotlinx-inline-numeric-enum.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, "kotlinx_serialization")
                .addAdditionalProperty(CodegenConstants.SERIALIZABLE_MODEL, serializableModel);
        typeMappings.forEach(configurator::addTypeMapping);

        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate();

        return Paths.get(output.getAbsolutePath(), "src/main/kotlin/org/openapitools/client/models");
    }

    @Test
    public void testKotlinxSerializationInlineNumericEnumUsesValueSerializer() throws IOException {
        Path models = generateKotlinxInlineNumericEnumModels(false);
        Path recordingKt = models.resolve("Recording.kt");

        // A plain @Serializable enum is written by serial name, so Plays would be the JSON string "1"
        // instead of the number 1. The value serializer reads and writes the Int itself.
        TestUtils.assertFileContains(recordingKt,
                "@Serializable(with = PlaysSerializer::class)",
                "enum class Plays(val value: kotlin.Int)",
                "internal object PlaysSerializer : KSerializer<Plays>",
                "decoder.decodeSerializableValue(kotlin.Int.serializer())",
                "encoder.encodeSerializableValue(kotlin.Int.serializer(), value.value)",
                "import kotlinx.serialization.KSerializer",
                "import kotlinx.serialization.builtins.serializer",
                "import kotlinx.serialization.encoding.Decoder",
                "import kotlinx.serialization.encoding.Encoder");
        // String enums stay on their @SerialName values.
        TestUtils.assertFileNotContains(recordingKt, "ModeSerializer");
        // Models without enums must not pick up the serializer imports.
        TestUtils.assertFileNotContains(models.resolve("Label.kt"), "KSerializer");
    }

    @Test
    public void testKotlinxSerializationInlineBigDecimalEnumKeepsPlainSerializable() throws IOException {
        Path recordingKt = generateKotlinxInlineNumericEnumModels(false).resolve("Recording.kt");

        // type: number maps to java.math.BigDecimal, which has no serializer() to build a value serializer from.
        TestUtils.assertFileContains(recordingKt,
                "@Serializable enum class Ratio(val value: java.math.BigDecimal)");
        TestUtils.assertFileNotContains(recordingKt, "RatioSerializer", "java.math.BigDecimal.serializer()");
        // type: number with format double maps to kotlin.Double and keeps the value serializer.
        TestUtils.assertFileContains(recordingKt,
                "@Serializable(with = WeightSerializer::class)",
                "encoder.encodeSerializableValue(kotlin.Double.serializer(), value.value)");
    }

    @Test
    public void testKotlinxSerializationInlineNumericEnumUsesValueSerializerForSerializableModel() throws IOException {
        // serializableModel imports kotlinx's Serializable under the alias KSerializable.
        Path recordingKt = generateKotlinxInlineNumericEnumModels(true).resolve("Recording.kt");

        TestUtils.assertFileContains(recordingKt,
                "@KSerializable(with = PlaysSerializer::class)",
                "internal object PlaysSerializer : KSerializer<Plays>");
    }

    @Test
    public void testKotlinxSerializationMappedNumberEnumRoundtripsAsNumber() throws IOException {
        // Issue #25588: an unformatted type: number enum keeps isNumber even when number is mapped
        // to kotlin.Double, so it must still get the value serializer and roundtrip as a number.
        Path recordingKt = generateKotlinxInlineNumericEnumModels(false, Map.of("number", "kotlin.Double"))
                .resolve("Recording.kt");

        TestUtils.assertFileContains(recordingKt,
                "@Serializable(with = RatioSerializer::class)",
                "enum class Ratio(val value: kotlin.Double)",
                "internal object RatioSerializer : KSerializer<Ratio>",
                "decoder.decodeSerializableValue(kotlin.Double.serializer())",
                "encoder.encodeSerializableValue(kotlin.Double.serializer(), value.value)");
        // Integer enums are unchanged.
        TestUtils.assertFileContains(recordingKt,
                "@Serializable(with = PlaysSerializer::class)",
                "enum class Plays(val value: kotlin.Int)");
        // String enums stay on their @SerialName values.
        TestUtils.assertFileNotContains(recordingKt, "ModeSerializer");
    }

    private Path generateMultiplatformEnumUnknownDefaultCaseModels(boolean enumUnknownDefaultCase) throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(KOTLIN_GENERATOR)
                .setLibrary("multiplatform")
                .addAdditionalProperty("dateLibrary", "kotlinx-datetime")
                .addAdditionalProperty(ENUM_UNKNOWN_DEFAULT_CASE, enumUnknownDefaultCase)
                .setInputSpec("src/test/resources/3_0/kotlin/multiplatform-enum-unknown-default-case.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(configurator.toClientOptInput()).generate();

        return Paths.get(output.getAbsolutePath(), "src/commonMain/kotlin/org/openapitools/client/models");
    }

    @Test(description = "Issue #12970: multiplatform decodes unrecognized enum values to unknown_default_open_api")
    public void testMultiplatformEnumUnknownDefaultCaseUsesFallbackSerializer() throws IOException {
        Path models = generateMultiplatformEnumUnknownDefaultCaseModels(true);
        Path petKt = models.resolve("Pet.kt");
        Path colorKt = models.resolve("Color.kt");

        // top-level string enum
        TestUtils.assertFileContains(colorKt,
                "@Serializable(with = ColorSerializer::class)",
                "internal object ColorSerializer : KSerializer<Color>",
                "decoder.decodeSerializableValue(kotlin.String.serializer())",
                "?: Color.unknown_default_open_api",
                "encoder.encodeSerializableValue(kotlin.String.serializer(), value.value)");
        // inline string enum
        TestUtils.assertFileContains(petKt,
                "import kotlinx.serialization.builtins.serializer",
                "@Serializable(with = StatusSerializer::class)",
                "internal object StatusSerializer : KSerializer<Status>",
                "?: Status.unknown_default_open_api");
        // inline non-string enums also fall back, as they do with kotlinx_serialization
        TestUtils.assertFileContains(petKt,
                "@Serializable(with = PropertySizeSerializer::class)",
                "?: PropertySize.unknown_default_open_api");
        // container enums are serialized with the item type, not the container type
        TestUtils.assertFileContains(petKt,
                "internal object CodesSerializer : KSerializer<Codes>",
                "override val descriptor = kotlin.Int.serializer().descriptor",
                "?: Codes.unknown_default_open_api");
        // top-level non-string enums keep rejecting unrecognized values, as they do with kotlinx_serialization
        TestUtils.assertFileContains(models.resolve("Priority.kt"),
                "@Serializable(with = PrioritySerializer::class)",
                "?: throw IllegalArgumentException(\"Unknown enum value: $value\")");
        TestUtils.assertFileNotContains(models.resolve("Priority.kt"), "?: Priority.unknown_default_open_api");
    }

    @Test
    public void testMultiplatformEnumWithoutUnknownDefaultCaseHasNoFallbackSerializer() throws IOException {
        Path models = generateMultiplatformEnumUnknownDefaultCaseModels(false);
        Path petKt = models.resolve("Pet.kt");
        Path colorKt = models.resolve("Color.kt");

        TestUtils.assertFileContains(colorKt, "@Serializable\nenum class Color(val value: kotlin.String)");
        TestUtils.assertFileNotContains(colorKt, "ColorSerializer", "unknown_default_open_api");
        TestUtils.assertFileNotContains(petKt,
                "Serializer",
                "import kotlinx.serialization.builtins.serializer",
                "unknown_default_open_api");
    }
}
