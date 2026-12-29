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

package org.openapitools.codegen.java;

import io.swagger.parser.OpenAPIParser;
import io.swagger.v3.oas.models.Components;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.media.*;
import io.swagger.v3.oas.models.parameters.Parameter;
import io.swagger.v3.parser.core.models.ParseOptions;
import org.mockito.Answers;
import org.mockito.Mockito;
import org.openapitools.codegen.CodegenConfig;
import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.CodegenModel;
import org.openapitools.codegen.CodegenParameter;
import org.openapitools.codegen.CodegenProperty;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.languages.AbstractJavaCodegen;
import org.openapitools.codegen.languages.JavaClientCodegen;
import org.openapitools.codegen.languages.JavaDubboServerCodegen;
import org.openapitools.codegen.languages.SpringCodegen;
import org.openapitools.codegen.testutils.ConfigAssert;
import org.openapitools.codegen.utils.ModelUtils;
import org.testng.Assert;
import org.testng.annotations.BeforeMethod;
import org.testng.annotations.Test;

import java.io.File;
import java.lang.reflect.Modifier;
import java.math.BigDecimal;
import java.time.*;
import java.util.*;
import java.util.stream.Collectors;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.tuple;
import static org.openapitools.codegen.languages.AbstractJavaCodegen.DISABLE_DISCRIMINATOR_JSON_IGNORE_PROPERTIES;

public class AbstractJavaCodegenTest {

    static final Map<String, OpenAPI> FLATTENED_SPEC = Map.of(
            "3_0/petstore", TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore.yaml"),
            "3_0/mapSchemas", TestUtils.parseFlattenSpec("src/test/resources/3_0/mapSchemas.yaml"),
            "3_0/spring/date-time-parameter-types-for-testing", TestUtils.parseFlattenSpec("src/test/resources/3_0/spring/date-time-parameter-types-for-testing.yml")
    );

    private AbstractJavaCodegen codegen;

    /**
     * In TEST-NG, test class (and its fields) is only constructed once (vs. for every test in Jupiter),
     * using @BeforeMethod to have a fresh codegen mock for each test
     */
    @BeforeMethod
    void mockAbstractCodegen() {
        codegen = Mockito.mock(
                AbstractJavaCodegen.class, Mockito.withSettings().defaultAnswer(Answers.CALLS_REAL_METHODS).useConstructor()
        );
    }

    @Test
    public void useRecordsIsOfferedOnlyBySpringAndJavaClientCodegen() {
        Map<Class<? extends CodegenConfig>, Boolean> useRecordsOptions = ServiceLoader.load(CodegenConfig.class)
                .stream()
                .filter(provider -> AbstractJavaCodegen.class.isAssignableFrom(provider.type()))
                .filter(provider -> !Modifier.isAbstract(provider.type().getModifiers()))
                .collect(Collectors.toMap(ServiceLoader.Provider::type, provider -> provider.get().cliOptions().stream()
                        .anyMatch(option -> "useRecords".equals(option.getOpt()))));

        Assert.assertTrue(useRecordsOptions.containsKey(SpringCodegen.class), "SpringCodegen must be registered");
        Assert.assertTrue(useRecordsOptions.containsKey(JavaClientCodegen.class), "JavaClientCodegen must be registered");
        useRecordsOptions.forEach((generator, offersUseRecords) ->
                Assert.assertEquals(offersUseRecords.booleanValue(), generator.equals(SpringCodegen.class) || generator.equals(JavaClientCodegen.class),
                        generator.getSimpleName() + " useRecords CLI option"));
    }

    @Test
    public void toEnumVarNameShouldNotShortenUnderScore() {
        codegen.setEnumPropertyNaming("MACRO_CASE");
        Assert.assertEquals(codegen.toEnumVarName("_", "String"), "UNDERSCORE");
        Assert.assertEquals(codegen.toEnumVarName("__", "String"), "__");
        Assert.assertEquals(codegen.toEnumVarName("_,.", "String"), "__");
    }

    /**
     * As of Java 9, '_' is a keyword, and may not be used as an identifier.
     */
    @Test
    public void toEnumVarNameShouldNotResultInSingleUnderscore() {
        codegen.setEnumPropertyNaming("MACRO_CASE");
        Assert.assertNotEquals(codegen.toEnumVarName(" ", "String"), "_");
        Assert.assertNotEquals(codegen.toEnumVarName("==", "String"), "_");
    }

    @Test
    public void toEnumVarNameAddUnderscoresIfValueIsPascalCase() {
        codegen.setEnumPropertyNaming("MACRO_CASE");
        Assert.assertEquals(codegen.toEnumVarName("OnlyCamelCase", "String"), "ONLY_CAMEL_CASE");
        Assert.assertEquals(codegen.toEnumVarName("WithNumber1", "String"), "WITH_NUMBER1");
        Assert.assertEquals(codegen.toEnumVarName("_LeadingUnderscore", "String"), "_LEADING_UNDERSCORE");
    }

    @Test
    public void toEnumVarKeepOriginal() {
        codegen.setEnumPropertyNaming(CodegenConstants.ENUM_PROPERTY_NAMING_TYPE.original.name());
        Assert.assertEquals(codegen.toEnumVarName("IfReallyNecessary_6_Keep__Original", "String"), "IfReallyNecessary_6_Keep__Original");
        Assert.assertEquals(codegen.toEnumVarName("this_should_Actually_not_Be_used_AS_ENUM_VALUE1", "String"), "this_should_Actually_not_Be_used_AS_ENUM_VALUE1");
        Assert.assertEquals(codegen.toEnumVarName("There should be warning in the logger", "String"), "thereShouldBeWarningInTheLogger");
        Assert.assertEquals(codegen.toEnumVarName("^", "String"), "CARET");
    }

    @Test
    public void toVarNameShouldAvoidOverloadingGetClassMethod() {
        Assert.assertEquals(codegen.toVarName("class"), "propertyClass");
        Assert.assertEquals(codegen.toVarName("_class"), "propertyClass");
        Assert.assertEquals(codegen.toVarName("__class"), "propertyClass");
    }

    @Test
    public void builtInTypeMappingsDoNotReplaceNamedModels() {
        for (AbstractJavaCodegen generator : List.of(new SpringCodegen(), new JavaClientCodegen(), new JavaDubboServerCodegen())) {
            generator.processOpts();
            Components components = new Components();
            generator.typeMapping().keySet().forEach(name ->
                    components.addSchemas(name, new ObjectSchema().addProperty("value", new StringSchema())));
            generator.setOpenAPI(new OpenAPI().components(components));

            for (String name : components.getSchemas().keySet()) {
                Schema<?> ref = new Schema<>().$ref("#/components/schemas/" + name);
                String modelName = generator.toModelName(name);
                assertThat(generator.getSchemaType(ref)).as("%s: %s", generator.getName(), name).isEqualTo(modelName);
                assertThat(generator.getTypeDeclaration(ref)).as("%s: %s", generator.getName(), name).isEqualTo(modelName);
            }
        }
    }

    @Test
    public void modelReferencesAreNotRemappedAfterCamelizing() {
        codegen.setOpenAPI(new OpenAPI().components(new Components()
                .addSchemas("byte_array", new ObjectSchema().addProperty("value", new StringSchema()))
                .addSchemas("AnyType", new StringSchema()._enum(List.of("a", "b")))));

        Schema<?> bytes = new Schema<>().$ref("#/components/schemas/byte_array");
        assertThat(codegen.getSchemaType(bytes)).isEqualTo("ByteArray");
        assertThat(codegen.getTypeDeclaration(bytes)).isEqualTo("ByteArray");
        assertThat(codegen.getTypeDeclaration(new ComposedSchema().addAllOfItem(bytes))).isEqualTo("ByteArray");
        assertThat(codegen.getTypeDeclaration(new MapSchema().additionalProperties(bytes))).isEqualTo("Map<String, ByteArray>");
        assertThat(codegen.getTypeDeclaration(new Schema<>().$ref("#/components/schemas/AnyType"))).isEqualTo("AnyType");
    }

    @Test
    public void toModelNameShouldNotUseProvidedMapping() {
        codegen.importMapping().put("json_myclass", "com.test.MyClass");
        Assert.assertEquals(codegen.toModelName("json_myclass"), "JsonMyclass");
    }

    @Test
    public void toModelNameUsesPascalCase() {
        Assert.assertEquals(codegen.toModelName("json_anotherclass"), "JsonAnotherclass");
    }

    @Test
    public void testPreprocessOpenApiIncludeAllMediaTypesInAcceptHeader() {
        final OpenAPI openAPI = FLATTENED_SPEC.get("3_0/petstore");
        codegen.preprocessOpenAPI(openAPI);

        Assert.assertEquals(codegen.getArtifactVersion(), openAPI.getInfo().getVersion());

        Object xAccepts = openAPI.getPaths().get("/pet").getPost().getExtensions().get("x-accepts");
        Assert.assertTrue(xAccepts instanceof String[]);
        Assert.assertTrue(List.of((String[]) xAccepts).containsAll(List.of("application/json", "application/xml")));
    }

    @Test
    public void testPreprocessOpenAPINumVersion() {
        final OpenAPI openAPIOtherNumVersion = TestUtils.parseFlattenSpec("src/test/resources/2_0/duplicateOperationIds.yaml");

        codegen.preprocessOpenAPI(openAPIOtherNumVersion);

        Assert.assertEquals(codegen.getArtifactVersion(), openAPIOtherNumVersion.getInfo().getVersion());
    }

    @Test
    public void convertVarName() {
        Assert.assertEquals(codegen.toVarName("name"), "name");
        Assert.assertEquals(codegen.toVarName("$name"), "$name");
        Assert.assertEquals(codegen.toVarName("nam$$e"), "nam$$e");
        Assert.assertEquals(codegen.toVarName("user-name"), "userName");
        Assert.assertEquals(codegen.toVarName("user_name"), "userName");
        Assert.assertEquals(codegen.toVarName("user|name"), "userName");
        Assert.assertEquals(codegen.toVarName("uSername"), "uSername");
        Assert.assertEquals(codegen.toVarName("USERname"), "usERname");
        Assert.assertEquals(codegen.toVarName("USERNAME"), "USERNAME");
        Assert.assertEquals(codegen.toVarName("USER123NAME"), "USER123NAME");
        Assert.assertEquals(codegen.toVarName("1"), "_1");
        Assert.assertEquals(codegen.toVarName("1a"), "_1a");
        Assert.assertEquals(codegen.toVarName("1A"), "_1A");
        Assert.assertEquals(codegen.toVarName("1AAAA"), "_1AAAA");
        Assert.assertEquals(codegen.toVarName("1AAaa"), "_1aAaa");
    }

    @Test
    public void convertVarNameWithCaml() {
        codegen.setCamelCaseDollarSign(true);

        Assert.assertEquals(codegen.toVarName("$name"), "$Name");
        Assert.assertEquals(codegen.toVarName("1AAaa"), "_1AAaa");
    }

    @Test
    public void convertModelName() {
        Assert.assertEquals(codegen.toModelName("name"), "Name");
        Assert.assertEquals(codegen.toModelName("$name"), "Name");
        Assert.assertEquals(codegen.toModelName("nam#e"), "Name");
        Assert.assertEquals(codegen.toModelName("$another-fake?"), "AnotherFake");
        Assert.assertEquals(codegen.toModelName("1a"), "Model1a");
        Assert.assertEquals(codegen.toModelName("1A"), "Model1A");
        Assert.assertEquals(codegen.toModelName("AAAb"), "AAAb");
        Assert.assertEquals(codegen.toModelName("aBB"), "ABB");
        Assert.assertEquals(codegen.toModelName("AaBBa"), "AaBBa");
        Assert.assertEquals(codegen.toModelName("A_B"), "AB");
        Assert.assertEquals(codegen.toModelName("A-B"), "AB");
        Assert.assertEquals(codegen.toModelName("Aa_Bb"), "AaBb");
        Assert.assertEquals(codegen.toModelName("Aa-Bb"), "AaBb");
        Assert.assertEquals(codegen.toModelName("Aa_bb"), "AaBb");
        Assert.assertEquals(codegen.toModelName("Aa-bb"), "AaBb");
    }

    @Test
    public void testInitialConfigValues() throws Exception {
        OpenAPI openAPI = TestUtils.createOpenAPI();

        codegen.processOpts();
        codegen.preprocessOpenAPI(openAPI);

        ConfigAssert configAssert = new ConfigAssert(codegen.additionalProperties());
        configAssert.assertValue(CodegenConstants.HIDE_GENERATION_TIMESTAMP, codegen::isHideGenerationTimestamp, Boolean.FALSE);
        configAssert.assertValue(CodegenConstants.MODEL_PACKAGE, codegen::modelPackage, "invalidPackageName");
        configAssert.assertValue(CodegenConstants.API_PACKAGE, codegen::apiPackage, "invalidPackageName");
        configAssert.assertValue(CodegenConstants.INVOKER_PACKAGE, codegen::getInvokerPackage, "org.openapitools");
        configAssert.assertValue(AbstractJavaCodegen.BOOLEAN_GETTER_PREFIX, "get");
        configAssert.assertValue(CodegenConstants.ARTIFACT_VERSION, codegen::getArtifactVersion, openAPI.getInfo().getVersion());
    }

    @Test
    public void testSettersForConfigValues() throws Exception {
        OpenAPI openAPI = TestUtils.createOpenAPI();


        codegen.setHideGenerationTimestamp(true);
        codegen.setModelPackage("xyz.yyyyy.zzzzzzz.model");
        codegen.setApiPackage("xyz.yyyyy.zzzzzzz.api");
        codegen.setInvokerPackage("xyz.yyyyy.zzzzzzz.invoker");
        codegen.setBooleanGetterPrefix("is");
        codegen.setArtifactVersion("0.9.0-SNAPSHOT");

        codegen.processOpts();
        codegen.preprocessOpenAPI(openAPI);
        ConfigAssert configAssert = new ConfigAssert(codegen.additionalProperties());
        configAssert.assertValue(CodegenConstants.HIDE_GENERATION_TIMESTAMP, codegen::isHideGenerationTimestamp, Boolean.TRUE);
        configAssert.assertValue(CodegenConstants.MODEL_PACKAGE, codegen::modelPackage, "xyz.yyyyy.zzzzzzz.model");
        configAssert.assertValue(CodegenConstants.API_PACKAGE, codegen::apiPackage, "xyz.yyyyy.zzzzzzz.api");
        configAssert.assertValue(CodegenConstants.INVOKER_PACKAGE, codegen::getInvokerPackage, "xyz.yyyyy.zzzzzzz.invoker");
        configAssert.assertValue(AbstractJavaCodegen.BOOLEAN_GETTER_PREFIX, "is");
        configAssert.assertValue(CodegenConstants.ARTIFACT_VERSION, codegen::getArtifactVersion, "0.9.0-SNAPSHOT");
    }

    @Test
    public void testAdditionalPropertiesPutForConfigValues() throws Exception {
        codegen.additionalProperties().put(CodegenConstants.HIDE_GENERATION_TIMESTAMP, false);
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.yyyyy.model.oooooo");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.yyyyy.api.oooooo");
        codegen.additionalProperties().put(CodegenConstants.INVOKER_PACKAGE, "xyz.yyyyy.invoker.oooooo");
        codegen.additionalProperties().put(AbstractJavaCodegen.BOOLEAN_GETTER_PREFIX, "getBoolean");
        codegen.additionalProperties().put(CodegenConstants.ARTIFACT_VERSION, "0.8.0-SNAPSHOT");

        codegen.processOpts();
        codegen.preprocessOpenAPI(TestUtils.createOpenAPI());
        ConfigAssert configAssert = new ConfigAssert(codegen.additionalProperties());
        configAssert.assertValue(CodegenConstants.HIDE_GENERATION_TIMESTAMP, codegen::isHideGenerationTimestamp, Boolean.FALSE);
        configAssert.assertValue(CodegenConstants.MODEL_PACKAGE, codegen::modelPackage, "xyz.yyyyy.model.oooooo");
        configAssert.assertValue(CodegenConstants.API_PACKAGE, codegen::apiPackage, "xyz.yyyyy.api.oooooo");
        configAssert.assertValue(CodegenConstants.INVOKER_PACKAGE, codegen::getInvokerPackage, "xyz.yyyyy.invoker.oooooo");
        configAssert.assertValue(AbstractJavaCodegen.BOOLEAN_GETTER_PREFIX, "getBoolean");
        configAssert.assertValue(CodegenConstants.ARTIFACT_VERSION, codegen::getArtifactVersion, "0.8.0-SNAPSHOT");
    }

    @Test
    public void testAdditionalModelTypeAnnotationsSemiColon() {
        codegen.additionalProperties().put(AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@Foo;@Bar");

        codegen.processOpts();
        codegen.preprocessOpenAPI(TestUtils.createOpenAPI());

        assertThat(codegen.getAdditionalModelTypeAnnotations())
                .containsExactlyInAnyOrder("@Bar", "@Foo");
    }

    @Test
    public void testAdditionalModelTypeAnnotationsNewLineLinux() {
        codegen.additionalProperties().put(AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@Foo\n@Bar");

        codegen.processOpts();
        codegen.preprocessOpenAPI(TestUtils.createOpenAPI());

        assertThat(codegen.getAdditionalModelTypeAnnotations())
                .containsExactlyInAnyOrder("@Bar", "@Foo");
    }

    @Test
    public void testAdditionalModelTypeAnnotationsNewLineWindows() {
        codegen.additionalProperties().put(AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@Foo\r\n@Bar");

        codegen.processOpts();
        codegen.preprocessOpenAPI(TestUtils.createOpenAPI());

        assertThat(codegen.getAdditionalModelTypeAnnotations())
                .containsExactlyInAnyOrder("@Bar", "@Foo");
    }

    @Test
    public void testAdditionalModelTypeAnnotationsMixed() {
        codegen.additionalProperties().put(AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, " \t @Foo;\r\n@Bar  ;\n @Foobar  ");

        codegen.processOpts();
        codegen.preprocessOpenAPI(TestUtils.createOpenAPI());

        assertThat(codegen.getAdditionalModelTypeAnnotations())
                .containsExactlyInAnyOrder("@Bar", "@Foo", "@Foobar");
    }

    @Test
    public void testAdditionalModelTypeAnnotationsNoDuplicate() {
        codegen.additionalProperties().put(AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@Foo;@Bar;@Foo");

        codegen.processOpts();
        codegen.preprocessOpenAPI(TestUtils.createOpenAPI());

        assertThat(codegen.getAdditionalModelTypeAnnotations())
                .containsExactlyInAnyOrder("@Bar", "@Foo", "@Foo");
    }

    @Test
    public void toEnumValue() {
        Assert.assertEquals(codegen.toEnumValue("1", "Integer"), "1");
        Assert.assertEquals(codegen.toEnumValue("42", "Double"), "42");
        Assert.assertEquals(codegen.toEnumValue("1337", "Long"), "1337l");
        Assert.assertEquals(codegen.toEnumValue("3.14", "Float"), "3.14f");
        Assert.assertEquals(codegen.toEnumValue("schema.json", "URI"), "URI.create(\"schema.json\")");
    }

    @Test
    public void apiFileFolder() {
        codegen.setOutputDir("/User/open.api.tools");
        codegen.setSourceFolder("source.folder");
        codegen.setApiPackage("org.openapitools.codegen.api");
        Assert.assertEquals(codegen.apiFileFolder(), "/User/open.api.tools/source.folder/org/openapitools/codegen/api".replace('/', File.separatorChar));
    }

    @Test
    public void apiTestFileFolder() {
        codegen.setOutputDir("/User/open.api.tools");
        codegen.setTestFolder("test.folder");
        codegen.setApiPackage("org.openapitools.codegen.api");
        Assert.assertEquals(codegen.apiTestFileFolder(), "/User/open.api.tools/test.folder/org/openapitools/codegen/api".replace('/', File.separatorChar));
    }

    @Test
    public void modelTestFileFolder() {
        codegen.setOutputDir("/User/open.api.tools");
        codegen.setTestFolder("test.folder");
        codegen.setModelPackage("org.openapitools.codegen.model");
        Assert.assertEquals(codegen.modelTestFileFolder(), "/User/open.api.tools/test.folder/org/openapitools/codegen/model".replace('/', File.separatorChar));
    }

    @Test
    public void apiTestFileFolderDirect() {
        codegen.setOutputTestFolder("/User/open.api.tools");
        codegen.setTestFolder("test.folder");
        codegen.setApiPackage("org.openapitools.codegen.api");
        Assert.assertEquals(codegen.apiTestFileFolder(), "/User/open.api.tools/test.folder/org/openapitools/codegen/api".replace('/', File.separatorChar));
    }

    @Test
    public void modelTestFileFolderDirect() {
        codegen.setOutputTestFolder("/User/open.api.tools");
        codegen.setTestFolder("test.folder");
        codegen.setModelPackage("org.openapitools.codegen.model");
        Assert.assertEquals(codegen.modelTestFileFolder(), "/User/open.api.tools/test.folder/org/openapitools/codegen/model".replace('/', File.separatorChar));
    }

    @Test
    public void modelFileFolder() {
        codegen.setOutputDir("/User/open.api.tools");
        codegen.setSourceFolder("source.folder");
        codegen.setModelPackage("org.openapitools.codegen.model");
        Assert.assertEquals(codegen.modelFileFolder(), "/User/open.api.tools/source.folder/org/openapitools/codegen/model".replace('/', File.separatorChar));
    }

    @Test
    public void apiDocFileFolder() {
        codegen.setOutputDir("/User/open.api.tools");
        Assert.assertEquals(codegen.apiDocFileFolder(), "/User/open.api.tools/docs/".replace('/', File.separatorChar));
    }

    @Test(description = "tests if API version specification is used if no version is provided in additional properties")
    public void openApiVersionTest() {

        codegen.processOpts();
        codegen.preprocessOpenAPI(TestUtils.createOpenAPI());

        Assert.assertEquals(codegen.getArtifactVersion(), "1.0.7");
    }

    @Test(description = "tests if API version specification is used if no version is provided in additional properties with snapshot version")
    public void openApiSnapShotVersionTest() {
        codegen.additionalProperties().put("snapshotVersion", "true");

        codegen.processOpts();
        codegen.preprocessOpenAPI(TestUtils.createOpenAPI());

        Assert.assertEquals(codegen.getArtifactVersion(), "1.0.7-SNAPSHOT");
    }

    @Test(description = "tests if artifactVersion additional property is used")
    public void additionalPropertyArtifactVersionTest() {
        codegen.additionalProperties().put("artifactVersion", "1.1.1");

        codegen.processOpts();
        codegen.preprocessOpenAPI(TestUtils.createOpenAPI());

        Assert.assertEquals(codegen.getArtifactVersion(), "1.1.1");
    }

    @Test(description = "tests if artifactVersion additional property is used with snapshot parameter")
    public void additionalPropertyArtifactSnapShotVersionTest() {

        codegen.additionalProperties().put("artifactVersion", "1.1.1");
        codegen.additionalProperties().put("snapshotVersion", "true");

        codegen.processOpts();
        codegen.preprocessOpenAPI(TestUtils.createOpenAPI());

        Assert.assertEquals(codegen.getArtifactVersion(), "1.1.1-SNAPSHOT");
    }

    @Test(description = "tests if default version is used when neither OpenAPI version nor artifactVersion additional property has been provided")
    public void defaultVersionTest() {
        codegen.setArtifactVersion(null);
        OpenAPI api = TestUtils.createOpenAPI();
        api.getInfo().setVersion(null);

        codegen.processOpts();
        codegen.preprocessOpenAPI(api);

        Assert.assertEquals(codegen.getArtifactVersion(), "1.0.0");
    }

    @Test(description = "tests if default version with snapshot is used when neither OpenAPI version nor artifactVersion additional property has been provided")
    public void snapshotVersionTest() {

        codegen.additionalProperties().put("snapshotVersion", "true");
        OpenAPI api = TestUtils.createOpenAPI();
        api.getInfo().setVersion(null);

        codegen.processOpts();
        codegen.preprocessOpenAPI(api);

        Assert.assertEquals(codegen.getArtifactVersion(), "1.0.0-SNAPSHOT");
    }

    @Test(description = "tests if default version with snapshot is used when OpenAPI version has been provided")
    public void snapshotVersionOpenAPITest() {

        codegen.additionalProperties().put(CodegenConstants.SNAPSHOT_VERSION, "true");
        OpenAPI api = TestUtils.createOpenAPI();
        api.getInfo().setVersion("2.0");

        codegen.processOpts();
        codegen.preprocessOpenAPI(api);

        Assert.assertEquals(codegen.getArtifactVersion(), "2.0-SNAPSHOT");
    }

    @Test(description = "tests if setting an artifact version programmatically persists to additional properties, when openapi version is null")
    public void allowsProgrammaticallySettingArtifactVersionWithNullOpenApiVersion() {
        final String version = "9.8.7-rc1";
        codegen.setArtifactVersion(version);
        OpenAPI api = TestUtils.createOpenAPI();
        api.getInfo().setVersion(null);

        codegen.processOpts();
        codegen.preprocessOpenAPI(api);

        Assert.assertEquals(codegen.getArtifactVersion(), version);
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.ARTIFACT_VERSION), version);
    }

    @Test(description = "tests if setting an artifact version programmatically persists to additional properties, even when openapi version is specified")
    public void allowsProgrammaticallySettingArtifactVersionWithSpecifiedOpenApiVersion() {
        final String version = "9.8.7-rc1";
        codegen.setArtifactVersion(version);
        OpenAPI api = TestUtils.createOpenAPI();
        api.getInfo().setVersion("1.2.3-SNAPSHOT");

        codegen.processOpts();
        codegen.preprocessOpenAPI(api);

        Assert.assertEquals(codegen.getArtifactVersion(), version);
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.ARTIFACT_VERSION), version);
    }

    @Test(description = "tests if a null in addition properties artifactVersion results in default version")
    public void usesDefaultVersionWhenAdditionalPropertiesVersionIsNull() {
        final String version = "1.0.0";
        OpenAPI api = TestUtils.createOpenAPI();
        api.getInfo().setVersion(null);
        codegen.setArtifactVersion(null);
        codegen.additionalProperties().put(CodegenConstants.ARTIFACT_VERSION, null);

        codegen.processOpts();
        codegen.preprocessOpenAPI(api);

        Assert.assertEquals(codegen.getArtifactVersion(), version);
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.ARTIFACT_VERSION), version);
    }


    @Test(description = "tests if default version with snapshot is used when setArtifactVersion is used")
    public void snapshotVersionAlreadySnapshotTest() {

        codegen.additionalProperties().put(CodegenConstants.SNAPSHOT_VERSION, "true");
        codegen.setArtifactVersion("4.1.2-SNAPSHOT");

        codegen.processOpts();
        codegen.preprocessOpenAPI(TestUtils.createOpenAPI());

        Assert.assertEquals(codegen.getArtifactVersion(), "4.1.2-SNAPSHOT");
    }

    @Test
    public void toDefaultValueDateTimeLegacyTest() {
        codegen.setDateLibrary("legacy");
        String defaultValue;

        // Test default value for date format (DateSchema)
        DateSchema dateSchema = new DateSchema();

        TimeZone.setDefault(TimeZone.getTimeZone("UTC"));
        LocalDate defaultLocalDate = LocalDate.of(2021, 5, 23);
        Date date = Date.from(defaultLocalDate.atStartOfDay(ZoneId.systemDefault()).toInstant());
        Assert.assertEquals(date.toString(), "Sun May 23 00:00:00 UTC 2021");

        dateSchema.setDefault(date);
        defaultValue = codegen.toDefaultValue(dateSchema);

        // dateLibrary <> java8
        Assert.assertEquals(defaultValue, "Sun May 23 00:00:00 UTC 2021");

        // Test default value for date format (DateTimeSchema)
        DateTimeSchema dateTimeSchema = new DateTimeSchema();

        OffsetDateTime defaultDateTime = OffsetDateTime.parse("1984-12-19T03:39:57-09:00");
        Assert.assertEquals(defaultDateTime.toString(), "1984-12-19T03:39:57-09:00");

        dateTimeSchema.setDefault(defaultDateTime);
        defaultValue = codegen.toDefaultValue(dateTimeSchema);

        // dateLibrary <> java8
        Assert.assertEquals(defaultValue, "1984-12-19T03:39:57-09:00");

        // Test default value for time-local format
        StringSchema timeLocalSchema = new StringSchema();
        timeLocalSchema.setFormat("time-local");
        timeLocalSchema.setDefault(LocalTime.parse("10:15:30"));
        defaultValue = codegen.toDefaultValue(timeLocalSchema);

        // dateLibrary <> java8
        Assert.assertEquals(defaultValue, "10:15:30");

        // Test default value for date-time-local format
        StringSchema dateTimeLocalSchema = new StringSchema();
        dateTimeLocalSchema.setFormat("date-time-local");
        dateTimeLocalSchema.setDefault(LocalDateTime.parse("2007-12-03T10:15:30"));
        defaultValue = codegen.toDefaultValue(dateTimeLocalSchema);

        // dateLibrary <> java8
        Assert.assertEquals(defaultValue, "2007-12-03T10:15:30");
    }

    @Test
    public void toDefaultValueTest() {
        codegen.setDateLibrary("java8");

        Schema<?> schema = new ObjectSchema().addProperty("id", new IntegerSchema().format("int32")).minItems(1);
        String defaultValue = codegen.toDefaultValue(schema);
        Assert.assertEquals(defaultValue, "null");

        // Create an alias to an array schema
        Schema<?> nestedArraySchema = new ArraySchema().items(new IntegerSchema().format("int32"));
        codegen.setOpenAPI(new OpenAPI().components(new Components().addSchemas("NestedArray", nestedArraySchema)));

        // Create an array schema with item type set to the array alias
        schema = new ArraySchema().items(new Schema<>().$ref("#/components/schemas/NestedArray"));

        ModelUtils.setGenerateAliasAsModel(false);
        defaultValue = codegen.toDefaultValue(codegen.fromProperty("", schema), schema);
        Assert.assertEquals(defaultValue, "new ArrayList<>()");

        ModelUtils.setGenerateAliasAsModel(true);
        defaultValue = codegen.toDefaultValue(codegen.fromProperty("", schema), schema);
        Assert.assertEquals(defaultValue, "new ArrayList<>()");

        // Create a map schema with additionalProperties type set to array alias
        schema = new MapSchema().additionalProperties(new Schema<>().$ref("#/components/schemas/NestedArray"));

        ModelUtils.setGenerateAliasAsModel(false);
        defaultValue = codegen.toDefaultValue(codegen.fromProperty("", schema), schema);
        Assert.assertEquals(defaultValue, "new HashMap<>()");

        ModelUtils.setGenerateAliasAsModel(true);
        defaultValue = codegen.toDefaultValue(codegen.fromProperty("", schema), schema);
        Assert.assertEquals(defaultValue, "new HashMap<>()");

        // Test default value for date format
        DateSchema dateSchema = new DateSchema();
        LocalDate defaultLocalDate = LocalDate.of(2019, 2, 15);
        Date date = Date.from(defaultLocalDate.atStartOfDay(ZoneId.systemDefault()).toInstant());
        dateSchema.setDefault(date);
        defaultValue = codegen.toDefaultValue(codegen.fromProperty("", schema), dateSchema);
        Assert.assertEquals(defaultValue, "LocalDate.parse(\"" + defaultLocalDate + "\")");

        DateTimeSchema dateTimeSchema = new DateTimeSchema();
        OffsetDateTime defaultDateTime = OffsetDateTime.parse("1984-12-19T03:39:57-08:00");
        ZonedDateTime expectedDateTime = defaultDateTime.atZoneSameInstant(ZoneId.systemDefault());
        dateTimeSchema.setDefault(defaultDateTime);
        defaultValue = codegen.toDefaultValue(codegen.fromProperty("", schema), dateTimeSchema);
        Assert.assertTrue(defaultValue.startsWith("OffsetDateTime.parse(\"" + expectedDateTime));

        // Test default value for number without format
        NumberSchema numberSchema = new NumberSchema();
        Double doubleValue = 100.0;
        numberSchema.setDefault(doubleValue);
        defaultValue = codegen.toDefaultValue(codegen.fromProperty("", schema), numberSchema);
        Assert.assertEquals(defaultValue, "new BigDecimal(\"" + doubleValue + "\")");

        // Test default value for number with format set to double
        numberSchema.setFormat("double");
        defaultValue = codegen.toDefaultValue(codegen.fromProperty("", schema), numberSchema);
        Assert.assertEquals(defaultValue, doubleValue + "d");

        // Test default value for time-local format
        StringSchema timeLocalSchema = new StringSchema();
        timeLocalSchema.setFormat("time-local");
        timeLocalSchema.setDefault("10:15:30");
        defaultValue = codegen.toDefaultValue(codegen.fromProperty("", timeLocalSchema), timeLocalSchema);
        Assert.assertEquals(defaultValue, "LocalTime.parse(\"10:15:30\")");

        // Test default value for date-time-local format
        StringSchema dateTimeLocalSchema = new StringSchema();
        dateTimeLocalSchema.setFormat("date-time-local");
        dateTimeLocalSchema.setDefault("2007-12-03T10:15:30");
        defaultValue = codegen.toDefaultValue(codegen.fromProperty("", dateTimeLocalSchema), dateTimeLocalSchema);
        Assert.assertEquals(defaultValue, "LocalDateTime.parse(\"2007-12-03T10:15:30\")");
    }

    @Test
    public void toDefaultValueForComposedObjectWithDefaultTest() {
        // A `$ref` to an object schema combined with a sibling `default` is parsed as a composed (allOf)
        // schema, so the object's properties live in the `allOf` members. The default must still be rendered
        // as a compilable fluent builder expression rather than the raw JSON object (see #23795).
        codegen.setDateLibrary("java8");
        codegen.setOpenAPI(new OpenAPI().components(new Components()
                .addSchemas("Nested", new ObjectSchema()
                        .addProperty("one", new StringSchema())
                        .addProperty("two", new StringSchema()))));

        Map<String, Object> defaultValue = new LinkedHashMap<>();
        defaultValue.put("one", "one");
        defaultValue.put("two", "two");

        Schema<?> composed = new ComposedSchema()
                .addAllOfItem(new Schema<>().$ref("#/components/schemas/Nested"));
        composed.setDefault(defaultValue);

        CodegenProperty cp = codegen.fromProperty("test", composed);
        String rendered = codegen.toDefaultValue(cp, composed);

        Assert.assertEquals(rendered, "new " + cp.datatypeWithEnum + "().one(\"one\").two(\"two\")");
    }

    @Test
    public void toDefaultValueForComposedOneOfSelectsMatchingMemberTest() {
        ObjectSchema first = new ObjectSchema();
        first.addProperty("firstOnly", new StringSchema());
        ObjectSchema later = new ObjectSchema();
        later.addProperty("laterOnly", new StringSchema());
        OpenAPI openAPI = new OpenAPI().components(new Components()
                .addSchemas("First", first)
                .addSchemas("Later", later));
        codegen.setOpenAPI(openAPI);

        ComposedSchema composed = new ComposedSchema();
        composed.addOneOfItem(new Schema<>().$ref("#/components/schemas/First"));
        composed.addOneOfItem(new Schema<>().$ref("#/components/schemas/Later"));
        composed.setDefault(Map.of("laterOnly", "later"));

        CodegenProperty cp = codegen.fromProperty("choice", composed);
        String rendered = codegen.toDefaultValue(cp, composed);

        Assert.assertTrue(rendered.contains("new Later().laterOnly(\"later\")"), rendered);
        Assert.assertFalse(rendered.contains("new First()"), rendered);
    }

    @Test
    public void toDefaultValueForRecursiveComposedSchemaDoesNotOverflow() {
        ComposedSchema recursive = new ComposedSchema();
        recursive.addProperty("name", new StringSchema());
        recursive.addAllOfItem(new Schema<>().$ref("#/components/schemas/Recursive"));
        recursive.setDefault(Map.of("name", "recursive"));
        codegen.setOpenAPI(new OpenAPI().components(new Components().addSchemas("Recursive", recursive)));

        CodegenProperty property = codegen.fromProperty("recursive", recursive);
        String rendered = codegen.toDefaultValue(property, recursive);

        Assert.assertEquals(rendered, "new " + property.datatypeWithEnum + "().name(\"recursive\")");
    }

    @Test
    public void toDefaultValueForNestedDatesUsesConfiguredDateLibraryTest() {
        ObjectSchema nested = new ObjectSchema();
        nested.addProperty("date", new DateSchema());
        nested.addProperty("dateTime", new DateTimeSchema());
        StringSchema timeLocal = new StringSchema();
        timeLocal.setFormat("time-local");
        nested.addProperty("timeLocal", timeLocal);
        StringSchema dateTimeLocal = new StringSchema();
        dateTimeLocal.setFormat("date-time-local");
        nested.addProperty("dateTimeLocal", dateTimeLocal);
        Map<String, Object> defaultValue = new LinkedHashMap<>();
        defaultValue.put("date", "2019-02-15");
        defaultValue.put("dateTime", "1984-12-19T03:39:57-08:00");
        defaultValue.put("timeLocal", "10:15:30");
        defaultValue.put("dateTimeLocal", "2007-12-03T10:15:30");
        nested.setDefault(defaultValue);
        codegen.setOpenAPI(new OpenAPI().components(new Components().addSchemas("Nested", nested)));

        codegen.setDateLibrary("java8");
        CodegenProperty java8Property = codegen.fromProperty("nested", nested);
        String java8Rendered = codegen.toDefaultValue(java8Property, nested);
        Assert.assertTrue(java8Rendered.contains(".date(java.time.LocalDate.parse(\"2019-02-15\"))"), java8Rendered);
        Assert.assertTrue(java8Rendered.contains(".dateTime(java.time.OffsetDateTime.parse(\"1984-12-19T03:39:57-08:00\""),
                java8Rendered);
        Assert.assertTrue(java8Rendered.contains(".timeLocal(java.time.LocalTime.parse(\"10:15:30\"))"), java8Rendered);
        Assert.assertTrue(java8Rendered.contains(".dateTimeLocal(java.time.LocalDateTime.parse(\"2007-12-03T10:15:30\"))"),
                java8Rendered);

        codegen.setDateLibrary("java8-localdatetime");
        CodegenProperty localDateTimeProperty = codegen.fromProperty("nested", nested);
        String localDateTimeRendered = codegen.toDefaultValue(localDateTimeProperty, nested);
        Assert.assertTrue(localDateTimeRendered.contains(".dateTime(java.time.OffsetDateTime.parse(\"1984-12-19T03:39:57-08:00\").toLocalDateTime())"),
                localDateTimeRendered);

        codegen.setDateLibrary("joda");
        CodegenProperty jodaProperty = codegen.fromProperty("nested", nested);
        String jodaRendered = codegen.toDefaultValue(jodaProperty, nested);
        Assert.assertTrue(jodaRendered.contains(".date(org.joda.time.LocalDate.parse(\"2019-02-15\"))"), jodaRendered);
        Assert.assertTrue(jodaRendered.contains(".dateTime(org.joda.time.DateTime.parse(\"1984-12-19T03:39:57-08:00\"))"),
                jodaRendered);
        Assert.assertFalse(jodaRendered.contains("java.time"), jodaRendered);

        codegen.setDateLibrary("legacy");
        CodegenProperty legacyProperty = codegen.fromProperty("nested", nested);
        String legacyRendered = codegen.toDefaultValue(legacyProperty, nested);
        Assert.assertFalse(legacyRendered.contains("java.time"), legacyRendered);
        Assert.assertFalse(legacyRendered.contains("org.joda.time"), legacyRendered);
        Assert.assertEquals(legacyRendered, "new " + legacyProperty.datatypeWithEnum
                + "().timeLocal(\"10:15:30\").dateTimeLocal(\"2007-12-03T10:15:30\")");
    }

    @Test
    public void toDefaultValueForObjectWithEnumPropertyDefaultTest() {
        // An object default that contains an enum property must render the enum constant
        // (e.g. `OutputFormat.OrderEnum.SIMILARITY`) rather than a raw quoted string, which
        // would not compile (see #24298).
        ObjectSchema outputFormat = new ObjectSchema();
        outputFormat.addProperty("order", new StringSchema()._enum(java.util.Arrays.asList("IMPORTANCE", "SIMILARITY")));
        outputFormat.addProperty("limit", new IntegerSchema());
        Map<String, Object> defaultValue = new LinkedHashMap<>();
        defaultValue.put("order", "SIMILARITY");
        defaultValue.put("limit", 10);
        outputFormat.setDefault(defaultValue);

        codegen.setOpenAPI(new OpenAPI().components(new Components().addSchemas("OutputFormat", outputFormat)));

        CodegenProperty cp = codegen.fromProperty("format", new Schema<>().$ref("#/components/schemas/OutputFormat"));
        String rendered = codegen.toDefaultValue(cp, outputFormat);

        Assert.assertEquals(rendered, "new " + cp.datatypeWithEnum + "().order("
                + cp.datatypeWithEnum + ".OrderEnum.SIMILARITY).limit(10)");
    }

    @Test
    public void toDefaultValueForComposedEnumWithDefaultTest() {
        // A `$ref` to an enum schema combined with a sibling `default` is parsed as a composed (allOf)
        // schema that wraps a non-object, so getComposedSchemaProperties resolves no properties. The raw
        // enum default must still be preserved (for later enum var-name conversion, e.g. `CurrencyCode.EUR`)
        // rather than dropped to null, which regressed the standard `allOf` + sibling-`default` idiom (see #24384).
        codegen.setDateLibrary("java8");
        codegen.setOpenAPI(new OpenAPI().components(new Components()
                .addSchemas("CurrencyCode", new StringSchema()._enum(Arrays.asList("EUR", "USD")))));

        Schema<?> composed = new ComposedSchema()
                .addAllOfItem(new Schema<>().$ref("#/components/schemas/CurrencyCode"));
        composed.setDefault("EUR");

        CodegenProperty cp = codegen.fromProperty("currency", composed);
        String rendered = codegen.toDefaultValue(cp, composed);

        Assert.assertEquals(rendered, "EUR");
    }

    @Test
    public void dateDefaultValueIsIsoDate() {
        final OpenAPI openAPI = FLATTENED_SPEC.get("3_0/spring/date-time-parameter-types-for-testing");
        codegen.setOpenAPI(openAPI);

        Set<String> imports = new HashSet<>();
        CodegenParameter parameter = codegen.fromParameter(openAPI.getPaths().get("/thingy/{date}").getGet().getParameters().get(2), imports);

        Assert.assertEquals(parameter.dataType, "Date");
        Assert.assertTrue(parameter.isDate);
        Assert.assertEquals(parameter.defaultValue, "1974-01-01");
        Assert.assertEquals(imports.size(), 1);
        Assert.assertEquals(imports.iterator().next(), "Date");

        Assert.assertNotNull(parameter.getSchema());
        Assert.assertEquals(parameter.getSchema().baseType, "Date");
    }

    @Test
    public void dateDefaultValueIsIsoDateTime() {
        final OpenAPI openAPI = FLATTENED_SPEC.get("3_0/spring/date-time-parameter-types-for-testing");
        codegen.setOpenAPI(openAPI);

        Set<String> imports = new HashSet<>();
        CodegenParameter parameter = codegen.fromParameter(openAPI.getPaths().get("/thingy/{date}").getGet().getParameters().get(1), imports);

        Assert.assertEquals(parameter.dataType, "Date");
        Assert.assertTrue(parameter.isDateTime);
        Assert.assertEquals(parameter.defaultValue, "1973-12-19T03:39:57-08:00");
        Assert.assertEquals(imports.size(), 1);
        Assert.assertEquals(imports.iterator().next(), "Date");

        Assert.assertNotNull(parameter.getSchema());
        Assert.assertEquals(parameter.getSchema().baseType, "Date");
    }

    @Test
    public void getTypeDeclarationGivenSchemaMappingTest() {
        codegen.schemaMapping().put("MyStringType", "com.example.foo");
        codegen.setOpenAPI(new OpenAPI().components(new Components().addSchemas("MyStringType", new StringSchema())));
        Schema<?> schema = new ArraySchema().items(new Schema<>().$ref("#/components/schemas/MyStringType"));

        String defaultValue = codegen.getTypeDeclaration(schema);

        Assert.assertEquals(defaultValue, "List<com.example.foo>");
    }

    @Test
    public void getTypeDeclarationTest() {

        Schema<?> schema = new ObjectSchema().addProperty("id", new IntegerSchema().format("int32")).minItems(1);
        String defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "Object");

        // Create an alias to an array schema
        Schema<?> nestedArraySchema = new ArraySchema().items(new IntegerSchema().format("int32"));
        codegen.setOpenAPI(new OpenAPI().components(new Components().addSchemas("NestedArray", nestedArraySchema)));

        // Create an array schema with item type set to the array alias
        schema = new ArraySchema().items(new Schema<>().$ref("#/components/schemas/NestedArray"));

        ModelUtils.setGenerateAliasAsModel(false);
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<List<Integer>>");

        ModelUtils.setGenerateAliasAsModel(true);
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<NestedArray>");

        // Create an array schema with item type set to the array alias
        schema = new ArraySchema().items(new Schema<>().$ref("#/components/schemas/NestedArray"));
        schema.setUniqueItems(true);

        ModelUtils.setGenerateAliasAsModel(false);
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "Set<List<Integer>>");

        ModelUtils.setGenerateAliasAsModel(true);
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "Set<NestedArray>");

        // Create a map schema with additionalProperties type set to array alias
        schema = new MapSchema().additionalProperties(new Schema<>().$ref("#/components/schemas/NestedArray"));

        ModelUtils.setGenerateAliasAsModel(false);
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "Map<String, List<Integer>>");

        ModelUtils.setGenerateAliasAsModel(true);
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "Map<String, NestedArray>");
    }

    @Test
    public void processOptsBooleanTrueFromString() {
        codegen.additionalProperties().put(CodegenConstants.SNAPSHOT_VERSION, "true");

        codegen.preprocessOpenAPI(FLATTENED_SPEC.get("3_0/petstore"));

        Assert.assertTrue((boolean) codegen.additionalProperties().get(CodegenConstants.SNAPSHOT_VERSION));
    }

    @Test
    public void processOptsBooleanTrueFromBoolean() {
        codegen.additionalProperties().put(CodegenConstants.SNAPSHOT_VERSION, true);

        codegen.preprocessOpenAPI(FLATTENED_SPEC.get("3_0/petstore"));

        Assert.assertTrue((boolean) codegen.additionalProperties().get(CodegenConstants.SNAPSHOT_VERSION));
    }

    @Test
    public void processOptsBooleanFalseFromString() {
        codegen.additionalProperties().put(CodegenConstants.SNAPSHOT_VERSION, "false");

        codegen.preprocessOpenAPI(FLATTENED_SPEC.get("3_0/petstore"));

        Assert.assertFalse((boolean) codegen.additionalProperties().get(CodegenConstants.SNAPSHOT_VERSION));
    }

    @Test
    public void processOptsBooleanFalseFromBoolean() {
        codegen.additionalProperties().put(CodegenConstants.SNAPSHOT_VERSION, false);

        codegen.preprocessOpenAPI(FLATTENED_SPEC.get("3_0/petstore"));

        Assert.assertFalse((boolean) codegen.additionalProperties().get(CodegenConstants.SNAPSHOT_VERSION));
    }

    @Test
    public void processOptsBooleanFalseFromGarbage() {
        codegen.additionalProperties().put(CodegenConstants.SNAPSHOT_VERSION, "blibb");

        codegen.preprocessOpenAPI(FLATTENED_SPEC.get("3_0/petstore"));

        Assert.assertFalse((boolean) codegen.additionalProperties().get(CodegenConstants.SNAPSHOT_VERSION));
    }

    @Test
    public void processOptsBooleanFalseFromNumeric() {
        codegen.additionalProperties().put(CodegenConstants.SNAPSHOT_VERSION, 42L);
        codegen.preprocessOpenAPI(FLATTENED_SPEC.get("3_0/petstore"));
        Assert.assertFalse((boolean) codegen.additionalProperties().get(CodegenConstants.SNAPSHOT_VERSION));
    }

    @Test
    public void nullDefaultValueForModelWithDynamicProperties() {
        final OpenAPI openAPI = FLATTENED_SPEC.get("3_0/mapSchemas");
        codegen.additionalProperties().put(CodegenConstants.GENERATE_ALIAS_AS_MODEL, true);
        codegen.setOpenAPI(openAPI);

        Schema<?> schema = openAPI.getComponents().getSchemas().get("ModelWithAdditionalProperties");
        CodegenModel cm = codegen.fromModel("ModelWithAdditionalProperties", schema);
        Assert.assertEquals(cm.vars.size(), 1, "Expected single declared var");
        Assert.assertEquals(cm.vars.get(0).name, "id");
        Assert.assertNull(cm.defaultValue, "Expected no defined default value in spec");

        String defaultValue = codegen.toDefaultValue(schema);
        Assert.assertEquals(defaultValue, "null");
    }

    @Test
    public void maplikeDefaultValueForModelWithStringToStringMapping() {
        final OpenAPI openAPI = FLATTENED_SPEC.get("3_0/mapSchemas");
        codegen.additionalProperties().put(CodegenConstants.GENERATE_ALIAS_AS_MODEL, true);
        codegen.setOpenAPI(openAPI);

        Schema<?> schema = openAPI.getComponents().getSchemas().get("ModelWithStringToStringMapping");
        CodegenModel cm = codegen.fromModel("ModelWithAdditionalProperties", schema);
        Assert.assertEquals(cm.vars.size(), 0, "Expected no declared vars");
        Assert.assertNull(cm.defaultValue, "Expected no defined default value in spec");

        String defaultValue = codegen.toDefaultValue(schema);
        Assert.assertEquals(defaultValue, "null", "Expected string-string map aliased model to default to null since nullable is not set to true");
    }

    @Test
    public void maplikeDefaultValueForModelWithStringToModelMapping() {
        final OpenAPI openAPI = FLATTENED_SPEC.get("3_0/mapSchemas");
        codegen.additionalProperties().put(CodegenConstants.GENERATE_ALIAS_AS_MODEL, true);
        codegen.setOpenAPI(openAPI);

        Schema<?> schema = openAPI.getComponents().getSchemas().get("ModelWithStringToModelMapping");
        CodegenModel cm = codegen.fromModel("ModelWithStringToModelMapping", schema);
        Assert.assertEquals(cm.vars.size(), 0, "Expected no declared vars");
        Assert.assertNull(cm.defaultValue, "Expected no defined default value in spec");

        String defaultValue = codegen.toDefaultValue(schema);
        Assert.assertEquals(defaultValue, "null", "Expected string-ref map aliased model to default to null since nullable is not set to tru");
    }

    @Test
    public void srcMainFolderShouldNotBeOperatingSystemSpecificPaths() {
        // it's not responsibility of the generator to fix OS-specific paths. This is left to template manager.
        // This path must be non-OS-specific for expectations in source outputs (e.g. gradle build files)
        Assert.assertEquals(codegen.getSourceFolder(), "src/main/java");
    }

    @Test
    public void srcTestFolderShouldNotBeOperatingSystemSpecificPaths() {
        // it's not responsibility of the generator to fix OS-specific paths. This is left to template manager.
        // This path must be non-OS-specific for expectations in source outputs (e.g. gradle build files)
        Assert.assertEquals(codegen.getTestFolder(), "src/test/java");
    }

    @Test
    public void testOneOfModelImports() {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/oneOf_nonPrimitive.yaml");
        codegen.setOpenAPI(openAPI);
        codegen.preprocessOpenAPI(openAPI);

        Schema<?> schema = openAPI.getComponents().getSchemas().get("Example");
        CodegenModel cm = codegen.fromModel("Example", schema);
        Assert.assertEquals(cm.imports.size(), 3);
        Assert.assertTrue(cm.imports.contains("BigDecimal"));
        Assert.assertTrue(cm.imports.contains("Date"));
        Assert.assertTrue(cm.imports.contains("UUID"));
    }

    @Test
    public void arrayParameterDefaultValueDoesNotNeedBraces() {
        ParseOptions parseOptions = new ParseOptions();
        parseOptions.setResolve(true);
        final OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/issue_16223.yaml", null, parseOptions)
                .getOpenAPI();
        codegen.setOpenAPI(openAPI);

        Map<String, Schema<?>> schemas = openAPI.getPaths().get("/test").getGet().getParameters().stream()
                .collect(Collectors.toMap(
                        Parameter::getName,
                        p -> ModelUtils.getReferencedSchema(openAPI, p.getSchema())));
        Assert.assertEquals(codegen.toDefaultParameterValue(schemas.get("fileEnumWithDefault")), "A,B");
        Assert.assertEquals(codegen.toDefaultParameterValue(schemas.get("fileEnumWithDefaultEmpty")), "");
        Assert.assertEquals(codegen.toDefaultParameterValue(schemas.get("inlineEnumWithDefault")), "A,B");
        Assert.assertEquals(codegen.toDefaultParameterValue(schemas.get("inlineEnumWithDefaultEmpty")), "");
    }

    @Test
    public void ignoreBeanValidationAnnotationsTest() {
        codegen.additionalProperties().put("useBeanValidation", true);

        Schema<?> schema = new Schema<>().type("string").format("uuid").pattern("^[a-z]$").maxLength(36);
        String defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "UUID");

        schema = new Schema<>().type("string").format("uri").pattern("^[a-z]$").maxLength(36);
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "URI");

        schema = new Schema<>().type("string").format("byte").pattern("^[a-z]$").maxLength(36);
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "byte[]");

        schema = new Schema<>().type("string").format("binary").pattern("^[a-z]$").maxLength(36);
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "File");

        schema = new Schema<>().type("string")._enum(List.of("A", "B")).pattern("^[a-z]$").maxLength(36);
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "String");
    }

    @Test
    public void ignoreBeanValidationAnnotationsContainerTest() {
        codegen.additionalProperties().put("useBeanValidation", true);

        Schema<?> schema = new ArraySchema().items(new Schema<>().type("string").format("uuid").pattern("^[a-z]$").maxLength(36));
        String defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<UUID>");

        schema = new ArraySchema().items(new Schema<>().type("string").format("uri").pattern("^[a-z]$").maxLength(36));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<URI>");

        schema = new ArraySchema().items(new Schema<>().type("string").format("byte").pattern("^[a-z]$").maxLength(36));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<byte[]>");

        schema = new ArraySchema().items(new Schema<>().type("string").format("binary").pattern("^[a-z]$").maxLength(36));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<File>");

        schema = new ArraySchema().items(new Schema<>().type("string")._enum(List.of("A", "B")).pattern("^[a-z]$").maxLength(36));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<String>");
    }

    @Test
    public void AnnotationsContainerTest() {
        codegen.setUseBeanValidation(true);

        // 1. string type
        Schema<?> schema = new ArraySchema().items(new Schema<>().type("string").pattern("^[a-z]$").minLength(0).maxLength(36));
        String defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@Pattern(regexp = \"^[a-z]$\")@Size(min = 0, max = 36)String>");

        schema = new ArraySchema().items(new Schema<>().type("string").pattern("^[a-z]$").minLength(0));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@Pattern(regexp = \"^[a-z]$\")@Size(min = 0)String>");

        schema = new ArraySchema().items(new Schema<>().type("string").pattern("^[a-z]$").maxLength(36));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@Pattern(regexp = \"^[a-z]$\")@Size(max = 36)String>");

        schema = new ArraySchema().items(new Schema<>().type("string").format("email"));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@Email String>");

        // 2. string type with number format
        schema = new ArraySchema().items(new Schema<>().type("string").format("number").minimum(BigDecimal.ZERO).maximum(BigDecimal.TEN).exclusiveMinimum(Boolean.TRUE).exclusiveMaximum(Boolean.TRUE));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@DecimalMin(value = \"0\", inclusive = false) @DecimalMax(value = \"10\", inclusive = false)BigDecimal>");

        schema = new ArraySchema().items(new Schema<>().type("string").format("number").minimum(BigDecimal.ZERO).exclusiveMinimum(Boolean.TRUE));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@DecimalMin( value = \"0\", inclusive = false)BigDecimal>");

        schema = new ArraySchema().items(new Schema<>().type("string").format("number").maximum(BigDecimal.TEN).exclusiveMaximum(Boolean.TRUE));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@DecimalMax( value = \"10\", inclusive = false)BigDecimal>");

        // 3. number type
        schema = new ArraySchema().items(new Schema<>().type("number").minimum(BigDecimal.ZERO).maximum(BigDecimal.TEN).exclusiveMinimum(Boolean.TRUE).exclusiveMaximum(Boolean.TRUE));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@DecimalMin(value = \"0\", inclusive = false) @DecimalMax(value = \"10\", inclusive = false)BigDecimal>");

        schema = new ArraySchema().items(new Schema<>().type("number").minimum(BigDecimal.ZERO).exclusiveMinimum(Boolean.TRUE));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@DecimalMin( value = \"0\", inclusive = false)BigDecimal>");

        schema = new ArraySchema().items(new Schema<>().type("number").maximum(BigDecimal.TEN).exclusiveMaximum(Boolean.TRUE));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@DecimalMax( value = \"10\", inclusive = false)BigDecimal>");

        schema = new ArraySchema().items(new Schema<>().type("number").minimum(BigDecimal.ZERO).maximum(BigDecimal.TEN));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@DecimalMin(value = \"0\", inclusive = true) @DecimalMax(value = \"10\", inclusive = true)BigDecimal>");

        schema = new ArraySchema().items(new Schema<>().type("number").minimum(BigDecimal.ZERO));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@DecimalMin( value = \"0\", inclusive = true)BigDecimal>");

        schema = new ArraySchema().items(new Schema<>().type("number").maximum(BigDecimal.TEN));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@DecimalMax( value = \"10\", inclusive = true)BigDecimal>");

        // 4. integer type with int64 format
        schema = new ArraySchema().items(new Schema<>().type("integer").format("int64").minimum(BigDecimal.ZERO).maximum(BigDecimal.TEN));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@Min(0L) @Max(10L)Long>");

        schema = new ArraySchema().items(new Schema<>().type("integer").format("int64").minimum(BigDecimal.ZERO));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@Min(0L)Long>");

        schema = new ArraySchema().items(new Schema<>().type("integer").format("int64").maximum(BigDecimal.TEN));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@Max(10L)Long>");

        // 5. integer type
        schema = new ArraySchema().items(new Schema<>().type("integer").minimum(BigDecimal.ZERO).maximum(BigDecimal.TEN));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@Min(0) @Max(10)Integer>");

        schema = new ArraySchema().items(new Schema<>().type("integer").minimum(BigDecimal.ZERO));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@Min(0)Integer>");

        schema = new ArraySchema().items(new Schema<>().type("integer").maximum(BigDecimal.TEN));
        defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue, "List<@Max(10)Integer>");
    }

    @Test
    public void annotationsContainerPatternMessageTest() {
        codegen.setUseBeanValidation(true);

        Schema<?> itemSchema = new Schema<>()
                .type("string")
                .pattern("^[a-z]$");
        itemSchema.addExtension("x-pattern-message", "Custom message for list");

        Schema<?> schema = new ArraySchema().items(itemSchema);
        String defaultValue = codegen.getTypeDeclaration(schema);
        Assert.assertEquals(defaultValue,
                "List<@Pattern(regexp = \"^[a-z]$\", message=\"Custom message for list\")String>");
    }

    @Test
    public void disableDiscriminatorJsonIgnorePropertiesFlagTest() {
        codegen.additionalProperties().put(DISABLE_DISCRIMINATOR_JSON_IGNORE_PROPERTIES, true);

        codegen.preprocessOpenAPI(FLATTENED_SPEC.get("3_0/petstore"));

        Assert.assertTrue((boolean) codegen.additionalProperties().get(DISABLE_DISCRIMINATOR_JSON_IGNORE_PROPERTIES));
    }

    @Test
    public void removeAnnotationsTest() {
        Assert.assertEquals(codegen.removeAnnotations("@Min(0) @Max(10)Integer"), "Integer");
        Assert.assertEquals(codegen.removeAnnotations("@Pattern(regexp = \"^[a-z]$\")String"), "String");
        Assert.assertEquals(codegen.removeAnnotations("List<@Min(0) @Max(10)Integer>"), "List<Integer>");
        Assert.assertEquals(codegen.removeAnnotations("List<@Pattern(regexp = \"^[a-z]$\")String>"), "List<String>");
        Assert.assertEquals(codegen.removeAnnotations("List<@Valid Pet>"), "List<Pet>");
    }

    // TODO: this test fails on Windows
    // the value it expects the example to contain is 2020-12-31 which is clearly wrong
    //
    // @Test(description = "test generated example values for string properties")
    // public void testGeneratedExampleValues() {
    //     final OpenAPI openAPI = FLATTENED_SPEC.get("3_0/spring/date-time-parameter-types-for-testing");
    //     codegen.setOpenAPI(openAPI);
    //     DateSchema dateSchema = (DateSchema) openAPI.getPaths().get("/thingy/{date}").getPost().getParameters().get(0).getSchema();
    //     Assert.assertTrue(codegen.escapeQuotationMark(codegen.toExampleValue(dateSchema)).matches("2021-01-01"));
    // }

    @Test(description = "test sanitizing name of dataType when using schemaMapping and oneOf/allOf (issue 20718)")
    public void testSanitizedDataType() {
        assertThat(codegen.sanitizeDataType("org.somepkg.DataType")).isEqualTo("orgsomepkgDataType");
    }

    @Test
    public void contentTypeVariantsCarryTheirOwnAcceptAndContentType() {
        // x-accepts and x-content-type are computed in preprocessOpenAPI, before the operations are split by
        // content-type; the variants are stamped again as they are split, so none inherits the media-types
        // of the operation it was split from
        codegen.setSplitOperationsByContentType(true);
        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/issue6708-split-by-content-type-error-responses.yaml");
        codegen.setOpenAPI(openAPI);
        codegen.preprocessOpenAPI(openAPI);

        // GET /reports/{id}: 200 is json | csv, 400 and 404 are json
        Operation get = openAPI.getPaths().get("/reports/{id}").getGet();
        assertThat(codegen.divideOperationsByContentType(openAPI, "/reports/{id}", "get", get))
                .extracting(v -> codegen.fromOperation("/reports/{id}", "get", v, null))
                .extracting(op -> op.operationId, op -> List.of((String[]) op.vendorExtensions.get("x-accepts")))
                .containsExactlyInAnyOrder(
                        tuple("getReportAsJson", List.of("application/json")),
                        tuple("getReportAsCsv", List.of("text/csv")));

        // POST /reports: request json | xml, 200 json | pdf, 400 json
        Operation post = openAPI.getPaths().get("/reports").getPost();
        assertThat(codegen.divideOperationsByContentType(openAPI, "/reports", "post", post))
                .extracting(v -> codegen.fromOperation("/reports", "post", v, null))
                .extracting(op -> op.operationId, op -> op.vendorExtensions.get("x-content-type"),
                        op -> List.of((String[]) op.vendorExtensions.get("x-accepts")))
                .containsExactlyInAnyOrder(
                        tuple("createReportWithJsonAsJson", "application/json", List.of("application/json")),
                        tuple("createReportWithJsonAsPdf", "application/json", List.of("application/pdf")),
                        tuple("createReportWithXmlAsJson", "application/xml", List.of("application/json")),
                        tuple("createReportWithXmlAsPdf", "application/xml", List.of("application/pdf")));

        // not split: the Accept computed from every response, as before
        Operation voucher = openAPI.getPaths().get("/reports/{id}/voucher").getGet();
        assertThat((String[]) codegen.fromOperation("/reports/{id}/voucher", "get", voucher, null).vendorExtensions.get("x-accepts"))
                .containsExactly("application/json", "application/pdf");
    }

    @Test(description = "the OAS 3.1 null type maps to Object instead of a never-generated ModelNull (issue 24520)")
    public void testNullTypeMapsToObject() {
        Schema<?> nullSchema = new Schema<>().type("null");

        assertThat(codegen.getSchemaType(nullSchema)).isEqualTo("Object");
        assertThat(codegen.getTypeDeclaration(nullSchema)).isEqualTo("Object");
        assertThat(codegen.getTypeDeclaration(new ArraySchema().items(nullSchema))).isEqualTo("List<Object>");
    }
}
