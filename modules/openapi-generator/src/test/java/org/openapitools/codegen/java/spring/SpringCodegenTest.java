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

package org.openapitools.codegen.java.spring;

import com.github.javaparser.StaticJavaParser;
import com.github.javaparser.ast.CompilationUnit;
import com.github.javaparser.ast.NodeList;
import com.github.javaparser.ast.body.ClassOrInterfaceDeclaration;
import com.github.javaparser.ast.body.FieldDeclaration;
import com.github.javaparser.ast.body.MethodDeclaration;
import com.github.javaparser.ast.comments.Comment;
import com.github.javaparser.ast.expr.AnnotationExpr;
import com.google.common.collect.ImmutableMap;
import com.samskivert.mustache.Mustache;
import io.swagger.parser.OpenAPIParser;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.info.Info;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.servers.Server;
import io.swagger.v3.parser.core.models.ParseOptions;
import org.apache.commons.lang3.StringUtils;
import org.assertj.core.api.Assertions;
import org.assertj.core.api.MapAssert;
import org.openapitools.codegen.*;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.config.GlobalSettings;
import org.openapitools.codegen.java.assertions.JavaFileAssert;
import org.openapitools.codegen.languages.AbstractJavaCodegen;
import org.openapitools.codegen.languages.JavaCamelServerCodegen;
import org.openapitools.codegen.languages.JavaClientCodegen;
import org.openapitools.codegen.languages.SpringCodegen;
import org.openapitools.codegen.languages.SpringPageableScanUtils;
import org.openapitools.codegen.languages.features.BeanValidationFeatures;
import org.openapitools.codegen.languages.features.CXFServerFeatures;
import org.openapitools.codegen.languages.features.DocumentationProviderFeatures;
import org.openapitools.codegen.model.ModelMap;
import org.openapitools.codegen.model.OperationsMap;
import org.openapitools.codegen.testutils.ConfigAssert;
import org.testng.Assert;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Ignore;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.math.BigDecimal;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.SortedSet;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.stream.Collectors;

import static java.util.stream.Collectors.groupingBy;
import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.openapitools.codegen.CodegenConstants.*;
import static org.openapitools.codegen.TestUtils.*;
import static org.openapitools.codegen.languages.AbstractJavaCodegen.GENERATE_BUILDERS;
import static org.openapitools.codegen.languages.AbstractJavaCodegen.GENERATE_CONSTRUCTOR_WITH_ALL_ARGS;
import static org.openapitools.codegen.languages.JavaClientCodegen.USE_SPRING_BOOT4;
import static org.openapitools.codegen.languages.SpringCodegen.*;
import static org.openapitools.codegen.languages.features.DocumentationProviderFeatures.ANNOTATION_LIBRARY;
import static org.openapitools.codegen.languages.features.DocumentationProviderFeatures.DOCUMENTATION_PROVIDER;
import static org.testng.Assert.*;

public class SpringCodegenTest {

    @Test
    public void clientOptsUnicity() {
        SpringCodegen codegen = new SpringCodegen();
        codegen.cliOptions()
                .stream()
                .collect(groupingBy(CliOption::getOpt))
                .forEach((k, v) -> assertEquals(v.size(), 1, k + " is described multiple times"));
    }

    @Test
    public void testComplexDefaultsGenerateValidJava() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/bugs/issue_24993.yaml", SPRING_BOOT);

        validateJavaSourceFiles(List.copyOf(files.values()));
        assertThat(files).containsKey("ComplexDefaults.java");
        assertThat(files.get("ComplexDefaults.java").toPath())
                .content()
                .contains(
                        "new ArrayList<>(Arrays.asList(new DefaultObject().name(\"first\").count(1).status(Status.ACTIVE), "
                                + "new DefaultObject().name(\"second\").count(2).status(Status.INACTIVE)))",
                        "new ArrayList<>(Arrays.asList(10l, 20l))",
                        "new DefaultObject().name(\"all-of\").count(3).status(Status.ACTIVE)",
                        "new DefaultObject().name(\"one-of\").count(4).status(Status.ACTIVE)",
                        "new ComplexDefaultsObjectAnyOf().name(\"any-of\").count(5).status(Status.INACTIVE)",
                        "java.util.Base64.getDecoder().decode(\"ZGVmYXVsdA==\")",
                        "private org.springframework.core.io.Resource binaryValue = new org.springframework.core.io.ByteArrayResource")
                .containsPattern("new\\s+ArrayList\\s*<\\s*>\\s*\\(\\s*Arrays\\.asList\\s*\\(\\s*"
                        + "new\\s+ArrayList\\s*<\\s*>\\s*\\(\\s*Arrays\\.asList\\s*\\(\\s*"
                        + "\\\"h1\\\"\\s*,\\s*\\\"Header 1\\\"\\s*\\)\\s*\\)\\s*,\\s*"
                        + "new\\s+ArrayList\\s*<\\s*>\\s*\\(\\s*Arrays\\.asList\\s*\\(\\s*"
                        + "\\\"h2\\\"\\s*,\\s*\\\"Header 2\\\"\\s*\\)\\s*\\)\\s*\\)\\s*\\)")
                .doesNotContain("Arrays.asList(, )", "= {", "[B@");
    }

    @Test
    public void containerItemHelpersUseConfiguredInstantiationTypes() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/bugs/issue_25642.yaml", SPRING_BOOT,
                new HashMap<>(), configurator -> configurator
                        .addInstantiationType("map", "LinkedHashMap")
                        .addInstantiationType("array", "LinkedList")
                        .addInstantiationType("set", "TreeSet"));

        JavaFileAssert.assertThat(files.get("Basket.java"))
                .hasImports("java.util.LinkedHashMap", "java.util.LinkedList", "java.util.TreeSet")
                .assertMethod("putEntriesItem", "String", "String")
                .bodyContainsLines("this.entries = new LinkedHashMap<>();")
                .toFileAssert()
                .assertMethod("addTagsItem", "String")
                .bodyContainsLines("this.tags = new LinkedList<>();")
                .toFileAssert()
                .assertMethod("addLabelsItem", "String")
                .bodyContainsLines("this.labels = new TreeSet<>();");
    }

    @Test
    public void containerItemHelpersDefaultToArrayListLinkedHashSetAndHashMap() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/bugs/issue_25642.yaml", SPRING_BOOT);

        JavaFileAssert.assertThat(files.get("Basket.java"))
                .assertMethod("putEntriesItem", "String", "String")
                .bodyContainsLines("this.entries = new HashMap<>();")
                .toFileAssert()
                .assertMethod("addTagsItem", "String")
                .bodyContainsLines("this.tags = new ArrayList<>();")
                .toFileAssert()
                .assertMethod("addLabelsItem", "String")
                .bodyContainsLines("this.labels = new LinkedHashSet<>();");
    }

    @Test
    public void doAnnotateDatesOnModelParameters() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/issue_5436.yml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();

        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");
        generator.setGenerateMetadata(false);
        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/ZebrasApi.java"))
                .assertTypeAnnotations()
                .hasSize(3)
                .containsWithName("Validated")
                .containsWithName("Generated")
                .containsWithNameAndAttributes("Generated", ImmutableMap.of(
                        "value", "\"org.openapitools.codegen.languages.SpringCodegen\""
                ))
                .containsWithNameAndAttributes("Tag", ImmutableMap.of(
                        "name", "\"zebras\""
                ))
                .toType()
                .assertMethod("getZebras")
                .hasReturnType("ResponseEntity<Void>")
                .assertMethodAnnotations()
                .hasSize(2)
                .containsWithNameAndAttributes("Operation", ImmutableMap.of("operationId", "\"getZebras\""))
                .containsWithNameAndAttributes("RequestMapping", ImmutableMap.of(
                        "method", "RequestMethod.GET",
                        "value", "ZebrasApi.PATH_GET_ZEBRAS"
                ))
                .toMethod()
                .assertParameter("limit").hasType("BigDecimal")
                .assertParameterAnnotations()
                .containsWithName("Valid")
                .containsWithNameAndAttributes("Parameter", ImmutableMap.of("name", "\"limit\""))
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("required", "false", "value", "\"limit\""))
                .toParameter()
                .toMethod()
                .assertParameter("animalParams").hasType("AnimalParams")
                .toMethod()
                .commentContainsLines("GET /zebras", "@param limit  (optional)")
                .bodyContainsLines("return new ResponseEntity<>(HttpStatus.NOT_IMPLEMENTED)");

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/model/AnimalParams.java"))
                .hasImports("org.springframework.format.annotation.DateTimeFormat")
                .assertProperty("born").withType("LocalDate")
                .assertPropertyAnnotations()
                .containsWithNameAndAttributes("DateTimeFormat", ImmutableMap.of("iso", "DateTimeFormat.ISO.DATE"))
                .toProperty()
                .toType()
                .assertProperty("lastSeen").withType("OffsetDateTime")
                .assertPropertyAnnotations()
                .containsWithNameAndAttributes("DateTimeFormat", ImmutableMap.of("iso", "DateTimeFormat.ISO.DATE_TIME"))
                .toProperty().toType()
                .assertMethod("born", "LocalDate")
                .bodyContainsLines("this.born = born")
                .doesNotHaveComment();
    }

    @Test
    public void doAnnotateDatesOnModelParametersWithOptionalAndJsonNullable() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/issue_5436.yml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenApiNullable(true);
        codegen.setUseOptional(true);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();

        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");
        generator.setGenerateMetadata(false);
        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/ZebrasApi.java"))
                .assertTypeAnnotations()
                .hasSize(3)
                .containsWithName("Validated")
                .containsWithName("Generated")
                .containsWithNameAndAttributes("Generated", ImmutableMap.of(
                        "value", "\"org.openapitools.codegen.languages.SpringCodegen\""
                ))
                .containsWithNameAndAttributes("Tag", ImmutableMap.of(
                        "name", "\"zebras\""
                ))
                .toType()
                .assertMethod("getZebras")
                .hasReturnType("ResponseEntity<Void>")
                .assertMethodAnnotations()
                .hasSize(2)
                .containsWithNameAndAttributes("Operation", ImmutableMap.of("operationId", "\"getZebras\""))
                .containsWithNameAndAttributes("RequestMapping", ImmutableMap.of(
                        "method", "RequestMethod.GET",
                        "value", "ZebrasApi.PATH_GET_ZEBRAS"
                ))
                .toMethod()
                .assertParameter("limit").hasType("Optional<BigDecimal>")
                .assertParameterAnnotations()
                // Optional-wrapped scalar: no @Valid (nothing to cascade into; avoids HV000271 on Optional)
                .doesNotContainWithName("Valid")
                .containsWithNameAndAttributes("Parameter", ImmutableMap.of("name", "\"limit\""))
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("required", "false", "value", "\"limit\""))
                .toParameter()
                .toMethod()
                .assertParameter("animalParams").hasType("Optional<AnimalParams>")
                .toMethod()
                .commentContainsLines("GET /zebras", "@param limit  (optional)")
                .bodyContainsLines("return new ResponseEntity<>(HttpStatus.NOT_IMPLEMENTED)");

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/model/AnimalParams.java"))
                .hasImports("org.springframework.format.annotation.DateTimeFormat")
                .assertProperty("born").withType("Optional<LocalDate>")
                .assertPropertyAnnotations()
                .containsWithNameAndAttributes("DateTimeFormat", ImmutableMap.of("iso", "DateTimeFormat.ISO.DATE"))
                .toProperty()
                .toType()
                .assertProperty("lastSeen").withType("Optional<OffsetDateTime>")
                .assertPropertyAnnotations()
                .containsWithNameAndAttributes("DateTimeFormat", ImmutableMap.of("iso", "DateTimeFormat.ISO.DATE_TIME"))
                .toProperty().toType()
                .assertMethod("born", "LocalDate")
                .bodyContainsLines("this.born = Optional.ofNullable(born)")
                .doesNotHaveComment();
    }

    @Test
    public void doGenerateCookieParams() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/issue_5386.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();

        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");
        generator.setGenerateMetadata(false);
        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/ElephantsApi.java"))
                .assertMethod("getElephants", "String", "BigDecimal")
                .assertParameter("userToken")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("CookieValue", ImmutableMap.of("name", "\"userToken\""));

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/ZebrasApi.java"))
                .assertMethod("getZebras", "String")
                .assertParameter("userToken")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("CookieValue", ImmutableMap.of("name", "\"userToken\""));

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/BirdsApi.java"))
                .assertMethod("getBirds", "BigDecimal")
                .doesNotHaveParameter("userToken")
                .noneOfParameterHasAnnotation("CookieValue");
    }

    @Test
    public void doGenerateRequestParamForSimpleParam() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/issue_3248.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();

        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");
        generator.setGenerateMetadata(false);

        generator.opts(input).generate();

        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/api/MonkeysApi.java"), "@RequestParam");
        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/api/ElephantsApi.java"), "@RequestParam");
        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/api/ZebrasApi.java"), "@RequestParam");
        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/api/BearsApi.java"), "@RequestParam");
        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/api/CamelsApi.java"), "@RequestParam");
        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/api/PandasApi.java"), "@RequestParam");
        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/api/CrocodilesApi.java"), "@RequestParam");
        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/api/PolarBearsApi.java"), "@RequestParam");
    }

    @Test
    public void exampleStringEscapesQuotesAndBackslashes() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/spring/example-string-escaping.yaml");

        assertFileContains(files.get("NotesApi.java").toPath(),
                "String exampleString = \"{ \\\"note\\\" : \\\"has \\\\\\\"quote\\\\\\\" inside\\\" }\";");
        assertFileContains(files.get("PathsApi.java").toPath(),
                "String exampleString = \"{ \\\"windowsPath\\\" : \\\"C:\\\\\\\\temp\\\\\\\\file.txt\\\", \\\"pattern\\\" : \\\"\\\\\\\\d+\\\" }\";");
        // #9976: array of a $ref object whose own example is a JSON string
        assertFileContains(files.get("AdminsApi.java").toPath(),
                "{ \\\"adminUser\\\" : \\\"{\\\\\\\"userName\\\\\\\":\\\\\\\"admin.user@example.com\\\\\\\"}\\\"");
        assertFileContains(files.get("WrappersApi.java").toPath(),
                "String exampleString = \"{ \\\"data\\\" : \\\"{\\\\\\\"someMeaningfulNumber\\\\\\\":25009779801}\\\", \\\"someProperty\\\" : \\\"someProperty\\\" }\";");
    }

    @Test
    public void doNotGenerateRequestParamForObjectQueryParam() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/objectQueryParam.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();

        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");
        generator.setGenerateMetadata(false);

        generator.opts(input).generate();

        assertFileNotContains(Paths.get(outputPath + "/src/main/java/org/openapitools/api/PonyApi.java"), "@RequestParam");
    }

    @Test
    public void generateFormatForDateAndDateTimeQueryParam() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/issue_2053.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");
        generator.setGenerateMetadata(false);
        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/ElephantsApi.java"))
                .hasImports("org.springframework.format.annotation.DateTimeFormat")
                .assertMethod("getElephants", "LocalDate")
                .assertParameter("startDate")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("DateTimeFormat", ImmutableMap.of("iso", "DateTimeFormat.ISO.DATE"));

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/ZebrasApi.java"))
                .hasImports("org.springframework.format.annotation.DateTimeFormat")
                .assertMethod("getZebras", "OffsetDateTime")
                .assertParameter("startDateTime")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("DateTimeFormat", ImmutableMap.of("iso", "DateTimeFormat.ISO.DATE_TIME"));
    }

    @Test
    public void generateLocalTimeForTimeLocalFormat() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/spring/date-time-parameter-types-for-testing.yml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "false");
        generator.setGenerateMetadata(false);
        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/model/Pet.java"))
                .hasImports("java.time.LocalTime")
                .assertProperty("feedingTime").withType("LocalTime");
    }

    @Test
    public void generateLocalDateTimeForDateTimeLocalFormat() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/spring/date-time-parameter-types-for-testing.yml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "false");
        generator.setGenerateMetadata(false);
        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/model/Pet.java"))
                .hasImports("java.time.LocalDateTime")
                .assertProperty("adoptionDate").withType("LocalDateTime");
    }

    @Test
    public void interfaceDefaultImplDisableWithResponseWrapper() {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.additionalProperties().put(RESPONSE_WRAPPER, "aWrapper");
        codegen.processOpts();

        // jdk8 tag has been removed
        Assert.assertNull(codegen.additionalProperties().get("jdk8"));
    }

    @Test(expectedExceptions = IllegalArgumentException.class)
    public void reactiveRequiredSpringBoot() {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.additionalProperties().put(SpringCodegen.REACTIVE, true);
        codegen.additionalProperties().put(CodegenConstants.LIBRARY, "spring-cloud");
        codegen.processOpts();
    }

    @Test
    public void shouldGenerateRequestParamForRefParams_3248_Regression() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/3248-regression.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();

        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");
        generator.setGenerateMetadata(false);

        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/ExampleApi.java"))
                .assertMethod("exampleApiGet", "String", "Format")
                .assertParameter("query")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("value", "\"query\""))
                .toParameter().toMethod()
                .assertParameter("format")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("value", "\"format\""));
    }

    @Test
    public void shouldGenerateRequestParamForRefParams_3248_RegressionDates() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/3248-regression-dates.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();

        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");
        generator.setGenerateMetadata(false);

        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/ExampleApi.java"))
                .assertMethod("exampleApiGet", "OffsetDateTime")
                .assertParameter("start")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("value", "\"start\""))
                .containsWithNameAndAttributes("DateTimeFormat", ImmutableMap.of("iso", "DateTimeFormat.ISO.DATE_TIME"));
    }

    @Test
    public void testJavaClientCorrectConstructorOrderForRequiredFields_issue15825() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(JavaClientCodegen.MICROPROFILE_REST_CLIENT_VERSION, "3.0");

        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setAdditionalProperties(properties)
                .setGeneratorName("spring")
                .setLibrary(SPRING_BOOT)
                .setInputSpec("src/test/resources/bugs/issue_constructor-required-values-with-multiple-inheritance.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        Map<String, File> files = generator.opts(clientOptInput).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("SubType.java"))
                .assertConstructor("TypeEnum", "SchemaVersion", "UUID", "Boolean", "Boolean", "SomeEnum")
                .bodyContainsLines("super(someBoolean, someEnum, schemaVersion, id, oneBoolean);",
                        "this.type = type;");
        JavaFileAssert.assertThat(files.get("IntermediateSubType.java"))
                .assertConstructor("Boolean", "SomeEnum", "SchemaVersion", "UUID", "Boolean")
                .bodyContainsLines("super(oneBoolean, schemaVersion, id);",
                        "this.someBoolean = someBoolean;",
                        "this.someEnum = someEnum");
        JavaFileAssert.assertThat(files.get("IntermediateType.java"))
                .assertConstructor("Boolean", "SchemaVersion", "UUID")
                .bodyContainsLines("super(schemaVersion, id);",
                        "this.oneBoolean = oneBoolean;");
        JavaFileAssert.assertThat(files.get("BaseType.java"))
                .assertConstructor("SchemaVersion", "UUID")
                .bodyContainsLines(
                        "this.schemaVersion = schemaVersion;",
                        "this.id = id;");
    }

    @Test
    public void springcloudWithAsyncAndJava8HasResponseWrapperCompletableFuture() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.ASYNC, "true");
        additionalProperties.put(CodegenConstants.LIBRARY, "spring-cloud");
        additionalProperties.put(CodegenConstants.MODEL_TESTS, "false");
        additionalProperties.put(CodegenConstants.MODEL_DOCS, "false");
        additionalProperties.put(CodegenConstants.APIS, "true");

        Map<String, File> files = generateFromContract("src/test/resources/3_0/petstore.yaml", SPRING_BOOT, additionalProperties);

        assertFileContains(files.get("PetApi.java").toPath(), "CompletableFuture<ResponseEntity<Void>> deletePet");
        assertFileNotContains(files.get("PetApi.java").toPath(), "default CompletableFuture<ResponseEntity<Void>> deletePet");
    }

    @Test
    public void springcloudWithJava8DisableJdk8() {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.additionalProperties().put(CodegenConstants.LIBRARY, "spring-cloud");
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get("jdk8-default-interface"), false);
    }

    @Test
    public void testAdditionalPropertiesPutForConfigValues() throws Exception {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.additionalProperties().put(CodegenConstants.HIDE_GENERATION_TIMESTAMP, "true");
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.yyyyy.mmmmm.model");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.yyyyy.aaaaa.api");
        codegen.additionalProperties().put(CodegenConstants.INVOKER_PACKAGE, "xyz.yyyyy.iiii.invoker");
        codegen.additionalProperties().put(SpringCodegen.BASE_PACKAGE, "xyz.yyyyy.bbbb.base");
        codegen.additionalProperties().put(SpringCodegen.CONFIG_PACKAGE, "xyz.yyyyy.cccc.config");
        codegen.additionalProperties().put(SpringCodegen.SERVER_PORT, "8088");
        codegen.processOpts();

        OpenAPI openAPI = new OpenAPI();
        openAPI.addServersItem(new Server().url("https://api.abcde.xy:8082/v2"));
        openAPI.setInfo(new Info());
        openAPI.getInfo().setTitle("Some test API");
        codegen.preprocessOpenAPI(openAPI);

        ConfigAssert configAssert = new ConfigAssert(codegen.additionalProperties());
        configAssert.assertValue(CodegenConstants.HIDE_GENERATION_TIMESTAMP, codegen::isHideGenerationTimestamp, Boolean.TRUE);
        configAssert.assertValue(CodegenConstants.MODEL_PACKAGE, codegen::modelPackage, "xyz.yyyyy.mmmmm.model");
        configAssert.assertValue(CodegenConstants.API_PACKAGE, codegen::apiPackage, "xyz.yyyyy.aaaaa.api");
        configAssert.assertValue(CodegenConstants.INVOKER_PACKAGE, codegen::getInvokerPackage, "xyz.yyyyy.iiii.invoker");
        configAssert.assertValue(SpringCodegen.BASE_PACKAGE, "xyz.yyyyy.bbbb.base");
        configAssert.assertValue(SpringCodegen.CONFIG_PACKAGE, "xyz.yyyyy.cccc.config");
        configAssert.assertValue(SpringCodegen.TITLE, "someTest");
        configAssert.assertValue(SpringCodegen.SERVER_PORT, "8088");
    }

    @Test
    public void testDefaultValuesFixed() {
        // we had an issue where int64, float, and double values were having single character string suffixes
        // included in their defaultValues
        // This test verifies that those characters are no longer present
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/2_0/issue1226.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);

        String int64Val = "9223372036854775807l";
        String floatVal = "3.14159f";
        String doubleVal = "3.14159d";

        // make sure that the model properties include character suffixes
        String modelName = "NumberHolder";
        Schema nhSchema = openAPI.getComponents().getSchemas().get(modelName);
        CodegenModel cm = codegen.fromModel(modelName, nhSchema);
        CodegenProperty int64Prop = cm.vars.get(0);
        CodegenProperty floatProp = cm.vars.get(1);
        CodegenProperty doubleProp = cm.vars.get(2);
        Assert.assertEquals(int64Prop.defaultValue, int64Val);
        Assert.assertEquals(floatProp.defaultValue, floatVal);
        Assert.assertEquals(doubleProp.defaultValue, doubleVal);

        int64Val = "9223372036854775807";
        floatVal = "3.14159";
        doubleVal = "3.14159";

        // make sure that the operation parameters omit character suffixes
        String route = "/numericqueryparams";
        Operation op = openAPI.getPaths().get(route).getGet();
        CodegenOperation co = codegen.fromOperation(route, "GET", op, null);
        CodegenParameter int64Param = co.queryParams.get(0);
        CodegenParameter floatParam = co.queryParams.get(1);
        CodegenParameter doubleParam = co.queryParams.get(2);
        Assert.assertEquals(int64Param.defaultValue, int64Val);
        Assert.assertEquals(floatParam.defaultValue, floatVal);
        Assert.assertEquals(doubleParam.defaultValue, doubleVal);
    }

    @Test
    public void testDoGenerateRequestBodyRequiredAttribute_3134_Regression() throws Exception {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/3134-regression.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();

        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");
        generator.setGenerateMetadata(false);

        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/ExampleApi.java"))
                .fileContains("@RequestBody(required = false")
                .assertMethod("exampleApiPost", "ExampleApiPostRequest")
                .assertParameter("exampleApiPostRequest")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestBody", ImmutableMap.of("required", "false"));
    }

    @Test
    public void testInitialConfigValues() throws Exception {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.processOpts();

        OpenAPI openAPI = new OpenAPI();
        openAPI.addServersItem(new Server().url("https://api.abcde.xy:8082/v2"));
        openAPI.setInfo(new Info());
        codegen.preprocessOpenAPI(openAPI);

//        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.FALSE);
//        Assert.assertEquals(codegen.isHideGenerationTimestamp(), false);
        ConfigAssert configAssert = new ConfigAssert(codegen.additionalProperties());
//        configAssert.assertValue(CodegenConstants.HIDE_GENERATION_TIMESTAMP, codegen::isHideGenerationTimestamp, Boolean.FALSE);
//        Assert.assertEquals(codegen.modelPackage(), "org.openapitools.model");
//        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.MODEL_PACKAGE), "org.openapitools.model");
        configAssert.assertValue(CodegenConstants.MODEL_PACKAGE, codegen::modelPackage, "org.openapitools.model");
//        Assert.assertEquals(codegen.apiPackage(), "org.openapitools.api");
//        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.API_PACKAGE), "org.openapitools.api");
        configAssert.assertValue(CodegenConstants.API_PACKAGE, codegen::apiPackage, "org.openapitools.api");
//        Assert.assertEquals(codegen.getInvokerPackage(), "org.openapitools.api");
//        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.INVOKER_PACKAGE), "org.openapitools.api");
        configAssert.assertValue(CodegenConstants.INVOKER_PACKAGE, codegen::getInvokerPackage, "org.openapitools.api");
//        Assert.assertEquals(codegen.getBasePackage(), "org.openapitools");
//        Assert.assertEquals(codegen.additionalProperties().get(SpringCodegen.BASE_PACKAGE), "org.openapitools");
        configAssert.assertValue(SpringCodegen.BASE_PACKAGE, "org.openapitools");
//        Assert.assertEquals(codegen.getConfigPackage(), "org.openapitools.configuration");
//        Assert.assertEquals(codegen.additionalProperties().get(SpringCodegen.CONFIG_PACKAGE), "org.openapitools.configuration");
        configAssert.assertValue(SpringCodegen.CONFIG_PACKAGE, "org.openapitools.configuration");
//        Assert.assertEquals(codegen.additionalProperties().get(SpringCodegen.SERVER_PORT), "8082");
        configAssert.assertValue(SpringCodegen.SERVER_PORT, "8082");
//        Assert.assertEquals(codegen.additionalProperties().get(SpringCodegen.UNHANDLED_EXCEPTION_HANDLING), false);
        configAssert.assertValue(SpringCodegen.UNHANDLED_EXCEPTION_HANDLING, false);
        configAssert.assertValue(SpringCodegen.USE_RESPONSE_ENTITY, true);
//        Assert.assertEquals(codegen.additionalProperties().get(SpringCodegen.USE_RESPONSE_ENTITY), true);
    }

    @Test
    public void testMultipartBoot() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary("spring-boot");
        codegen.setDelegatePattern(true);

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/form-multipart-binary-array.yaml");

        // Check that the delegate handles the array
        JavaFileAssert.assertThat(files.get("MultipartArrayApiDelegate.java"))
                .assertMethod("multipartArray", "List<MultipartFile>")
                .assertParameter("files").hasType("List<MultipartFile>");

        // Check that the api handles the array
        JavaFileAssert.assertThat(files.get("MultipartArrayApi.java"))
                .assertMethod("multipartArray", "List<MultipartFile>")
                .assertParameter("files").hasType("List<MultipartFile>")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Parameter", ImmutableMap.of("name", "\"files\"", "description", "\"Many files\""))
                .containsWithNameAndAttributes("RequestPart", ImmutableMap.of("value", "\"files\"", "required", "false"));

        // UPDATE: the following test has been ignored due to https://github.com/OpenAPITools/openapi-generator/pull/11081/
        // We will contact the contributor of the following test to see if the fix will break their use cases and
        // how we can fix it accordingly.
        //// Check that the delegate handles the single file
        // final File multipartSingleApiDelegate = files.get("MultipartSingleApiDelegate.java");
        // assertFileContains(multipartSingleApiDelegate.toPath(), "MultipartFile file");

        // Check that the api handles the single file
        JavaFileAssert.assertThat(files.get("MultipartSingleApi.java"))
                .assertMethod("multipartSingle", "MultipartFile")
                .assertParameter("file").hasType("MultipartFile")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Parameter", ImmutableMap.of("name", "\"file\"", "description", "\"One file\""))
                .containsWithNameAndAttributes("RequestPart", ImmutableMap.of("value", "\"file\"", "required", "false"));

        // Check that api validates mixed multipart request
        JavaFileAssert.assertThat(files.get("MultipartMixedApi.java"))
                .assertMethod("multipartMixed", "MultipartMixedStatus", "MultipartFile", "MultipartMixedRequestMarker", "List<MultipartMixedStatus>")
                .assertParameter("status").hasType("MultipartMixedStatus")
                .assertParameterAnnotations()
                .containsWithName("Valid")
                .containsWithNameAndAttributes("Parameter", ImmutableMap.of("name", "\"status\"", "description", "\"\"", "required", "true"))
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("value", "\"status\"", "required", "true"))
                .toParameter().toMethod()
                .assertParameter("file").hasType("MultipartFile")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestPart", ImmutableMap.of("value", "\"file\"", "required", "true"))
                .toParameter().toMethod()
                .assertParameter("marker").hasType("MultipartMixedRequestMarker")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestPart", ImmutableMap.of("value", "\"marker\"", "required", "false"))
                .toParameter().toMethod()
                .assertParameter("statusArray").hasType("List<MultipartMixedStatus>")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestPart", ImmutableMap.of("value", "\"statusArray\"", "required", "false"));

        // Check extra annotation
        JavaFileAssert.assertThat(files.get("ExtraAnnotationApi.java"))
              .assertMethod("multipartExtraAnnotation", "MultipartFile")
              .assertParameter("file").hasType("MultipartFile")
              .assertParameterAnnotations()
              .containsWithName("jakarta.validation.constraints.NotNull");

    }

    @Test
    public void testSpringBoot3ReactiveDefaultsToIncludeHttpRequestContextTrue() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setReactive(true);
        codegen.setLibrary("spring-boot");
        codegen.setUseSpringBoot3(true);

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/petstore.yaml");
        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .assertMethod("createUser", "Mono<User>", "ServerWebExchange")
                .assertParameter("exchange").hasType("ServerWebExchange")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Parameter", ImmutableMap.of("hidden", "true"))
                .doesNotContainWithName("ApiIgnore");

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .hasNoImports("jakarta.servlet.http.HttpServletRequest", "javax.servlet.http.HttpServletRequest")
                .hasImports("org.springframework.web.server.ServerWebExchange");
    }

    @Test
    public void testSpringBootReactiveDefaultsToIncludeHttpRequestContextTrue() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setReactive(true);
        codegen.setLibrary("spring-boot");
        codegen.setUseSpringBoot3(false);

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/petstore.yaml");
        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .assertMethod("createUser", "Mono<User>", "ServerWebExchange")
                .assertParameter("exchange").hasType("ServerWebExchange")
                .assertParameterAnnotations()
                .containsWithName("Parameter");

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .hasNoImports("jakarta.servlet.http.HttpServletRequest",
                        "springfox.documentation.annotations.ApiIgnore",
                        "javax.servlet.http.HttpServletRequest")
                .hasImports("org.springframework.web.server.ServerWebExchange");
    }


    @Test
    public void testSpringBoot3ReactiveIncludeHttpRequestContextFalse() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setReactive(true);
        codegen.setLibrary("spring-boot");
        codegen.setUseSpringBoot3(true);
        codegen.additionalProperties().put(INCLUDE_HTTP_REQUEST_CONTEXT, "false");

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/petstore.yaml");
        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .assertMethod("createUser", "Mono<User>");

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .hasNoMethod("createUser", "Mono<User>", "ServerWebExchange");

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .hasNoImports("jakarta.servlet.http.HttpServletRequest", "javax.servlet.http.HttpServletRequest", "org.springframework.web.server.ServerWebExchange");
    }

    @Test
    public void testSpringBootReactiveIncludeHttpRequestContextFalse() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setReactive(true);
        codegen.setLibrary("spring-boot");
        codegen.setUseSpringBoot3(false);
        codegen.additionalProperties().put(INCLUDE_HTTP_REQUEST_CONTEXT, "false");

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/petstore.yaml");
        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .assertMethod("createUser", "Mono<User>");

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .hasNoMethod("createUser", "Mono<User>", "ServerWebExchange");

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .hasNoImports("jakarta.servlet.http.HttpServletRequest",
                        "javax.servlet.http.HttpServletRequest",
                        "org.springframework.web.server.ServerWebExchange",
                        "springfox.documentation.annotations.ApiIgnore");
    }

    @Test
    public void testSpringBoot3BlockingDefaultsToIncludeHttpRequestContextFalse() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setReactive(false);
        codegen.setLibrary("spring-boot");
        codegen.setUseSpringBoot3(true);

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/petstore.yaml");
        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .assertMethod("createUser", "User");

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .hasNoImports("jakarta.servlet.http.HttpServletRequest", "javax.servlet.http.HttpServletRequest", "org.springframework.web.server.ServerWebExchange");

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .hasNoMethod("createUser", "User", "HttpServletRequest");
    }


    @Test
    public void testSpringBoot3BlockingIncludeHttpRequestContextTrue() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setReactive(false);
        codegen.setLibrary("spring-boot");
        codegen.setUseSpringBoot3(true);
        codegen.additionalProperties().put(INCLUDE_HTTP_REQUEST_CONTEXT, "true");

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/petstore.yaml");
        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .hasNoMethod("createUser", "User");

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .hasImports("jakarta.servlet.http.HttpServletRequest")
                .hasNoImports("javax.servlet.http.HttpServletRequest", "org.springframework.web.server.ServerWebExchange");

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .assertMethod("createUser", "User", "HttpServletRequest")
                .assertParameter("servletRequest").hasType("HttpServletRequest")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Parameter", ImmutableMap.of("hidden", "true"))
                .doesNotContainWithName("ApiIgnore");
    }


    @Test
    public void testSpringBootBlockingIncludeHttpRequestContextTrue() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setReactive(false);
        codegen.setLibrary("spring-boot");
        codegen.setUseSpringBoot3(false);
        codegen.additionalProperties().put(INCLUDE_HTTP_REQUEST_CONTEXT, "true");

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/petstore.yaml");
        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .hasNoMethod("createUser", "User");

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .hasImports("javax.servlet.http.HttpServletRequest")
                .hasNoImports("springfox.documentation.annotations.ApiIgnore",
                        "jakarta.servlet.http.HttpServletRequest",
                        "org.springframework.web.server.ServerWebExchange");

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .assertMethod("createUser", "User", "HttpServletRequest")
                .assertParameter("servletRequest").hasType("HttpServletRequest")
                .assertParameterAnnotations()
                .containsWithName("Parameter");
    }


    @Test
    public void testReactiveMultipartBoot() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary("spring-boot");
        codegen.setDelegatePattern(true);
        codegen.additionalProperties().put(SpringCodegen.REACTIVE, "true");

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/form-multipart-binary-array.yaml");

        // Check that the delegate handles the array
        JavaFileAssert.assertThat(files.get("MultipartArrayApiDelegate.java"))
            .assertMethod("multipartArray", "Flux<Part>", "ServerWebExchange")
            .assertParameter("files").hasType("Flux<Part>");

        // Check that the api handles the array
        JavaFileAssert.assertThat(files.get("MultipartArrayApi.java"))
            .assertMethod("multipartArray", "Flux<Part>", "ServerWebExchange")
            .assertParameter("files").hasType("Flux<Part>")
            .assertParameterAnnotations()
            .containsWithNameAndAttributes("Parameter", ImmutableMap.of("name", "\"files\"", "description", "\"Many files\""))
            .containsWithNameAndAttributes("RequestPart", ImmutableMap.of("value", "\"files\"", "required", "false"));

        // UPDATE: the following test has been ignored due to https://github.com/OpenAPITools/openapi-generator/pull/11081/
        // We will contact the contributor of the following test to see if the fix will break their use cases and
        // how we can fix it accordingly.
        //// Check that the delegate handles the single file
        // final File multipartSingleApiDelegate = files.get("MultipartSingleApiDelegate.java");
        // assertFileContains(multipartSingleApiDelegate.toPath(), "MultipartFile file");

        // Check that the api handles the single file
        JavaFileAssert.assertThat(files.get("MultipartSingleApi.java"))
            .assertMethod("multipartSingle", "Part", "ServerWebExchange")
            .assertParameter("file").hasType("Part")
            .assertParameterAnnotations()
            .containsWithNameAndAttributes("Parameter", ImmutableMap.of("name", "\"file\"", "description", "\"One file\""))
            .containsWithNameAndAttributes("RequestPart", ImmutableMap.of("value", "\"file\"", "required", "false"));

        // Check that api validates mixed multipart request
        JavaFileAssert.assertThat(files.get("MultipartMixedApi.java"))
            .assertMethod("multipartMixed", "MultipartMixedStatus", "Part", "MultipartMixedRequestMarker", "List<MultipartMixedStatus>", "ServerWebExchange")
            .assertParameter("status").hasType("MultipartMixedStatus")
            .assertParameterAnnotations()
            .containsWithName("Valid")
            .containsWithNameAndAttributes("Parameter", ImmutableMap.of("name", "\"status\"", "description", "\"\""))
            .containsWithNameAndAttributes("RequestPart", ImmutableMap.of("value", "\"status\"", "required", "true"))
            .toParameter().toMethod()
            .assertParameter("file").hasType("Part")
            .assertParameterAnnotations()
            .containsWithNameAndAttributes("RequestPart", ImmutableMap.of("value", "\"file\"", "required", "true"))
            .toParameter().toMethod()
            .assertParameter("marker").hasType("MultipartMixedRequestMarker")
            .assertParameterAnnotations()
            .containsWithNameAndAttributes("RequestPart", ImmutableMap.of("value", "\"marker\"", "required", "false"))
            .toParameter().toMethod()
            .assertParameter("statusArray").hasType("List<MultipartMixedStatus>")
            .assertParameterAnnotations()
            .containsWithNameAndAttributes("RequestPart", ImmutableMap.of("value", "\"statusArray\"", "required", "false"));
    }

    @Test
    public void testAdditionalProperties_issue1466() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/spring/petstore-with-fake-endpoints-models-for-testing.yaml");

        JavaFileAssert.assertThat(files.get("AdditionalPropertiesAnyType.java"))
                .assertProperty("additionalProperties").withType("Map<String, Object>")
                .toType()
                .assertMethod("putAdditionalProperty", "String", "Object")
                .toFileAssert()
                .assertMethod("getAdditionalProperty", "String").hasReturnType("Object");

        JavaFileAssert.assertThat(files.get("AdditionalPropertiesArray.java"))
                .assertProperty("additionalProperties").withType("Map<String, List>")
                .toType()
                .assertMethod("putAdditionalProperty", "String", "List")
                .toFileAssert()
                .assertMethod("getAdditionalProperty", "String").hasReturnType("List");

        JavaFileAssert.assertThat(files.get("AdditionalPropertiesInteger.java"))
                .assertProperty("additionalProperties").withType("Map<String, Integer>")
                .toType()
                .assertMethod("putAdditionalProperty", "String", "Integer")
                .toFileAssert()
                .assertMethod("getAdditionalProperty", "String").hasReturnType("Integer");
    }

    private static final String NESTED_CONSTRAINTS = "src/test/resources/3_0/spring/issue_19601.yaml";

    @Test
    public void nestedModelConstraintsAreRenderedAtEachLevel() throws IOException {
        String batch = sourceOf(generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT).get("Batch.java"));
        String set = "Set<@Pattern(regexp = \"^[0-9]{10,15}$\", message = \"invalid \\\"code\\\"\") String>";
        String codes = "List<@Size(max = 5, message = \"at most five codes\") " + set + ">";
        String values = "List<@Min(value = 7, message = \"at least seven\") Integer>";
        String readings = "Map<String, @Size(min = 2, max = 3, message = \"two or three readings\") " + values + ">";
        assertThat(batch).contains("private " + codes + " codes", "@Size(max = 10)", codes + " getCodes()",
                "setCodes(" + codes + " codes)", "addCodesItem(" + set + " codesItem)",
                "private " + readings + " readings", readings + " getReadings()",
                "putReadingsItem(String key, " + values + " readingsItem)",
                "List<Map<String, @Valid Entry>> rows", "List<FlagsEnum> flags");
    }

    @Test
    public void nestedTypesRespectMappingsAndDisabledValidation() throws IOException {
        String mapped = sourceOf(generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT, Map.of(),
                c -> c.addSchemaMapping("Entry", "com.example.Entry")
                        .addTypeMapping("set", "java.util.Set")).get("Batch.java"));
        assertThat(mapped).contains("List<Map<String, com.example.@Valid Entry>> rows",
                "List<java.util.@Size(max = 5, message = \"at most five codes\") Set<");

        String plain = sourceOf(generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT,
                Map.of(USE_BEANVALIDATION, "false")).get("Batch.java"));
        assertThat(plain).contains("List<Set<String>> codes", "Map<String, List<Integer>> readings",
                "List<Map<String, Entry>> rows", "List<FlagsEnum> flags")
                .doesNotContain("@Valid", "@Size", "@Pattern", "@Min");
    }

    @Test
    public void itemValidationHasAnIndependentOverrideAndKeepsTheLegacyType() throws IOException {
        Path templates = Files.createTempDirectory("spring-validation");
        Path core = templates.resolve("beanValidationCore.mustache");
        Files.writeString(core, "{{#pattern}}@OnGetter {{/pattern}}");
        String propertyOnly = sourceOf(generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT, Map.of(),
                c -> c.setTemplateDir(templates.toString())).get("Batch.java"));
        assertThat(propertyOnly).containsOnlyOnce("@OnGetter").contains("Set<@Pattern(", "List<@Size(");

        Files.writeString(templates.resolve("beanValidationItem.mustache"),
                "{{#pattern}}@OnElement {{/pattern}}{{^pattern}}{{>beanValidationConstraints}}{{/pattern}}");
        String both = sourceOf(generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT, Map.of(),
                c -> c.setTemplateDir(templates.toString())).get("Batch.java"));
        assertThat(both).containsOnlyOnce("@OnGetter").contains("Set<@OnElement String>", "List<@Size(")
                .doesNotContain("@Pattern(");

        Files.delete(core);
        String itemOnly = sourceOf(generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT, Map.of(),
                c -> c.setTemplateDir(templates.toString())).get("Batch.java"));
        assertThat(itemOnly).contains("Set<@OnElement String>", "@Pattern(regexp = \"^[A-Z]+$\")")
                .doesNotContain("@OnGetter");

        Files.writeString(templates.resolve("pojo.mustache"),
                "{{#vars}}{{{dataType}}} | {{{datatypeWithEnum}}}\n{{/vars}}");
        String legacy = sourceOf(generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT, Map.of(),
                c -> c.setTemplateDir(templates.toString())).get("Batch.java"));
        assertThat(legacy).contains("List<String> | List<FlagsEnum>", "List<Set<@Pattern(")
                .doesNotContain("@OnElement");
    }

    @Test
    public void recursiveItemConstraintsAlsoApplyToRecordComponents() throws IOException {
        String record = sourceOf(generateRecords(NESTED_CONSTRAINTS,
                Map.of(USE_BEANVALIDATION, "true", GENERATE_BUILDERS, "true")).get("Batch.java"));
        assertThat(record).contains("public record Batch(", "List<@Size(max = 5, message = \"at most five codes\") Set<@Pattern(",
                "List<Map<String, @Valid Entry>> rows", "private List<Set<String>> codes;",
                "Batch.Builder codes(List<Set<String>> codes)", "Batch.Builder readings(Map<String, List<Integer>> readings)");
    }

    @Test
    public void nestedParameterConstraintsMatchTheDelegate() throws IOException {
        Map<String, File> files = generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT,
                Map.of(DELEGATE_PATTERN, "true", USE_OPTIONAL, "true"));
        String api = sourceOf(files.get("BatchesApi.java"));
        String delegate = sourceOf(files.get("BatchesApiDelegate.java"));
        for (String source : List.of(api, delegate)) {
            assertThat(source).contains(
                    "List<@Size(min = 2, message = \"short code\") String> codes",
                    "Optional<Set<@Pattern(regexp = \"^[A-Z]+$\") String>> labels",
                    "Optional<List<String>> flags",
                    "Optional<@Min(value = 0) Integer> offset",
                    "List<@Size(max = 5, message = \"at most five codes\") Set<@Pattern(regexp = \"^[0-9]{10,15}$\", message = \"invalid \\\"code\\\"\") String>> requestBody",
                    "Map<String, @Size(min = 2) List<@Valid Entry>> requestBody",
                    "Optional<List<@Size(max = 7, message = \"long label\") String>> labels")
                    .doesNotContain("FlagsEnum", "@Valid @Valid");
        }
        assertThat(api).contains("@NotNull @RequestBody List<", "@NotNull @RequestBody Map<",
                "@RequestHeader(value = \"labels\", required = false)", "@RequestParam(value = \"labels\", required = false)");
    }

    @Test
    public void nestedParameterTypesRespectMappingsAndDisabledValidation() throws IOException {
        String mapped = sourceOf(generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT,
                Map.of(USE_SPRING_BUILT_IN_VALIDATION, "true", USE_SPRING_BOOT3, "true"),
                c -> c.addSchemaMapping("Entry", "com.example.Entry")
                        .addTypeMapping("array", "java.util.List")).get("BatchesApi.java"));
        assertThat(mapped).contains("@NotNull @RequestBody java.util.List<@Size(max = 5,",
                "Map<String, java.util.@Size(min = 2) List<com.example.@Valid Entry>> requestBody")
                .doesNotContain("@Validated");

        String plain = sourceOf(generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT,
                Map.of(USE_BEANVALIDATION, "false")).get("BatchesApi.java"));
        assertThat(plain).contains("List<Set<String>> requestBody", "Map<String, List<Entry>> requestBody",
                "List<String> codes", "Set<String> labels").doesNotContain("@Valid", "@Size", "@Pattern", "@Min");
    }

    @Test
    public void reactiveBodiesKeepOnePublisherAndTheCompleteNestedElement() throws IOException {
        Map<String, File> files = generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT,
                Map.of(DELEGATE_PATTERN, "true", REACTIVE, "true"));
        for (String file : List.of("BatchesApi.java", "BatchesApiDelegate.java")) {
            assertThat(sourceOf(files.get(file))).contains("Flux<Set<@Pattern(",
                    "Mono<Map<String, @Size(min = 2) List<@Valid Entry>>> requestBody")
                    .doesNotContain("Flux<@Valid", "Flux<Set>", "Flux<List<Set", "Mono<Mono<");
        }
    }

    @Test
    public void nestedReturnConstraintsRespectResponseWrappers() throws IOException {
        String readings = "Map<String, @Size(min = 2) List<@Min(value = 7, message = \"at least seven\") Integer>>";
        String entries = "List<Map<String, @Valid Entry>>";
        String raw = sourceOf(generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT,
                Map.of(USE_RESPONSE_ENTITY, "false")).get("BatchesApi.java"));
        assertThat(raw).contains(readings + " submitBatches(", entries + " findBatches(", "void replaceBatches(")
                .doesNotContain("@Valid List<", "@Valid Map<", "@Valid void");

        String wrapped = sourceOf(generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT).get("BatchesApi.java"));
        assertThat(wrapped).contains("ResponseEntity<Map<String, List<Integer>>> submitBatches(",
                "ResponseEntity<List<Map<String, Entry>>> findBatches(");
        String async = sourceOf(generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT,
                Map.of(VALIDATE_RESPONSE_ENTITY, "true", ASYNC, "true")).get("BatchesApi.java"));
        assertThat(async).contains("CompletableFuture<@NotNull ResponseEntity<" + readings + ">> submitBatches(",
                "CompletableFuture<@NotNull ResponseEntity<" + entries + ">> findBatches(");

        String reactive = sourceOf(generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT,
                Map.of(REACTIVE, "true")).get("BatchesApi.java"));
        assertThat(reactive).contains("Mono<ResponseEntity<Flux<Map<String, Entry>>>> findBatches(",
                "Mono<ResponseEntity<Map<String, List<Integer>>>> submitBatches(");
        String generic = sourceOf(generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT,
                Map.of(GENERATE_GENERIC_RESPONSE_ENTITY, "true")).get("BatchesApi.java"));
        assertThat(generic).contains("ResponseEntity<?> findBatches(");
    }

    @Test
    public void nestedReturnTypesUseMappedNamesAndItemOverrides() throws IOException {
        Path templates = Files.createTempDirectory("spring-api-validation");
        Files.writeString(templates.resolve("beanValidationItem.mustache"),
                "{{#isContainer}}@CheckGroup {{/isContainer}}{{#isModel}}@Valid {{/isModel}}");
        String api = sourceOf(generateFromContract(NESTED_CONSTRAINTS, SPRING_BOOT,
                Map.of(USE_RESPONSE_ENTITY, "false"),
                c -> c.setTemplateDir(templates.toString()).addSchemaMapping("Entry", "com.example.Entry")
                        .addTypeMapping("array", "java.util.List")).get("BatchesApi.java"));
        assertThat(api).contains("Map<String, java.util.@CheckGroup List<Integer>> submitBatches(",
                "List<@CheckGroup Map<String, com.example.@Valid Entry>> findBatches(",
                "Map<String, java.util.@CheckGroup List<com.example.@Valid Entry>> requestBody",
                "java.util.List<@CheckGroup Set<String>> requestBody", "@Min(value = 0)")
                .doesNotContain("@Size(", "@Pattern(");
    }

    @Test
    public void beanValidationOnContainerTypeArgument_issue23614() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setUseBeanValidation(true);

        final Map<String, File> files = generateFiles(codegen,
                "src/test/resources/3_0/spring/petstore-with-fake-endpoints-models-for-testing.yaml");

        // Array elements keep @Valid on the type argument; the container itself is no longer
        // annotated with @Valid, which Hibernate Validator 9.1+ deprecates (HV000271).
        JavaFileAssert.assertThat(files.get("Pet.java"))
                .fileContains("List<@Valid Tag> getTags()")
                .fileDoesNotContain("@Valid List<");

        // Map values carry @Valid on the value type argument rather than on the map itself,
        // preserving cascade validation without the deprecated container-level annotation.
        JavaFileAssert.assertThat(files.get("MixedPropertiesAndAdditionalPropertiesClass.java"))
                .fileContains("Map<String, @Valid Animal> getMap()")
                .fileDoesNotContain("@Valid Map<String, Animal>");
    }

    @Test
    public void beanValidationOnComposedContainerElement_issue23614() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setUseBeanValidation(true);

        final Map<String, File> files = generateFiles(codegen,
                "src/test/resources/3_0/spring/issue_23614_composed.yaml");

        // A list element that is a oneOf/anyOf/allOf model still cascades validation, so it carries
        // @Valid on the type argument just like a plain object model does.
        JavaFileAssert.assertThat(files.get("Zoo.java"))
                .fileContains("List<@Valid Animal> getAnimals()")
                // an enum element type is not cascadable, so it must NOT receive @Valid.
                .fileContains("List<Color> getColors()")
                .fileDoesNotContain("@Valid Color");
    }

    @Test
    public void beanValidationOnContainerParameter_issue23614() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setUseBeanValidation(true);

        final Map<String, File> files = generateFiles(codegen,
                "src/test/resources/3_0/spring/petstore-with-fake-endpoints-models-for-testing.yaml");

        // A list request body keeps @Valid on the element type argument, but the parameter itself is no
        // longer annotated with the container-level @Valid that Hibernate Validator 9.1+ deprecates (HV000271).
        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .fileContains("@RequestBody List<@Valid User> user")
                .fileDoesNotContain("@Valid @RequestBody List");

        // A map request body drops the container-level @Valid too.
        JavaFileAssert.assertThat(files.get("FakeApi.java"))
                .fileContains("@RequestBody Map<String, String> requestBody")
                .fileDoesNotContain("@Valid @RequestBody Map");

        // A list query parameter loses the container-level @Valid, while a single-object request body
        // still cascades via the parameter-level @Valid (non-containers are unaffected).
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .fileContains("@RequestParam(value = \"status\", required = true) List<String> status")
                .fileContains("@Valid @RequestBody Pet pet")
                // The scalar "status" form parameter of updatePetWithForm still keeps its (harmless) @Valid,
                // so the negative assertion must target the container form specifically.
                .fileDoesNotContain("@Valid @RequestParam(value = \"status\", required = true) List<String>");
    }

    @Test
    public void containerRequestBodyValidationWithSpringBuiltInValidation_issue25734() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setUseBeanValidation(true);
        codegen.setUseSpringBuiltInValidation(true);

        final Map<String, File> files = generateFiles(codegen,
                "src/test/resources/3_0/spring/petstore-with-fake-endpoints-models-for-testing.yaml");

        // useSpringBuiltInValidation=true suppresses the class-level @Validated, so Spring MVC's built-in
        // method validation only runs for a request body when the parameter itself carries a validation
        // trigger: @Valid or a jakarta constraint annotation such as @NotNull or @Size. The cascade stays
        // on the type argument (@Valid inside List/Map) to avoid the deprecated container-level @Valid
        // (HV000271 with Hibernate Validator 9+), so the required @NotNull restores the trigger without
        // reintroducing that warning.
        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .fileContains("@NotNull @RequestBody List<@Valid User> user");

        JavaFileAssert.assertThat(files.get("FakeApi.java"))
                .fileContains("@NotNull @RequestBody Map<String, String> requestBody");

        // Without the flag the class-level @Validated stays on the generated interface, so method validation
        // runs through Spring's MethodValidationPostProcessor instead, and the same @NotNull triggers it.
        // The annotation is plain bean validation, so it is emitted with and without useSpringBuiltInValidation.
        final SpringCodegen defaultCodegen = new SpringCodegen();
        defaultCodegen.setUseBeanValidation(true);

        final Map<String, File> defaultFiles = generateFiles(defaultCodegen,
                "src/test/resources/3_0/spring/petstore-with-fake-endpoints-models-for-testing.yaml");

        JavaFileAssert.assertThat(defaultFiles.get("UserApi.java"))
                .fileContains("@RequestBody List<@Valid User> user")
                .fileContains("@NotNull @RequestBody List<@Valid User> user")
                .fileDoesNotContain("@Valid @RequestBody List");
    }

    @Test
    public void nullableRequiredContainerBodyStaysNullPermissive_issue25734() throws IOException {
        // A required container body whose schema is nullable must not carry @NotNull: the contract permits
        // a null value, so the trigger is dropped while the required-ness stays on @RequestBody. Request
        // bodies are never wrapped in JsonNullable (openApiNullable applies to model properties only), so
        // the same rule holds with and without the flag.
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setUseBeanValidation(true);

        final Map<String, File> files = generateFiles(codegen,
                "src/test/resources/3_0/spring/issue_25734_nullable_container_body.yaml");

        JavaFileAssert.assertThat(files.get("RequiredNullableListApi.java"))
                .fileContains("@RequestBody List<@Valid User> user")
                .fileDoesNotContain("@NotNull @RequestBody List");

        // The optional nullable body keeps required = false and gains no trigger either.
        JavaFileAssert.assertThat(files.get("OptionalNullableListApi.java"))
                .fileContains("@RequestBody(required = false) List<@Valid User> user")
                .fileDoesNotContain("@NotNull @RequestBody List");

        final SpringCodegen builtInCodegen = new SpringCodegen();
        builtInCodegen.setUseBeanValidation(true);
        builtInCodegen.setUseSpringBuiltInValidation(true);

        final Map<String, File> builtInFiles = generateFiles(builtInCodegen,
                "src/test/resources/3_0/spring/issue_25734_nullable_container_body.yaml");

        JavaFileAssert.assertThat(builtInFiles.get("RequiredNullableListApi.java"))
                .fileContains("@RequestBody List<@Valid User> user")
                .fileDoesNotContain("@NotNull @RequestBody List");
    }

    @Test
    public void testXImplements() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/spring/petstore-with-fake-endpoints-models-for-testing-x-implements.yaml");
        JavaFileAssert.assertThat(files.get("Animal.java"))
                .implementsInterfaces("com.custompackage.InterfaceToKeep", "com.custompackage.InterfaceToSkip");
    }

    @Test
    public void testXImplementsSkip() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();

        String interfaceToSkip = "com.custompackage.InterfaceToSkip";
        codegen.additionalProperties().put(X_IMPLEMENTS_SKIP, List.of(interfaceToSkip));

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/spring/petstore-with-fake-endpoints-models-for-testing-x-implements.yaml");
        JavaFileAssert.assertThat(files.get("Animal.java"))
                .implementsInterfaces("com.custompackage.InterfaceToKeep")
                .doesNotImplementInterfaces(interfaceToSkip);
    }

    @Test
    public void testSchemaImplements() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();

        String fooInterface = "com.custompackage.FooInterface";
        String fooAnotherInterface = "com.custompackage.FooAnotherInterface";
        String anotherInterface = "com.custompackage.AnimalAnotherInterface";
        codegen.additionalProperties().put(SCHEMA_IMPLEMENTS, Map.of(
                "Foo", List.of(fooInterface, fooAnotherInterface), /* add multiple interfaces (as list) */
                "Animal", anotherInterface)); /* add just one interface */

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/spring/petstore-with-fake-endpoints-models-for-testing-x-implements.yaml");
        JavaFileAssert.assertThat(files.get("Animal.java"))
                .implementsInterfaces(anotherInterface, "com.custompackage.InterfaceToKeep", "com.custompackage.InterfaceToSkip")
                .doesNotImplementInterfaces("com.custompackage.SubstitutedInterface");

        JavaFileAssert.assertThat(files.get("Foo.java"))
                .implementsInterfaces(fooInterface, fooAnotherInterface);
    }

    @Test
    public void shouldAddParameterWithInHeaderWhenImplicitHeadersIsTrue_issue14418() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/bugs/issue_14418.yaml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, "true");
        codegen.additionalProperties().put(SpringCodegen.PERFORM_BEANVALIDATION, "true");
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.model");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.controller");
        codegen.additionalProperties().put(SpringCodegen.IMPLICIT_HEADERS, "true");

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("TestApi.java"))
                .isInterface()
                .hasImports("io.swagger.v3.oas.annotations.enums.ParameterIn")
                .assertMethod("test")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("Parameters", ImmutableMap.of(
                        "value", "{ @Parameter(name = \"testHeader\", description = \"Test header\", required = true, in = ParameterIn.HEADER) }"
                        // in = ParameterIn.HEADER is missing?!
                ));
    }

    @Test
    public void shouldApiNameSuffixForApiClassname() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_1/petstore.yaml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_CLOUD_LIBRARY);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.model");
        codegen.additionalProperties().put(CodegenConstants.API_NAME_SUFFIX, "Controller");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.controller");
        codegen.additionalProperties().put(CodegenConstants.MODEL_NAME_SUFFIX, "Dto");


        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("PetController.java"))
                .isInterface();

        File notExisting = files.get("PetApi.java");
        assertThat(notExisting).isNull();
    }

    @Test
    public void shouldGenerateExclusiveMinMaxForOAS31() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_1/exclusive-min-max.yaml", null, new ParseOptions())
                .getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_CLOUD_LIBRARY);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.controller");
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.model");

        ClientOptInput input = new ClientOptInput().openAPI(openAPI).config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        System.out.println("Generated files:");
        files.keySet().stream().sorted().forEach(System.out::println);


        File apiFile = files.get("XApi.java");
        assertThat(apiFile).isNotNull();

        String content = Files.readString(apiFile.toPath());

        var param = openAPI.getPaths()
                .get("/x").getGet().getParameters().get(0);

        var schema = (io.swagger.v3.oas.models.media.Schema<?>) param.getSchema();

        System.out.println("minimum=" + schema.getMinimum());
        System.out.println("maximum=" + schema.getMaximum());
        System.out.println("exclusiveMinimum=" + schema.getExclusiveMinimum());
        System.out.println("exclusiveMaximum=" + schema.getExclusiveMaximum());
        System.out.println("exclusiveMinimum class=" + (schema.getExclusiveMinimum() == null ? null : schema.getExclusiveMinimum().getClass()));

        System.out.println("schema extensions=" + schema.getExtensions());

        assertThat(content).contains("@DecimalMin");
        assertThat(content).contains("\"0\"");
        assertThat(content).contains("@DecimalMax");
        assertThat(content).contains("\"10\"");
        assertThat(content).contains("inclusive = false");
        assertThat(content).doesNotContain("inclusive = true");
    }


    @Test
    public void shouldUseTagsForClassname() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/bugs/issue_15933.yaml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_CLOUD_LIBRARY);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_TAGS, "true");
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.model");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.controller");
        codegen.additionalProperties().put(CodegenConstants.MODEL_NAME_SUFFIX, "Dto");


        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("PetTagApi.java"))
                .isInterface();

        File notExisting = files.get("PetApi.java");
        assertThat(notExisting).isNull();
    }

    @Test
    public void shouldNotUseTagsForClassname() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/bugs/issue_15933.yaml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_CLOUD_LIBRARY);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_TAGS, "false");
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.model");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.controller");
        codegen.additionalProperties().put(CodegenConstants.MODEL_NAME_SUFFIX, "Dto");


        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .isInterface();

        File notExisting = files.get("PetTagApi.java");
        assertThat(notExisting).isNull();
    }

    @Test
    public void useTags_false_groupsByFirstPathSegment_springHttpInterface() {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_HTTP_INTERFACE);
        codegen.additionalProperties().put(USE_TAGS, "false");
        codegen.processOpts();

        CodegenOperation co = new CodegenOperation();
        co.operationId = "findByStatus";
        co.path = "/pet/findByStatus";
        Map<String, List<CodegenOperation>> groups = new HashMap<>();

        codegen.addOperationToGroup("Pet", "/pet/findByStatus", new Operation(), co, groups);

        assertTrue(groups.containsKey("pet"));
        assertEquals(co.baseName, "pet");
    }

    @Test
    public void useTags_true_groupsByTag_springHttpInterface() {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_HTTP_INTERFACE);
        codegen.additionalProperties().put(USE_TAGS, "true");
        codegen.processOpts();

        CodegenOperation co = new CodegenOperation();
        co.operationId = "findByStatus";
        Map<String, List<CodegenOperation>> groups = new HashMap<>();

        codegen.addOperationToGroup("Pet", "/pet/findByStatus", new Operation(), co, groups);

        assertTrue(groups.containsKey("Pet"));
    }

    @Test
    public void useTags_false_groupsByFirstPathSegment_sanitizesInvalidIdentifierChars_springHttpInterface() {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_HTTP_INTERFACE);
        codegen.additionalProperties().put(USE_TAGS, "false");
        codegen.processOpts();

        CodegenOperation co = new CodegenOperation();
        co.operationId = "dummy";
        co.path = "/another-fake/dummy";
        Map<String, List<CodegenOperation>> groups = new HashMap<>();

        codegen.addOperationToGroup("$another-fake?", "/another-fake/dummy", new Operation(), co, groups);

        // the first path segment "another-fake" must be sanitized into a valid Java identifier
        // (no hyphen) instead of being used as-is, which previously produced e.g.
        // "AnotherFakeApi another-fakeHttpProxy()" - invalid Java syntax.
        assertTrue(groups.containsKey("anotherFake"));
        assertEquals(co.baseName, "anotherFake");
    }

    @Test
    public void useTags_false_pathGroupsRemainDistinctAndOperationIdsUnique_springHttpInterface() {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_HTTP_INTERFACE);
        codegen.additionalProperties().put(USE_TAGS, "false");
        codegen.processOpts();

        CodegenOperation first = new CodegenOperation();
        first.operationId = "dummy";
        first.path = "/another-fake/dummy";
        CodegenOperation duplicate = new CodegenOperation();
        duplicate.operationId = "dummy";
        duplicate.path = "/another-fake/other";
        CodegenOperation colliding = new CodegenOperation();
        colliding.operationId = "dummy";
        colliding.path = "/another_fake/dummy";
        Map<String, List<CodegenOperation>> groups = new HashMap<>();

        codegen.addOperationToGroup("First", "/another-fake/dummy", new Operation(), first, groups);
        codegen.addOperationToGroup("Second", "/another-fake/other", new Operation(), duplicate, groups);
        codegen.addOperationToGroup("Third", "/another_fake/dummy", new Operation(), colliding, groups);

        assertTrue(groups.containsKey("anotherFake"));
        assertTrue(groups.containsKey("anotherFake2"));
        assertEquals(duplicate.operationId, "dummy_0");
        assertEquals(colliding.baseName, "anotherFake2");
    }

    @Test
    public void useTags_false_groupsRootOperationsAndPrefixesDigitLeadingPath_springHttpInterface() {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_HTTP_INTERFACE);
        codegen.additionalProperties().put(USE_TAGS, "false");
        codegen.processOpts();

        CodegenOperation rootGet = new CodegenOperation();
        rootGet.operationId = "getRoot";
        rootGet.path = "/";
        CodegenOperation rootPost = new CodegenOperation();
        rootPost.operationId = "postRoot";
        rootPost.path = "/";
        CodegenOperation digitLeading = new CodegenOperation();
        digitLeading.operationId = "getPets";
        digitLeading.path = "/123/pets";
        Map<String, List<CodegenOperation>> groups = new HashMap<>();

        codegen.addOperationToGroup("Root", "/", new Operation(), rootGet, groups);
        codegen.addOperationToGroup("Root", "/", new Operation(), rootPost, groups);
        codegen.addOperationToGroup("Pets", "/123/pets", new Operation(), digitLeading, groups);

        assertEquals(groups.get("default").size(), 2);
        assertTrue(groups.containsKey("class123"));
        assertEquals(digitLeading.baseName, "class123");
        assertEquals(codegen.toApiName(digitLeading.baseName), "Class123Api");
    }

    @Test
    public void useTags_false_pathGroupsWithEmptySanitizedNamesRemainDistinct_springHttpInterface() {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_HTTP_INTERFACE);
        codegen.additionalProperties().put(USE_TAGS, "false");
        codegen.processOpts();

        CodegenOperation first = new CodegenOperation();
        first.operationId = "first";
        first.path = "/@/first";
        CodegenOperation second = new CodegenOperation();
        second.operationId = "second";
        second.path = "/!/second";
        Map<String, List<CodegenOperation>> groups = new HashMap<>();

        codegen.addOperationToGroup("First", "/@/first", new Operation(), first, groups);
        codegen.addOperationToGroup("Second", "/!/second", new Operation(), second, groups);

        assertTrue(groups.containsKey("path"));
        assertTrue(groups.containsKey("path2"));
        assertEquals(codegen.toApiName(second.baseName), "Path2Api");
    }

    @Test
    public void useTags_false_preservesRawPathGroupName_springCloud() {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_CLOUD_LIBRARY);
        codegen.additionalProperties().put(USE_TAGS, "false");
        codegen.processOpts();

        CodegenOperation co = new CodegenOperation();
        co.operationId = "dummy";
        co.path = "/another-fake/dummy";
        Map<String, List<CodegenOperation>> groups = new HashMap<>();

        codegen.addOperationToGroup("AnotherFake", "/another-fake/dummy", new Operation(), co, groups);

        assertTrue(groups.containsKey("another-fake"));
        assertEquals(co.baseName, "another-fake");
    }

    @Test
    public void shouldAddValidAnnotationIntoCollectionWhenBeanValidationIsEnabled_issue14723() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/bugs/issue_14723.yaml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_CLOUD_LIBRARY);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, "true");
        codegen.additionalProperties().put(SpringCodegen.PERFORM_BEANVALIDATION, "true");
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.model");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.controller");
        codegen.additionalProperties().put("useSpringBoot3", false);

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("ResponseTest.java"))
                .isNormalClass()
                .hasImports("javax.validation.Valid")
                .assertProperty("details")
                .withType("Map<String, Object>")
                .toType()
                .assertProperty("response")
                .withType("JsonNullable<Set<@Valid ResponseTest2>>")
                .toType()
                .assertProperty("nullableDtos")
                .withType("JsonNullable<Set<@Valid ResponseTest2>>")
                .toType()
                .assertProperty("dtos")
                .withType("Set<@Valid ResponseTest2>")
                .toType()
                .assertProperty("listNullableDtos")
                .withType("JsonNullable<List<@Valid ResponseTest2>>")
                .toType()
                .assertProperty("listDtos")
                .withType("List<@Valid ResponseTest2>")
                .toType()
                .assertProperty("nullableStrings")
                .withType("JsonNullable<Set<String>>")
                .toType()
                .assertProperty("strings")
                .withType("Set<String>")
                .toType()
                .assertProperty("nullableInts")
                .withType("JsonNullable<Set<Integer>>")
                .toType()
                .assertProperty("ints")
                .withType("Set<Integer>");
    }

    @Test
    public void shouldAddValidAnnotationIntoCollectionWhenBeanValidationIsEnabled_issue17150() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/spring/issue_17150.yaml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_CLOUD_LIBRARY);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, "true");
        // codegen.additionalProperties().put(SpringCodegen.PERFORM_BEANVALIDATION, "true");
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.model");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.controller");
        codegen.setUseSpringBoot3(true);

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("Foo.java"))
                .isNormalClass()
                .hasImports("jakarta.validation.Valid")
                .hasImports("jakarta.validation.constraints")
                .assertProperty("stringPattern")
                .withType("Set<@Pattern(regexp = \"[a-z]\") String>")
                .toType()
                .assertProperty("stringMaxMinLength")
                .withType("Set<@Size(min = 1, max = 10) String>")
                .toType()
                .assertProperty("stringMinLength")
                .withType("List<@Size(min = 1) String>")
                .toType()
                .assertProperty("stringMaxLength")
                .withType("Set<@Size(max = 1) String>")
                .toType()
                .assertProperty("intMinMax")
                .withType("List<@Min(1) @Max(10) Integer>")
                .toType()
                .assertProperty("intMin")
                .withType("List<@Min(1) Integer>")
                .toType()
                .assertProperty("intMax")
                .withType("List<@Max(10) Integer>")
                .toType()
                .assertProperty("numberMinMax")
                .withType("List<@DecimalMin(value = \"1\", inclusive = true) @DecimalMax(value = \"10\", inclusive = true) BigDecimal>")
                .toType()
                .assertProperty("numberMin")
                .withType("List<@DecimalMin(value = \"1\", inclusive = true) BigDecimal>")
                .toType()
                .assertProperty("numberMax")
                .withType("List<@DecimalMax(value = \"10\", inclusive = true) BigDecimal>")
                .toType()

                .assertProperty("stringPatternNullable")
                .withType("JsonNullable<Set<@Pattern(regexp = \"[a-z]\") String>>")
                .toType()
                .assertProperty("stringMaxMinLengthNullable")
                .withType("JsonNullable<Set<@Size(min = 1, max = 10) String>>")
                .toType()
                .assertProperty("stringMinLengthNullable")
                .withType("JsonNullable<List<@Size(min = 1) String>>")
                .toType()
                .assertProperty("stringMaxLengthNullable")
                .withType("JsonNullable<Set<@Size(max = 1) String>>")
                .toType()
                .assertProperty("intMinMaxNullable")
                .withType("JsonNullable<List<@Min(1) @Max(10) Integer>>")
                .toType()
                .assertProperty("intMinNullable")
                .withType("JsonNullable<List<@Min(1) Integer>>")
                .toType()
                .assertProperty("intMaxNullable")
                .withType("JsonNullable<List<@Max(10) Integer>>")
                .toType()
                .assertProperty("numberMinMaxNullable")
                .withType("JsonNullable<List<@DecimalMin(value = \"1\", inclusive = true) @DecimalMax(value = \"10\", inclusive = true) BigDecimal>>")
                .toType()
                .assertProperty("numberMinNullable")
                .withType("JsonNullable<List<@DecimalMin(value = \"1\", inclusive = true) BigDecimal>>")
                .toType()
                .assertProperty("numberMaxNullable")
                .withType("JsonNullable<List<@DecimalMax(value = \"10\", inclusive = true) BigDecimal>>")
                .toType()
        ;
    }

    // Helper function, intended to reduce boilerplate
    private Map<String, File> generateFiles(SpringCodegen codegen, String filePath) throws IOException {
        final File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        final String outputPath = output.getAbsolutePath().replace('\\', '/');

        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");

        final ClientOptInput input = new ClientOptInput();
        final OpenAPI openAPI = new OpenAPIParser().readLocation(filePath, null, new ParseOptions()).getOpenAPI();
        input.openAPI(openAPI);
        input.config(codegen);

        final DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation
        List<File> files = generator.opts(input).generate();

        return files.stream().collect(Collectors.toMap(e -> e.getName().replace(outputPath, ""), i -> i));
    }

    /*
     * UPDATE: the following test has been ignored due to https://github.com/OpenAPITools/openapi-generator/pull/11081/
     * We will contact the contributor of the following test to see if the fix will break their use cases and
     * how we can fix it accordingly.
     */
    @Test
    @Ignore
    public void testMultipartCloud() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary("spring-cloud");
        codegen.setDelegatePattern(true);

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/form-multipart-binary-array.yaml");

        // Check that the delegate handles the array and the file
        final File multipartApiDelegate = files.get("MultipartApiDelegate.java");
        assertFileContains(multipartApiDelegate.toPath(),
                "List<MultipartFile> files",
                "MultipartFile file");

        // Check that the api handles the array and the file
        final File multipartApi = files.get("MultipartApi.java");
        assertFileContains(multipartApi.toPath(),
                "List<MultipartFile> files",
                "MultipartFile file");
    }

    @Test
    public void testRequestMappingAnnotation() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary("spring-boot");
        codegen.additionalProperties().put(REQUEST_MAPPING_OPTION, SpringCodegen.RequestMappingMode.api_interface);

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/2_0/petstore.yaml");

        // Check that the @RequestMapping annotation is generated in the Api file
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .fileContains("@RequestMapping(\"${openapi.openAPIPetstore.base-path:/v2}\")",
                        "String PATH_ADD_PET = \"/pet\";",
                        "value = PetApi.PATH_ADD_PET");

        // Check that the @RequestMapping annotation is not generated in the Controller file
        final File petApiControllerFile = files.get("PetApiController.java");
        assertFileNotContains(petApiControllerFile.toPath(), "@RequestMapping(\"${openapi.openAPIPetstore.base-path:/v2}\")");
    }

    @Test
    public void testNoRequestMappingAnnotation_spring_cloud_default() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary("spring-cloud");

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/2_0/petstore.yaml");

        // Check that the @RequestMapping annotation is not generated in the Api file
        final File petApiFile = files.get("PetApi.java");
        JavaFileAssert.assertThat(petApiFile).assertTypeAnnotations().hasSize(3).containsWithName("Validated")
                .containsWithName("Generated").containsWithName("Tag");

    }

    @Test
    public void testNoRequestMappingAnnotation() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary("spring-cloud");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(REQUEST_MAPPING_OPTION, SpringCodegen.RequestMappingMode.none);

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/2_0/petstore.yaml");

        // Check that the @RequestMapping annotation is not generated in the Api file
        final File petApiFile = files.get("PetApi.java");
        JavaFileAssert.assertThat(petApiFile).assertTypeAnnotations().hasSize(3).containsWithName("Validated")
                .containsWithName("Generated").containsWithName("Tag");
    }

    @Test
    public void testSettersForConfigValues() throws Exception {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setHideGenerationTimestamp(true);
        codegen.setModelPackage("xx.yyyyyyyy.model");
        codegen.setApiPackage("xx.yyyyyyyy.api");
        codegen.setInvokerPackage("xx.yyyyyyyy.invoker");
        codegen.setBasePackage("xx.yyyyyyyy.base");
        codegen.setConfigPackage("xx.yyyyyyyy.config");
        codegen.setUnhandledException(true);
        codegen.processOpts();

        ConfigAssert configAssert = new ConfigAssert(codegen.additionalProperties());
        configAssert.assertValue(CodegenConstants.HIDE_GENERATION_TIMESTAMP, codegen::isHideGenerationTimestamp, Boolean.TRUE);
        configAssert.assertValue(CodegenConstants.MODEL_PACKAGE, codegen::modelPackage, "xx.yyyyyyyy.model");
        configAssert.assertValue(CodegenConstants.API_PACKAGE, codegen::apiPackage, "xx.yyyyyyyy.api");
        configAssert.assertValue(CodegenConstants.INVOKER_PACKAGE, codegen::getInvokerPackage, "xx.yyyyyyyy.invoker");
        configAssert.assertValue(SpringCodegen.BASE_PACKAGE, codegen::getBasePackage, "xx.yyyyyyyy.base");
        configAssert.assertValue(SpringCodegen.CONFIG_PACKAGE, codegen::getConfigPackage, "xx.yyyyyyyy.config");
        configAssert.assertValue(SpringCodegen.UNHANDLED_EXCEPTION_HANDLING, codegen::isUnhandledException, true);
    }

    @Test
    public void testGenerationOfClientPropertiesConfigurationForOAuth() throws Exception {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/spring/petstore-auth.yaml", null, new ParseOptions()).getOpenAPI();

        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.setHideGenerationTimestamp(true);
        codegen.setInterfaceOnly(false);
        codegen.setLibrary(SPRING_CLOUD_LIBRARY);

        codegen.processOpts();

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();

        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.SUPPORTING_FILES, "true");
        generator.setGenerateMetadata(false); // skip metadata generation

        generator.opts(input).generate();

        Path filePath = Paths.get(output.getAbsolutePath(), "src/main/java/org/openapitools/configuration/ClientPropertiesConfiguration.java");


        assertFileContains(filePath,
                "oAuth2AccessCode.put(\"spring.security.oauth2.client.registration.oAuth2AccessCode.redirect-uri\", \"set-oAuth2AccessCode-redirect-uri\" );",
                "oAuth2AccessCode.put(\"spring.security.oauth2.client.registration.oAuth2AccessCode.authorization-grant-type\", \"authorization_code\" );",
                "oAuth2AccessCode.put(\"spring.security.oauth2.client.registration.oAuth2AccessCode.client-id\", \"set-oAuth2AccessCode-client-id\" );",
                "oAuth2AccessCode.put(\"spring.security.oauth2.client.registration.oAuth2AccessCode.scope\", \"openid,profile,aud\" );",
                "oAuth2AccessCode.put(\"spring.security.oauth2.client.provider.oAuth2AccessCode.token-uri\", \"${tokenUrl}\" );",
                "oAuth2AccessCode.put(\"spring.security.oauth2.client.provider.oAuth2AccessCode.authorization-uri\", \"${authorizationUrl}\" );",


                "oAuth2Application.put(\"spring.security.oauth2.client.registration.oAuth2Application.client-id\", \"set-oAuth2Application-client-id\" );",
                "oAuth2Application.put(\"spring.security.oauth2.client.registration.oAuth2Application.authorization-grant-type\", \"client_credentials\" );",
                "oAuth2Application.put(\"spring.security.oauth2.client.provider.oAuth2Application.token-uri\", \"/openid-connect/token\" );"

        );

        assertFileNotContains(filePath, "spring.security.oauth2.client.registration.oAuth2Application.scope");
    }

    @Test
    public void useBeanValidationTruePerformBeanValidationFalseForFormatEmail() throws IOException {
        beanValidationForFormatEmail(true, false, "@javax.validation.constraints.Email", "@org.hibernate.validator.constraints.Email");
    }

    @Test
    public void useBeanValidationTruePerformBeanValidationTrueForFormatEmail() throws IOException {
        beanValidationForFormatEmail(true, true, "@javax.validation.constraints.Email", "@org.hibernate.validator.constraints.Email");
    }

    @Test
    public void useBeanValidationTruePerformBeanValidationFalseJakartaeeTrueForFormatEmail() throws IOException {
        beanValidationForFormatEmail(true, false, true, "@jakarta.validation.constraints.Email", "@javax.validation.constraints.Email");
    }

    // note: java8 option/mustache tag has been removed and default to true
    private void beanValidationForFormatEmail(boolean useBeanValidation, boolean performBeanValidation, String contains, String notContains) throws IOException {
        this.beanValidationForFormatEmail(useBeanValidation, performBeanValidation, false, contains, notContains);
    }

    private void beanValidationForFormatEmail(boolean useBeanValidation, boolean performBeanValidation, boolean useJakarta, String contains, String notContains) throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/issue_4876_format_email.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.setUseBeanValidation(useBeanValidation);
        codegen.setPerformBeanValidation(performBeanValidation);
        codegen.setUseSpringBoot3(useJakarta);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("PersonWithEmail.java"));
        if (useBeanValidation)
            javaFileAssert.hasImports((useJakarta ? "jakarta" : "javax") + ".validation.constraints");
        if (performBeanValidation) javaFileAssert.hasImports("org.hibernate.validator.constraints");
        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/model/PersonWithEmail.java"))
                .fileContains(contains)
                .fileDoesNotContain(notContains);
    }

    @Test
    public void reactiveMapTypeRequestMonoTest() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/spring/issue_8045.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(SpringCodegen.REACTIVE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate API files
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/SomeApi.java"))
                .fileContains("Mono<Map<String, @Valid DummyRequest>>")
                // Reactive bodies keep the parameter-level @Valid: Mono/Flux are not
                // Jakarta containers, so they do not trigger HV000271 (issue #23614).
                .fileContains("@Valid @RequestBody Mono<Map<String, @Valid DummyRequest>>")
                .fileDoesNotContain("Mono<DummyRequest>");
        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/SomeApiDelegate.java"))
                .fileContains("Mono<Map<String, @Valid DummyRequest>>")
                .fileDoesNotContain("Mono<DummyRequest>");
    }

    @Test
    public void reactiveArrayShouldBeWrappedInFluxWithoutMono() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.DELEGATE_PATTERN, "false");
        additionalProperties.put(SpringCodegen.REACTIVE, "true");
        additionalProperties.put(SpringCodegen.USE_RESPONSE_ENTITY, "false");
        additionalProperties.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        additionalProperties.put(CodegenConstants.APIS, "true");
        Map<String, File> files = generateFromContract("src/test/resources/3_0/petstore.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert
                .assertThat(files.get("PetApi.java"))
                .assertMethod("addPet").hasReturnType("Mono<Pet>")
                .toFileAssert()
                .assertMethod("findPetsByStatus").hasReturnType("Flux<Pet>")
                .toFileAssert()
                .assertMethod("deletePet").hasReturnType("Mono<Void>");
    }

    @Test
    public void reactiveArrayShouldBeWrappedInMonoFluxWhenUsingResponseEntity() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.DELEGATE_PATTERN, "false");
        additionalProperties.put(SpringCodegen.REACTIVE, "true");
        additionalProperties.put(SpringCodegen.USE_RESPONSE_ENTITY, "true");
        additionalProperties.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        additionalProperties.put(CodegenConstants.MODEL_TESTS, "false");
        additionalProperties.put(CodegenConstants.MODEL_DOCS, "false");
        additionalProperties.put(CodegenConstants.APIS, "true");
        additionalProperties.put(CodegenConstants.SUPPORTING_FILES, "false");
        Map<String, File> files = generateFromContract("src/test/resources/3_0/petstore.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert
                .assertThat(files.get("PetApi.java"))
                .assertMethod("addPet").hasReturnType("Mono<ResponseEntity<Pet>>")
                .toFileAssert()
                .assertMethod("findPetsByStatus").hasReturnType("Mono<ResponseEntity<Flux<Pet>>>")
                .toFileAssert()
                .assertMethod("deletePet").hasReturnType("Mono<ResponseEntity<Void>>");
    }

    @Test
    public void shouldPlaceReturnTypeValidationAnnotationWithoutContextOrMarker() throws IOException {
        SpringCodegen codegen = new SpringCodegen();
        codegen.processOpts();
        var template = Mustache.compiler().compile(
                "{{#lambdaValidateReturnType}}{{{returnType}}}{{/lambdaValidateReturnType}}");
        Map<String, Object> context = new HashMap<>(codegen.additionalProperties());

        context.put("returnType", "com.example.Pet");
        assertThat(template.execute(context)).isEqualTo("com.example.@Valid Pet");

        context.put("returnType", "com.example.Wrapper<other.model.Pet>");
        assertThat(template.execute(context)).isEqualTo("com.example.@Valid Wrapper<other.model.Pet>");

        Map<String, File> files = generateFromContract("src/test/resources/3_0/spring/collection-response-validation.yaml", SPRING_BOOT,
                Map.of(VALIDATE_RESPONSE_ENTITY, true, USE_BEANVALIDATION, true, USE_RESPONSE_ENTITY, true, USE_TAGS, true));
        assertThat(Files.readString(files.get("CollectionApi.java").toPath()))
                .contains("default @NotNull ResponseEntity<Void> getNothing(")
                .doesNotContain("@Valid Void");
    }

    @DataProvider
    public Object[][] responseEntityValidationOptions() {
        return new Object[][]{
                {Map.of(), "ResponseEntity<Pet> addPet("},
                {Map.of(REACTIVE, "true"), "Mono<ResponseEntity<Pet>> addPet("},
                {Map.of(USE_BEANVALIDATION, "false"), "ResponseEntity<Pet>"},
                {Map.of(USE_BEANVALIDATION, "true"), "ResponseEntity<Pet>"},
                {Map.of(VALIDATE_RESPONSE_ENTITY, "false"), "ResponseEntity<Pet> addPet("},
                {Map.of(VALIDATE_RESPONSE_ENTITY, "true"), "@NotNull ResponseEntity<@Valid Pet> addPet("},
                {Map.of(VALIDATE_RESPONSE_ENTITY, "false", USE_SPRING_BUILT_IN_VALIDATION, "true", USE_SPRING_BOOT3, "true"),
                        "ResponseEntity<Pet> addPet("},
                {Map.of(VALIDATE_RESPONSE_ENTITY, "true", USE_SPRING_BUILT_IN_VALIDATION, "true", USE_SPRING_BOOT3, "true"),
                        "@NotNull ResponseEntity<@Valid Pet> addPet("},
                {Map.of(VALIDATE_RESPONSE_ENTITY, "false", USE_SPRING_BUILT_IN_VALIDATION, "true", USE_SPRING_BOOT4, "true"),
                        "ResponseEntity<Pet> addPet("},
                {Map.of(VALIDATE_RESPONSE_ENTITY, "true", USE_SPRING_BUILT_IN_VALIDATION, "true", USE_SPRING_BOOT4, "true"),
                        "@NotNull ResponseEntity<@Valid Pet> addPet("},
        };
    }

    @Test(dataProvider = "responseEntityValidationOptions")
    public void shouldGenerateResponseEntityValidation(Map<String, Object> additionalProperties, String expectedSignature) throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/3_0/petstore.yaml", SPRING_BOOT, new HashMap<>(additionalProperties));
        assertThat(Files.readString(files.get("PetApi.java").toPath())).contains("default " + expectedSignature);
    }

    @Test
    public void shouldAnnotateSimpleNameOfQualifiedResponseEntityBody() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/3_0/petstore.yaml", SPRING_BOOT,
                Map.of(VALIDATE_RESPONSE_ENTITY, "true"), configurator -> configurator.addSchemaMapping("Pet", "com.example.ExternalPet"));
        assertThat(Files.readString(files.get("PetApi.java").toPath()))
                .contains("default @NotNull ResponseEntity<com.example.@Valid ExternalPet> addPet(");
    }

    @Test
    public void shouldAnnotateResponseEntityBodyInsideResponseWrapper() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/3_0/petstore.yaml", SPRING_BOOT,
                Map.of(VALIDATE_RESPONSE_ENTITY, true, RESPONSE_WRAPPER, "Callable"));
        assertThat(Files.readString(files.get("PetApi.java").toPath()))
                .contains("\n    java.util.concurrent.Callable<@NotNull ResponseEntity<@Valid Pet>> addPet(");
    }

    @Test
    public void shouldValidateCollectionElementsWithoutAnnotatingContainers() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/3_0/spring/collection-response-validation.yaml", SPRING_BOOT,
                Map.of(VALIDATE_RESPONSE_ENTITY, true, USE_TAGS, true));
        assertThat(Files.readString(files.get("CollectionApi.java").toPath())).contains(
                "default @NotNull ResponseEntity<List<@Valid Pet>> getPets(",
                "default @NotNull ResponseEntity<Set<@Valid Pet>> getUniquePets(",
                "default @NotNull ResponseEntity<Map<String, @Valid Pet>> getPetsByName(",
                "default @NotNull ResponseEntity<List<String>> getNames(");
    }

    @DataProvider
    public Object[][] incompatibleResponseEntityValidationOptions() {
        return new Object[][]{
                {REACTIVE, "true", "is not supported with reactive=true"},
                {USE_RESPONSE_ENTITY, "false", "requires useResponseEntity=true"},
                {USE_BEANVALIDATION, "false", "requires useBeanValidation=true"},
        };
    }

    @Test(dataProvider = "incompatibleResponseEntityValidationOptions")
    public void shouldRejectIncompatibleResponseEntityValidationOptions(String option, String value, String message) {
        SpringCodegen codegen = new SpringCodegen();
        codegen.additionalProperties().put(option, value);
        codegen.additionalProperties().put(VALIDATE_RESPONSE_ENTITY, "true");

        assertThatThrownBy(codegen::processOpts)
                .isInstanceOf(IllegalArgumentException.class)
                .hasMessageContaining("validateResponseEntity=true " + message);
    }

    @Test
    public void shouldOmitValidFromReactiveResponseEntityBodies() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/3_0/spring/collection-response-validation.yaml", SPRING_BOOT,
                Map.of(USE_TAGS, true, REACTIVE, true));
        assertThat(Files.readString(files.get("CollectionApi.java").toPath())).contains(
                "default Mono<ResponseEntity<Flux<Pet>>> getPets(",
                "default Mono<ResponseEntity<List<String>>> getNames(",
                "default Mono<ResponseEntity<Map<String, Pet>>> getPetsByName(",
                "default Mono<ResponseEntity<Void>> getNothing(")
                .doesNotContain("@Valid Void");
    }

    @Test
    public void shouldRejectExplicitSseForNonReactiveApi() {
        assertThatThrownBy(() -> generateFromContract("src/test/resources/3_0/spring/explicit-sse-response.yaml", SPRING_BOOT,
                Map.of(REACTIVE, false)))
                .hasRootCauseInstanceOf(IllegalArgumentException.class)
                .hasMessageContaining("x-sse=true requires reactive=true")
                .hasMessageContaining("Resource: get /events");
    }

    @Test
    public void shouldGenerateFluxForExplicitSseInReactiveApi() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/3_0/spring/explicit-sse-response.yaml", SPRING_BOOT,
                Map.of(REACTIVE, true));
        assertThat(Files.readString(files.get("EventsApi.java").toPath())).contains(
                "import reactor.core.publisher.Flux;", "default Flux<Pet> getEvents(");
    }

    @Test
    public void shouldGenerateValidCodeForReactiveControllerWithoutParams_issue14907() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/bugs/issue_14907.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.REACTIVE, "true");
        codegen.additionalProperties().put(USE_TAGS, "true");
        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(SKIP_DEFAULT_INTERFACE, "true");
        codegen.additionalProperties().put(IMPLICIT_HEADERS, "true");
        codegen.additionalProperties().put(SpringCodegen.OPENAPI_NULLABLE, "false");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("ConsentControllerApi.java"))
                .assertMethod("readAgreements", "ServerWebExchange");
    }

    @Test
    public void shouldGenerateValidCodeWithPaginated_reactive_issue15265() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/bugs/issue_15265.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.REACTIVE, "true");
        codegen.additionalProperties().put(USE_TAGS, "true");
        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(SKIP_DEFAULT_INTERFACE, "true");
        codegen.additionalProperties().put(IMPLICIT_HEADERS, "true");
        codegen.additionalProperties().put(SpringCodegen.OPENAPI_NULLABLE, "false");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("ConsentControllerApi.java"))
                .assertMethod("paginated", "ServerWebExchange", "Pageable")
                .toFileAssert()
                .assertMethod("paginatedWithParams", "String", "ServerWebExchange", "Pageable");
    }

    @Test
    public void shouldGenerateValidCodeWithPaginated_nonReactive_issue15265() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/bugs/issue_15265.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(USE_TAGS, "true");
        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(SKIP_DEFAULT_INTERFACE, "true");
        codegen.additionalProperties().put(IMPLICIT_HEADERS, "true");
        codegen.additionalProperties().put(SpringCodegen.OPENAPI_NULLABLE, "false");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("ConsentControllerApi.java"))
                .assertMethod("paginated", "Pageable")
                .toFileAssert()
                .assertMethod("paginatedWithParams", "String", "Pageable");
    }

    @Test
    public void shouldEscapeReservedKeyWordsForRequestParameters_7506_Regression() throws Exception {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary("spring-boot");
        codegen.setDelegatePattern(true);

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/issue7506.yaml");

        final File multipartArrayApiDelegate = files.get("ExampleApi.java");
        assertFileContains(multipartArrayApiDelegate.toPath(), "@RequestPart(value = \"super\", required = false) MultipartFile _super");
        assertFileContains(multipartArrayApiDelegate.toPath(), "@RequestPart(value = \"package\", required = false) MultipartFile _package");
    }

    @Test
    public void doGeneratePathVariableForSimpleParam() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/issue_6762.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate API
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/ZebrasApi.java"))
                .fileContains("@PathVariable(\"status\")");
        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/BearsApi.java"))
                .fileContains("@PathVariable(\"refCondition\")");
        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/CamelsApi.java"))
                .fileContains("@PathVariable(\"condition\")");
        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/GiraffesApi.java"))
                .fileContains("@PathVariable(\"refStatus\")");
    }

    @Test
    public void shouldGenerateDefaultValueForEnumRequestParameter() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/spring/issue_10278.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(SpringCodegen.REACTIVE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate API
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        generator.opts(input).generate();

        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/api/GetApi.java"),
                "@RequestParam(value = \"testParameter1\", required = false, defaultValue = \"BAR\")",
                "@RequestParam(value = \"TestParameter2\", required = false, defaultValue = \"BAR\")");

    }

    /**
     * Define documentation providers to test
     */
    private final static String SPRINGDOC = "springdoc";
    private final static String SPRINGDOC_DESTINATIONFILE = "SpringDocConfiguration.java";
    private final static String SPRINGDOC_TEMPLATEFILE = "springdocDocumentationConfig.mustache";

    /**
     * test whether SpringDocDocumentationConfig.java is generated
     * fix issue #12220
     */
    @Test
    public void testConfigFileGeneration_springdoc() {
        testConfigFileCommon(SPRINGDOC, SPRINGDOC_DESTINATIONFILE, SPRINGDOC_TEMPLATEFILE);
    }

    private void testConfigFileCommon(String documentationProvider, String destinationFile, String templateFileName) {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.additionalProperties().put(DOCUMENTATION_PROVIDER, documentationProvider);
        codegen.additionalProperties().put(INTERFACE_ONLY, false);
        codegen.additionalProperties().put(SpringCodegen.SPRING_CLOUD_LIBRARY, "spring-cloud");
        codegen.additionalProperties().put(SpringCodegen.REACTIVE, false);
        codegen.additionalProperties().put(SpringCodegen.API_FIRST, false);

        codegen.processOpts();

        final List<SupportingFile> supList = codegen.supportingFiles();
        String tmpFile;
        String desFile;
        boolean flag = false;
        for (final SupportingFile s : supList) {
            tmpFile = s.getTemplateFile();
            desFile = s.getDestinationFilename();

            if (templateFileName.equals(tmpFile)) {
                flag = true;
                assertEquals(desFile, destinationFile);
            }
        }
        if (!flag) {
            fail(templateFileName + " not generated");
        }
    }

    @Test
    public void shouldAddNotNullOnRequiredAttributes() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/spring/issue_5026-b.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");

        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/model/Dummy.java"))
                .fileContains("status", "@NotNull");
    }

    @Test
    public void shouldNotAddNotNullOnReadOnlyAttributes() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/spring/issue_5026.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");

        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/model/Dummy.java"))
                .fileContains("status")
                .fileDoesNotContain("@NotNull");
    }

    @Test
    public void testOneOf5381() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');
        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/issue_5381.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");
        codegen.setUseOneOfInterfaces(true);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        //       codegen.setHateoas(true);
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.LEGACY_DISCRIMINATOR_BEHAVIOR, "false");

        codegen.setUseOneOfInterfaces(true);
        codegen.setLegacyDiscriminatorBehavior(false);

        generator.opts(input).generate();

        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/model/Foo.java"), "public class Foo implements FooRefOrValue");
        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/model/FooRef.java"), "public class FooRef implements FooRefOrValue");
        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/model/FooRefOrValue.java"), "public interface FooRefOrValue");
    }

    @Test
    public void testOneOfAndAllOf() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/3_0/oneof_polymorphism_and_inheritance.yaml", SPRING_BOOT,
                Map.of(HATEOAS, true, GENERATE_MODEL_TESTS, false, GENERATE_MODEL_DOCS, false, LEGACY_DISCRIMINATOR_BEHAVIOR, false,
                        AbstractJavaCodegen.USE_ONE_OF_INTERFACES, true,
                        USE_DEDUCTION_FOR_ONE_OF_INTERFACES, true,
                        CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true")
        );
        JavaFileAssert.assertThat(files.get("Fruit.java"))
                .isInterface()
                .assertTypeAnnotations().containsWithName("JsonSubTypes")
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "Apple.class", "name", "\"APPLE\""))
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "Banana.class", "name", "\"BANANA\""));
        // test deduction
        JavaFileAssert.assertThat(files.get("Animal.java"))
                .isInterface()
                .assertTypeAnnotations().containsWithName("JsonSubTypes")
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "Dog.class"))
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "Cat.class"))
                .containsWithNameAndAttributes("JsonTypeInfo", Map.of("use", "JsonTypeInfo.Id.DEDUCTION"));

        assertFileContains(files.get("Foo.java").toPath(), "public class Foo extends Entity implements FooRefOrValue");
        assertFileContains(files.get("FooRef.java").toPath(), "public class FooRef extends EntityRef implements FooRefOrValue");
        assertFileContains(files.get("FooRefOrValue.java").toPath(), "public interface FooRefOrValue");
        // previous bugs
        JavaFileAssert.assertThat(files.get("BarRef.java"))
                .fileDoesNotContain("atTypesuper.hashCode", "private String atBaseType");
        // imports for inherited properties
        assertFileContains(files.get("PizzaSpeziale.java").toPath(), "import java.math.BigDecimal");
    }

    @Test
    public void testDiscriminatorWithMappingIssue14731() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');
        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/bugs/issue_14731.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");
        codegen.setUseOneOfInterfaces(true);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        codegen.setHateoas(true);
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.LEGACY_DISCRIMINATOR_BEHAVIOR, "false");


        codegen.setUseOneOfInterfaces(true);
        codegen.setLegacyDiscriminatorBehavior(false);
        codegen.setUseSpringBoot3(true);
        codegen.setModelNameSuffix("DTO");

        generator.opts(input).generate();

        assertFileNotContains(Paths.get(outputPath + "/src/main/java/org/openapitools/model/ChildWithMappingADTO.java"), "@JsonTypeName");
        assertFileNotContains(Paths.get(outputPath + "/src/main/java/org/openapitools/model/ChildWithMappingBDTO.java"), "@JsonTypeName");
    }

    @Test
    public void testDiscriminatorWithoutMappingIssue14731() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');
        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/bugs/issue_14731.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");
        codegen.setUseOneOfInterfaces(true);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        codegen.setHateoas(true);
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.LEGACY_DISCRIMINATOR_BEHAVIOR, "false");


        codegen.setUseOneOfInterfaces(true);
        codegen.setLegacyDiscriminatorBehavior(false);
        codegen.setUseSpringBoot3(true);
        codegen.setModelNameSuffix("DTO");

        generator.opts(input).generate();


        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/model/ChildWithoutMappingADTO.java"), "@JsonTypeName");
        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/model/ChildWithoutMappingBDTO.java"), "@JsonTypeName");
    }

    @Test
    void testOneOfWithInheritedEnumDiscriminator() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');
        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/oneOfDiscriminator.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");
        codegen.setUseOneOfInterfaces(true);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        codegen.setHateoas(true);
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.LEGACY_DISCRIMINATOR_BEHAVIOR, "false");

        codegen.setUseOneOfInterfaces(true);
        codegen.setLegacyDiscriminatorBehavior(false);

        generator.opts(input).generate();

        // The discriminator (inline enum) is inherited from the base PetEnumDisc via allOf. The
        // oneOf interface getter must use the same enum type as the concrete base class, not
        // String, otherwise the generated code does not compile (issue #22541).
        assertFileContains(
                Paths.get(outputPath + "/src/main/java/org/openapitools/model/PetResponseEnumDisc.java"),
                "public PetTypeEnum getPetType();"
        );
        assertFileContains(
                Paths.get(outputPath + "/src/main/java/org/openapitools/model/PetEnumDisc.java"),
                "public PetTypeEnum getPetType()"
        );
    }

    @Test
    void testOneOfWithInheritedUriDiscriminator() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');
        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/oneOfDiscriminator.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");
        codegen.setUseOneOfInterfaces(true);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        codegen.setHateoas(true);
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.LEGACY_DISCRIMINATOR_BEHAVIOR, "false");

        codegen.setUseOneOfInterfaces(true);
        codegen.setLegacyDiscriminatorBehavior(false);

        generator.opts(input).generate();

        // The discriminator (string, format: uri) is inherited from the base PetUriDisc via allOf.
        // The oneOf interface getter must use URI, matching the concrete base class, not String,
        // otherwise the generated code does not compile (issue #18693).
        assertFileContains(
                Paths.get(outputPath + "/src/main/java/org/openapitools/model/PetResponseUriDisc.java"),
                "public URI getPetType();"
        );
        assertFileContains(
                Paths.get(outputPath + "/src/main/java/org/openapitools/model/PetUriDisc.java"),
                "public URI getPetType()"
        );
    }

    @Test
    void testOneOfWithEnumDiscriminator() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');
        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/oneOfDiscriminator.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");
        codegen.setUseOneOfInterfaces(true);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        codegen.setHateoas(true);
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.LEGACY_DISCRIMINATOR_BEHAVIOR, "false");

        codegen.setUseOneOfInterfaces(true);
        codegen.setLegacyDiscriminatorBehavior(false);

        generator.opts(input).generate();

        assertFileContains(
                Paths.get(outputPath + "/src/main/java/org/openapitools/model/FruitOneOfEnumMappingDisc.java"),
                "public FruitTypeEnum getFruitType();"
        );
        assertFileContains(
                Paths.get(outputPath + "/src/main/java/org/openapitools/model/AppleOneOfEnumMappingDisc.java"),
                "private FruitTypeEnum fruitType;",
                "public FruitTypeEnum getFruitType() {"
        );
        assertFileContains(
                Paths.get(outputPath + "/src/main/java/org/openapitools/model/BananaOneOfEnumMappingDisc.java"),
                "private FruitTypeEnum fruitType;",
                "public FruitTypeEnum getFruitType() {"
        );
    }

    @Test
    public void testTypeMappings() {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.processOpts();
        Assert.assertEquals(codegen.typeMapping().get("file"), "org.springframework.core.io.Resource");
    }

    @Test
    public void testImportMappings() {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.additionalProperties().put("useSpringBoot3", false);
        codegen.processOpts();
        Assert.assertEquals(codegen.importMapping().get("org.springframework.core.io.Resource"), "org.springframework.core.io.Resource");
        Assert.assertEquals(codegen.importMapping().get("DateTimeFormat"), "org.springframework.format.annotation.DateTimeFormat");
        Assert.assertEquals(codegen.importMapping().get("ParameterObject"), "org.springdoc.api.annotations.ParameterObject");
    }

    @Test(dataProvider = "issue11464TestCases")
    public void shouldGenerateOneTagAttributeForMultipleTags_Regression11464(String documentProvider, Consumer<String> assertFunction) throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/bugs/issue_11464.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(DOCUMENTATION_PROVIDER, documentProvider);
        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate API
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        generator.opts(input).generate();

        assertFunction.accept(outputPath);
    }

    @DataProvider
    public Object[][] issue11464TestCases() {
        return new Object[][]{
                {DocumentationProviderFeatures.DocumentationProvider.SPRINGDOC.name(), (Consumer<String>) outputPath -> {
                    assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/api/NoneApi.java"),
                            "@Operation( operationId = \"getNone\", summary = \"No Tag\", responses = {");
                    assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/api/SingleApi.java"),
                            "@Operation( operationId = \"getSingleTag\", summary = \"Single Tag\", tags = { \"tag1\" }, responses = {");
                    assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/api/MultipleApi.java"),
                            "@Operation( operationId = \"getMultipleTags\", summary = \"Multiple Tags\", tags = { \"tag1\", \"tag2\" }, responses = {");
                }}
        };
    }

    @Test
    public void apiFirstShouldNotGenerateApiOrModel() {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.additionalProperties().put(SpringCodegen.API_FIRST, true);
        codegen.processOpts();
        Assert.assertTrue(codegen.modelTemplateFiles().isEmpty());
        Assert.assertTrue(codegen.apiTemplateFiles().isEmpty());
    }

    @Test
    public void testIssue11323() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/spring/issue_11323.yml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        //codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.opts(input).generate();

        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/model/Address.java"),
                "@JsonValue", "import com.fasterxml.jackson.annotation.JsonValue;");
    }

    @Test
    public void shouldPurAdditionalModelTypesOverAllModels() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/petstore.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(SpringCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@path.Annotation(param1 = \"test1\", param2 = 3);@path.Annotation2;@custom.Annotation");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.opts(input).generate();

        File[] generatedModels = new File(outputPath + "/src/main/java/org/openapitools/model").listFiles();
        assertThat(generatedModels).isNotEmpty();

        for (File modelPath : generatedModels) {
            JavaFileAssert.assertThat(modelPath)
                    .assertTypeAnnotations()
                    .containsWithName("custom.Annotation")
                    .containsWithName("path.Annotation2")
                    .containsWithNameAndAttributes("path.Annotation", ImmutableMap.of("param1", "\"test1\"", "param2", "3"));
        }
    }

    @Test
    public void shouldGenerateExternalDocs() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/petstore.yaml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(SpringCodegen.USE_TAGS, "true");
        codegen.additionalProperties().put(BeanValidationFeatures.USE_BEANVALIDATION, "true");

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate API
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .hasImports("io.swagger.v3.oas.annotations.ExternalDocumentation")
                .assertMethod("updatePet")
                .assertMethodAnnotations()
                .containsWithName("Operation")
                .containsWithNameAndAttributes("Operation",
                        ImmutableMap.of(
                                "operationId", "\"updatePet\"",
                                //"security", "{ @SecurityRequirement(name = \"petstore_auth\", scopes = { \"write:pets\", \"read:pets\" }) }",
                                "externalDocs", "@ExternalDocumentation(description = \"API documentation for the updatePet operation\", url = \"http://petstore.swagger.io/v2/doc/updatePet\")"
                        )
                );
    }

    @Test
    public void testHandleDefaultValue_issue8535() throws Exception {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");
        Map<String, File> files = generateFromContract("src/test/resources/3_0/issue_8535.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("TestHeadersApi.java"))
                .assertMethod("headersTest")
                .assertParameter("headerNumber").hasType("BigDecimal")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestHeader", ImmutableMap.of("defaultValue", "\"11.2\""))
                .toParameter().toMethod()
                .assertParameter("headerString").hasType("String")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestHeader", ImmutableMap.of("defaultValue", "\"qwerty\""))
                .toParameter().toMethod()
                .assertParameter("headerStringWrapped").hasType("String")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestHeader", ImmutableMap.of("defaultValue", "\"qwerty\""))
                .toParameter().toMethod()
                .assertParameter("headerStringQuotes").hasType("String")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestHeader", ImmutableMap.of("defaultValue", "\"qwerty\\\"with quotes\\\" test\""))
                .toParameter().toMethod()
                .assertParameter("headerStringQuotesWrapped").hasType("String")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestHeader", ImmutableMap.of("defaultValue", "\"qwerty\\\"with quotes\\\" test\""))
                .toParameter().toMethod()
                .assertParameter("headerBoolean").hasType("Boolean")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestHeader", ImmutableMap.of("defaultValue", "\"true\""));

        JavaFileAssert.assertThat(files.get("TestQueryParamsApi.java"))
                .assertMethod("queryParamsTest")
                .assertParameter("queryNumber").hasType("BigDecimal")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("defaultValue", "\"11.2\""))
                .toParameter().toMethod()
                .assertParameter("queryString").hasType("String")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("defaultValue", "\"qwerty\""))
                .toParameter().toMethod()
                .assertParameter("queryStringWrapped").hasType("String")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("defaultValue", "\"qwerty\""))
                .toParameter().toMethod()
                .assertParameter("queryStringQuotes").hasType("String")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("defaultValue", "\"qwerty\\\"with quotes\\\" test\""))
                .toParameter().toMethod()
                .assertParameter("queryStringQuotesWrapped").hasType("String")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("defaultValue", "\"qwerty\\\"with quotes\\\" test\""))
                .toParameter().toMethod()
                .assertParameter("queryBoolean").hasType("Boolean")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("defaultValue", "\"true\""));
    }

    @Test
    public void testExtraAnnotations() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/issue_11772.yml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.opts(input).generate();

        TestUtils.assertExtraAnnotationFiles(outputPath + "/src/main/java/org/openapitools/model");

    }

    @Test
    public void testResponseWithArray_issue11897() throws Exception {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.USE_TAGS, "true");
        additionalProperties.put(INTERFACE_ONLY, "true");
        additionalProperties.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        additionalProperties.put(SpringCodegen.PERFORM_BEANVALIDATION, "true");
        additionalProperties.put(SpringCodegen.SPRING_CONTROLLER, "true");
        additionalProperties.put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
        Map<String, File> files = generateFromContract("src/test/resources/bugs/issue_11897.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("MetadataApi.java"))
                .assertMethod("getWithArrayOfObjects").hasReturnType("ResponseEntity<List<TestResponse>>")
                .toFileAssert()
                .assertMethod("getWithArrayOfString").hasReturnType("ResponseEntity<List<String>>")
                .toFileAssert()
                .assertMethod("getWithSetOfObjects").hasReturnType("ResponseEntity<Set<TestResponse>>")
                .toFileAssert()
                .assertMethod("getWithSetOfStrings").hasReturnType("ResponseEntity<Set<String>>")
                .toFileAssert()
                .assertMethod("getWithMapOfObjects").hasReturnType("ResponseEntity<Map<String, TestResponse>>")
                .toFileAssert()
                .assertMethod("getWithMapOfStrings").hasReturnType("ResponseEntity<Map<String, String>>");
    }

    @Test
    public void shouldGenerateMethodsWithoutUsingResponseEntityAndWithoutDelegation_issue11537() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.USE_TAGS, "true");
        additionalProperties.put(INTERFACE_ONLY, "true");
        additionalProperties.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        additionalProperties.put(SpringCodegen.PERFORM_BEANVALIDATION, "true");
        additionalProperties.put(SpringCodegen.SPRING_CONTROLLER, "true");
        additionalProperties.put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
        additionalProperties.put(USE_RESPONSE_ENTITY, "false");
        Map<String, File> files = generateFromContract("src/test/resources/bugs/issue_11537.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("MetadataApi.java"))
                .assertMethod("getSomething")
                .hasReturnType("List<String>")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes(
                        "ResponseStatus",
                        ImmutableMap.of("value", "HttpStatus.OK")
                )
                .toMethod()
                .toFileAssert()
                .assertMethod("putSomething")
                .hasReturnType("String")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes(
                        "ResponseStatus",
                        ImmutableMap.of("value", "HttpStatus.CREATED")
                );
    }

    @Test
    public void shouldGenerateMethodsWithoutUsingResponseEntityAndDelegation_issue11537() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.USE_TAGS, "true");
        additionalProperties.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        additionalProperties.put(SpringCodegen.PERFORM_BEANVALIDATION, "true");
        additionalProperties.put(SpringCodegen.SPRING_CONTROLLER, "true");
        additionalProperties.put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
        additionalProperties.put(USE_RESPONSE_ENTITY, "false");
        additionalProperties.put(DELEGATE_PATTERN, "true");
        Map<String, File> files = generateFromContract("src/test/resources/bugs/issue_11537.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("MetadataApiDelegate.java"))
                .assertMethod("getSomething").hasReturnType("List<String>")
                .toFileAssert()
                .assertMethod("putSomething").hasReturnType("String");

        JavaFileAssert.assertThat(files.get("MetadataApi.java"))
                .assertMethod("getSomething")
                .hasReturnType("List<String>")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes(
                        "ResponseStatus",
                        ImmutableMap.of("value", "HttpStatus.OK")
                )
                .toMethod()
                .toFileAssert()
                .assertMethod("putSomething")
                .hasReturnType("String")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes(
                        "ResponseStatus",
                        ImmutableMap.of("value", "HttpStatus.CREATED")
                );
    }

    @Test
    public void splitOperationsByContentTypeVariantsSendTheirOwnAccept() throws IOException {
        // spring-cloud renders produces from x-accepts (singleContentTypes) and SpringMvcContract sends
        // produces[0] as Accept: a variant must carry the media-type it was narrowed to, not the json of the
        // error responses the operation also declares, or it would ask the server for another media-type
        // than the one it is typed on
        GlobalSettings.setProperty(CodegenConstants.SPLIT_OPERATIONS_BY_CONTENT_TYPE, "true");
        try {
            Map<String, Object> additionalProperties = new HashMap<>();
            additionalProperties.put(DOCUMENTATION_PROVIDER, "none");
            additionalProperties.put(ANNOTATION_LIBRARY, "none");
            Map<String, File> files = generateFromContract("src/test/resources/3_0/issue6708-split-by-content-type-error-responses.yaml", SPRING_CLOUD_LIBRARY, additionalProperties);

            JavaFileAssert.assertThat(files.get("ReportsApi.java"))
                    .assertMethod("getReportAsCsv")
                    .assertMethodAnnotations()
                    .containsWithNameAndAttributes("RequestMapping", ImmutableMap.of("produces", "{ \"text/csv\" }"))
                    .toMethod().toFileAssert()
                    .assertMethod("createReportWithXmlAsPdf")
                    .assertMethodAnnotations()
                    .containsWithNameAndAttributes("RequestMapping", ImmutableMap.of(
                            "consumes", "\"application/xml\"",
                            "produces", "{ \"application/pdf\" }"));
        } finally {
            GlobalSettings.reset();
        }
    }

    @Test
    public void testResponseWithArray_issue12524() throws Exception {
        GlobalSettings.setProperty("skipFormModel", "true");

        try {
            Map<String, Object> additionalProperties = new HashMap<>();
            additionalProperties.put(DOCUMENTATION_PROVIDER, "none");
            additionalProperties.put(ANNOTATION_LIBRARY, "none");
            additionalProperties.put(RETURN_SUCCESS_CODE, "true");
            Map<String, File> files = generateFromContract("src/test/resources/bugs/issue_12524.json", SPRING_BOOT, additionalProperties);

            JavaFileAssert.assertThat(files.get("API01ListOfStuff.java"))
                    .hasImports("com.fasterxml.jackson.annotation.JsonTypeName");
        } finally {
            GlobalSettings.reset();
        }
    }

    @Test
    public void paramObjectImportForDifferentSpringBootVersions_issue14077() throws Exception {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.USE_TAGS, "true");
        additionalProperties.put(DOCUMENTATION_PROVIDER, "springdoc");
        additionalProperties.put(INTERFACE_ONLY, "true");
        additionalProperties.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        additionalProperties.put("useSpringBoot3", false);

        Map<String, File> files = generateFromContract("src/test/resources/2_0/petstore-with-spring-pageable.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .hasImports("org.springdoc.api.annotations.ParameterObject")
                .assertMethod("findPetsByStatus")
                .assertParameter("pageable").hasType("Pageable")
                .assertParameterAnnotations()
                .containsWithName("ParameterObject");


        // different import for SB3
        additionalProperties.put(USE_SPRING_BOOT3, "true");
        files = generateFromContract("src/test/resources/2_0/petstore-with-spring-pageable.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .hasImports("org.springdoc.core.annotations.ParameterObject", "org.springframework.data.domain.Pageable")
                .assertMethod("findPetsByStatus")
                .assertParameter("pageable").hasType("Pageable")
                .assertParameterAnnotations()
                .containsWithName("ParameterObject");
    }

    @Test
    public void paramPageableIsNotSpringPaginated_issue13052() throws Exception {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.USE_TAGS, "true");
        additionalProperties.put(DOCUMENTATION_PROVIDER, "springdoc");
        additionalProperties.put(INTERFACE_ONLY, "true");
        additionalProperties.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        additionalProperties.put(USE_SPRING_BOOT3, "true");

        Map<String, File> files = generateFromContract("src/test/resources/bugs/issue_13052.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .hasImports("org.openapitools.model.Pageable")
                .hasNoImports("org.springframework.data.domain.Pageable", "org.springdoc.core.annotations.ParameterObject")
                .assertMethod("findPageable")
                .assertParameter("pageable").hasType("Pageable");
    }

    @Test
    public void shouldIgnorePageableForSpringHttpInterface_issue24720() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.USE_TAGS, "true");
        additionalProperties.put(INTERFACE_ONLY, "true");
        additionalProperties.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        additionalProperties.put(USE_SPRING_BOOT3, "true");
        additionalProperties.put(SpringCodegen.OPENAPI_NULLABLE, "false");

        Map<String, File> files = generateFromContract("src/test/resources/bugs/issue_15265.yaml",
                SPRING_HTTP_INTERFACE, additionalProperties);

        // spring-http-interface still does not support Pageable: no Pageable parameter must be emitted
        JavaFileAssert.assertThat(files.get("ConsentControllerApi.java"))
                .hasNoImports("org.springframework.data.domain.Pageable")
                .assertMethod("paginated")
                .doesNotHaveParameter("pageable");
    }

    @Test
    public void explicitXSpringPaginatedFalseKeepsQueryParamsForSpringCloud_issue24720() throws IOException {
        // Regression #24720: x-spring-paginated: false on a spring-cloud operation must NOT be
        // treated as enabled. The individual page/size/sort query params must be retained and no
        // Pageable parameter added (the value must be checked, not just the key's presence).
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-auto-paginated.yaml", SPRING_CLOUD_LIBRARY, props);

        // findPetsManualFalse has x-spring-paginated: false with page/size/sort query params:
        // Pageable must NOT be injected and the query params must remain.
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsManualFalse", "Integer", "Integer", "String")
                .doesNotHaveParameter("pageable");
    }

    @DataProvider(name = "sealedScenarios")
    public static Object[][] sealedScenarios() {
        return new Object[][]{
                {"oneof_polymorphism_and_inheritance.yaml", Map.of(
                        "Foo.java", "public final class Foo extends Entity implements FooRefOrValue",
                        "FooRef.java", "public final class FooRef extends EntityRef implements FooRefOrValue",
                        "FooRefOrValue.java", "public sealed interface FooRefOrValue permits Foo, FooRef ",
                        "Entity.java", "public sealed class Entity extends RepresentationModel<Entity> permits Bar, BarCreate, Foo, Pasta, Pizza {")},
                {"oneOf_additionalProperties.yaml", Map.of(
                        "SchemaA.java", "public final class SchemaA extends RepresentationModel<SchemaA>  implements PostRequest {",
                        "PostRequest.java", "public sealed interface PostRequest permits SchemaA {")},
                {"oneOf_array.yaml", Map.of(
                        "MyExampleGet200Response.java", "public sealed interface MyExampleGet200Response")},
                {"oneOf_duplicateArray.yaml", Map.of(
                        "Example.java", "public interface Example  {")},
                {"oneOf_nonPrimitive.yaml", Map.of(
                        "Example.java", "public interface Example  {")},
                {"oneOf_primitive.yaml", Map.of(
                        "Child.java", "public final class Child extends RepresentationModel<Child>  implements Example {",
                        "Example.java", "public sealed interface Example permits Child {")},
                {"oneOf_primitiveAndArray.yaml", Map.of(
                        "Example.java", "public interface Example  {")},
                {"oneOf_reuseRef.yaml", Map.of(
                        "Fruit.java", "public sealed interface Fruit permits Apple, Banana {",
                        "Banana.java", "public final class Banana extends RepresentationModel<Banana>  implements Fruit {",
                        "Apple.java", "public final class Apple extends RepresentationModel<Apple>  implements Fruit {")},
                {"oneOf_twoPrimitives.yaml", Map.of(
                        "MyExamplePostRequest.java", "public interface MyExamplePostRequest {")},
                {"oneOfArrayMapImport.yaml", Map.of(
                        "Fruit.java", "public interface Fruit  {",
                        "Grape.java", "public final class Grape extends RepresentationModel<Grape>  {",
                        "Apple.java", "public final class Apple extends RepresentationModel<Apple>  {")},
                {"oneOfDiscriminator.yaml", Map.of(
                        "FruitAllOfDisc.java", "public sealed interface FruitAllOfDisc permits AppleAllOfDisc, BananaAllOfDisc {",
                        "AppleAllOfDisc.java", "public final class AppleAllOfDisc extends RepresentationModel<AppleAllOfDisc>  implements FruitAllOfDisc {",
                        "BananaAllOfDisc.java", "public final class BananaAllOfDisc extends RepresentationModel<BananaAllOfDisc>  implements FruitAllOfDisc {",
                        "FruitReqDisc.java", "public sealed interface FruitReqDisc permits AppleReqDisc, BananaReqDisc {",
                        "AppleReqDisc.java", "public final class AppleReqDisc extends RepresentationModel<AppleReqDisc>  implements FruitReqDisc {",
                        "BananaReqDisc.java", "public final class BananaReqDisc extends RepresentationModel<BananaReqDisc>  implements FruitReqDisc {")}
        };
    }

    @Test(dataProvider = "sealedScenarios", description = "sealed scenarios")
    public void sealedScenarios(String apiFile, Map<String, String> definitions) {
        Path output = newTempFolder();
        String outputPath = output.toString().replace('\\', '/');
        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/" + apiFile, null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(outputPath);
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");
        codegen.setUseOneOfInterfaces(true);
        codegen.setUseSealed(true);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        codegen.setHateoas(true);
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.LEGACY_DISCRIMINATOR_BEHAVIOR, "false");

        codegen.setLegacyDiscriminatorBehavior(false);

        generator.opts(input).generate();

        definitions.forEach((file, check) ->
                assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/model/" + file), check));
    }

    @Test
    public void shouldSetDefaultValueForMultipleArrayItems() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.USE_TAGS, "true");
        additionalProperties.put(INTERFACE_ONLY, "true");
        additionalProperties.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        additionalProperties.put(SpringCodegen.PERFORM_BEANVALIDATION, "true");
        additionalProperties.put(SpringCodegen.SPRING_CONTROLLER, "true");
        additionalProperties.put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");

        Map<String, File> files = generateFromContract("src/test/resources/bugs/issue_11957.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("SearchApi.java"))
                .assertMethod("defaultList")
                .assertParameter("orderBy")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("defaultValue", "\"updatedAt:DESC,createdAt:DESC\""))
                .toParameter().toMethod().toFileAssert()
                .assertMethod("defaultSet")
                .assertParameter("orderBy")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("defaultValue", "\"updatedAt:DESC,createdAt:DESC\""))
                .toParameter().toMethod().toFileAssert()
                .assertMethod("emptyDefaultList")
                .assertParameter("orderBy")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("defaultValue", "\"\""))
                .toParameter().toMethod().toFileAssert()
                .assertMethod("emptyDefaultSet")
                .assertParameter("orderBy")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("defaultValue", "\"\""));
    }

    @Test
    public void testPutItemsMethodContainsKeyInSuperClassMethodCall_issue12494() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/bugs/issue_12494.yaml", null);

        JavaFileAssert.assertThat(files.get("ChildClass.java"))
                .assertMethod("putSomeMapItem")
                .bodyContainsLines("super.putSomeMapItem(key, someMapItem);");
    }

    @Test
    public void shouldHandleCustomResponseType_issue11731() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/bugs/issue_11731.yaml", SPRING_BOOT);

        JavaFileAssert.assertThat(files.get("CustomersApi.java"))
                .assertMethod("getAllUsingGET1")
                .bodyContainsLines("if (mediaType.isCompatibleWith(MediaType.valueOf(\"application/hal+json\"))) {");
    }

    @Test
    public void shouldHandleContentTypeWithSecondWildcardSubtype_issue12457() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.USE_TAGS, "true");
        Map<String, File> files = generateFromContract("src/test/resources/bugs/issue_12457.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("UsersApi.java"))
                .assertMethod("wildcardSubTypeForContentType")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("RequestMapping", ImmutableMap.of(
                        "produces", "{ \"application/json\", \"application/*\" }",
                        "consumes", "{ \"application/octet-stream\", \"application/*\" }"
                ));
    }

    @Test
    public void shouldGenerateDiscriminatorFromAllOfWhenUsingLegacyDiscriminatorBehaviour_issue12692() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(CodegenConstants.LEGACY_DISCRIMINATOR_BEHAVIOR, "true");
        Map<String, File> output = generateFromContract("src/test/resources/bugs/issue_12692.yml", SPRING_BOOT, additionalProperties);

        String jsonTypeInfo = "@JsonTypeInfo(use = JsonTypeInfo.Id.NAME, include = JsonTypeInfo.As.PROPERTY, property = \"type\", visible = true)";
        String jsonSubType = "@JsonSubTypes({\n" +
                "  @JsonSubTypes.Type(value = Cat.class, name = \"cat\")" +
                "})";
        assertFileContains(output.get("Pet.java").toPath(), jsonTypeInfo, jsonSubType);
    }

    @Test
    public void shouldGenerateBeanValidationOnHeaderParams() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/bugs/issue_7125.json", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(SpringCodegen.USE_TAGS, "true");
        codegen.additionalProperties().put(BeanValidationFeatures.USE_BEANVALIDATION, "true");

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");
        generator.setGenerateMetadata(false);

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("SomeMethodApi.java"))
                .assertMethod("methodWithValidation")
                .assertParameter("headerOne")
                .assertParameterAnnotations()
                .containsWithName("RequestHeader")
                .containsWithName("NotNull")
                .containsWithNameAndAttributes("Size", ImmutableMap.of(
                        "min", "1",
                        "max", "10"
                ))
                .containsWithNameAndAttributes("Pattern", ImmutableMap.of("regexp", "\"\\\\d+\""))
                .toParameter()
                .toMethod()
                .assertParameter("headerTwo")
                .assertParameterAnnotations()
                .containsWithName("RequestHeader")
                .containsWithName("NotNull")
                .containsWithNameAndAttributes("Min", ImmutableMap.of("value", "500"))
                .containsWithNameAndAttributes("Max", ImmutableMap.of("value", "10000"));
    }

    @Test
    public void requiredFieldShouldNotIncludeNotNullAnnotationWhenBeanValidationFalse_issue13365() throws IOException {

        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, "false");
        codegen.additionalProperties().put(SpringCodegen.PERFORM_BEANVALIDATION, "false");
        codegen.additionalProperties().put(SpringCodegen.OPENAPI_NULLABLE, "false");
        codegen.additionalProperties().put(SpringCodegen.UNHANDLED_EXCEPTION_HANDLING, "false");
        codegen.additionalProperties().put(CodegenConstants.SORT_MODEL_PROPERTIES_BY_REQUIRED_FLAG, "false");
        codegen.additionalProperties().put(CodegenConstants.SORT_PARAMS_BY_REQUIRED_FLAG, "false");
        codegen.additionalProperties().put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
        codegen.additionalProperties().put(SpringCodegen.USE_TAGS, "true");
        codegen.additionalProperties().put("useSpringBoot3", false);

        Map<String, File> files = generateFiles(codegen, "src/test/resources/bugs/issue_13365.yml");

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("Person.java"));
        javaFileAssert.assertMethod("getName").assertMethodAnnotations()
                .doesNotContainWithName("NotNull");
        javaFileAssert.hasNoImports("javax.validation.constraints.NotNull");
    }

    @Test
    public void requiredFieldShouldNotIncludeNotNullAnnotationJakartaWhenBeanValidationFalse_issue13365_issue13885() throws IOException {

        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, "false");
        codegen.additionalProperties().put(SpringCodegen.PERFORM_BEANVALIDATION, "false");
        codegen.additionalProperties().put(SpringCodegen.USE_SPRING_BOOT3, "true");
        codegen.additionalProperties().put(SpringCodegen.OPENAPI_NULLABLE, "false");
        codegen.additionalProperties().put(SpringCodegen.UNHANDLED_EXCEPTION_HANDLING, "false");
        codegen.additionalProperties().put(CodegenConstants.SORT_MODEL_PROPERTIES_BY_REQUIRED_FLAG, "false");
        codegen.additionalProperties().put(CodegenConstants.SORT_PARAMS_BY_REQUIRED_FLAG, "false");
        codegen.additionalProperties().put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
        codegen.additionalProperties().put(SpringCodegen.USE_TAGS, "true");

        Map<String, File> files = generateFiles(codegen, "src/test/resources/bugs/issue_13365.yml");

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("Person.java"));
        javaFileAssert.assertMethod("getName").assertMethodAnnotations()
                .doesNotContainWithName("NotNull");
        javaFileAssert.hasNoImports("jakarta.validation.constraints.NotNull");
    }

    @Test
    public void requiredFieldShouldNotIncludeNotNullAnnotationWhenBeanValidationFalse_issue23751() throws IOException {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, "false");
        codegen.additionalProperties().put(SpringCodegen.USE_SPRING_BOOT3, "true");
        codegen.additionalProperties().put(DOCUMENTATION_PROVIDER, "none");

        Map<String, File> files = generateFiles(codegen, "src/test/resources/bugs/issue_13365.yml");

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("Person.java"));
        javaFileAssert.assertMethod("getName").assertMethodAnnotations()
                .doesNotContainWithName("NotNull");
        javaFileAssert.hasNoImports("jakarta.validation.constraints.NotNull");
    }

    @Test
    public void requiredFieldShouldNotIncludeNotNullAnnotationWhenBeanValidationFalseSpringHttpInterface_issue23751() throws IOException {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_HTTP_INTERFACE);
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, "false");
        codegen.additionalProperties().put(SpringCodegen.USE_SPRING_BOOT3, "true");

        Map<String, File> files = generateFiles(codegen, "src/test/resources/bugs/issue_13365.yml");

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("Person.java"));
        javaFileAssert.assertMethod("getName").assertMethodAnnotations()
                .doesNotContainWithName("NotNull");
        javaFileAssert.hasNoImports("jakarta.validation.constraints.NotNull");
    }

    @Test
    public void requiredFieldShouldNotIncludeNotNullAnnotationWhenBeanValidationFalseJavaCamel_issue23751() throws IOException {
        JavaCamelServerCodegen codegen = new JavaCamelServerCodegen();
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, "false");
        codegen.additionalProperties().put(SpringCodegen.USE_SPRING_BOOT3, "true");

        Map<String, File> files = generateFiles(codegen, "src/test/resources/bugs/issue_13365.yml");

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("Person.java"));
        javaFileAssert.assertMethod("getName").assertMethodAnnotations()
                .doesNotContainWithName("NotNull");
        javaFileAssert.hasNoImports("jakarta.validation.constraints.NotNull");
    }

    @Test
    public void nonRequiredFieldShouldNotIncludeNotNullAnnotation_issue13365() throws IOException {

        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, "true");
        codegen.additionalProperties().put(SpringCodegen.PERFORM_BEANVALIDATION, "true");
        codegen.additionalProperties().put(SpringCodegen.OPENAPI_NULLABLE, "false");
        codegen.additionalProperties().put(SpringCodegen.UNHANDLED_EXCEPTION_HANDLING, "false");
        codegen.additionalProperties().put(CodegenConstants.SORT_MODEL_PROPERTIES_BY_REQUIRED_FLAG, "false");
        codegen.additionalProperties().put(CodegenConstants.SORT_PARAMS_BY_REQUIRED_FLAG, "false");
        codegen.additionalProperties().put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
        codegen.additionalProperties().put(SpringCodegen.USE_TAGS, "true");

        Map<String, File> files = generateFiles(codegen, "src/test/resources/bugs/issue_13365.yml");

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("Alien.java"));
        javaFileAssert.assertMethod("getName")
                .assertMethodAnnotations().anyMatch(annotation -> !annotation.getNameAsString().equals("NotNull"));
        javaFileAssert.hasNoImports("javax.validation.constraints.NotNull");
    }

    @Test
    public void requiredFieldShouldIncludeNotNullAnnotationWithBeanValidationTrue_issue14252() throws IOException {

        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.additionalProperties().put(CodegenConstants.SERIALIZE_BIG_DECIMAL_AS_STRING, "true");

        Map<String, File> files = generateFiles(codegen, "src/test/resources/bugs/issue_14252.yaml");

        JavaFileAssert.assertThat(files.get("MyResponse.java"))
                .hasImports("com.fasterxml.jackson.annotation.JsonFormat")
                .assertMethod("getMyPropTypeNumber")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("JsonFormat", ImmutableMap.of(
                        "shape", "JsonFormat.Shape.STRING"
                ));
    }

    @Test
    public void requiredFieldShouldIncludeNotNullAnnotationWithBeanValidationTrue_issue13365() throws IOException {

        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, "true");
        codegen.additionalProperties().put(SpringCodegen.PERFORM_BEANVALIDATION, "false");
        codegen.additionalProperties().put(SpringCodegen.OPENAPI_NULLABLE, "false");
        codegen.additionalProperties().put(SpringCodegen.UNHANDLED_EXCEPTION_HANDLING, "false");
        codegen.additionalProperties().put(CodegenConstants.SORT_MODEL_PROPERTIES_BY_REQUIRED_FLAG, "false");
        codegen.additionalProperties().put(CodegenConstants.SORT_PARAMS_BY_REQUIRED_FLAG, "false");
        codegen.additionalProperties().put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
        codegen.additionalProperties().put(SpringCodegen.USE_TAGS, "true");
        codegen.additionalProperties().put("useSpringBoot3", false);

        Map<String, File> files = generateFiles(codegen, "src/test/resources/bugs/issue_13365.yml");

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("Person.java"));
        javaFileAssert.assertMethod("getName").assertMethodAnnotations()
                .containsWithName("NotNull").containsWithName("Size").containsWithName("javax.validation.constraints.Email");
        javaFileAssert
                .hasNoImports("javax.validation.constraints.NotNull")
                .hasImports("javax.validation.constraints");
    }

    @Test
    public void shouldUseEqualsNullableForArrayWhenSetInConfig_issue13385() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/bugs/issue_13385.yml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, "true");
        codegen.additionalProperties().put(SpringCodegen.PERFORM_BEANVALIDATION, "true");
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.model");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.controller");

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("TestObject.java"))
                .assertMethod("equals")
                .bodyContainsLines("return equalsNullable(this.picture, testObject.picture);");

    }

    @Test
    public void shouldNotUseEqualsNullableForArrayWhenNotSetInConfig_issue13385() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/bugs/issue_13385_2.yml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, "true");
        codegen.additionalProperties().put(SpringCodegen.PERFORM_BEANVALIDATION, "true");
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.model");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.controller");

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("TestObject.java"))
                .assertMethod("equals")
                .bodyContainsLines("return Arrays.equals(this.picture, testObject.picture);");
    }

    @Test
    public void useBeanValidationGenerateAnnotationsForRequestBody_issue13932() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/bugs/issue_13932.yml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, "true");
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.model");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.controller");

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("AddApi.java"))
                .assertMethod("addPost")
                .assertParameter("body")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Min", ImmutableMap.of("value", "2"));
    }

    @DataProvider
    public Object[][] collectionResponseValidationOptions() {
        return new Object[][] {
                {true, false, true, false}, {false, false, true, false},
                {true, false, false, false}, {false, false, false, false},
                {true, true, true, false}, {false, true, true, false},
                {true, true, false, false}, {false, true, false, false},
                {true, false, true, true}, {false, false, true, true},
                {true, false, false, true}, {false, false, false, true},
                {true, true, true, true}, {false, true, true, true},
                {true, true, false, true}, {false, true, false, true}
        };
    }

    @Test(dataProvider = "collectionResponseValidationOptions")
    public void validatesNonVoidReturnsAndObjectCollectionElements(boolean validation, boolean reactive,
                                                                  boolean responseEntity, boolean mappedModel) throws IOException {
        OpenAPI openAPI = new OpenAPIParser().readLocation(
                "src/test/resources/3_0/spring/collection-response-validation.yaml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(Files.createTempDirectory("collection-response-validation").toString());
        codegen.additionalProperties().put(USE_TAGS, true);
        codegen.additionalProperties().put(INTERFACE_ONLY, true);
        codegen.additionalProperties().put(USE_BEANVALIDATION, validation);
        codegen.additionalProperties().put(REACTIVE, reactive);
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, responseEntity);
        if (mappedModel) {
            codegen.schemaMapping().put("Pet", "com.example.ExternalPet");
        }

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        Map<String, File> files = generator.opts(new ClientOptInput().openAPI(openAPI).config(codegen))
                .generate().stream().collect(Collectors.toMap(File::getName, Function.identity()));
        String api = Files.readString(files.get("CollectionApi.java").toPath());
        String model = mappedModel ? "com.example.ExternalPet" : "Pet";
        String validatedElement = validation ? (mappedModel ? "com.example.@Valid ExternalPet" : "@Valid Pet") : model;
        String element = responseEntity ? model : validatedElement;
        String list = reactive ? "Flux<" + model + ">" : "List<" + element + ">";
        String set = reactive ? "Flux<" + model + ">" : "Set<" + element + ">";
        String map = "Map<String, " + (reactive ? model : element) + ">";
        String strings = "List<String>";
        String integers = reactive ? "Flux<Integer>" : "List<Integer>";
        String stringMap = "Map<String, String>";
        String pet = model;
        String name = "String";
        String noContent = responseEntity ? "ResponseEntity<Void>" : (reactive ? "Void" : "void");
        if (responseEntity) {
            list = "ResponseEntity<" + list + ">";
            set = "ResponseEntity<" + set + ">";
            map = "ResponseEntity<" + map + ">";
            strings = "ResponseEntity<" + strings + ">";
            integers = "ResponseEntity<" + integers + ">";
            stringMap = "ResponseEntity<" + stringMap + ">";
            pet = "ResponseEntity<" + pet + ">";
            name = "ResponseEntity<" + name + ">";
        }
        if (reactive) {
            if (responseEntity) {
                list = "Mono<" + list + ">";
                set = "Mono<" + set + ">";
                integers = "Mono<" + integers + ">";
            }
            map = "Mono<" + map + ">";
            strings = "Mono<" + strings + ">";
            stringMap = "Mono<" + stringMap + ">";
            pet = "Mono<" + pet + ">";
            name = "Mono<" + name + ">";
            noContent = "Mono<" + noContent + ">";
        }
        String scalarPrefix = validation && !responseEntity && !reactive ? "default @Valid " : "default ";
        assertThat(api).contains("default " + list + " getPets(", "default " + set + " getUniquePets(",
                "default " + map + " getPetsByName(", "default " + strings + " getNames(",
                "default " + integers + " getNumbers(", "default " + stringMap + " getNamesById(",
                scalarPrefix + pet + " getPet(", scalarPrefix + name + " getName(",
                "default " + noContent + " getNothing(")
                .doesNotContain("ResponseEntity<@Valid", "Mono<@Valid", "List<@Valid String", "Flux<@Valid",
                        "Flux<com.example.@Valid",
                        "ResponseEntity<com.example.@Valid", "Mono<com.example.@Valid",
                        "@Valid " + noContent + " getNothing(");
        if (validation) {
            assertThat(api).contains("@Validated");
        } else {
            assertThat(api).doesNotContain("@Valid");
        }
    }

    @Test
    public void useBeanValidationGenerateAnnotationsForFormsRequestBody() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/spring/form-requestbody-params-with-constraints.yaml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, "true");
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.model");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.controller");

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("AddApi.java"))
                .assertMethod("addPost")
                .assertParameter("name")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Pattern", ImmutableMap.of("regexp", "\"^[[:print:]]+$\""))
                .toParameter()
                .toMethod()
                .assertParameter("quantity")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Min", ImmutableMap.of("value", "1"));
    }

    @Test
    public void shouldHandleSeparatelyInterfaceAndModelAdditionalAnnotations() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/bugs/issue_13917.yaml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, "true");
        codegen.additionalProperties().put(SpringCodegen.PERFORM_BEANVALIDATION, "true");
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.model");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.controller");
        codegen.additionalProperties().put(AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@marker.Class1;@marker.Class2;@marker.Common");
        codegen.additionalProperties().put(AbstractJavaCodegen.ADDITIONAL_ONE_OF_TYPE_ANNOTATIONS, "@marker.Interface1;@marker.Common");

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("PatchRequestInner.java"))
                .isInterface()
                .assertTypeAnnotations()
                .containsWithName("marker.Interface1")
                .containsWithName("marker.Common");

        JavaFileAssert.assertThat(files.get("JSONPatchRequestRemove.java"))
                .isNormalClass()
                .assertTypeAnnotations()
                .containsWithName("marker.Class1")
                .containsWithName("marker.Class2")
                .containsWithName("marker.Common");
    }

    @Test
    public void contractWithUriEnumContainsEnumConverterWithUriImport() throws IOException {
        Map<String, File> output = generateFromContract("src/test/resources/3_0/enum_uri.yaml", SPRING_BOOT);

        JavaFileAssert.assertThat(output.get("EnumConverterConfiguration.java"))
                .hasImports("java.net.URI")
                .fileContains("Converter<URI, ExampleUriEnum>")
                .assertMethod("exampleUriEnumConverter");
    }

    @Test
    public void contractWithUuidEnumContainsEnumConverterWithUuidImport() throws IOException {
        Map<String, File> output = generateFromContract("src/test/resources/3_0/enum_uuid.yaml", SPRING_BOOT);

        JavaFileAssert.assertThat(output.get("EnumConverterConfiguration.java"))
                .hasImports("java.util.UUID")
                .fileContains("Converter<UUID, ExampleUuidEnum>")
                .assertMethod("exampleUuidEnumConverter");
    }

    @Test
    public void contractWithNumberEnumContainsEnumConverterWithBigDecimalImport() throws IOException {
        Map<String, File> output = generateFromContract("src/test/resources/3_0/enum_number.yaml", SPRING_BOOT);

        JavaFileAssert.assertThat(output.get("EnumConverterConfiguration.java"))
                .hasImports("java.math.BigDecimal")
                .fileContains("Converter<BigDecimal, ExampleNumberEnum>")
                .assertMethod("exampleNumberEnumConverter");
    }

    @Test
    public void contractWithoutEnumDoesNotContainEnumConverter() throws IOException {
        Map<String, File> output = generateFromContract("src/test/resources/3_0/generic.yaml", SPRING_BOOT);

        assertThat(output).doesNotContainKey("EnumConverterConfiguration.java");
    }

    @Test
    public void contractWithEnumContainsEnumConverter() throws IOException {
        Map<String, File> output = generateFromContract("src/test/resources/3_0/enum.yaml", SPRING_BOOT);

        JavaFileAssert.assertThat(output.get("EnumConverterConfiguration.java"))
                .assertMethod("typeConverter");
    }

    @Test
    public void contractWithDeprecatedEnumGeneratesDeprecatedAnnotation() throws IOException {
        Map<String, File> output = generateFromContract(
                "src/test/resources/3_0/java/petstore-with-fake-endpoints-models-for-testing-okhttp-gson.yaml", SPRING_BOOT);

        JavaFileAssert.assertThat(output.get("OuterEnumInteger.java"))
                .fileContains("@Deprecated", "public enum OuterEnumInteger");

        JavaFileAssert.assertThat(output.get("OuterEnum.java"))
                .fileDoesNotContain("@Deprecated");
    }

    @Test
    public void contractWithDeprecatedPropertiesAnnotatesFluentSettersAndCollectionHelpers() throws IOException {
        Map<String, File> output = generateFromContract(
                "src/test/resources/3_0/spring/issue_24704.yaml",
                SPRING_BOOT,
                Map.of(GENERATE_BUILDERS, true)
        );

        JavaFileAssert.assertThat(output.get("Example.java"))
                .fileContains(
                        "  /**\n   * @deprecated deprecated\n   */\n  @Deprecated\n  public Example deprecatedProperty(",
                        "  /**\n   * @deprecated deprecated\n   */\n  @Deprecated\n  public Example deprecatedValues(",
                        "  /**\n   * @deprecated deprecated\n   */\n  @Deprecated\n  public Example addDeprecatedValuesItem(",
                        "  /**\n   * @deprecated deprecated\n   */\n  @Deprecated\n  public Example deprecatedMap(",
                        "  /**\n   * @deprecated deprecated\n   */\n  @Deprecated\n  public Example putDeprecatedMapItem("
                )
                .assertMethod("deprecatedProperty", "String")
                .hasAnnotation("Deprecated")
                .toFileAssert()
                .assertMethod("deprecatedValues")
                .hasAnnotation("Deprecated")
                .toFileAssert()
                .assertMethod("deprecatedMap")
                .hasAnnotation("Deprecated")
                .toFileAssert()
                .assertMethod("addDeprecatedValuesItem", "String")
                .hasAnnotation("Deprecated")
                .toFileAssert()
                .assertMethod("putDeprecatedMapItem", "String", "String")
                .hasAnnotation("Deprecated")
                .toFileAssert()
                .assertMethod("currentProperty", "String")
                .doesNotHaveAnnotation("Deprecated")
                .toFileAssert()
                .assertInnerClass("Builder")
                .assertMethod("deprecatedProperty", "String")
                .hasAnnotation("Deprecated")
                .toInnerClassAssert()
                .assertMethod("currentProperty", "String")
                .doesNotHaveAnnotation("Deprecated");
    }

    @Test
    public void contractWithResolvedInnerEnumContainsEnumConverter() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("spring")
                .setInputSpec("src/test/resources/3_0/inner_enum.yaml")
                .addInlineSchemaOption("RESOLVE_INLINE_ENUMS", "true")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);

        Map<String, File> files = generator.opts(clientOptInput).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("EnumConverterConfiguration.java"))
                .assertMethod("ponyTypeConverter");
    }

    @Test
    public void contractWithUuidEnumShouldGenerateValidEnum() throws IOException {
        Map<String, File> output = generateFromContract("src/test/resources/3_0/enum_uuid.yaml", SPRING_BOOT);

        JavaFileAssert.assertThat(output.get("ExampleUuidEnum.java"))
                .fileContains("UUID.fromString(\"d6a8f2b0-1c34-4e56-a789-0abcdef12345\")")
                .fileContains("UUID.fromString(\"e7b9c3d1-2d45-5f67-b890-1bcdef023456\")")
                .fileContains("private final UUID value");
    }

    @Test
    public void shouldUseTheSameTagNameForTheInterfaceAndTheMethod_issue11570() throws IOException {
        final Map<String, File> output = generateFromContract(
                "src/test/resources/bugs/issue_11570.yml", SPRING_BOOT, Map.of(INTERFACE_ONLY, "true")
        );

        final String expectedTagName = "\"personTagWithExclamation!\"";
        final String expectedTagDescription = "\"the personTagWithExclamation! API\"";

        final String interfaceTag = "@Tag(name = " + expectedTagName + ", description = " + expectedTagDescription + ")";
        final String methodTag = "tags = { " + expectedTagName + " }";
        assertFileContains(output.get("PersonApi.java").toPath(), interfaceTag, methodTag);
    }

    @Test
    public void shouldGenerateConstructorWithOnlyRequiredParameters() throws IOException {
        final Map<String, File> output = generateFromContract(
                "src/test/resources/3_0/spring/issue_9789.yml",
                SPRING_BOOT,
                Map.of(GENERATE_CONSTRUCTOR_WITH_ALL_ARGS, "false")
        );

        JavaFileAssert.assertThat(output.get("ObjectWithNoRequiredParameter.java")).hasNoConstructor("String");

        JavaFileAssert.assertThat(output.get("ObjectWithRequiredParameter.java")).assertConstructor();
        JavaFileAssert.assertThat(output.get("ObjectWithRequiredParameter.java")).assertConstructor("String", "String")
                .hasParameter("param2").toConstructor()
                .hasParameter("param3");

        JavaFileAssert.assertThat(output.get("ObjectWithInheritedRequiredParameter.java")).assertConstructor();
        JavaFileAssert.assertThat(output.get("ObjectWithInheritedRequiredParameter.java")).assertConstructor("Integer", "String", "String")
                .hasParameter("param2").toConstructor()
                .hasParameter("param3").toConstructor()
                .hasParameter("param6").toConstructor()
                .bodyContainsLines("super(param2, param3)", "this.param6 = param6");
    }

    private Map<String, File> generateFromContract(String url, String library) throws IOException {
        return generateFromContract(url, library, new HashMap<>());
    }

    private Map<String, File> generateFromContract(String url, String library, Map<String, Object> additionalProperties) throws IOException {
        return generateFromContract(url, library, additionalProperties, codegen -> {
        });
    }

    /**
     * Generate the contract with additional configuration.
     * <p>
     * use CodegenConfigurator instead of CodegenConfig for easier configuration like in JavaClientCodeGenTest
     */
    private Map<String, File> generateFromContract(String url, String library, Map<String, Object> additionalProperties,
                                                   Consumer<CodegenConfigurator> consumer) throws IOException {

        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("spring")
                .setAdditionalProperties(additionalProperties)
                .setValidateSpec(false)
                .setInputSpec(url)
                .setOutputDir(output.getAbsolutePath());
        if (null != library) {
            configurator.setLibrary(library);
        }
        consumer.accept(configurator);

        ClientOptInput input = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);

        return generator.opts(input).generate().stream()
                .collect(Collectors.toMap(this::getUniqueName, Function.identity()));
    }

    private String getUniqueName(File file) {
        String name = file.getName();
        if ("package-info.java".equals(name)) {
            return file.getParentFile().getName() + "/" + name;
        }
        return name;
    }

    @Test
    public void testMappingSubtypesIssue13150() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');
        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/bugs/issue_13150.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");
        codegen.setUseOneOfInterfaces(true);
        codegen.setHateoas(true);
        codegen.setUseOneOfInterfaces(true);
        codegen.setLegacyDiscriminatorBehavior(false);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.LEGACY_DISCRIMINATOR_BEHAVIOR, "false");

        generator.opts(input).generate();

        String jsonSubType = "@JsonSubTypes({\n" +
                "  @JsonSubTypes.Type(value = Foo.class, name = \"foo\")\n" +
                "})";
        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/model/Parent.java"), jsonSubType);
    }

    @Test
    public void shouldGenerateJsonPropertyAnnotationLocatedInGetters_issue5705() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/spring/petstore-with-fake-endpoints-models-for-testing.yaml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setWithXml(true);
        codegen.setOutputDir(output.getAbsolutePath());

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("ResponseObjectWithDifferentFieldNames.java"))
                .assertProperty("normalPropertyName")
                .assertPropertyAnnotations()
                .doesNotContainWithName("JsonProperty")
                .doesNotContainWithName("JacksonXmlProperty")
                .toProperty().toType()
                .assertProperty("UPPER_CASE_PROPERTY_SNAKE")
                .assertPropertyAnnotations()
                .doesNotContainWithName("JsonProperty")
                .doesNotContainWithName("JacksonXmlProperty")
                .toProperty().toType()
                .assertProperty("lowerCasePropertyDashes")
                .assertPropertyAnnotations()
                .doesNotContainWithName("JsonProperty")
                .doesNotContainWithName("JacksonXmlProperty")
                .toProperty().toType()
                .assertProperty("propertyNameWithSpaces")
                .assertPropertyAnnotations()
                .doesNotContainWithName("JsonProperty")
                .doesNotContainWithName("JacksonXmlProperty")
                .toProperty().toType()
                .assertMethod("getNormalPropertyName")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("JsonProperty", ImmutableMap.of("value", "\"normalPropertyName\""))
                .containsWithNameAndAttributes("JacksonXmlProperty", ImmutableMap.of("localName", "\"normalPropertyName\""))
                .toMethod().toFileAssert()
                .assertMethod("getUPPERCASEPROPERTYSNAKE")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("JsonProperty", ImmutableMap.of("value", "\"UPPER_CASE_PROPERTY_SNAKE\""))
                .containsWithNameAndAttributes("JacksonXmlProperty", ImmutableMap.of("localName", "\"UPPER_CASE_PROPERTY_SNAKE\""))
                .toMethod().toFileAssert()
                .assertMethod("getLowerCasePropertyDashes")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("JsonProperty", ImmutableMap.of("value", "\"lower-case-property-dashes\""))
                .containsWithNameAndAttributes("JacksonXmlProperty", ImmutableMap.of("localName", "\"lower-case-property-dashes\""))
                .toMethod().toFileAssert()
                .assertMethod("getPropertyNameWithSpaces")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("JsonProperty", ImmutableMap.of("value", "\"property name with spaces\""))
                .containsWithNameAndAttributes("JacksonXmlProperty", ImmutableMap.of("localName", "\"property name with spaces\""));
    }

    @Test
    public void testReturnTypeVoidWithResponseEntity_issue12341() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/2_0/issue12341.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8-localdatetime");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "true");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("TestApi.java"));
        javaFileAssert
                .assertMethod("_postToTest", "ObjTest")
                .hasReturnType("ResponseEntity<ObjTest>")
                .bodyContainsLines("return postToTest(objToTest);");
        javaFileAssert
                .assertMethod("postToTest", "ObjTest")
                .hasReturnType("ResponseEntity<ObjTest>")
                .bodyContainsLines("return new ResponseEntity<>(HttpStatus.NOT_IMPLEMENTED);");
        javaFileAssert
                .assertMethod("_putToTest", "ObjTest")
                .hasReturnType("ResponseEntity<Void>")
                .bodyContainsLines("return putToTest(objToTest);");
        javaFileAssert
                .assertMethod("putToTest", "ObjTest")
                .hasReturnType("ResponseEntity<Void>")
                .bodyContainsLines("return new ResponseEntity<>(HttpStatus.NOT_IMPLEMENTED);");
    }

    @Test
    public void testReturnTypeVoidWithoutResponseEntityWithDelegate_issue12341() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/2_0/issue12341.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8-localdatetime");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "false");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("TestApi.java"));
        javaFileAssert
                .assertMethod("_postToTest", "ObjTest")
                .hasReturnType("ObjTest")
                .bodyContainsLines("return postToTest(objToTest);");
        javaFileAssert
                .assertMethod("postToTest", "ObjTest")
                .hasReturnType("ObjTest")
                .bodyContainsLines("throw new IllegalArgumentException(\"Not implemented\");");
        javaFileAssert
                .assertMethod("_putToTest", "ObjTest")
                .hasReturnType("void")
                .bodyContainsLines("putToTest(objToTest);")
                .bodyNotContainsLines("return putToTest(objToTest);");
        javaFileAssert
                .assertMethod("putToTest", "ObjTest")
                .hasReturnType("void")
                .bodyContainsLines("throw new IllegalArgumentException(\"Not implemented\");");
    }

    @Test
    public void testReturnTypeVoidWithoutResponseEntityWithoutDelegateWithAsync_issue12341() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/2_0/issue12341.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8-localdatetime");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "false");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "false");
        codegen.additionalProperties().put(ASYNC, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("TestApi.java"));
        javaFileAssert
                .assertMethod("postToTest", "ObjTest")
                .hasReturnType("CompletableFuture<ObjTest>")
                .bodyContainsLines("return CompletableFuture.supplyAsync(()-> {")
                .bodyContainsLines("throw new IllegalArgumentException(\"Not implemented\");");
        javaFileAssert
                .assertMethod("putToTest", "ObjTest")
                .hasReturnType("CompletableFuture<Void>")
                .bodyContainsLines("throw new IllegalArgumentException(\"Not implemented\");");
    }

    @Test
    public void testReturnTypeVoidWithoutResponseEntityWithoutDelegateWithoutAsync_issue12341() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/2_0/issue12341.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8-localdatetime");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "false");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "false");
        codegen.additionalProperties().put(ASYNC, "false");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("TestApi.java"));
        javaFileAssert
                .assertMethod("postToTest", "ObjTest")
                .hasReturnType("ObjTest")
                .bodyContainsLines("throw new IllegalArgumentException(\"Not implemented\");");
        javaFileAssert
                .assertMethod("putToTest", "ObjTest")
                .hasReturnType("void")
                .bodyContainsLines("throw new IllegalArgumentException(\"Not implemented\");");
    }

    @Test
    public void testHasRestControllerDoesNotHaveController_issue15264() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/2_0/issue15264.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8-localdatetime");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "false");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(REQUEST_MAPPING_OPTION, "api_interface");
        codegen.additionalProperties().put(SPRING_CONTROLLER, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("TestApi.java"));
        javaFileAssert
                .isInterface()
                .hasImports("org.springframework.web.bind.annotation.RestController")
                .hasNoImports("org.springframework.stereotype.Controller")
                .assertTypeAnnotations()
                .containsWithName("RestController")
                .doesNotContainWithName("Controller");
    }

    @Test
    public void testDoesNotHasRestControllerHaveController_issue15264() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/2_0/issue15264.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8-localdatetime");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "true");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(REQUEST_MAPPING_OPTION, "api_interface");
        codegen.additionalProperties().put(SPRING_CONTROLLER, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("TestApi.java"));
        javaFileAssert
                .isInterface()
                .hasImports("org.springframework.stereotype.Controller")
                .hasNoImports("org.springframework.web.bind.annotation.RestController")
                .assertTypeAnnotations()
                .containsWithName("Controller")
                .doesNotContainWithName("RestController");
    }

    @Test
    public void testXPatternMessage_issue5857() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/2_0/issue5857.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8-localdatetime");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "false");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("ObjTest.java"));
        javaFileAssert
                .assertMethod("getField2")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("Pattern", ImmutableMap.of(
                        "regexp", "\"\\\\w\"",
                        "message", "\"Only letters, numbers and underscore\""
                ));
        javaFileAssert
                .assertMethod("getField3")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("Pattern", ImmutableMap.of(
                        "regexp", "\"\\\\w\""
                ));
    }

    @Test
    public void testXPatternMessage_issue18959() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/issue_18959.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8-localdatetime");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "false");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(USE_BEANVALIDATION, "true");
        codegen.additionalProperties().put(PERFORM_BEANVALIDATION, "true");
        codegen.additionalProperties().put(REQUEST_MAPPING_OPTION, "api_interface");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("TestApi.java"));
        javaFileAssert
                .assertMethod("_postToTest")
                .assertParameter("groupObj")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Pattern", ImmutableMap.of(
                        "regexp", "\"[a-zA-Z]\"",
                        "message", "\"Only letters\""
                ))
                .toParameter()
                .toMethod()
                .assertParameter("token")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Pattern", ImmutableMap.of(
                        "regexp", "\"[0-9a-fA-F]\"",
                        "message", "\"Only numbers and letters a-f\""
                ))
                .toParameter()
                .toMethod()
                .assertParameter("clientId")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Pattern", ImmutableMap.of(
                        "regexp", "\"\\\\d\"",
                        "message", "\"Only numbers\""
                ));
    }

    @Test
    public void testEnumCaseInsensitive_issue8084() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/2_0/issue8084.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8-localdatetime");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "false");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(USE_ENUM_CASE_INSENSITIVE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("EnumTest.java"));
        javaFileAssert
                .assertMethod("fromValue")
                .bodyContainsLines("if (b.value.equalsIgnoreCase(value)) {");
    }

    @Test
    public void testEnumCaseSensitive_issue8084() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/2_0/issue8084.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8-localdatetime");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "false");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(USE_ENUM_CASE_INSENSITIVE, "false");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("EnumTest.java"));
        javaFileAssert
                .assertMethod("fromValue")
                .bodyContainsLines("if (b.value.equals(value)) {");
    }

    @Test
    public void testHasOperationParameterExtraAnnotation_issue18224() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/issue_18224.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8-localdatetime");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "false");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(REQUEST_MAPPING_OPTION, "api_interface");
        codegen.additionalProperties().put(SPRING_CONTROLLER, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("TestApi.java"));
        javaFileAssert
                .assertMethod("_postToTest")
                .assertParameter("groupObj")
                .assertParameterAnnotations()
                .containsWithName("com.test.MyAnnotationInPath")
                .toParameter()
                .toMethod()
                .assertParameter("token")
                .assertParameterAnnotations()
                .containsWithName("com.test.MyAnnotationInQuery")
                .toParameter()
                .toMethod()
                .assertParameter("clientId")
                .assertParameterAnnotations()
                .containsWithName("com.test.MyAnnotationInHeader");
    }

    @Test
    public void testModelHasParameterExtraAnnotations_issue19953() {
        Path output = TestUtils.newTempFolder();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/issue_18224.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.toString());

        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8-localdatetime");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "false");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(REQUEST_MAPPING_OPTION, "api_interface");
        codegen.additionalProperties().put(SPRING_CONTROLLER, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("ObjTest.java"));
        javaFileAssert.assertProperty("field3")
                .assertPropertyAnnotations()
                .containsWithName("com.test.MyAnnotation")
                .containsWithName("com.test.MyAnnotation2");
    }

    @Test
    public void testHasOperationExtraAnnotation_issue15822() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/2_0/issue15822.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8-localdatetime");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "false");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(REQUEST_MAPPING_OPTION, "api_interface");
        codegen.additionalProperties().put(SPRING_CONTROLLER, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("TestApi.java"));
        javaFileAssert
                .assertMethod("_postToTest")
                .assertMethodAnnotations()
                .containsWithName("javax.annotation.security.RolesAllowed");
    }

    @Test
    public void testHasOperationExtraAnnotation_issue12219() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/2_0/issue12219.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8-localdatetime");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "false");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(REQUEST_MAPPING_OPTION, "api_interface");
        codegen.additionalProperties().put(SPRING_CONTROLLER, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("TestApi.java"));
        javaFileAssert
                .assertMethod("_postToTest")
                .assertMethodAnnotations()
                .containsWithName("javax.annotation.security.RolesAllowed")
                .containsWithName("org.springframework.security.access.annotation.Secured")
                .containsWithName("org.springframework.security.access.prepost.PreAuthorize");
    }

    @Test
    public void testHasOperationExtraAnnotation_issue12219_array() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/2_0/issue12219_array.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8-localdatetime");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "false");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(REQUEST_MAPPING_OPTION, "api_interface");
        codegen.additionalProperties().put(SPRING_CONTROLLER, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("TestApi.java"));
        javaFileAssert
                .assertMethod("_postToTest")
                .assertMethodAnnotations()
                .containsWithName("javax.annotation.security.RolesAllowed")
                .containsWithName("org.springframework.security.access.annotation.Secured")
                .containsWithName("org.springframework.security.access.prepost.PreAuthorize");
    }

    @Test
    public void testGeneratePreAuthorizeFromOAuth2Scopes() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/spring/preauthorize-scopes.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(USE_SPRING_SECURITY_PRE_AUTHORIZE, true);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.SUPPORTING_FILES, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("ApiApi.java"))
                .assertMethod("getOverview")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("PreAuthorize", ImmutableMap.of("value",
                        "\"hasAuthority('SCOPE_client-data:read') or hasAuthority('SCOPE_utility-data:read')\""));
        JavaFileAssert.assertThat(files.get("ApiApi.java"))
                .assertMethod("getCombined")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("PreAuthorize", ImmutableMap.of("value",
                        "\"(hasAuthority('SCOPE_client-data:read') and hasAuthority('SCOPE_utility-data:read')) or hasAuthority('SCOPE_other-data:read')\""));
        JavaFileAssert.assertThat(files.get("ApiApi.java"))
                .assertMethod("getAuthenticated")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("PreAuthorize", ImmutableMap.of("value", "\"isAuthenticated()\""));
        JavaFileAssert.assertThat(files.get("ApiApi.java"))
                .assertMethod("getNormalized")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("PreAuthorize", ImmutableMap.of("value",
                        "\"hasAuthority('SCOPE_client-data:read')\""));
        assertThat(Files.readString(files.get("ApiApi.java").toPath()))
                .contains("import org.springframework.security.access.prepost.PreAuthorize;")
                .contains("@PreAuthorize(\"hasAuthority('SCOPE_client-data:read''quoted')\")");
        assertThat(Files.readString(files.get("OpenApiGeneratorApplication.java").toPath()))
                .contains("import org.springframework.security.config.annotation.method.configuration.EnableMethodSecurity;")
                .contains("@EnableMethodSecurity")
                .doesNotContain("SecurityFilterChain")
                .doesNotContain("HttpSecurity");
        assertThat(Files.readString(files.get("pom.xml").toPath()))
                .contains("<artifactId>spring-boot-starter-security</artifactId>")
                .doesNotContain("<artifactId>spring-security-config</artifactId>");
    }

    @Test
    public void testGeneratePreAuthorizeWithCustomAuthorityPrefix() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/spring/preauthorize-scopes.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(USE_SPRING_SECURITY_PRE_AUTHORIZE, true);
        codegen.additionalProperties().put(SPRING_SECURITY_AUTHORITY_PREFIX, "PERMISSION_");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("ApiApi.java"))
                .assertMethod("getOverview")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("PreAuthorize", ImmutableMap.of("value",
                        "\"hasAuthority('PERMISSION_client-data:read') or hasAuthority('PERMISSION_utility-data:read')\""));
    }

    @Test
    public void doCallFluentParentSettersFromChildModel() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/issue_16496.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.setOpenApiNullable(true);
        codegen.additionalProperties().put(CXFServerFeatures.LOAD_TEST_DATA_FROM_FILE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();

        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGenerateMetadata(false); // skip metadata generation
        generator.opts(input).generate();


        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/model/Animal.java"))
                // Fluent method assertions
                .assertMethod("alias")
                .hasReturnType("Animal")
                .bodyContainsLines("this.alias = JsonNullable.of(alias);", "return this;")
                .assertParameter("alias")
                .hasType("String")
                .toMethod()
                .toFileAssert()

                // Setter method assertions
                .assertMethod("setAlias")
                .hasReturnType("void")
                .assertParameter("alias")
                .hasType("JsonNullable<String>");

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/model/Zebra.java"))
                // Fluent method assertions
                .assertMethod("alias")
                .hasReturnType("Zebra")
                .bodyContainsLines("super.alias(alias);", "return this;")
                .assertParameter("alias")
                .hasType("String")
                .toMethod()
                .toFileAssert()

                // No overridden setter on child object
                .hasNoMethod("setAlias");
    }

    @Test
    public void testModelsWithNoneOptionalAndJsonNullable() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/issue_14765.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.setOpenApiNullable(true);
        codegen.setUseOptional(false);
        codegen.setUseSpringBoot3(true);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();

        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.opts(input).generate();


        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/model/Animal.java"))
                .hasImports("jakarta.validation.Valid")
                .hasImports("jakarta.validation.constraints")

                .assertProperty("name")
                .withType("String")
                .toType()
                .assertProperty("age")
                .withType("JsonNullable<Integer>")
                .toType()
                .assertProperty("alias")
                .withType("JsonNullable<String>")
                .toType()
                .assertProperty("color")
                .withType("String")
                .toType()
                .assertProperty("names")
                .withType("List<String>")
                .toType()
                .assertProperty("colors")
                .withType("JsonNullable<List<String>>")
                .toType()
                .assertProperty("stringPattern")
                .withType("String")
                .toType()
                .assertProperty("stringMaxMinLength")
                .withType("String")
                .toType()
                .assertProperty("stringMinLength")
                .withType("String")
                .toType()
                .assertProperty("stringMaxLength")
                .withType("String")
                .toType()
                .assertProperty("stringEmail")
                .withType("String")
                .toType()
                .assertProperty("intMinMax")
                .withType("Integer")
                .toType()
                .assertProperty("intMin")
                .withType("Integer")
                .toType()
                .assertProperty("intMax")
                .withType("Integer")
                .toType()
                .assertProperty("numberMinMax")
                .withType("BigDecimal")
                .toType()
                .assertProperty("numberMin")
                .withType("BigDecimal")
                .toType()
                .assertProperty("numberMax")
                .withType("BigDecimal")
                .toType()
                .assertProperty("stringDefault")
                .withType("String")
                .toType()
                .fileContains("stringDefault = \"ABC\"")
                .assertProperty("zebra")
                .withType("Zebra")
                .toType()

                .assertProperty("stringPatternNullable")
                .withType("JsonNullable<@Pattern(regexp = \"[a-z]\") String>")
                .toType()
                .assertProperty("stringMaxMinLengthNullable")
                .withType("JsonNullable<@Size(min = 1, max = 10) String>")
                .toType()
                .assertProperty("stringMinLengthNullable")
                .withType("JsonNullable<@Size(min = 1) String>")
                .toType()
                .assertProperty("stringMaxLengthNullable")
                .withType("JsonNullable<@Size(max = 1) String>")
                .toType()
                .assertProperty("intMinMaxNullable")
                .withType("JsonNullable<@Min(value = 1) @Max(value = 10) Integer>")
                .toType()
                .assertProperty("intMinNullable")
                .withType("JsonNullable<@Min(value = 1) Integer>")
                .toType()
                .assertProperty("intMaxNullable")
                .withType("JsonNullable<@Max(value = 10) Integer>")
                .toType()
                .assertProperty("numberMinMaxNullable")
                .withType("JsonNullable<@DecimalMin(value = \"1\") @DecimalMax(value = \"10\") BigDecimal>")
                .toType()
                .assertProperty("numberMinNullable")
                .withType("JsonNullable<@DecimalMin(value = \"1\") BigDecimal>")
                .toType()
                .assertProperty("numberMaxNullable")
                .withType("JsonNullable<@DecimalMax(value = \"10\") BigDecimal>")
                .toType()
                .assertProperty("stringDefaultNullable")
                .withType("JsonNullable<@Size(max = 1) String>")
                .toType()
                .fileContains("stringDefaultNullable = JsonNullable.<String>undefined();")

                .assertMethod("name")
                .hasReturnType("Animal")
                .bodyContainsLines("this.name = name;", "return this;")
                .assertParameter("name")
                .hasType("String")
                .toMethod()
                .toFileAssert()
                // Setter method assertions
                .assertMethod("setName")
                .hasReturnType("void")
                .assertParameter("name")
                .hasType("String")
                .toMethod()
                .toFileAssert()
                // Getter method assertions
                .assertMethod("getName")
                .hasReturnType("String")
                .doesNotHaveParameters()
                .toFileAssert()

                .assertMethod("colors")
                .hasReturnType("Animal")
                .bodyContainsLines("this.colors = JsonNullable.of(colors);", "return this;")
                .assertParameter("colors")
                .hasType("List<String>")
                .toMethod()
                .toFileAssert()
                // Setter method assertions
                .assertMethod("setColors")
                .hasReturnType("void")
                .assertParameter("colors")
                .hasType("JsonNullable<List<String>>")
                .toMethod()
                .toFileAssert()
                // Getter method assertions
                .assertMethod("getColors")
                .hasReturnType("JsonNullable<List<String>>")
                .doesNotHaveParameters()
                .toFileAssert()

                .assertMethod("names")
                .hasReturnType("Animal")
                .bodyContainsLines("this.names = names;", "return this;")
                .assertParameter("names")
                .hasType("List<String>")
                .toMethod()
                .toFileAssert()
                // Setter method assertions
                .assertMethod("setNames")
                .hasReturnType("void")
                .assertParameter("names")
                .hasType("List<String>")
                .toMethod()
                .toFileAssert()
                // Getter method assertions
                .assertMethod("getNames")
                .hasReturnType("List<String>")
                .doesNotHaveParameters()
                .toFileAssert();

        assertJsonNullableMethod(javaFileAssert, Integer.class, "age", "JsonNullable<Integer>");
        assertJsonNullableMethod(javaFileAssert, String.class, "alias", "JsonNullable<String>");
        assertMethod(javaFileAssert, String.class, "color");

        assertMethod(javaFileAssert, String.class, "stringPattern");
        assertMethod(javaFileAssert, String.class, "stringMaxMinLength");
        assertMethod(javaFileAssert, String.class, "stringMinLength");
        assertMethod(javaFileAssert, String.class, "stringMaxLength");
        assertMethod(javaFileAssert, String.class, "stringEmail");
        assertMethod(javaFileAssert, Integer.class, "intMinMax");
        assertMethod(javaFileAssert, Integer.class, "intMin");
        assertMethod(javaFileAssert, Integer.class, "intMax");
        assertMethod(javaFileAssert, BigDecimal.class, "numberMinMax");
        assertMethod(javaFileAssert, BigDecimal.class, "numberMin");
        assertMethod(javaFileAssert, BigDecimal.class, "numberMax");
        assertMethod(javaFileAssert, "Zebra", "zebra");

        assertJsonNullableMethod(javaFileAssert, String.class, "stringPatternNullable", "JsonNullable<@Pattern(regexp = \"[a-z]\") String>");
        assertJsonNullableMethod(javaFileAssert, String.class, "stringMaxMinLengthNullable", "JsonNullable<@Size(min = 1, max = 10) String>");
        assertJsonNullableMethod(javaFileAssert, String.class, "stringMinLengthNullable", "JsonNullable<@Size(min = 1) String>");
        assertJsonNullableMethod(javaFileAssert, String.class, "stringMaxLengthNullable", "JsonNullable<@Size(max = 1) String>");
        assertJsonNullableMethod(javaFileAssert, String.class, "stringEmailNullable", "JsonNullable<@jakarta.validation.constraints.Email String>");
        assertJsonNullableMethod(javaFileAssert, Integer.class, "intMinMaxNullable", "JsonNullable<@Min(value = 1) @Max(value = 10) Integer>");
        assertJsonNullableMethod(javaFileAssert, Integer.class, "intMinNullable", "JsonNullable<@Min(value = 1) Integer>");
        assertJsonNullableMethod(javaFileAssert, Integer.class, "intMaxNullable", "JsonNullable<@Max(value = 10) Integer>");
        assertJsonNullableMethod(javaFileAssert, BigDecimal.class, "numberMinMaxNullable", "JsonNullable<@DecimalMin(value = \"1\") @DecimalMax(value = \"10\") BigDecimal>");
        assertJsonNullableMethod(javaFileAssert, BigDecimal.class, "numberMinNullable", "JsonNullable<@DecimalMin(value = \"1\") BigDecimal>");
        assertJsonNullableMethod(javaFileAssert, BigDecimal.class, "numberMaxNullable", "JsonNullable<@DecimalMax(value = \"10\") BigDecimal>");

    }

    @Test
    public void testModelsWithOptionalAndJsonNullable() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/issue_14765.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.setOpenApiNullable(true);
        codegen.setUseOptional(true);
        codegen.setUseSpringBoot3(true);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.opts(input).generate();


        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/model/Animal.java"))
                .hasImports("jakarta.validation.Valid")
                .hasImports("jakarta.validation.constraints")

                .assertProperty("name")
                .withType("String")
                .toType()
                .assertProperty("age")
                .withType("JsonNullable<Integer>")
                .toType()
                .assertProperty("alias")
                .withType("JsonNullable<String>")
                .toType()
                .assertProperty("color")
                .withType("Optional<String>")
                .toType()
                .assertProperty("names")
                .withType("List<String>")
                .toType()
                .assertProperty("colors")
                .withType("JsonNullable<List<String>>")
                .toType()
                .assertProperty("stringPattern")
                .withType("Optional<@Pattern(regexp = \"[a-z]\") String>")
                .toType()
                .assertProperty("stringMaxMinLength")
                .withType("Optional<@Size(min = 1, max = 10) String>")
                .toType()
                .assertProperty("stringMinLength")
                .withType("Optional<@Size(min = 1) String>")
                .toType()
                .assertProperty("stringMaxLength")
                .withType("Optional<@Size(max = 1) String>")
                .toType()
                .assertProperty("stringEmail")
                .withType("Optional<@jakarta.validation.constraints.Email String>")
                .toType()
                .assertProperty("intMinMax")
                .withType("Optional<@Min(value = 1) @Max(value = 10) Integer>")
                .toType()
                .assertProperty("intMin")
                .withType("Optional<@Min(value = 1) Integer>")
                .toType()
                .assertProperty("intMax")
                .withType("Optional<@Max(value = 10) Integer>")
                .toType()
                .assertProperty("numberMinMax")
                .withType("Optional<@DecimalMin(value = \"1\") @DecimalMax(value = \"10\") BigDecimal>")
                .toType()
                .assertProperty("numberMin")
                .withType("Optional<@DecimalMin(value = \"1\") BigDecimal>")
                .toType()
                .assertProperty("numberMax")
                .withType("Optional<@DecimalMax(value = \"10\") BigDecimal>")
                .toType()
                .assertProperty("stringDefault")
                .withType("Optional<@Size(max = 1) String>")
                .toType()
                .fileContains("stringDefault = Optional.of(\"ABC\")")
                .assertProperty("zebra")
                .withType("Optional<Zebra>")
                .toType()

                .assertProperty("stringPatternNullable")
                .withType("JsonNullable<@Pattern(regexp = \"[a-z]\") String>")
                .toType()
                .assertProperty("stringMaxMinLengthNullable")
                .withType("JsonNullable<@Size(min = 1, max = 10) String>")
                .toType()
                .assertProperty("stringMinLengthNullable")
                .withType("JsonNullable<@Size(min = 1) String>")
                .toType()
                .assertProperty("stringMaxLengthNullable")
                .withType("JsonNullable<@Size(max = 1) String>")
                .toType()
                .assertProperty("intMinMaxNullable")
                .withType("JsonNullable<@Min(value = 1) @Max(value = 10) Integer>")
                .toType()
                .assertProperty("intMinNullable")
                .withType("JsonNullable<@Min(value = 1) Integer>")
                .toType()
                .assertProperty("intMaxNullable")
                .withType("JsonNullable<@Max(value = 10) Integer>")
                .toType()
                .assertProperty("numberMinMaxNullable")
                .withType("JsonNullable<@DecimalMin(value = \"1\") @DecimalMax(value = \"10\") BigDecimal>")
                .toType()
                .assertProperty("numberMinNullable")
                .withType("JsonNullable<@DecimalMin(value = \"1\") BigDecimal>")
                .toType()
                .assertProperty("numberMaxNullable")
                .withType("JsonNullable<@DecimalMax(value = \"10\") BigDecimal>")
                .toType()
                .assertProperty("stringDefaultNullable")
                .withType("JsonNullable<@Size(max = 1) String>")
                .toType()
                .fileContains("stringDefaultNullable = JsonNullable.<String>undefined();")

                .assertMethod("name")
                .hasReturnType("Animal")
                .bodyContainsLines("this.name = name;", "return this;")
                .assertParameter("name")
                .hasType("String")
                .toMethod()
                .toFileAssert()
                // Setter method assertions
                .assertMethod("setName")
                .hasReturnType("void")
                .assertParameter("name")
                .hasType("String")
                .toMethod()
                .toFileAssert()
                // Getter method assertions
                .assertMethod("getName")
                .hasReturnType("String")
                .doesNotHaveParameters()
                .toFileAssert()

                .assertMethod("colors")
                .hasReturnType("Animal")
                .bodyContainsLines("this.colors = JsonNullable.of(colors);", "return this;")
                .assertParameter("colors")
                .hasType("List<String>")
                .toMethod()
                .toFileAssert()
                // Setter method assertions
                .assertMethod("setColors")
                .hasReturnType("void")
                .assertParameter("colors")
                .hasType("JsonNullable<List<String>>")
                .toMethod()
                .toFileAssert()
                // Getter method assertions
                .assertMethod("getColors")
                .hasReturnType("JsonNullable<List<String>>")
                .doesNotHaveParameters()
                .toFileAssert()

                .assertMethod("names")
                .hasReturnType("Animal")
                .bodyContainsLines("this.names = names;", "return this;")
                .assertParameter("names")
                .hasType("List<String>")
                .toMethod()
                .toFileAssert()
                // Setter method assertions
                .assertMethod("setNames")
                .hasReturnType("void")
                .assertParameter("names")
                .hasType("List<String>")
                .toMethod()
                .toFileAssert()
                // Getter method assertions
                .assertMethod("getNames")
                .hasReturnType("List<String>")
                .doesNotHaveParameters()
                .toFileAssert();

        assertJsonNullableMethod(javaFileAssert, String.class, "alias", "JsonNullable<String>");
        assertJsonNullableMethod(javaFileAssert, Integer.class, "age", "JsonNullable<Integer>");
        assertOptionalMethod(javaFileAssert, String.class, "color", "Optional<String>");

        assertOptionalMethod(javaFileAssert, String.class, "stringPattern", "Optional<@Pattern(regexp = \"[a-z]\") String>");
        assertOptionalMethod(javaFileAssert, String.class, "stringMaxMinLength", "Optional<@Size(min = 1, max = 10) String>");
        assertOptionalMethod(javaFileAssert, String.class, "stringMinLength", "Optional<@Size(min = 1) String>");
        assertOptionalMethod(javaFileAssert, String.class, "stringMaxLength", "Optional<@Size(max = 1) String>");
        assertOptionalMethod(javaFileAssert, String.class, "stringEmail", "Optional<@jakarta.validation.constraints.Email String>");
        assertOptionalMethod(javaFileAssert, Integer.class, "intMinMax", "Optional<@Min(value = 1) @Max(value = 10) Integer>");
        assertOptionalMethod(javaFileAssert, Integer.class, "intMin", "Optional<@Min(value = 1) Integer>");
        assertOptionalMethod(javaFileAssert, Integer.class, "intMax", "Optional<@Max(value = 10) Integer>");
        assertOptionalMethod(javaFileAssert, BigDecimal.class, "numberMinMax", "Optional<@DecimalMin(value = \"1\") @DecimalMax(value = \"10\") BigDecimal>");
        assertOptionalMethod(javaFileAssert, BigDecimal.class, "numberMin", "Optional<@DecimalMin(value = \"1\") BigDecimal>");
        assertOptionalMethod(javaFileAssert, BigDecimal.class, "numberMax", "Optional<@DecimalMax(value = \"10\") BigDecimal>");
        assertOptionalMethod(javaFileAssert, "Zebra", "zebra", "Optional<Zebra>");

        assertJsonNullableMethod(javaFileAssert, String.class, "stringPatternNullable", "JsonNullable<@Pattern(regexp = \"[a-z]\") String>");
        assertJsonNullableMethod(javaFileAssert, String.class, "stringMaxMinLengthNullable", "JsonNullable<@Size(min = 1, max = 10) String>");
        assertJsonNullableMethod(javaFileAssert, String.class, "stringMinLengthNullable", "JsonNullable<@Size(min = 1) String>");
        assertJsonNullableMethod(javaFileAssert, String.class, "stringMaxLengthNullable", "JsonNullable<@Size(max = 1) String>");
        assertJsonNullableMethod(javaFileAssert, String.class, "stringEmailNullable", "JsonNullable<@jakarta.validation.constraints.Email String>");
        assertJsonNullableMethod(javaFileAssert, Integer.class, "intMinMaxNullable", "JsonNullable<@Min(value = 1) @Max(value = 10) Integer>");
        assertJsonNullableMethod(javaFileAssert, Integer.class, "intMinNullable", "JsonNullable<@Min(value = 1) Integer>");
        assertJsonNullableMethod(javaFileAssert, Integer.class, "intMaxNullable", "JsonNullable<@Max(value = 10) Integer>");
        assertJsonNullableMethod(javaFileAssert, BigDecimal.class, "numberMinMaxNullable", "JsonNullable<@DecimalMin(value = \"1\") @DecimalMax(value = \"10\") BigDecimal>");
        assertJsonNullableMethod(javaFileAssert, BigDecimal.class, "numberMinNullable", "JsonNullable<@DecimalMin(value = \"1\") BigDecimal>");
        assertJsonNullableMethod(javaFileAssert, BigDecimal.class, "numberMaxNullable", "JsonNullable<@DecimalMax(value = \"10\") BigDecimal>");

    }

    @Test
    public void testModelsWithOptionalAndNoneJsonNullable() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/issue_14765.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.setOpenApiNullable(false);
        codegen.setUseOptional(true);
        codegen.setUseSpringBoot3(true);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.opts(input).generate();


        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/model/Animal.java"))
                .hasImports("jakarta.validation.Valid")
                .hasImports("jakarta.validation.constraints")

                .assertProperty("name")
                .withType("String")
                .toType()
                .assertProperty("age")
                .withType("Integer")
                .toType()
                .assertProperty("alias")
                .withType("String")
                .toType()
                .assertProperty("color")
                .withType("String")
                .toType()
                .assertProperty("names")
                .withType("List<String>")
                .toType()
                .assertProperty("colors")
                .withType("List<String>")
                .toType()
                .assertProperty("stringPattern")
                .withType("String")
                .toType()
                .assertProperty("stringMaxMinLength")
                .withType("String")
                .toType()
                .assertProperty("stringMinLength")
                .withType("String")
                .toType()
                .assertProperty("stringMaxLength")
                .withType("String")
                .toType()
                .assertProperty("stringEmail")
                .withType("String")
                .toType()
                .assertProperty("intMinMax")
                .withType("Integer")
                .toType()
                .assertProperty("intMin")
                .withType("Integer")
                .toType()
                .assertProperty("intMax")
                .withType("Integer")
                .toType()
                .assertProperty("numberMinMax")
                .withType("BigDecimal")
                .toType()
                .assertProperty("numberMin")
                .withType("BigDecimal")
                .toType()
                .assertProperty("numberMax")
                .withType("BigDecimal")
                .toType()
                .assertProperty("stringDefault")
                .withType("String")
                .toType()
                .fileContains("stringDefault = \"ABC\"")
                .assertProperty("zebra")
                .withType("Zebra")
                .toType()

                .assertProperty("stringPatternNullable")
                .withType("String")
                .toType()
                .assertProperty("stringMaxMinLengthNullable")
                .withType("String")
                .toType()
                .assertProperty("stringMinLengthNullable")
                .withType("String")
                .toType()
                .assertProperty("stringMaxLengthNullable")
                .withType("String")
                .toType()
                .assertProperty("intMinMaxNullable")
                .withType("Integer")
                .toType()
                .assertProperty("intMinNullable")
                .withType("Integer")
                .toType()
                .assertProperty("intMaxNullable")
                .withType("Integer")
                .toType()
                .assertProperty("numberMinMaxNullable")
                .withType("BigDecimal")
                .toType()
                .assertProperty("numberMinNullable")
                .withType("BigDecimal")
                .toType()
                .assertProperty("numberMaxNullable")
                .withType("BigDecimal")
                .toType()
                .assertProperty("stringDefaultNullable")
                .withType("String")
                .toType()
                .fileContains("stringDefaultNullable = null;")

                .assertMethod("name")
                .hasReturnType("Animal")
                .bodyContainsLines("this.name = name;", "return this;")
                .assertParameter("name")
                .hasType("String")
                .toMethod()
                .toFileAssert()
                // Setter method assertions
                .assertMethod("setName")
                .hasReturnType("void")
                .assertParameter("name")
                .hasType("String")
                .toMethod()
                .toFileAssert()
                // Getter method assertions
                .assertMethod("getName")
                .hasReturnType("String")
                .doesNotHaveParameters()
                .toFileAssert()

                .assertMethod("age")
                .hasReturnType("Animal")
                .bodyContainsLines("this.age = age;", "return this;")
                .assertParameter("age")
                .hasType("Integer")
                .toMethod()
                .toFileAssert()
                // Setter method assertions
                .assertMethod("setAge")
                .hasReturnType("void")
                .assertParameter("age")
                .hasType("Integer")
                .toMethod()
                .toFileAssert()
                // Getter method assertions
                .assertMethod("getAge")
                .hasReturnType("Integer")
                .doesNotHaveParameters()
                .toFileAssert()

                .assertMethod("colors")
                .hasReturnType("Animal")
                .bodyContainsLines("this.colors = colors;", "return this;")
                .assertParameter("colors")
                .hasType("List<String>")
                .toMethod()
                .toFileAssert()
                // Setter method assertions
                .assertMethod("setColors")
                .hasReturnType("void")
                .assertParameter("colors")
                .hasType("List<String>")
                .toMethod()
                .toFileAssert()
                // Getter method assertions
                .assertMethod("getColors")
                .hasReturnType("List<String>")
                .doesNotHaveParameters()
                .toFileAssert()

                .assertMethod("names")
                .hasReturnType("Animal")
                .bodyContainsLines("this.names = names;", "return this;")
                .assertParameter("names")
                .hasType("List<String>")
                .toMethod()
                .toFileAssert()
                // Setter method assertions
                .assertMethod("setNames")
                .hasReturnType("void")
                .assertParameter("names")
                .hasType("List<String>")
                .toMethod()
                .toFileAssert()
                // Getter method assertions
                .assertMethod("getNames")
                .hasReturnType("List<String>")
                .doesNotHaveParameters()
                .toFileAssert();

        assertMethod(javaFileAssert, String.class, "alias");
        assertMethod(javaFileAssert, String.class, "color");

        assertMethod(javaFileAssert, String.class, "stringPattern");
        assertMethod(javaFileAssert, String.class, "stringMaxMinLength");
        assertMethod(javaFileAssert, String.class, "stringMinLength");
        assertMethod(javaFileAssert, String.class, "stringMaxLength");
        assertMethod(javaFileAssert, String.class, "stringEmail");
        assertMethod(javaFileAssert, Integer.class, "intMinMax");
        assertMethod(javaFileAssert, Integer.class, "intMin");
        assertMethod(javaFileAssert, Integer.class, "intMax");
        assertMethod(javaFileAssert, BigDecimal.class, "numberMinMax");
        assertMethod(javaFileAssert, BigDecimal.class, "numberMin");
        assertMethod(javaFileAssert, BigDecimal.class, "numberMax");
        assertMethod(javaFileAssert, "Zebra", "zebra");

        assertMethod(javaFileAssert, String.class, "stringPatternNullable");
        assertMethod(javaFileAssert, String.class, "stringMaxMinLengthNullable");
        assertMethod(javaFileAssert, String.class, "stringMinLengthNullable");
        assertMethod(javaFileAssert, String.class, "stringMaxLengthNullable");
        assertMethod(javaFileAssert, String.class, "stringEmailNullable");
        assertMethod(javaFileAssert, Integer.class, "intMinMaxNullable");
        assertMethod(javaFileAssert, Integer.class, "intMinNullable");
        assertMethod(javaFileAssert, Integer.class, "intMaxNullable");
        assertMethod(javaFileAssert, BigDecimal.class, "numberMinMaxNullable");
        assertMethod(javaFileAssert, BigDecimal.class, "numberMinNullable");
        assertMethod(javaFileAssert, BigDecimal.class, "numberMaxNullable");

    }

    @Test
    public void testModelsWithNoneOptionalAndNoneOpenApiNullable() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/issue_14765.yaml", null, new ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.setOpenApiNullable(false);
        codegen.setUseOptional(false);
        codegen.setUseSpringBoot3(true);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.opts(input).generate();


        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/model/Animal.java"))
                .hasImports("jakarta.validation.Valid")
                .hasImports("jakarta.validation.constraints")

                .assertProperty("name")
                .withType("String")
                .toType()
                .assertProperty("age")
                .withType("Integer")
                .toType()
                .assertProperty("alias")
                .withType("String")
                .toType()
                .assertProperty("color")
                .withType("String")
                .toType()
                .assertProperty("names")
                .withType("List<String>")
                .toType()
                .assertProperty("colors")
                .withType("List<String>")
                .toType()
                .assertProperty("stringPattern")
                .withType("String")
                .toType()
                .assertProperty("stringMaxMinLength")
                .withType("String")
                .toType()
                .assertProperty("stringMinLength")
                .withType("String")
                .toType()
                .assertProperty("stringMaxLength")
                .withType("String")
                .toType()
                .assertProperty("stringEmail")
                .withType("String")
                .toType()
                .assertProperty("intMinMax")
                .withType("Integer")
                .toType()
                .assertProperty("intMin")
                .withType("Integer")
                .toType()
                .assertProperty("intMax")
                .withType("Integer")
                .toType()
                .assertProperty("numberMinMax")
                .withType("BigDecimal")
                .toType()
                .assertProperty("numberMin")
                .withType("BigDecimal")
                .toType()
                .assertProperty("numberMax")
                .withType("BigDecimal")
                .toType()
                .assertProperty("stringDefault")
                .withType("String")
                .toType()
                .fileContains("stringDefault = \"ABC\"")
                .assertProperty("zebra")
                .withType("Zebra")
                .toType()

                .assertProperty("stringPatternNullable")
                .withType("String")
                .toType()
                .assertProperty("stringMaxMinLengthNullable")
                .withType("String")
                .toType()
                .assertProperty("stringMinLengthNullable")
                .withType("String")
                .toType()
                .assertProperty("stringMaxLengthNullable")
                .withType("String")
                .toType()
                .assertProperty("intMinMaxNullable")
                .withType("Integer")
                .toType()
                .assertProperty("intMinNullable")
                .withType("Integer")
                .toType()
                .assertProperty("intMaxNullable")
                .withType("Integer")
                .toType()
                .assertProperty("numberMinMaxNullable")
                .withType("BigDecimal")
                .toType()
                .assertProperty("numberMinNullable")
                .withType("BigDecimal")
                .toType()
                .assertProperty("numberMaxNullable")
                .withType("BigDecimal")
                .toType()
                .assertProperty("stringDefaultNullable")
                .withType("String")
                .toType()
                .fileContains("stringDefaultNullable = null;")

                .assertMethod("name")
                .hasReturnType("Animal")
                .bodyContainsLines("this.name = name;", "return this;")
                .assertParameter("name")
                .hasType("String")
                .toMethod()
                .toFileAssert()
                // Setter method assertions
                .assertMethod("setName")
                .hasReturnType("void")
                .assertParameter("name")
                .hasType("String")
                .toMethod()
                .toFileAssert()
                // Getter method assertions
                .assertMethod("getName")
                .hasReturnType("String")
                .doesNotHaveParameters()
                .toFileAssert()

                .assertMethod("age")
                .hasReturnType("Animal")
                .bodyContainsLines("this.age = age;", "return this;")
                .assertParameter("age")
                .hasType("Integer")
                .toMethod()
                .toFileAssert()
                // Setter method assertions
                .assertMethod("setAge")
                .hasReturnType("void")
                .assertParameter("age")
                .hasType("Integer")
                .toMethod()
                .toFileAssert()
                // Getter method assertions
                .assertMethod("getAge")
                .hasReturnType("Integer")
                .doesNotHaveParameters()
                .toFileAssert()

                .assertMethod("colors")
                .hasReturnType("Animal")
                .bodyContainsLines("this.colors = colors;", "return this;")
                .assertParameter("colors")
                .hasType("List<String>")
                .toMethod()
                .toFileAssert()
                // Setter method assertions
                .assertMethod("setColors")
                .hasReturnType("void")
                .assertParameter("colors")
                .hasType("List<String>")
                .toMethod()
                .toFileAssert()
                // Getter method assertions
                .assertMethod("getColors")
                .hasReturnType("List<String>")
                .doesNotHaveParameters()
                .toFileAssert()

                .assertMethod("names")
                .hasReturnType("Animal")
                .bodyContainsLines("this.names = names;", "return this;")
                .assertParameter("names")
                .hasType("List<String>")
                .toMethod()
                .toFileAssert()
                // Setter method assertions
                .assertMethod("setNames")
                .hasReturnType("void")
                .assertParameter("names")
                .hasType("List<String>")
                .toMethod()
                .toFileAssert()
                // Getter method assertions
                .assertMethod("getNames")
                .hasReturnType("List<String>")
                .doesNotHaveParameters()
                .toFileAssert();

        assertMethod(javaFileAssert, String.class, "alias");
        assertMethod(javaFileAssert, String.class, "color");

        assertMethod(javaFileAssert, String.class, "stringPattern");
        assertMethod(javaFileAssert, String.class, "stringMaxMinLength");
        assertMethod(javaFileAssert, String.class, "stringMinLength");
        assertMethod(javaFileAssert, String.class, "stringMaxLength");
        assertMethod(javaFileAssert, String.class, "stringEmail");
        assertMethod(javaFileAssert, Integer.class, "intMinMax");
        assertMethod(javaFileAssert, Integer.class, "intMin");
        assertMethod(javaFileAssert, Integer.class, "intMax");
        assertMethod(javaFileAssert, BigDecimal.class, "numberMinMax");
        assertMethod(javaFileAssert, BigDecimal.class, "numberMin");
        assertMethod(javaFileAssert, BigDecimal.class, "numberMax");
        assertMethod(javaFileAssert, "Zebra", "zebra");

        assertMethod(javaFileAssert, String.class, "stringPatternNullable");
        assertMethod(javaFileAssert, String.class, "stringMaxMinLengthNullable");
        assertMethod(javaFileAssert, String.class, "stringMinLengthNullable");
        assertMethod(javaFileAssert, String.class, "stringMaxLengthNullable");
        assertMethod(javaFileAssert, String.class, "stringEmailNullable");
        assertMethod(javaFileAssert, Integer.class, "intMinMaxNullable");
        assertMethod(javaFileAssert, Integer.class, "intMinNullable");
        assertMethod(javaFileAssert, Integer.class, "intMaxNullable");
        assertMethod(javaFileAssert, BigDecimal.class, "numberMinMaxNullable");
        assertMethod(javaFileAssert, BigDecimal.class, "numberMinNullable");
        assertMethod(javaFileAssert, BigDecimal.class, "numberMaxNullable");

    }

    private void assertOptionalMethod(JavaFileAssert javaFileAssert, Class<?> type, String expectedName, String getterReturnType) {
        assertOptionalMethod(javaFileAssert, type.getSimpleName(), expectedName, getterReturnType);
    }

    private void assertOptionalMethod(JavaFileAssert javaFileAssert, String type, String expectedName, String getterReturnType) {
        assertWrapperMethod(javaFileAssert, "Optional", type, expectedName, getterReturnType);
    }

    private void assertJsonNullableMethod(JavaFileAssert javaFileAssert, Class<?> type, String expectedName, String getterReturnType) {
        assertJsonNullableMethod(javaFileAssert, type.getSimpleName(), expectedName, getterReturnType);
    }

    private void assertJsonNullableMethod(JavaFileAssert javaFileAssert, String type, String expectedName, String getterReturnType) {
        assertWrapperMethod(javaFileAssert, "JsonNullable", type, expectedName, getterReturnType);
    }

    private void assertWrapperMethod(JavaFileAssert javaFileAssert, String wrapperType, String type, String expectedName, String getterReturnType) {
        String methodName = StringUtils.capitalize(expectedName);
        var of = wrapperType.equals("Optional") ? "ofNullable" : "of";
        javaFileAssert.assertMethod(expectedName)
                .hasReturnType("Animal")
                .bodyContainsLines("this." + expectedName + " = " + wrapperType + "." + of + "(" + expectedName + ");", "return this;")
                .assertParameter(expectedName)
                .hasType(type)
                .toMethod()
                .toFileAssert()
                // Setter method assertions
                .assertMethod("set" + methodName)
                .hasReturnType("void")
                .assertParameter(expectedName)
                .hasType(wrapperType + "<" + type + ">")
                .toMethod()
                .toFileAssert()
                // Getter method assertions
                .assertMethod("get" + methodName)
                .hasReturnType(getterReturnType)
                .doesNotHaveParameters()
                .toFileAssert();
    }

    private void assertMethod(JavaFileAssert javaFileAssert, String type, String expectedName) {
        String methodName = StringUtils.capitalize(expectedName);
        javaFileAssert.assertMethod(expectedName)
                .hasReturnType("Animal")
                .bodyContainsLines("this." + expectedName + " = " + expectedName + ";", "return this;")
                .assertParameter(expectedName)
                .hasType(type)
                .toMethod()
                .toFileAssert()
                // Setter method assertions
                .assertMethod("set" + methodName)
                .hasReturnType("void")
                .assertParameter(expectedName)
                .hasType(type)
                .toMethod()
                .toFileAssert()
                // Getter method assertions
                .assertMethod("get" + methodName)
                .hasReturnType(type)
                .doesNotHaveParameters()
                .toFileAssert();
    }

    private void assertMethod(JavaFileAssert javaFileAssert, Class<?> type, String expectedName) {
        assertMethod(javaFileAssert, type.getSimpleName(), expectedName);
    }


    @Test
    public void multiLineOperationDescription() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.USE_TAGS, "true");
        additionalProperties.put(INTERFACE_ONLY, "true");
        additionalProperties.put(DOCUMENTATION_PROVIDER, DocumentationProvider.SPRINGDOC.name());

        Map<String, File> files = generateFromContract("src/test/resources/3_0/spring/issue12474-multiline-description.yaml", SPRING_BOOT, additionalProperties);

        String expectedDescription = "# Multi-line descriptions  This is an example of a multi-line description.  It: - has multiple lines - uses Markdown (CommonMark) for rich text representation";
        JavaFileAssert.assertThat(files.get("PingTagApi.java"))
                .fileContains(expectedDescription);
    }

    @Test
    public void multiLineTagDescription() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.USE_TAGS, "true");
        additionalProperties.put(INTERFACE_ONLY, "true");
        additionalProperties.put(DOCUMENTATION_PROVIDER, DocumentationProvider.SPRINGDOC.name());

        Map<String, File> files = generateFromContract("src/test/resources/3_0/spring/issue12474-multiline-description.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("PingTagApi.java"))
                .fileContains("This is a multine tag : * tag item 1 * tag item 2 ");
    }

    @Test
    public void testSSEOperationSupport() throws Exception {

        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/sse.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SSE, "true");
        codegen.additionalProperties().put(REACTIVE, "true");
        codegen.additionalProperties().put(INTERFACE_ONLY, "false");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");
        generator.setGenerateMetadata(false);

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        MapAssert.assertThatMap(files).isNotEmpty();
        File api = files.get("PathApi.java");
        File delegate = files.get("PathApiDelegate.java");

        JavaFileAssert.assertThat(api)
                .assertMethod("sseVariant1", "ServerWebExchange")
                .isNotNull()
                .hasReturnType("List<String>")
                .toFileAssert()
                .assertMethod("sseVariant2", "ServerWebExchange")
                .isNotNull()
                .hasReturnType("Flux<EventType>")
                .toFileAssert()
                .assertMethod("nonSSE", "ServerWebExchange")
                .isNotNull()
                .hasReturnType("Mono<ResponseEntity<String>>");

        JavaFileAssert.assertThat(delegate)
                .assertMethod("sseVariant1", "ServerWebExchange")
                .isNotNull()
                .hasReturnType("List<String>")
                .bodyContainsLines("return Flux.empty();")
                .toFileAssert()
                .assertMethod("sseVariant2", "ServerWebExchange")
                .isNotNull()
                .hasReturnType("Flux<EventType>")
                .bodyContainsLines("return Flux.empty();")
                .toFileAssert()
                .assertMethod("nonSSE", "ServerWebExchange")
                .isNotNull()
                .hasReturnType("Mono<ResponseEntity<String>>")
                .bodyContainsLines("return result.then(Mono.empty());")
        ;

    }

    @Test
    public void givenMultipartForm_whenGenerateReactiveServer_thenParameterAreCreatedAsRequestPart() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/spring/petstore-with-tags.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(SpringCodegen.REACTIVE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        generator.opts(input).generate();

        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/api/PetApi.java"),
                "@Valid @RequestPart(value = \"additionalMetadata\", required = false) String additionalMetadata");
    }

    @Test
    public void givenMultipartForm_whenGenerateBlockedServer_thenParameterAreCreatedAsRequestPart() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/spring/petstore-with-tags.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        generator.opts(input).generate();

        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/api/PetApi.java"),
                "@Valid @RequestParam(value = \"additionalMetadata\", required = false) String additionalMetadata");
    }

    @Test
    public void testUrlEncodedFormArraysUseRequestParam() throws IOException {
        final Map<String, File> files = generateFromContract("src/test/resources/3_0/spring/issue_14866.yaml", SPRING_BOOT,
                Map.of(INTERFACE_ONLY, "true"));
        JavaFileAssert.assertThat(files.get("IssueApi.java"))
                .assertMethod("reproduceIssue", "List<String>", "List<String>")
                .assertParameter("listOfStrings").hasType("List<String>")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("value", "\"listOfStrings\"", "required", "false"))
                .toParameter().toMethod()
                .assertParameter("requiredStrings").hasType("List<String>")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("RequestParam", ImmutableMap.of("value", "\"requiredStrings\"", "required", "true"));
    }

    @Test
    public void testAllArgsConstructor_16797() throws IOException {
        final Map<String, File> output = generateFromContract("src/test/resources/3_0/spring/issue_16797.yaml", SPRING_BOOT,
                Map.of(GENERATE_CONSTRUCTOR_WITH_ALL_ARGS, Boolean.TRUE, INTERFACE_ONLY, "true"),
                codegen -> codegen.addOpenapiNormalizer("REFACTOR_ALLOF_WITH_PROPERTIES_ONLY", "false"));
        JavaFileAssert.assertThat(output.get("Object4.java"))
                .assertConstructor("String", "Type1", "String", "String", "Boolean")
                .hasParameter("responseType").toConstructor()
                .hasParameter("requestId").toConstructor()
                .hasParameter("success").toConstructor()
                .hasParameter("pageInfo")
        ;

    }

    @Test
    public void testAllArgsConstructor_16797_REFACTOR_ALLOF_WITH_PROPERTIES_ONLY() throws IOException {
        final Map<String, File> output = generateFromContract("src/test/resources/3_0/spring/issue_16797.yaml", SPRING_BOOT,
                Map.of(GENERATE_CONSTRUCTOR_WITH_ALL_ARGS, Boolean.TRUE, INTERFACE_ONLY, "true"),
                codegen -> codegen.addOpenapiNormalizer("REFACTOR_ALLOF_WITH_PROPERTIES_ONLY", "true"));
        JavaFileAssert.assertThat(output.get("Object4.java"))
                .assertConstructor("String", "Type1", "String", "String", "Boolean")
                .hasParameter("responseType").toConstructor()
                .hasParameter("requestId").toConstructor()
                .hasParameter("success").toConstructor()
                .hasParameter("pageInfo")
        ;
    }

    @Test
    public void testMultiInheritanceParentRequiredParams_issue16797() throws IOException {
        final Map<String, File> output = generateFromContract(
                "src/test/resources/3_0/spring/issue_16797.yaml", SPRING_BOOT, Map.of(INTERFACE_ONLY, "true")
        );
        // constructor should as
        //       public Object4(Type1 pageInfo, String responseType, String requestId, Boolean success) {
        //            super(responseType, requestId, success, pageInfo);
        //        }
        JavaFileAssert.assertThat(output.get("Object4.java"))
                .assertConstructor("String", "String", "Boolean", "Type1")
                .hasParameter("responseType").toConstructor()
                .hasParameter("requestId").toConstructor()
                .hasParameter("success").toConstructor()
                .hasParameter("pageInfo").toConstructor()
        ;
    }

    @Test
    public void testMultiInheritanceParentRequiredParams_issue15796() throws IOException {
        final Map<String, File> output = generateFromContract(
                "src/test/resources/3_0/spring/issue_15796.yaml", SPRING_BOOT, Map.of(INTERFACE_ONLY, "true")
        );
        // constructor should as this
        //public Poodle(String race, String type) {
        //    super(race, type);
        //}
        JavaFileAssert.assertThat(output.get("Poodle.java"))
                .assertConstructor("String", "String")
                .hasParameter("type").toConstructor()
                .hasParameter("race").toConstructor()
        ;
    }

    @Test
    public void testAllArgsConstructor_defaultOrder_15796() throws IOException {
        final Map<String, File> output = generateFromContract("src/test/resources/3_0/spring/issue_15796.yaml", SPRING_BOOT,
                Map.of(GENERATE_CONSTRUCTOR_WITH_ALL_ARGS, Boolean.TRUE, INTERFACE_ONLY, "true"),
                config -> config.addOpenapiNormalizer("REFACTOR_ALLOF_WITH_PROPERTIES_ONLY", " true"));
        // constructors should as this
        //public Poodle(String race, String type) {
        //    super(race, type);
        //}
        // and
        //public Poodle(String hairType, Integer tails, String race, String name, String type) {
        //  super(tails, race, name, type);
        //  this.hairType = hairType;
        //}
        JavaFileAssert.assertThat(output.get("Poodle.java"))
                .assertConstructor("String", "String")
                .hasParameter("type").toConstructor()
                .hasParameter("race").toConstructor()
                .toFileAssert()
                .assertConstructor("String", "Integer", "String", "String", "String")
                .hasParameter("tails").toConstructor()
                .hasParameter("race").toConstructor()
                .hasParameter("name").toConstructor()
                .hasParameter("type").toConstructor()
                .hasParameter("hairType").toConstructor()
        ;
    }

    @Test
    public void generateAllArgsConstructor() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/3_0/java/all_args_constructor.yaml", null,
                Map.of(AbstractJavaCodegen.GENERATE_CONSTRUCTOR_WITH_ALL_ARGS, Boolean.TRUE, INTERFACE_ONLY, "true"),
                codegenConfig -> codegenConfig.addOpenapiNormalizer("REFACTOR_ALLOF_WITH_PROPERTIES_ONLY", " true"));
        JavaFileAssert.assertThat(files.get("Pet.java"))
                .assertConstructor("String")
                .hasParameter("type").toConstructor()
                .toFileAssert()
                .assertConstructor("LocalDate", "String", "String")
                .hasParameter("dateOfBirth").toConstructor()
                .hasParameter("name").toConstructor()
                .hasParameter("type").toConstructor();
        JavaFileAssert.assertThat(files.get("Cat.java"))
                .assertConstructor("Integer", "String", "LocalDate", "String", "String");

        // test required constructor
        JavaFileAssert.assertThat(files.get("Page.java"))
                .assertConstructor("Integer")
                .toFileAssert()
                .fileContains("Constructor with only required parameters and all parameters");

        JavaFileAssert.assertThat(files.get("PageOfPets.java"))
                .assertConstructor("Integer", "List<Pet>")
                .hasParameter("count").toConstructor()
                .hasParameter("_list").toConstructor()
                .toFileAssert()
                .assertConstructor("Integer")
                .hasParameter("count").toConstructor();
    }

    @Test
    public void lombokAllArgsConstructorReplacesRequiredArgsConstructor_issue25395() throws IOException {
        Map<String, File> output = generateFromContract(
                "src/test/resources/3_0/spring/issue_25395.yaml",
                SPRING_BOOT,
                Map.of(AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@lombok.AllArgsConstructor",
                        CodegenConstants.OPENAPI_NULLABLE, "false",
                        INTERFACE_ONLY, "true")
        );

        // lombok generates Pet(Long, String), a generated one would be a duplicate
        JavaFileAssert.assertThat(output.get("Pet.java"))
                .assertConstructor().toFileAssert()
                .hasNoConstructor("Long", "String");
        JavaFileAssert.assertThat(output.get("NicknamedPet.java"))
                .assertConstructor().toFileAssert()
                .hasNoConstructor("Long", "String");
        JavaFileAssert.assertThat(output.get("Tag.java"))
                .assertConstructor("Long");
    }

    @Test
    public void lombokAllArgsConstructorKeepsRequiredArgsConstructorOfNullableProperty_issue25395() throws IOException {
        Map<String, File> output = generateFromContract(
                "src/test/resources/3_0/spring/issue_25395.yaml",
                SPRING_BOOT,
                Map.of(AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@lombok.AllArgsConstructor",
                        CodegenConstants.OPENAPI_NULLABLE, "true",
                        INTERFACE_ONLY, "true")
        );

        // the field is JsonNullable<String> but the generated parameter is String, so lombok's constructor differs
        JavaFileAssert.assertThat(output.get("NicknamedPet.java"))
                .assertConstructor("Long", "String");
    }

    @Test
    public void lombokAllArgsConstructorWithInheritedProperties_issue25395() throws IOException {
        Map<String, File> output = generateFromContract(
                "src/test/resources/3_0/spring/issue_25395.yaml",
                SPRING_BOOT,
                Map.of(AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@lombok.AllArgsConstructor",
                        CodegenConstants.OPENAPI_NULLABLE, "false",
                        INTERFACE_ONLY, "true")
        );

        // lombok only covers the own field, the generated constructor also takes the inherited one
        JavaFileAssert.assertThat(output.get("Dog.java"))
                .assertConstructor("String", "String")
                .bodyContainsLines("super(kind)", "this.breed = breed");
        // the parent has no required property, so the signature is the same as lombok's
        JavaFileAssert.assertThat(output.get("Hound.java"))
                .assertConstructor().toFileAssert()
                .hasNoConstructor("String");
    }

    @Test
    public void lombokAllArgsConstructorKeepsRequiredArgsConstructorWithAdditionalProperties_issue25395() throws IOException {
        Map<String, File> output = generateFromContract(
                "src/test/resources/3_0/spring/issue_25395.yaml",
                SPRING_BOOT,
                Map.of(AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@lombok.AllArgsConstructor",
                        CodegenConstants.OPENAPI_NULLABLE, "false",
                        INTERFACE_ONLY, "true")
        );

        // the additionalProperties map is a field too, so lombok's constructor takes it as a third parameter
        JavaFileAssert.assertThat(output.get("Bag.java"))
                .assertConstructor().toFileAssert()
                .assertConstructor("Long", "String");
    }

    @Test
    public void allOfDuplicatedProperties() throws IOException {
        Map<String, File> output = generateFromContract(
                "src/test/resources/3_0/allOfDuplicatedProperties.yaml",
                SPRING_BOOT,
                Map.of(GENERATE_CONSTRUCTOR_WITH_ALL_ARGS, true, INTERFACE_ONLY, "true")
        );

        JavaFileAssert.assertThat(output.get("ModelC.java"))
                .assertConstructor("String", "Integer", "Integer", "String", "String");
    }

    @Test
    public void testLombokAnnotations() throws IOException {
        final Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@lombok.Data;@lombok.NoArgsConstructor;@lombok.AllArgsConstructor");
        additionalProperties.put(INTERFACE_ONLY, "true");
        Map<String, File> output = generateFromContract("src/test/resources/3_0/petstore.yaml", SPRING_BOOT, additionalProperties);
        JavaFileAssert.assertThat(output.get("Pet.java"))
                .hasNoConstructor()
                .hasNoMethod("toString")
                .hasNoMethod("hashCode")
                .hasNoMethod("equals")
                .hasNoMethod("getId")
                .hasNoMethod("setId")
                .hasNoMethod("getName")
                .hasNoMethod("setName")
        ;
        additionalProperties.put(AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@lombok.ToString");
        output = generateFromContract("src/test/resources/3_0/petstore.yaml", SPRING_BOOT, additionalProperties);
        JavaFileAssert.assertThat(output.get("Pet.java"))
                .assertConstructor().toFileAssert()
                .hasNoMethod("toString")
                .assertMethod("hashCode")
                .toFileAssert()
                .assertMethod("equals")
                .toFileAssert()
                .assertMethod("getId")
                .toFileAssert()
                .assertMethod("setId")
                .toFileAssert()
                .assertMethod("getName")
                .toFileAssert()
                .assertMethod("setName")
        ;
        additionalProperties.put(AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@lombok.Getter;@lombok.Setter");
        output = generateFromContract("src/test/resources/3_0/petstore.yaml", SPRING_BOOT, additionalProperties);
        JavaFileAssert.assertThat(output.get("Pet.java"))
                .assertConstructor().toFileAssert()
                .assertMethod("toString")
                .toFileAssert()
                .assertMethod("hashCode")
                .toFileAssert()
                .assertMethod("equals")
        ;
    }

    @DataProvider(name = "lombokModelEquivalenceSpecs")
    public Object[][] lombokModelEquivalenceSpecs() {
        return new Object[][]{
                {"src/test/resources/3_0/petstore.yaml"},
                {"src/test/resources/3_1/petstore.yaml"},
                {"src/test/resources/3_0/typescript-fetch/validation-attributes.yaml"},
                {"src/test/resources/3_0/spring/petstore-with-fake-endpoints-models-for-testing.yaml"}
        };
    }

    @Test(dataProvider = "lombokModelEquivalenceSpecs")
    public void testLombokModelEquivalence(String specPath) throws IOException {
        Map<String, File> withoutLombokFiles = generateFromContract(
                specPath,
                SPRING_BOOT,
                Map.of(
                        INTERFACE_ONLY, "true",
                        CodegenConstants.HIDE_GENERATION_TIMESTAMP, "true"
                )
        );
        Map<String, File> lombokGetterSetterFiles = generateFromContract(
                specPath,
                SPRING_BOOT,
                Map.of(
                        INTERFACE_ONLY, "true",
                        CodegenConstants.HIDE_GENERATION_TIMESTAMP, "true",
                        AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@lombok.Getter;@lombok.Setter"
                )
        );
        Map<String, File> lombokGetterOnlyFiles = generateFromContract(
                specPath,
                SPRING_BOOT,
                Map.of(
                        INTERFACE_ONLY, "true",
                        CodegenConstants.HIDE_GENERATION_TIMESTAMP, "true",
                        AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@lombok.Getter"
                )
        );
        Map<String, File> lombokSetterOnlyFiles = generateFromContract(
                specPath,
                SPRING_BOOT,
                Map.of(
                        INTERFACE_ONLY, "true",
                        CodegenConstants.HIDE_GENERATION_TIMESTAMP, "true",
                        AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@lombok.Setter"
                )
        );
        Map<String, File> lombokDataFiles = generateFromContract(
                specPath,
                SPRING_BOOT,
                Map.of(
                        INTERFACE_ONLY, "true",
                        CodegenConstants.HIDE_GENERATION_TIMESTAMP, "true",
                        AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@lombok.Data"
                )
        );

        List<String> modelFileNames = withoutLombokFiles.entrySet().stream()
                .filter(e -> e.getValue().getParentFile().getName().equals("model")
                        && e.getKey().endsWith(".java")
                        && !"model/package-info.java".equals(e.getKey()))
                .map(Map.Entry::getKey)
                .sorted()
                .collect(Collectors.toList());

        assertThat(modelFileNames).isNotEmpty();

        for (String fileName : modelFileNames) {
            CompilationUnit withoutLombokCu = StaticJavaParser.parse(withoutLombokFiles.get(fileName));
            CompilationUnit getterSetterCu = StaticJavaParser.parse(lombokGetterSetterFiles.get(fileName));
            CompilationUnit getterOnlyCu = StaticJavaParser.parse(lombokGetterOnlyFiles.get(fileName));
            CompilationUnit setterOnlyCu = StaticJavaParser.parse(lombokSetterOnlyFiles.get(fileName));
            CompilationUnit dataCu = StaticJavaParser.parse(lombokDataFiles.get(fileName));

            if (!withoutLombokCu.getType(0).isClassOrInterfaceDeclaration()) {
                assertThat(getterSetterCu).as("Enum %s with @Getter;@Setter", fileName).isEqualTo(withoutLombokCu);
                assertThat(getterOnlyCu).as("Enum %s with @Getter", fileName).isEqualTo(withoutLombokCu);
                assertThat(setterOnlyCu).as("Enum %s with @Setter", fileName).isEqualTo(withoutLombokCu);
                assertThat(dataCu).as("Enum %s with @Data", fileName).isEqualTo(withoutLombokCu);
                continue;
            }

            CompilationUnit expectedGetterOnlyCu = withoutLombokCu.clone();
            CompilationUnit expectedSetterOnlyCu = withoutLombokCu.clone();

            ClassOrInterfaceDeclaration withoutLombokClass = withoutLombokCu.getType(0).asClassOrInterfaceDeclaration();
            ClassOrInterfaceDeclaration expectedGetterOnlyClass = expectedGetterOnlyCu.getType(0).asClassOrInterfaceDeclaration();
            ClassOrInterfaceDeclaration expectedSetterOnlyClass = expectedSetterOnlyCu.getType(0).asClassOrInterfaceDeclaration();
            ClassOrInterfaceDeclaration getterSetterClass = getterSetterCu.getType(0).asClassOrInterfaceDeclaration();
            ClassOrInterfaceDeclaration getterOnlyClass = getterOnlyCu.getType(0).asClassOrInterfaceDeclaration();
            ClassOrInterfaceDeclaration setterOnlyClass = setterOnlyCu.getType(0).asClassOrInterfaceDeclaration();
            ClassOrInterfaceDeclaration dataClass = dataCu.getType(0).asClassOrInterfaceDeclaration();

            List<MethodDeclaration> methodsToRemove = new ArrayList<>();

            for (FieldDeclaration withoutLombokField : withoutLombokClass.getFields()) {
                String fieldName = withoutLombokField.getVariable(0).getNameAsString();
                if ("serialVersionUID".equals(fieldName)) {
                    continue;
                }

                MethodDeclaration getter = withoutLombokClass.getMethods().stream()
                        .filter(m -> m.getParameters().isEmpty()
                                && m.getAnnotationByName("JsonAnyGetter").isEmpty()
                                && m.getBody().map(b -> b.getStatements().size() == 1
                                        && b.getStatement(0).toString().equals("return " + fieldName + ";"))
                                .orElse(false))
                        .findFirst()
                        .orElse(null);

                if (getter == null && "additionalProperties".equals(fieldName)) {
                    NodeList<AnnotationExpr> expectedAdditionalPropsSetterAnnotations = new NodeList<>(
                            StaticJavaParser.parseAnnotation("@lombok.Setter(lombok.AccessLevel.NONE)")
                    );
                    assertThat(getterOnlyClass.getFieldByName(fieldName).orElseThrow().getAnnotations())
                            .as("additionalProperties annotations in %s with @Getter", fileName)
                            .isEmpty();
                    assertThat(getterSetterClass.getFieldByName(fieldName).orElseThrow().getAnnotations())
                            .as("additionalProperties annotations in %s with @Getter;@Setter", fileName)
                            .isEqualTo(expectedAdditionalPropsSetterAnnotations);
                    assertThat(setterOnlyClass.getFieldByName(fieldName).orElseThrow().getAnnotations())
                            .as("additionalProperties annotations in %s with @Setter", fileName)
                            .isEqualTo(expectedAdditionalPropsSetterAnnotations);
                    assertThat(dataClass.getFieldByName(fieldName).orElseThrow().getAnnotations())
                            .as("additionalProperties annotations in %s with @Data", fileName)
                            .isEqualTo(expectedAdditionalPropsSetterAnnotations);

                    withoutLombokField.setAnnotations(expectedAdditionalPropsSetterAnnotations);
                    expectedSetterOnlyClass.getFieldByName(fieldName).orElseThrow()
                            .setAnnotations(new NodeList<>(
                                    StaticJavaParser.parseAnnotation("@lombok.Setter(lombok.AccessLevel.NONE)")
                            ));
                    continue;
                }

                assertThat(getter)
                        .as("Getter for field %s in %s", fieldName, fileName)
                        .isNotNull();

                MethodDeclaration setter = withoutLombokClass.getMethods().stream()
                        .filter(m -> m.getType().isVoidType()
                                && m.getParameters().size() == 1
                                && m.getBody().map(b -> b.getStatements().size() == 1
                                        && b.getStatement(0).toString().equals("this." + fieldName + " = " + fieldName + ";"))
                                .orElse(false))
                        .findFirst()
                        .orElse(null);

                assertThat(setter)
                        .as("Setter for field %s in %s", fieldName, fileName)
                        .isNotNull();

                assertThat(getterSetterClass.getMethodsByName(getter.getNameAsString()))
                        .as("@Getter;@Setter should omit %s in %s", getter.getNameAsString(), fileName)
                        .isEmpty();
                assertThat(getterSetterClass.getMethodsByName(setter.getNameAsString()))
                        .as("@Getter;@Setter should omit %s in %s", setter.getNameAsString(), fileName)
                        .isEmpty();
                assertThat(getterOnlyClass.getMethodsByName(getter.getNameAsString()))
                        .as("@Getter should omit %s in %s", getter.getNameAsString(), fileName)
                        .isEmpty();
                assertThat(getterOnlyClass.getMethodsByName(setter.getNameAsString()))
                        .as("@Getter should keep %s in %s", setter.getNameAsString(), fileName)
                        .hasSize(1);
                assertThat(setterOnlyClass.getMethodsByName(getter.getNameAsString()))
                        .as("@Setter should keep %s in %s", getter.getNameAsString(), fileName)
                        .hasSize(1);
                assertThat(setterOnlyClass.getMethodsByName(setter.getNameAsString()))
                        .as("@Setter should omit %s in %s", setter.getNameAsString(), fileName)
                        .isEmpty();
                assertThat(dataClass.getMethodsByName(getter.getNameAsString()))
                        .as("@Data should omit %s in %s", getter.getNameAsString(), fileName)
                        .isEmpty();
                assertThat(dataClass.getMethodsByName(setter.getNameAsString()))
                        .as("@Data should omit %s in %s", setter.getNameAsString(), fileName)
                        .isEmpty();

                NodeList<AnnotationExpr> expectedGetterOnlyFieldAnnotations = new NodeList<>();
                for (AnnotationExpr getterAnn : getter.getAnnotations()) {
                    if (!withoutLombokField.getAnnotations().contains(getterAnn)) {
                        expectedGetterOnlyFieldAnnotations.add(getterAnn.clone());
                    }
                }
                for (AnnotationExpr fieldAnn : withoutLombokField.getAnnotations()) {
                    expectedGetterOnlyFieldAnnotations.add(fieldAnn.clone());
                }

                NodeList<AnnotationExpr> expectedFieldAnnotations = new NodeList<>();
                for (AnnotationExpr getterAnn : getter.getAnnotations()) {
                    if (!withoutLombokField.getAnnotations().contains(getterAnn)) {
                        expectedFieldAnnotations.add(getterAnn.clone());
                    }
                }
                for (AnnotationExpr setterAnn : setter.getAnnotations()) {
                    if (!withoutLombokField.getAnnotations().contains(setterAnn)
                            && !expectedFieldAnnotations.contains(setterAnn)) {
                        expectedFieldAnnotations.add(setterAnn.clone());
                    }
                }
                for (AnnotationExpr fieldAnn : withoutLombokField.getAnnotations()) {
                    expectedFieldAnnotations.add(fieldAnn.clone());
                }

                NodeList<AnnotationExpr> expectedSetterOnlyFieldAnnotations = new NodeList<>();
                for (AnnotationExpr setterAnn : setter.getAnnotations()) {
                    if (!withoutLombokField.getAnnotations().contains(setterAnn)) {
                        expectedSetterOnlyFieldAnnotations.add(setterAnn.clone());
                    }
                }
                for (AnnotationExpr fieldAnn : withoutLombokField.getAnnotations()) {
                    expectedSetterOnlyFieldAnnotations.add(fieldAnn.clone());
                }

                FieldDeclaration getterSetterField = getterSetterClass.getFieldByName(fieldName).orElseThrow();
                FieldDeclaration getterOnlyField = getterOnlyClass.getFieldByName(fieldName).orElseThrow();
                FieldDeclaration setterOnlyField = setterOnlyClass.getFieldByName(fieldName).orElseThrow();
                FieldDeclaration dataField = dataClass.getFieldByName(fieldName).orElseThrow();

                assertThat(getterSetterField.getElementType())
                        .as("Field type for %s.%s with @Getter;@Setter", fileName, fieldName)
                        .isEqualTo(withoutLombokField.getElementType());
                assertThat(getterOnlyField.getElementType())
                        .as("Field type for %s.%s with @Getter", fileName, fieldName)
                        .isEqualTo(withoutLombokField.getElementType());
                assertThat(setterOnlyField.getElementType())
                        .as("Field type for %s.%s with @Setter", fileName, fieldName)
                        .isEqualTo(withoutLombokField.getElementType());
                assertThat(dataField.getElementType())
                        .as("Field type for %s.%s with @Data", fileName, fieldName)
                        .isEqualTo(withoutLombokField.getElementType());

                assertThat(getterSetterField.getAnnotations())
                        .as("Field annotations for %s.%s with @Getter;@Setter", fileName, fieldName)
                        .isEqualTo(expectedFieldAnnotations);
                assertThat(getterOnlyField.getAnnotations())
                        .as("Field annotations for %s.%s with @Getter", fileName, fieldName)
                        .isEqualTo(expectedGetterOnlyFieldAnnotations);
                assertThat(setterOnlyField.getAnnotations())
                        .as("Field annotations for %s.%s with @Setter", fileName, fieldName)
                        .isEqualTo(expectedSetterOnlyFieldAnnotations);

                boolean isPasswordField = withoutLombokClass.getMethodsByName("toString").stream()
                        .anyMatch(m -> m.getBody()
                                .map(b -> b.toString().contains("    " + fieldName + ": \").append(\"*\")"))
                                .orElse(false));
                NodeList<AnnotationExpr> expectedDataFieldAnnotations = new NodeList<>();
                if (isPasswordField) {
                    expectedDataFieldAnnotations.add(StaticJavaParser.parseAnnotation("@lombok.ToString.Exclude"));
                }
                for (AnnotationExpr ann : expectedFieldAnnotations) {
                    expectedDataFieldAnnotations.add(ann.clone());
                }
                assertThat(dataField.getAnnotations())
                        .as("Field annotations for %s.%s with @Data", fileName, fieldName)
                        .isEqualTo(expectedDataFieldAnnotations);

                withoutLombokField.setAnnotations(expectedFieldAnnotations);
                methodsToRemove.add(getter);
                methodsToRemove.add(setter);

                expectedGetterOnlyClass.getFieldByName(fieldName).orElseThrow()
                        .setAnnotations(expectedGetterOnlyFieldAnnotations);
                expectedGetterOnlyClass.getMethodsByName(getter.getNameAsString()).forEach(expectedGetterOnlyClass::remove);

                expectedSetterOnlyClass.getFieldByName(fieldName).orElseThrow()
                        .setAnnotations(expectedSetterOnlyFieldAnnotations);
                expectedSetterOnlyClass.getMethodsByName(setter.getNameAsString()).forEach(expectedSetterOnlyClass::remove);
            }

            // Remove getters, setters, and inherited fluent setters (omitted when @lombok.Setter is used)
            methodsToRemove.forEach(withoutLombokClass::remove);
            withoutLombokClass.getMethods().stream()
                    .filter(m -> m.getBody().map(b -> b.toString().contains("super.") && b.toString().contains("return this;")).orElse(false))
                    .collect(Collectors.toList())
                    .forEach(withoutLombokClass::remove);
            expectedSetterOnlyClass.getMethods().stream()
                    .filter(m -> m.getBody().map(b -> b.toString().contains("super.") && b.toString().contains("return this;")).orElse(false))
                    .collect(Collectors.toList())
                    .forEach(expectedSetterOnlyClass::remove);

            NodeList<AnnotationExpr> expectedDataClassAnnotations = new NodeList<>();
            expectedDataClassAnnotations.add(StaticJavaParser.parseAnnotation("@lombok.Data"));
            expectedDataClassAnnotations.addAll(withoutLombokClass.getAnnotations());
            assertThat(dataClass.getAnnotations())
                    .as("Class annotations of %s with @Data", fileName)
                    .isEqualTo(expectedDataClassAnnotations);

            // Prepend @lombok.Getter and/or @lombok.Setter to the normalized without-Lombok classes
            NodeList<AnnotationExpr> normalizedClassAnnotations = new NodeList<>();
            normalizedClassAnnotations.add(StaticJavaParser.parseAnnotation("@lombok.Getter"));
            normalizedClassAnnotations.add(StaticJavaParser.parseAnnotation("@lombok.Setter"));
            normalizedClassAnnotations.addAll(withoutLombokClass.getAnnotations());
            withoutLombokClass.setAnnotations(normalizedClassAnnotations);

            NodeList<AnnotationExpr> normalizedGetterOnlyAnnotations = new NodeList<>();
            normalizedGetterOnlyAnnotations.add(StaticJavaParser.parseAnnotation("@lombok.Getter"));
            normalizedGetterOnlyAnnotations.addAll(expectedGetterOnlyClass.getAnnotations());
            expectedGetterOnlyClass.setAnnotations(normalizedGetterOnlyAnnotations);

            NodeList<AnnotationExpr> normalizedSetterOnlyAnnotations = new NodeList<>();
            normalizedSetterOnlyAnnotations.add(StaticJavaParser.parseAnnotation("@lombok.Setter"));
            normalizedSetterOnlyAnnotations.addAll(expectedSetterOnlyClass.getAnnotations());
            expectedSetterOnlyClass.setAnnotations(normalizedSetterOnlyAnnotations);

            withoutLombokCu.getAllContainedComments().forEach(Comment::remove);
            expectedGetterOnlyCu.getAllContainedComments().forEach(Comment::remove);
            expectedSetterOnlyCu.getAllContainedComments().forEach(Comment::remove);
            getterSetterCu.getAllContainedComments().forEach(Comment::remove);
            getterOnlyCu.getAllContainedComments().forEach(Comment::remove);
            setterOnlyCu.getAllContainedComments().forEach(Comment::remove);

            assertThat(getterSetterCu)
                    .as("Normalized AST of %s should match @lombok.Getter;@lombok.Setter", fileName)
                    .isEqualTo(withoutLombokCu);
            assertThat(getterOnlyCu)
                    .as("Normalized AST of %s should match @lombok.Getter", fileName)
                    .isEqualTo(expectedGetterOnlyCu);
            assertThat(setterOnlyCu)
                    .as("Normalized AST of %s should match @lombok.Setter", fileName)
                    .isEqualTo(expectedSetterOnlyCu);
        }
    }

    @Test
    void testBuilderJavaSpring_noOptional() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/java/builder.yaml",
                SPRING_BOOT,
                Map.of(
                        GENERATE_BUILDERS, true,
                        SpringCodegen.OPENAPI_NULLABLE, false,
                        SpringCodegen.USE_OPTIONAL, false,
                        INTERFACE_ONLY, "true"
                )
        );

        JavaFileAssert.assertThat(files.get("Pet.java"))
                .fileContains("toBuilder()",
                        "builder()",
                        "public static class Builder {");
        JavaFileAssert.assertThat(files.get("Snake.java"))
                .fileContains("toBuilder()",
                        "builder()",
                        "public static class Builder extends Reptile.Builder {",
                        "return builder.copyOf(this);");
        JavaFileAssert.assertThat(files.get("SimpleObject.java"))
                .fileContains("public SimpleObject.Builder additionalProperties(Map<String, Integer> additionalProperties) {",
                        "SimpleObject.Builder nullableObject(String nullableObject) {",
                        "SimpleObject.Builder nb(BigDecimal nb) {")
                .fileDoesNotContain("SimpleObject.Builder nullableObject(JsonNullable<String> nullableObject) {");
    }

    /**
     * The copy path of the nested Builder (copyOf, reached from toBuilder()) carries the additionalProperties map of the
     * model, for a plain model, an allOf model whose member declares the map and an allOf model under a discriminator
     * parent.
     */
    @Test
    void testBuilderJavaSpringCopiesAdditionalProperties() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/allof-member-additional-properties.yaml",
                SPRING_BOOT,
                Map.of(
                        GENERATE_BUILDERS, true,
                        SpringCodegen.OPENAPI_NULLABLE, false,
                        INTERFACE_ONLY, "true"
                )
        );

        for (String model : List.of("PlainStr", "FlatInlineStr", "FlatRefStr", "ChildInlineStr", "ChildRefStr")) {
            String source = Files.readString(files.get(model + ".java").toPath());
            assertThat(methodBody(source, "protected Builder copyOf(" + model + " value)"))
                    .as("%s.Builder.copyOf", model)
                    .contains("dditionalProperties");
        }
    }

    /** The text of the method whose declaration starts with the signature, braces balanced. */
    private static String methodBody(String source, String signature) {
        int start = source.indexOf(signature);
        assertThat(start).as("%s is generated", signature).isNotNegative();
        int open = source.indexOf('{', start);
        int depth = 0;
        for (int i = open; i < source.length(); i++) {
            if (source.charAt(i) == '{') {
                depth++;
            } else if (source.charAt(i) == '}' && --depth == 0) {
                return source.substring(start, i + 1);
            }
        }
        throw new AssertionError("unbalanced braces after " + signature);
    }

    @Test
    void testBuilderJavaSpring_useOptional() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/java/builder.yaml",
                SPRING_BOOT,
                Map.of(
                        GENERATE_BUILDERS, true,
                        SpringCodegen.OPENAPI_NULLABLE, true,
                        SpringCodegen.USE_OPTIONAL, true,
                        INTERFACE_ONLY, "true"
                )
        );

        JavaFileAssert.assertThat(files.get("Pet.java"))
                .fileContains("toBuilder()",
                        "builder()",
                        "public static class Builder {");
        JavaFileAssert.assertThat(files.get("Snake.java"))
                .fileContains("toBuilder()",
                        "builder()",
                        "public static class Builder extends Reptile.Builder {",
                        "return builder.copyOf(this);");
        JavaFileAssert.assertThat(files.get("SimpleObject.java"))
                .fileContains("public SimpleObject.Builder additionalProperties(Map<String, Integer> additionalProperties) {",
                        "SimpleObject.Builder nullableObject(String nullableObject) {",
                        "SimpleObject.Builder nullableObject(JsonNullable<String> nullableObject) {",
                        "SimpleObject.Builder nb(BigDecimal nb) {");
    }

    @Test
    public void optionalListShouldBeEmpty() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_1/petstore.yaml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_CLOUD_LIBRARY);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.model");
        codegen.additionalProperties().put(CodegenConstants.API_NAME_SUFFIX, "Controller");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.controller");
        codegen.additionalProperties().put(CodegenConstants.MODEL_NAME_SUFFIX, "Dto");


        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("PetDto.java"))
                .fileContains("private List<@Valid TagDto> tags = new ArrayList<>();")
                .fileContains("private List<String> photoUrls = new ArrayList<>();");

    }

    @Test
    public void testCollectionTypesWithDefaults_issue_18102() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_1/java/issue_18102.yaml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_CLOUD_LIBRARY);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.model");
        codegen.additionalProperties().put(CodegenConstants.API_NAME_SUFFIX, "Controller");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.controller");
        codegen.additionalProperties().put(CodegenConstants.MODEL_NAME_SUFFIX, "Dto");
        codegen.setContainerDefaultToNull(true);


        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata and ↓ only generate models
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("PetDto.java"))
                .fileContains("private @Nullable List<@Valid TagDto> tags")
                .fileContains("private List<@Valid TagDto> tagsDefaultList = new ArrayList<>()")
                .fileContains("private @Nullable Set<@Valid TagDto> tagsUnique")
                .fileContains("private Set<@Valid TagDto> tagsDefaultSet = new LinkedHashSet<>();")
                .fileContains("private @Nullable List<String> stringList")
                .fileContains("private List<String> stringDefaultList = new ArrayList<>(Arrays.asList(\"A\", \"B\"));")
                .fileContains("private List<String> stringEmptyDefaultList = new ArrayList<>();")
                .fileContains("@Nullable Set<String> stringSet")
                .fileContains("private Set<String> stringDefaultSet = new LinkedHashSet<>(Arrays.asList(\"A\", \"B\"));")
                .fileContains("private Set<String> stringEmptyDefaultSet = new LinkedHashSet<>();")
                .fileContains("private String toIndentedString(@Nullable Object o)")
                .fileDoesNotContain("private List<@Valid TagDto> tags = new ArrayList<>()")
                .fileDoesNotContain("private Set<@Valid TagDto> tagsUnique = new LinkedHashSet<>()")
                .fileDoesNotContain("private List<String> stringList = new ArrayList<>()")
                .fileDoesNotContain("private Set<String> stringSet = new LinkedHashSet<>()");
    }

    @Test
    public void shouldGenerateOptionalParameterTypesWhenUsingOptionalAndDelegate_issue17768() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.USE_TAGS, "true");
        additionalProperties.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        additionalProperties.put(SpringCodegen.PERFORM_BEANVALIDATION, "true");
        additionalProperties.put(SpringCodegen.SPRING_CONTROLLER, "true");
        additionalProperties.put(CodegenConstants.SERIALIZATION_LIBRARY, "jackson");
        additionalProperties.put(SpringCodegen.USE_OPTIONAL, "true");
        additionalProperties.put(DELEGATE_PATTERN, "true");
        Map<String, File> files = generateFromContract("src/test/resources/bugs/issue_17768.yaml", SPRING_BOOT, additionalProperties);
        JavaFileAssert.assertThat(files.get("TestApiDelegate.java"))
                .assertMethod("updatePost")
                .assertParameter("updateRequest")
                .hasType("Optional<UpdateRequest>")
                .toMethod()
                .toFileAssert();
        JavaFileAssert.assertThat(files.get("TestApi.java"))
                .assertMethod("updatePost")
                .assertParameter("updateRequest")
                .hasType("Optional<UpdateRequest>")
                .toMethod()
                .toFileAssert();
    }

    @Test
    public void testEnumUnknownDefaultCaseDeserializationTrue_issue13241() throws IOException {

        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.additionalProperties().put(CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE, "true");

        Map<String, File> files = generateFiles(codegen, "src/test/resources/bugs/issue_13241.yaml");

        JavaFileAssert.assertThat(files.get("Color.java"))
                .assertMethod("fromValue").bodyContainsLines("return UNKNOWN_DEFAULT_OPEN_API");
    }

    @Test
    public void testEnumUnknownDefaultCaseDeserializationNotSet_issue13241() throws IOException {

        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        Map<String, File> files = generateFiles(codegen, "src/test/resources/bugs/issue_13241.yaml");

        JavaFileAssert.assertThat(files.get("Color.java"))
                .assertMethod("fromValue").bodyContainsLines("throw new IllegalArgumentException(\"Unexpected value '\" + value + \"'\");");
    }

    /**
     * General XML annotations test (both JAXB and Jackson)
     * <br>
     * Includes regression tests for:
     * - <a href="https://github.com/OpenAPITools/openapi-generator/issues/2417">Correct Jackson annotation when `wrapped: false`</a>
     */
    @Test
    void shouldGenerateCorrectXmlAnnotations() {
        // Arrange
        final CodegenConfigurator config = new CodegenConfigurator()
                .addAdditionalProperty(CodegenConstants.WITH_XML, true)
                .addGlobalProperty(CodegenConstants.MODELS, "Pet")
                .setGeneratorName("spring")
                .setInputSpec("src/test/resources/3_0/java/xml-annotations-test.yaml")
                .setLibrary(SPRING_BOOT)
                .setOutputDir(newTempFolder().toString());

        // Act
        final List<File> files = new DefaultGenerator().opts(config.toClientOptInput()).generate();

        // Assert
        JavaFileAssert.assertThat(files.get(0))
                .assertTypeAnnotations()
                .containsWithNameAndAttributes("JacksonXmlRootElement", Map.of("localName", "\"Pet\"", "namespace", "\"urn:jacksonxml\""))
                .containsWithNameAndAttributes("XmlRootElement", Map.of("name", "\"Pet\"", "namespace", "\"urn:jacksonxml\""))
                .containsWithNameAndAttributes("XmlAccessorType", Map.of("value", "XmlAccessType.FIELD"))
                .toType()

                // ↓ test custom-name on wrapper element (https://swagger.io/docs/specification/data-models/representing-xml/#:~:text=Use%20xml/name%20to%20give%20different%20names)
                .assertMethod("getTags")
                .doesNotHaveAnnotation("XmlAttribute")
                .hasAnnotation("XmlElement", Map.of("name", "\"Tag\""))
                .hasAnnotation("XmlElementWrapper", Map.of("name", "\"TagList\""))
                .hasAnnotation("JacksonXmlProperty", Map.of("localName", "\"Tag\""))
                .hasAnnotation("JacksonXmlElementWrapper", Map.of("localName", "\"TagList\"", "useWrapping", "true"))
                .toFileAssert()

                // ↓ custom internal xml-array element name, non-wrapped (1st example in https://spec.openapis.org/oas/v3.0.0#xml-arrays)
                .assertMethod("getFriends")
                .doesNotHaveAnnotation("XmlAttribute")
                .doesNotHaveAnnotation("XmlElementWrapper")
                .hasAnnotation("XmlElement", Map.of("name", "\"friend-pet\""))
                .hasAnnotation("JacksonXmlProperty", Map.of("localName", "\"friend-pet\""))
                .hasAnnotation("JacksonXmlElementWrapper", Map.of("useWrapping", "false"))
                .toFileAssert()

                // ↓ test custom element name (https://swagger.io/docs/specification/data-models/representing-xml/#:~:text=Change%20Element%20Names)
                .assertMethod("getStatus")
                .doesNotHaveAnnotation("XmlAttribute")
                .doesNotHaveAnnotation("XmlElementWrapper")
                .hasAnnotation("XmlElement", Map.of("name", "\"PetStatus\""))
                .doesNotHaveAnnotation("JacksonXmlElementWrapper")
                .hasAnnotation("JacksonXmlProperty", Map.of("localName", "\"PetStatus\""))
                .toFileAssert()

                // ↓ test same-name wrapping element (https://swagger.io/docs/specification/data-models/representing-xml/#:~:text=Wrapping%20Arrays)
                //   maps to 3rd example in https://spec.openapis.org/oas/v3.0.0#xml-arrays
                .assertMethod("getPhotoUrls")
                .doesNotHaveAnnotation("XmlAttribute")
                .hasAnnotation("XmlElement", Map.of("name", "\"photoUrls\""))
                .hasAnnotation("XmlElementWrapper", Map.of("name", "\"photoUrls\""))
                .hasAnnotation("JacksonXmlProperty", Map.of("localName", "\"photoUrls\""))
                .hasAnnotation("JacksonXmlElementWrapper", Map.of("localName", "\"photoUrls\"", "useWrapping", "true"))
                .toFileAssert()

                // ↓ test attribute generation (https://swagger.io/docs/specification/data-models/representing-xml/#:~:text=Convert%20Property%20to%20an%20Attribute)
                .assertMethod("getName")
                .doesNotHaveAnnotation("XmlElement")
                .doesNotHaveAnnotation("XmlElementWrapper")
                .hasAnnotation("XmlAttribute", Map.of("name", "\"name\""))
                .doesNotHaveAnnotation("JacksonXmlElementWrapper")
                .hasAnnotation("JacksonXmlProperty", Map.of("isAttribute", "true", "localName", "\"name\""))
                .toFileAssert()

                // ↓ test XML namespace and prefix (https://swagger.io/docs/specification/data-models/representing-xml/#:~:text=Prefixes%20and%20Namespaces)
                .assertMethod("getId")
                .doesNotHaveAnnotation("XmlAttribute")
                .doesNotHaveAnnotation("XmlElementWrapper")
                .hasAnnotation("XmlElement", Map.of("name", "\"id\"", "namespace", "\"http://example.com/schema\""))
                .doesNotHaveAnnotation("JacksonXmlElementWrapper")
                .hasAnnotation("JacksonXmlProperty", Map.of("localName", "\"id\"", "namespace", "\"http://example.com/schema\""))
                .toFileAssert()

                // ↓ external xml-array element name only (last example in https://spec.openapis.org/oas/v3.0.0#xml-arrays)
                .assertMethod("getFoods")
                .doesNotHaveAnnotation("XmlAttribute")
                .hasAnnotation("XmlElement", Map.of("name", "\"yummy-yummy\""))
                .hasAnnotation("XmlElementWrapper", Map.of("name", "\"yummy-yummy\""))
                .hasAnnotation("JacksonXmlProperty", Map.of("localName", "\"yummy-yummy\""))
                .hasAnnotation("JacksonXmlElementWrapper", Map.of("localName", "\"yummy-yummy\""))
                .toFileAssert()

                // ↓ internal xml-array element name (4th example in https://spec.openapis.org/oas/v3.0.0#xml-arrays)
                .assertMethod("getColors")
                .doesNotHaveAnnotation("XmlAttribute")
                .hasAnnotation("XmlElement", Map.of("name", "\"color\""))
                .hasAnnotation("XmlElementWrapper", Map.of("name", "\"colors\""))
                .hasAnnotation("JacksonXmlProperty", Map.of("localName", "\"color\""))
                .hasAnnotation("JacksonXmlElementWrapper", Map.of("localName", "\"colors\""))
                .toFileAssert()

                // ↓ ignored external xml-array element name, non-wrapped (2nd example in https://spec.openapis.org/oas/v3.0.0#xml-arrays)
                .assertMethod("getCategories")
                .doesNotHaveAnnotation("XmlAttribute")
                .doesNotHaveAnnotation("XmlElementWrapper")
                .hasAnnotation("XmlElement", Map.of("name", "\"Category\""))
                .hasAnnotation("JacksonXmlProperty", Map.of("localName", "\"Category\""))
                // ↓ specific regression test for #2417: (useWrapping=false) needs to be present
                .hasAnnotation("JacksonXmlElementWrapper", Map.of("useWrapping", "false"))
                .toFileAssert()

                // ↓ test custom-name on wrapper AND children (https://swagger.io/docs/specification/data-models/representing-xml/#:~:text=Use%20xml/name%20to%20give%20different%20names)
                //   maps to 5th example in https://spec.openapis.org/oas/v3.0.0#xml-arrays
                .assertMethod("getActivities")
                .doesNotHaveAnnotation("XmlAttribute")
                .hasAnnotation("XmlElement", Map.of("name", "\"item\""))
                .hasAnnotation("XmlElementWrapper", Map.of("name", "\"activities-array\""))
                .hasAnnotation("JacksonXmlProperty", Map.of("localName", "\"item\""))
                .hasAnnotation("JacksonXmlElementWrapper", Map.of("localName", "\"activities-array\""));
    }

    /**
     * Regression test for <a href="https://github.com/OpenAPITools/openapi-generator/issues/12804">#12804</a>
     */
    @Test
    public void shouldGenerateSingleDeprecatedAnnotation() {
        final var tempDir = TestUtils.newTempFolder();
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .addAdditionalProperty(GENERATE_BUILDERS, true)
                .addGlobalProperty(CodegenConstants.MODELS, "Pet")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setGeneratorName("spring")
                .setOutputDir(tempDir.toString());

        new DefaultGenerator().opts(configurator.toClientOptInput()).generate();

        JavaFileAssert.assertThat(tempDir.resolve("src/main/java/org/openapitools/model/Pet.java"))
                .assertInnerClass("Builder")
                .assertMethod("status").hasAnnotation("Deprecated")
                .toInnerClassAssert()
                .assertMethod("build")
                .doesNotHaveAnnotation("Deprecated");
    }

    @Test
    public void shouldAnnotateNonRequiredFieldsAsNullable() throws IOException {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setGenerateConstructorWithAllArgs(true);

        Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/nullable-annotation.yaml");
        var file = files.get("Item.java");

        JavaFileAssert.assertThat(file)
                .assertProperty("mandatoryName")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("optionalDescription")
                .hasAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("optionalOneWithDefault")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("nullableStr")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("mandatoryContainer")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("optionalContainer")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("optionalContainerWithDefault")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("nullableContainer")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .fileContains(
                        "public Item(" +
                                "String mandatoryName," +
                                " @Nullable String optionalDescription," +
                                " String optionalOneWithDefault," +
                                " String nullableStr," +
                                " List<String> mandatoryContainer," +
                                " List<String> optionalContainer," +
                                " List<String> optionalContainerWithDefault," +
                                " List<String> nullableContainer)"
                );
    }

    @Test
    public void shouldAnnotateNonRequiredFieldsAsNullableWhenSetContainerDefaultToNull() throws IOException {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setGenerateConstructorWithAllArgs(true);
        codegen.setContainerDefaultToNull(true);

        Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/nullable-annotation.yaml");
        var file = files.get("Item.java");

        JavaFileAssert.assertThat(file)
                .assertProperty("mandatoryContainer")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("optionalContainer")
                .hasAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("optionalContainerWithDefault")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("nullableContainer")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .fileContains(
                        ", List<String> mandatoryContainer," +
                                " @Nullable List<String> optionalContainer," +
                                " List<String> optionalContainerWithDefault," +
                                " List<String> nullableContainer)"
                );
    }

    @Test
    public void shouldNotAnnotateNonRequiredFieldsAsNullableWhileUseOptional() throws IOException {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setGenerateConstructorWithAllArgs(true);
        codegen.setUseOptional(true);

        Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/nullable-annotation.yaml");
        var file = files.get("Item.java");

        JavaFileAssert.assertThat(file)
                .assertProperty("mandatoryName")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("optionalDescription")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("optionalOneWithDefault")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("nullableStr")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .fileContains(
                        "public Item(String mandatoryName, String optionalDescription," +
                                " String optionalOneWithDefault, String nullableStr"
                );
    }

    @Test
    public void shouldAnnotateNonRequiredFieldsAsNullableWhileNotUsingOpenApiNullableAndContainerDefaultToNullSet() throws IOException {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setGenerateConstructorWithAllArgs(true);
        codegen.setOpenApiNullable(false);
        codegen.setContainerDefaultToNull(true);

        Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/nullable-annotation.yaml");
        var file = files.get("Item.java");

        JavaFileAssert.assertThat(file)
                .assertProperty("mandatoryName")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("optionalDescription")
                .hasAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("optionalOneWithDefault")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("nullableStr")
                .hasAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("mandatoryContainer")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("optionalContainer")
                .hasAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("optionalContainerWithDefault")
                .doesNotHaveAnnotation("Nullable");
        JavaFileAssert.assertThat(file)
                .assertProperty("nullableContainer")
                .hasAnnotation("Nullable");

        JavaFileAssert.assertThat(file)
                .fileContains(
                        " List<String> mandatoryContainer," +
                                " @Nullable List<String> optionalContainer," +
                                " List<String> optionalContainerWithDefault," +
                                " @Nullable List<String> nullableContainer)"
                );
    }

    @Test
    public void shouldNotAcceptNullValues() throws IOException {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setUseSpringBoot3(true);
        codegen.setUseOptional(true);
        codegen.setOptionalAcceptNullable(false);

        Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/petstore.yaml");
        var file = files.get("Category.java");

        JavaFileAssert.assertThat(file)
                .fileContains(
                        "this.name = Optional.of(name);"
                );
        JavaFileAssert.assertThat(file)
                .fileDoesNotContain(
                        "this.name = Optional.ofNullable(name);"
                );
    }

    @Test
    public void shouldAcceptNullValues() throws IOException {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setUseSpringBoot3(true);
        codegen.setUseOptional(true);
        //codegen.setOptionalAcceptNullable(true); // default to true

        Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/petstore.yaml");
        var file = files.get("Category.java");

        JavaFileAssert.assertThat(file)
                .fileContains(
                        "this.name = Optional.ofNullable(name);"
                );
        JavaFileAssert.assertThat(file)
                .fileDoesNotContain(
                        "this.name = Optional.of(name);"
                );
    }

    @Test
    public void testEnumWithImplements() {
        final Path output = newTempFolder();
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/enum-implements.yaml");
        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.toString());

        Map<String, File> files = new DefaultGenerator().opts(new ClientOptInput().openAPI(openAPI).config(codegen))
                .generate().stream().collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("Type.java")).fileContains("Type implements java.io.Serializable {");
    }

    @Test
    public void givenMultipartForm_whenGenerateUsingOptional_thenParameterAreCreatedAsOptional() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/spring/issue_9530.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(SpringCodegen.USE_OPTIONAL, "true");
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);


        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        generator.opts(input).generate();

        assertFileContains(Paths.get(outputPath + "/src/main/java/org/openapitools/api/PetApi.java"),
                // an Optional-wrapped scalar carries no cascade target, so no @Valid (avoids HV000271 on Optional)
                "@RequestParam(value = \"additionalMetadata\", required = false) Optional<String> additionalMetadata",
                "@Valid @RequestParam(value = \"length\", required = true) Integer length");
    }

    @Test
    public void shouldEnableBuiltInValidationOptionWhenSetToTrue() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setUseSpringBoot3(true);
        codegen.setUseOptional(true);
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, true);
        codegen.additionalProperties().put(SpringCodegen.USE_SPRING_BUILT_IN_VALIDATION, true);

        Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/petstore.yaml");
        var file = files.get("UserApi.java");

        JavaFileAssert.assertThat(file)
                .hasNoImports("org.springframework.validation.annotation.Validated")
                .assertTypeAnnotations()
                .doesNotContainWithName("Validated");
    }

    @Test
    public void shouldDisableBuiltInValidationOptionWhenSetToFalse() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setUseSpringBoot3(true);
        codegen.setUseOptional(true);
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, true);
        codegen.additionalProperties().put(SpringCodegen.USE_SPRING_BUILT_IN_VALIDATION, false);

        Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/petstore.yaml");
        var file = files.get("UserApi.java");

        JavaFileAssert.assertThat(file)
                .hasImports("org.springframework.validation.annotation.Validated")
                .assertTypeAnnotations()
                .containsWithName("Validated");
    }

    @Test
    public void shouldDisableBuiltInValidationOptionByDefault() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setUseSpringBoot3(true);
        codegen.setUseOptional(true);
        codegen.additionalProperties().put(SpringCodegen.USE_BEANVALIDATION, true);

        Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/petstore.yaml");
        var file = files.get("UserApi.java");

        JavaFileAssert.assertThat(file)
                .hasImports("org.springframework.validation.annotation.Validated")
                .assertTypeAnnotations()
                .containsWithName("Validated");
    }

    @Test
    public void testExampleAnnotationGeneration_issue17610() throws IOException {
        final Map<String, File> generatedCodeFiles = generateFromContract("src/test/resources/3_0/spring/api-response-examples_issue17610.yaml", SPRING_BOOT);

        JavaFileAssert.assertThat(generatedCodeFiles.get("DogsApi.java"))
                .assertMethod("createDog")
                .assertMethodAnnotations()
                .recursivelyContainsWithName("ExampleObject");
    }

    @Test
    public void testExampleAnnotationGeneration_issue17610_2() throws IOException {
        final Map<String, File> generatedCodeFiles = generateFromContract("src/test/resources/3_0/spring/petstore_with_api_response_examples.yaml", SPRING_BOOT);

        JavaFileAssert.assertThat(generatedCodeFiles.get("PetApi.java"))
                .assertMethod("addPet")
                .assertMethodAnnotations()
                .recursivelyContainsWithName("ExampleObject")
                .toMethod().toFileAssert()
                .assertMethod("findPetsByStatus")
                .assertMethodAnnotations()
                .recursivelyContainsWithName("ExampleObject");
    }

    @Test
    public void testEnumFieldShouldBeFinal_issue21018() throws IOException {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        Map<String, File> files = generateFiles(codegen, "src/test/resources/bugs/issue_21018.yaml");

        JavaFileAssert.assertThat(files.get("SomeEnum.java"))
                .fileContains("private final String value;");

        JavaFileAssert.assertThat(files.get("SomeObject.java"))
                .fileContains("private final String value");
    }

    @Test
    public void testCollectionTypesWithDefaults_issue_collection() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/java/issue_collection.yaml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_CLOUD_LIBRARY);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.model");
        codegen.additionalProperties().put(CodegenConstants.API_NAME_SUFFIX, "Controller");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.controller");
        codegen.additionalProperties().put(CodegenConstants.MODEL_NAME_SUFFIX, "Dto");
        codegen.additionalProperties().put("defaultToEmptyContainer", "array");

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("PetDto.java"))
                .fileContains("private @Nullable List<@Valid TagDto> tags;")
                .fileContains("private List<@Valid TagDto> tagsRequiredList = new ArrayList<>();")
                .fileContains("private @Nullable List<String> stringList;")
                .fileContains("private List<String> stringRequiredList = new ArrayList<>();");
    }

    @Test
    public void testDefaultForRequiredNonNullableMap() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/java/issue_21890.yaml", null, new ParseOptions()).getOpenAPI();
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put("defaultToEmptyContainer", "map");

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(files.get("Pet.java"))
                .fileContains("private Map<String, String> requiredNonNullableMap = new HashMap<>();");
    }

    @Test
    public void testGenericReturnTypeWhenUsingResponseEntity_issue1096() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.USE_RESPONSE_ENTITY, "true");
        additionalProperties.put(SpringCodegen.GENERATE_GENERIC_RESPONSE_ENTITY, "true");
        additionalProperties.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        additionalProperties.put(CodegenConstants.MODEL_TESTS, "false");
        additionalProperties.put(CodegenConstants.MODEL_DOCS, "false");
        additionalProperties.put(CodegenConstants.APIS, "true");
        additionalProperties.put(CodegenConstants.SUPPORTING_FILES, "false");

        Map<String, File> files = generateFromContract("src/test/resources/3_0/petstore.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("getPetById").hasReturnType("ResponseEntity<?>")
                .toFileAssert()
                .assertMethod("findPetsByStatus").hasReturnType("ResponseEntity<?>");
    }

    @Test
    public void testGenericReturnTypeWhenNotUsingResponseEntity_issue1096() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.USE_RESPONSE_ENTITY, "false");
        additionalProperties.put(SpringCodegen.GENERATE_GENERIC_RESPONSE_ENTITY, "true");
        additionalProperties.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        additionalProperties.put(CodegenConstants.MODEL_TESTS, "false");
        additionalProperties.put(CodegenConstants.MODEL_DOCS, "false");
        additionalProperties.put(CodegenConstants.APIS, "true");
        additionalProperties.put(CodegenConstants.SUPPORTING_FILES, "false");

        Map<String, File> files = generateFromContract("src/test/resources/3_0/petstore.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("getPetById").hasReturnType("Pet")
                .toFileAssert()
                .assertMethod("findPetsByStatus").hasReturnType("List<@Valid Pet>");
    }

    @Test
    public void testHasRestControllerDoesNotHaveController_issue21156() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_1/issue_21156.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.setLibrary("spring-boot");

        codegen.additionalProperties().put(INTERFACE_ONLY, "false");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(SPRING_CONTROLLER, "true");
        codegen.additionalProperties().put(RETURN_SUCCESS_CODE, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("TestApiDelegate.java"));
        javaFileAssert
                .hasImports("java.util.concurrent.atomic.AtomicInteger");
    }

    @Test
    public void testOneOfInterfaceWithAnnotation() throws IOException {
        final Map<String, File> files = generateFromContract("src/test/resources/3_0/java/oneOf-with-annotations.yaml", SPRING_BOOT);
        JavaFileAssert.assertThat(files.get("Fruit.java"))
                .isInterface()
                .assertTypeAnnotations().containsWithName("SuppressWarnings");
    }

    @Test
    public void testAllOfClassWithAnnotations() throws IOException {
        final Map<String, File> files = generateFromContract("src/test/resources/3_0/java/allOf-with-annotations.yaml", SPRING_BOOT);
        JavaFileAssert.assertThat(files.get("Cat.java"))
                .isNormalClass()
                .assertTypeAnnotations().containsWithName("SuppressWarnings");
        JavaFileAssert.assertThat(files.get("Dog.java"))
                .isNormalClass()
                .assertTypeAnnotations()
                .containsWithName("SuppressWarnings")
                .containsWithName("Deprecated");
        JavaFileAssert.assertThat(files.get("Dog.java"))
                .assertProperty("breed")
                .assertPropertyAnnotations()
                .containsWithName("SuppressWarnings")
                .containsWithName("Deprecated");
        JavaFileAssert.assertThat(files.get("Bird.java"))
                .isNormalClass()
                .assertTypeAnnotations()
                .containsWithName("SuppressWarnings")
                .containsWithName("Deprecated");
        JavaFileAssert.assertThat(files.get("Fish.java"))
                .isNormalClass()
                .assertTypeAnnotations().containsWithName("Deprecated");
        JavaFileAssert.assertThat(files.get("DefaultApi.java"))
                .assertMethod("getDog")
                .assertMethodAnnotations()
                .containsWithName("SuppressWarnings")
                .containsWithName("Deprecated")
                .toMethod()
                .assertParameter("includeDetails")
                .assertParameterAnnotations()
                .containsWithName("SuppressWarnings")
                .containsWithName("Deprecated");
    }

    @Test
    public void testApiVersion() throws IOException {
        final Map<String, File> files = generateFromContract("src/test/resources/3_0/spring/apiVersion.yaml", SPRING_BOOT,
                Map.of(SpringCodegen.SPRING_API_VERSION, "v1",
                        USE_TAGS, true));
        JavaFileAssert.assertThat(files.get("TestApi.java"))
                .assertMethod("getVersions")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("RequestMapping", Map.of("version", "\"v1\""))
                .toMethod().toFileAssert()

                .assertMethod("getOverrides")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("RequestMapping", Map.of("version", "\"2+\""))
                .toMethod().toFileAssert()

                .assertMethod("getNones")
                .assertMethodAnnotations()
                .containsWithNameAndDoesNotContainAttributes("RequestMapping", List.of("version"));
    }

    @Test
    public void testXSizeMessage_length() throws IOException {
        final Map<String, File> files = generateFromContract("src/test/resources/3_0/error-message-for-size-max-min.yaml", SPRING_BOOT);
        JavaFileAssert.assertThat(files.get("TestApi.java"))
                .assertMethod("lengthTest")
                .assertParameter("word")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Size", ImmutableMap.of(
                        "max", "10",
                        "message", "\"Must be max 10 characters\""
                ))
                .toParameter()
                .toMethod()
                .assertParameter("token")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Size", ImmutableMap.of(
                        "min", "1",
                        "message", "\"Must not be empty\""
                ))
                .toParameter()
                .toMethod()
                .assertParameter("clientId")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Size", ImmutableMap.of(
                        "min", "3",
                        "max", "5",
                        "message", "\"Must be between 3 and 5 characters\""
                ));
        JavaFileAssert.assertThat(files.get("LengthTest.java"))
                .assertMethod("getField1")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("Size", ImmutableMap.of(
                        "max", "10",
                        "message", "\"Must be max 10 characters\""
                ))
                .toMethod()
                .toFileAssert()
                .assertMethod("getField2")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("Size", ImmutableMap.of(
                        "min", "1",
                        "message", "\"Must not be empty\""
                ))
                .toMethod()
                .toFileAssert()
                .assertMethod("getField3")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("Size", ImmutableMap.of(
                        "min", "3",
                        "max", "5",
                        "message", "\"Must be between 3 and 5 characters\""
                ))
                .toMethod()
                .toFileAssert()
                .assertMethod("getField4")
                .assertMethodAnnotations()
                .containsWithNameAndDoesNotContainAttributes("Size", List.of("message"))
                .toMethod()
                .toFileAssert()
                .assertMethod("getField5")
                .assertMethodAnnotations()
                .containsWithNameAndDoesNotContainAttributes("Size", List.of("message"))
                .toMethod()
                .toFileAssert()
                .assertMethod("getField6")
                .assertMethodAnnotations()
                .containsWithNameAndDoesNotContainAttributes("Size", List.of("message"));
    }

    @Test
    public void testXSizeMessage_size() throws IOException {
        final Map<String, File> files = generateFromContract("src/test/resources/3_0/error-message-for-size-max-min.yaml", SPRING_BOOT);
        JavaFileAssert.assertThat(files.get("TestApi.java"))
                .assertMethod("sizeTest")
                .assertParameter("values")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Size", ImmutableMap.of(
                        "max", "10",
                        "message", "\"Must be max 10 elements\""
                ))
                .toParameter()
                .toMethod()
                .assertParameter("tokens")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Size", ImmutableMap.of(
                        "min", "1",
                        "message", "\"Must not be empty\""
                ))
                .toParameter()
                .toMethod()
                .assertParameter("clientIds")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Size", ImmutableMap.of(
                        "min", "3",
                        "max", "5",
                        "message", "\"Must be between 3 and 5 elements\""
                ));
        JavaFileAssert.assertThat(files.get("SizeTest.java"))
                .assertMethod("getField1")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("Size", ImmutableMap.of(
                        "max", "10",
                        "message", "\"Must be max 10 elements\""
                ))
                .toMethod()
                .toFileAssert()
                .assertMethod("getField2")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("Size", ImmutableMap.of(
                        "min", "1",
                        "message", "\"Must not be empty\""
                ))
                .toMethod()
                .toFileAssert()
                .assertMethod("getField3")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("Size", ImmutableMap.of(
                        "min", "3",
                        "max", "5",
                        "message", "\"Must be between 3 and 5 elements\""
                ))
                .toMethod()
                .toFileAssert()
                .assertMethod("getField4")
                .assertMethodAnnotations()
                .containsWithNameAndDoesNotContainAttributes("Size", List.of("message"))
                .toMethod()
                .toFileAssert()
                .assertMethod("getField5")
                .assertMethodAnnotations()
                .containsWithNameAndDoesNotContainAttributes("Size", List.of("message"))
                .toMethod()
                .toFileAssert()
                .assertMethod("getField6")
                .assertMethodAnnotations()
                .containsWithNameAndDoesNotContainAttributes("Size", List.of("message"));
    }

    @Test
    public void testXMinimumMessageAndXMaximumMessage_decimal() throws IOException {
        final Map<String, File> files = generateFromContract("src/test/resources/3_0/error-message-for-size-max-min.yaml", SPRING_BOOT);
        JavaFileAssert.assertThat(files.get("TestApi.java"))
                .assertMethod("minmaxNumberTest")
                .assertParameter("number")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("DecimalMin", ImmutableMap.of(
                        "value", "\"0.1\"",
                        "message", "\"Must be positive\""
                ))
                .containsWithNameAndAttributes("DecimalMax", ImmutableMap.of(
                        "value", "\"99.9\"",
                        "message", "\"Must be less than 100\""
                ))
                .toParameter()
                .toMethod()
                .assertParameter("token")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("DecimalMin", ImmutableMap.of(
                        "value", "\"0.1\"",
                        "message", "\"Must be positive\""
                ))
                .containsWithNameAndAttributes("DecimalMax", ImmutableMap.of(
                        "value", "\"99.9\"",
                        "message", "\"Must be less than 100\""
                ))
                .toParameter()
                .toMethod()
                .assertParameter("clientNumber")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("DecimalMin", ImmutableMap.of(
                        "value", "\"0.1\"",
                        "message", "\"Must be positive\""
                ))
                .containsWithNameAndAttributes("DecimalMax", ImmutableMap.of(
                        "value", "\"99.9\"",
                        "message", "\"Must be less than 100\""
                ));
        JavaFileAssert.assertThat(files.get("NumberTest.java"))
                .assertMethod("getField1")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("DecimalMin", ImmutableMap.of(
                        "value", "\"0.1\"",
                        "message", "\"Must be positive\""
                ))
                .containsWithNameAndAttributes("DecimalMax", ImmutableMap.of(
                        "value", "\"99.9\"",
                        "message", "\"Must be less than 100\""
                ))
                .toMethod()
                .toFileAssert()
                .assertMethod("getField2")
                .assertMethodAnnotations()
                .containsWithNameAndDoesNotContainAttributes("DecimalMin", List.of("message"))
                .containsWithNameAndDoesNotContainAttributes("DecimalMax", List.of("message"));
    }

    @Test
    public void testXMinimumMessageAndXMaximumMessage_integer() throws IOException {
        final Map<String, File> files = generateFromContract("src/test/resources/3_0/error-message-for-size-max-min.yaml", SPRING_BOOT);
        JavaFileAssert.assertThat(files.get("TestApi.java"))
                .assertMethod("minmaxIntegerTest")
                .assertParameter("number")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Min", ImmutableMap.of(
                        "value", "1",
                        "message", "\"Must be positive\""
                ))
                .containsWithNameAndAttributes("Max", ImmutableMap.of(
                        "value", "99",
                        "message", "\"Must be less than 100\""
                ))
                .toParameter()
                .toMethod()
                .assertParameter("token")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Min", ImmutableMap.of(
                        "value", "1",
                        "message", "\"Must be positive\""
                ))
                .containsWithNameAndAttributes("Max", ImmutableMap.of(
                        "value", "99",
                        "message", "\"Must be less than 100\""
                ))
                .toParameter()
                .toMethod()
                .assertParameter("clientNumber")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Min", ImmutableMap.of(
                        "value", "1",
                        "message", "\"Must be positive\""
                ))
                .containsWithNameAndAttributes("Max", ImmutableMap.of(
                        "value", "99",
                        "message", "\"Must be less than 100\""
                ));
        JavaFileAssert.assertThat(files.get("IntegerTest.java"))
                .assertMethod("getField1")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("Min", ImmutableMap.of(
                        "value", "1",
                        "message", "\"Must be positive\""
                ))
                .containsWithNameAndAttributes("Max", ImmutableMap.of(
                        "value", "99",
                        "message", "\"Must be less than 100\""
                ))
                .toMethod()
                .toFileAssert()
                .assertMethod("getField2")
                .assertMethodAnnotations()
                .containsWithNameAndDoesNotContainAttributes("Min", List.of("message"))
                .containsWithNameAndDoesNotContainAttributes("Max", List.of("message"));
    }

    @Test
    public void testXMinimumMessageAndXMaximumMessage_long() throws IOException {
        final Map<String, File> files = generateFromContract("src/test/resources/3_0/error-message-for-size-max-min.yaml", SPRING_BOOT);
        JavaFileAssert.assertThat(files.get("TestApi.java"))
                .assertMethod("minmaxLongTest")
                .assertParameter("number")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Min", ImmutableMap.of(
                        "value",  "1L",
                        "message", "\"Must be positive\""
                ))
                .containsWithNameAndAttributes("Max", ImmutableMap.of(
                        "value",  "99L",
                        "message", "\"Must be less than 100\""
                ))
                .toParameter()
                .toMethod()
                .assertParameter("token")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Min", ImmutableMap.of(
                        "value",  "1L",
                        "message", "\"Must be positive\""
                ))
                .containsWithNameAndAttributes("Max", ImmutableMap.of(
                        "value",  "99L",
                        "message", "\"Must be less than 100\""
                ))
                .toParameter()
                .toMethod()
                .assertParameter("clientNumber")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Min", ImmutableMap.of(
                        "value",  "1L",
                        "message", "\"Must be positive\""
                ))
                .containsWithNameAndAttributes("Max", ImmutableMap.of(
                        "value",  "99L",
                        "message", "\"Must be less than 100\""
                ));
        JavaFileAssert.assertThat(files.get("LongTest.java"))
                .assertMethod("getField1")
                .assertMethodAnnotations()
                .containsWithNameAndAttributes("Min", ImmutableMap.of(
                        "value",  "1L",
                        "message", "\"Must be positive\""
                ))
                .containsWithNameAndAttributes("Max", ImmutableMap.of(
                        "value",  "99L",
                        "message", "\"Must be less than 100\""
                ))
                .toMethod()
                .toFileAssert()
                .assertMethod("getField2")
                .assertMethodAnnotations()
                .containsWithNameAndDoesNotContainAttributes("Min", List.of("message"))
                .containsWithNameAndDoesNotContainAttributes("Max", List.of("message"));
    }

    @Test
    public void annotationLibraryDoesNotCauseImportConflictsInSpring() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put("documentationProvider", "source");
        properties.put("annotationLibrary", "none");

        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/java/native/issue21991.yaml");

        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SPRING_BOOT);
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().putAll(properties);

        ClientOptInput input = new ClientOptInput()
            .openAPI(openAPI)
            .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();

        Map<String, File> files = generator.opts(input).generate().stream()
            .collect(Collectors.toMap(File::getName, Function.identity()));

        File apiFile = files.get("Schema.java");
        assertNotNull(apiFile);

        JavaFileAssert.assertThat(apiFile).fileDoesNotContain(
            "import io.swagger.v3.oas.annotations.media.Schema;"
        );
    }

    @Test
    public void annotationLibraryDoesNotCauseImportConflictsInSpringWithAnnotationLibrary() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put("documentationProvider", "source");
        properties.put("annotationLibrary", "swagger2");

        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/java/native/issue21991.yaml");

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setLibrary(SPRING_BOOT);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().putAll(properties);

        ClientOptInput input = new ClientOptInput()
            .openAPI(openAPI)
            .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();

        Map<String, File> files = generator.opts(input).generate().stream()
            .collect(Collectors.toMap(File::getName, Function.identity()));

        File apiFile = files.get("Schema.java");
        assertNotNull(apiFile);

        JavaFileAssert.assertThat(apiFile).fileContains(
            "import io.swagger.v3.oas.annotations.media.Schema;"
        );
    }

    @Test
    public void testExtensionsOnSchema_issue9183() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/issue_9138_resolve_extensions_on_schema.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.DATE_LIBRARY, "java8-localdatetime");
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "false");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(USE_BEANVALIDATION, "true");
        codegen.additionalProperties().put(PERFORM_BEANVALIDATION, "true");
        codegen.additionalProperties().put(REQUEST_MAPPING_OPTION, "api_interface");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert javaFileAssert = JavaFileAssert.assertThat(files.get("TestApi.java"));
        javaFileAssert
                .assertMethod("_postToTest")
                .assertParameter("groupObj")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Pattern", ImmutableMap.of(
                        "regexp", "\"[a-zA-Z]\"",
                        "message", "\"Only letters\""
                                                                         ))
                .toParameter()
                .toMethod()
                .assertParameter("token")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("Pattern", ImmutableMap.of(
                        "regexp", "\"[0-9a-fA-F]\"",
                        "message", "\"Only numbers and letters a-f\""
                                                                         ));
    }

    @Test
    public void shouldAddNullableImportForArrayTypeModels() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec(
                "src/test/resources/3_0/spring/petstore-with-fake-endpoints-models-for-testing-with-spring-pageable.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(CodegenConstants.GENERATE_ALIAS_AS_MODEL, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "true");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        // AnimalFarm is an array-type model with no properties (issue #22788)
        JavaFileAssert.assertThat(files.get("AnimalFarm.java"))
                .hasImports("org.springframework.lang.Nullable");
        JavaFileAssert.assertThat(files.get("Pet.java"))
                .hasImports("org.springframework.lang.Nullable");
    }

    @Test
    public void testClientRegistrationIdAnnotation() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary("spring-http-interface");
        codegen.setUseSpringBoot4(true);
        codegen.setClientRegistrationId("my-oauth-client");

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/petstore.yaml");

        // Check that the @ClientRegistrationId annotation is generated at class level
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .hasImports("org.springframework.security.oauth2.client.annotation.ClientRegistrationId")
                .assertTypeAnnotations()
                .containsWithNameAndAttributes("ClientRegistrationId", ImmutableMap.of("value", "\"my-oauth-client\""));
    }

    @Test
    public void testPathConstantGeneratedForSpringHttpInterfaceLibrary() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary("spring-http-interface");

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/petstore.yaml");

        // Check that the path constant field is generated
        JavaFileAssert.assertThat(files.get("PetApi.java"))
            .fileContains("String PATH_GET_PET_BY_ID = \"/pet/{petId}\";");

        // Check that @HttpExchange's value attribute reuses the constant instead of a hardcoded path
        JavaFileAssert.assertThat(files.get("PetApi.java"))
            .assertMethod("getPetById")
            .assertMethodAnnotations()
            .containsWithNameAndAttributes("HttpExchange", ImmutableMap.of("value", "PetApi.PATH_GET_PET_BY_ID"));
    }

    @Test
    public void testHttpInterfacesAbstractConfiguratorIsGenerated() throws IOException {
        final SpringCodegen defaultConfiguratorCodegen = new SpringCodegen();
        defaultConfiguratorCodegen.setLibrary(SPRING_HTTP_INTERFACE);
        defaultConfiguratorCodegen.setUseSpringBoot3(true);

        final Map<String, File> defaultConfiguratorFiles = generateFiles(
                defaultConfiguratorCodegen, "src/test/resources/3_0/petstore.yaml");

        assertGeneratedAnnotation(defaultConfiguratorFiles.get("HttpInterfacesAbstractConfigurator.java"));

        final SpringCodegen proxyFactoryConfiguratorCodegen = new SpringCodegen();
        proxyFactoryConfiguratorCodegen.setLibrary(SPRING_HTTP_INTERFACE);
        proxyFactoryConfiguratorCodegen.setUseSpringBoot3(true);
        proxyFactoryConfiguratorCodegen.setUseHttpServiceProxyFactoryInterfacesConfigurator(true);

        final Map<String, File> proxyFactoryConfiguratorFiles = generateFiles(
                proxyFactoryConfiguratorCodegen, "src/test/resources/3_0/petstore.yaml");

        assertGeneratedAnnotation(proxyFactoryConfiguratorFiles.get("HttpInterfacesAbstractConfigurator.java"));
    }

    private void assertGeneratedAnnotation(File file) {
        JavaFileAssert.assertThat(file)
                .hasImports("jakarta.annotation.Generated")
                .assertTypeAnnotations()
                .containsWithNameAndAttributes("Generated", ImmutableMap.of(
                        "value", "\"org.openapitools.codegen.languages.SpringCodegen\""
                ));
    }

    @Test
    public void testClientRegistrationIdAnnotationNotPresentWhenNotConfigured() throws IOException {
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary("spring-http-interface");
        codegen.setUseSpringBoot4(true);
        // clientRegistrationId not set

        final Map<String, File> files = generateFiles(codegen, "src/test/resources/3_0/petstore.yaml");

        // Check that the @ClientRegistrationId annotation is NOT generated
        assertFileNotContains(files.get("PetApi.java").toPath(), "@ClientRegistrationId", "ClientRegistrationId");
    }

    @Test
    public void shouldRefuseClientRegistrationIdWithoutSpringBoot4() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.setLibrary("spring-http-interface");
        codegen.setClientRegistrationId("my-oauth-client");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        Generator generator = new DefaultGenerator()
                .opts(input);

        Assertions.assertThatExceptionOfType(IllegalArgumentException.class)
                .isThrownBy(generator::generate)
                .withMessageContaining(SpringCodegen.USE_SPRING_BOOT4);
    }

    @Test
    public void shouldRefuseClientRegistrationIdOutsideSpringHttpInterface() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.setUseSpringBoot4(true);
        codegen.setClientRegistrationId("my-oauth-client");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        Generator generator = new DefaultGenerator()
                .opts(input);

        Assertions.assertThatExceptionOfType(IllegalArgumentException.class)
                .isThrownBy(generator::generate)
                .withMessageContaining("spring-http-interface");
    }

    @Test
    public void shouldRefuseJackson3WithoutSpringboot4() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore-echo.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.USE_SPRING_BOOT4, "false");
        codegen.additionalProperties().put(SpringCodegen.USE_JACKSON_3, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        Generator generator = new DefaultGenerator()
                .opts(input);

        Assertions.assertThatExceptionOfType(IllegalArgumentException.class)
                .isThrownBy(generator::generate);
    }

    @Test
    public void shouldImportJackson2JsonDeserializeForUniqueItemsWhenJackson3NotSet() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore-echo.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.USE_SPRING_BOOT4, "true");
        codegen.additionalProperties().put(SpringCodegen.USE_JACKSON_3, "false");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/model/Pet.java"))
                .hasImports("com.fasterxml.jackson.databind.annotation.JsonDeserialize");
    }

    @Test
    public void shouldImportJackson3JsonDeserializeForUniqueItemsWhenJackson3Set() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore-echo.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());

        codegen.additionalProperties().put(SpringCodegen.USE_SPRING_BOOT4, "true");
        codegen.additionalProperties().put(SpringCodegen.USE_JACKSON_3, "true");
        codegen.additionalProperties().put(SpringCodegen.OPENAPI_NULLABLE, "false");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/model/Pet.java"))
                .hasImports("tools.jackson.databind.annotation.JsonDeserialize");
    }

    @Test
    public void shouldRegisterJsonNullableModuleMatchingJacksonVersion() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(SpringCodegen.USE_SPRING_BOOT4, "true");
        additionalProperties.put(SpringCodegen.USE_JACKSON_3, "true");
        additionalProperties.put(SpringCodegen.OPENAPI_NULLABLE, "true");

        Map<String, File> files = generateFromContract("src/test/resources/3_0/petstore.yaml", SPRING_BOOT, additionalProperties);

        assertThat(Files.readString(files.get("OpenApiGeneratorApplication.java").toPath()))
                .contains("import tools.jackson.databind.JacksonModule;")
                .contains("public JacksonModule jsonNullableModule()")
                .contains("return new JsonNullableJackson3Module();")
                .doesNotContain("com.fasterxml.jackson");

        additionalProperties.put(SpringCodegen.USE_JACKSON_3, "false");

        files = generateFromContract("src/test/resources/3_0/petstore.yaml", SPRING_BOOT, additionalProperties);

        assertThat(Files.readString(files.get("OpenApiGeneratorApplication.java").toPath()))
                .contains("import com.fasterxml.jackson.databind.Module;")
                .contains("public Module jsonNullableModule()")
                .contains("return new JsonNullableModule();")
                .doesNotContain("tools.jackson.databind");
    }

    @Test
    public void shouldNotHaveDocumentationAnnotationWhenUsingLibrarySpringHttpInterface() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore-echo.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.setLibrary(SPRING_HTTP_INTERFACE);
        codegen.setUseSpringBoot3(true);
        codegen.setAnnotationLibrary(AnnotationLibrary.SWAGGER2);
        codegen.setDocumentationProvider(DocumentationProvider.SPRINGDOC);

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false); // skip metadata generation

        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/PetApi.java"))
                .assertMethod("addPet").assertParameter("pet").assertParameterAnnotations().doesNotContainWithName("Parameter");
    }


    @Test
    public void testSpringHttpInterfaceUseBeanValidationRespected() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore-echo.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.setLibrary(SPRING_HTTP_INTERFACE);
        codegen.setUseSpringBoot3(true);
        codegen.additionalProperties().put(BeanValidationFeatures.USE_BEANVALIDATION, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);

        generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/StoreApi.java"))
                .hasImports("jakarta.validation.Valid")
                .hasImports("jakarta.validation.constraints")
                .assertTypeAnnotations().containsWithName("Validated");
    }

    @Test
    public void testSpringHttpInterfaceUseBeanValidationFalseHasNoValidationAnnotations() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore-echo.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.setLibrary(SPRING_HTTP_INTERFACE);
        codegen.setUseSpringBoot3(true);
        codegen.additionalProperties().put(BeanValidationFeatures.USE_BEANVALIDATION, "false");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);

        generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/StoreApi.java"))
                .hasNoImports("jakarta.validation.Valid")
                .hasNoImports("jakarta.validation.constraints")
                .assertTypeAnnotations().doesNotContainWithName("Validated");
    }

    @Test
    public void testSpringHttpInterfaceUseBeanValidationDefaultsToFalse() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore-echo.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.setLibrary(SPRING_HTTP_INTERFACE);
        codegen.setUseSpringBoot3(true);
        // useBeanValidation not set — should default to false

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);

        generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/StoreApi.java"))
                .hasNoImports("jakarta.validation.Valid")
                .hasNoImports("jakarta.validation.constraints")
                .assertTypeAnnotations().doesNotContainWithName("Validated");
    }

    @Test
    public void testSpringHttpInterfaceConstraintAnnotationsOnParams() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore-echo.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.setLibrary(SPRING_HTTP_INTERFACE);
        codegen.setUseSpringBoot3(true);
        codegen.additionalProperties().put(BeanValidationFeatures.USE_BEANVALIDATION, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);

        generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        // getOrderById has minimum:1 and maximum:5 on orderId path param
        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/StoreApi.java"))
                .assertMethod("getOrderById")
                .assertParameter("orderId")
                .assertParameterAnnotations()
                .containsWithName("Min")
                .containsWithName("Max");
    }

    @DataProvider(name = "jspecifyLibraries")
    public Object[][] jspecifyLibraries() {
        return new Object[][]{
                {SPRING_BOOT, 2},
                {SPRING_BOOT, 3},
                {SPRING_BOOT, 4},
                {SPRING_CLOUD_LIBRARY, 2},
                {SPRING_CLOUD_LIBRARY, 3},
                {SPRING_CLOUD_LIBRARY, 4},
                {SPRING_HTTP_INTERFACE, 3},
                {SPRING_HTTP_INTERFACE, 4}
        };
    }

    @Test(dataProvider = "jspecifyLibraries")
    public void testJspecify(String library, int springBootVersion) throws IOException {
        String springVersionProperty = springBootVersion == 4? USE_SPRING_BOOT4: USE_SPRING_BOOT3;
        boolean useJakarta = springBootVersion >2;
        final Map<String, File> files = generateFromContract("src/test/resources/3_0/java/jspecify.yaml", library,
                Map.of(USE_JSPECIFY, true,
                        CONTAINER_DEFAULT_TO_NULL, true,
                        SpringCodegen.OPENAPI_NULLABLE, false,
                        USE_BEANVALIDATION, true,
                        GENERATE_CONSTRUCTOR_WITH_ALL_ARGS, true,
                        GENERATE_CONSTRUCTOR_WITH_REQUIRED_ARGS, true,
                        INTERFACE_ONLY, false,
                        GENERATE_BUILDERS, true,
                        springVersionProperty, springBootVersion > 2,
                        USE_JAKARTA_EE, useJakarta
                ),
                codegenConfigurator ->
                        codegenConfigurator
                                .addTypeMapping("OffsetDateTime", "java.time.Instant"));

        if (springBootVersion == 4) {
            assertThat(files.get("pom.xml")).content()
                    .doesNotContain("jspecify")
                    .doesNotContain("findbugs");
        } else {
            assertThat(files.get("pom.xml")).content()
                    .contains(
                            "<groupId>org.jspecify</groupId>",
                            "<artifactId>jspecify</artifactId>",
                            "<version>1.0.0</version>")
                    .doesNotContain("findbugs");
        }
        JavaFileAssert.assertThat(files.get("Foo.java"))
                .assertTypeAnnotations().doesImportAnnotation("org.jspecify.annotations.Nullable").toType()
                .fileContains(
                        "private java.time.@Nullable Instant dt;",
                        "private org.springframework.core.io.@Nullable Resource binary",
                        "setBinary(org.springframework.core.io.@Nullable Resource binary)",
                        "public Foo(java.time.@Nullable Instant dt, java.time.@Nullable Instant nullableDt, org.springframework.core.io.@Nullable Resource binary, org.springframework.core.io.@Nullable Resource nullableBinary, @Nullable List<java.time.Instant> listOfDt, @Nullable List<java.time.Instant> listMinIntems, @Nullable List<java.time.Instant> nullableListMinIntems, java.time.Instant requiredDt, @Nullable BigDecimal number, @Nullable BigDecimal nullableNumber, @Nullable String color, String requiredColor, @Nullable String nullableColor) {",
                        "Foo listOfDt(@Nullable List<java.time.Instant> listOfDt) {",
                        "private @Nullable String color = \"red\";",
                        "public @Nullable String getColor() {",
                        "public void setColor(@Nullable String color) {",
                        "Foo color(@Nullable String color) {",
                        "private String toIndentedString(@Nullable Object o)",
                        "Foo.Builder dt(java.time.@Nullable Instant dt)",
                        "Foo.Builder requiredDt(java.time.Instant requiredDt)",
                        "Foo.Builder nullableNumber(@Nullable BigDecimal nullableNumber)"
                ).fileDoesNotContain(
                        "javax.annotation.Nullable",
                        "jakarta.annotation.Nullable")
                .assertMethod("getRequiredDt").assertMethodAnnotations().containsWithName("NotNull").containsWithName("Valid");
        JavaFileAssert.assertThat(files.get("FooApi.java"))
                .assertTypeAnnotations().doesImportAnnotation("org.jspecify.annotations.Nullable").toType()
                .fileContains(
                        "java.time.@Nullable Instant dtParam",
                        "java.time.@Nullable Instant dtQuery",
                        "java.time.@Nullable Instant dtCookie",
                        " @RequestParam(value = \"color\", required = false, defaultValue = \"red\") String color"
                );
        JavaFileAssert.assertThat(files.get("RequiredAndNullable.java"))
                .fileContains(
                        "private @Nullable String str = null;",
                        "private @Nullable List<String> _list;",
                        "RequiredAndNullable(@Nullable String str, org.springframework.core.io.@Nullable Resource file, @Nullable String color, String onlyRequired, @Nullable List<String> _list)",
                        "@Nullable String getStr()",
                        "void setStr(@Nullable String str)",
                        "RequiredAndNullable str(@Nullable String str)",
                        "RequiredAndNullable.Builder str(@Nullable String str)"
                )
                .fileDoesNotContain(
                        ".validation.valueextraction.Unwrapping",
                        "Present")
                .assertMethod("getStr").assertMethodAnnotations().doesNotContainWithName("NotNull");
        if (!library.equals(SPRING_HTTP_INTERFACE)) {
            // SPRING_HTTP_INTERFACE does not support @Schema generation (yet)
            JavaFileAssert.assertThat(files.get("RequiredAndNullable.java"))
                    .fileContains(
                            "@Schema(name = \"str\", requiredMode = Schema.RequiredMode.REQUIRED, nullable = true)");
        }
        JavaFileAssert.assertThat(files.get("FileContent.java"))
                .fileContains("VirusScanEnum getVirusScan()");
        JavaFileAssert.assertThat(files.get("api/package-info.java"))
                .fileContains("@org.jspecify.annotations.NullMarked");
        JavaFileAssert.assertThat(files.get("model/package-info.java"))
                .fileContains("@org.jspecify.annotations.NullMarked");

        if (SPRING_BOOT.equals(library)) {
            // Nullable annotation is not (yet) put on NativeWebRequest, but still present as import when useJspecify=true
            JavaFileAssert.assertThat(files.get("UploadApiController.java").toPath())
                    .assertTypeAnnotations()
                    .doesNotContainWithName("Nullable")
                    .doesImportAnnotation("org.jspecify.annotations.Nullable");
        }
    }

    @Test(dataProvider = "jspecifyLibraries")
    public void testJspecify_openapiNullable(String library, int springBootVersion) throws IOException {
        String springVersionProperty = springBootVersion == 4? USE_SPRING_BOOT4: USE_SPRING_BOOT3;
        boolean useJakarta = springBootVersion >2;
        final Map<String, File> files = generateFromContract("src/test/resources/3_0/java/jspecify.yaml", library,
                Map.ofEntries(
                        Map.entry(USE_JSPECIFY, true),
                        Map.entry(CONTAINER_DEFAULT_TO_NULL, true),
                        Map.entry(USE_BEANVALIDATION, true),
                        Map.entry(GENERATE_CONSTRUCTOR_WITH_ALL_ARGS, true),
                        Map.entry(GENERATE_CONSTRUCTOR_WITH_REQUIRED_ARGS, true),
                        Map.entry(CodegenConstants.OPENAPI_NULLABLE, true),
                        Map.entry(INTERFACE_ONLY, false),
                        Map.entry(GENERATE_BUILDERS, true),
                        Map.entry(springVersionProperty, springBootVersion > 2),
                        Map.entry(USE_JAKARTA_EE, useJakarta),
                        Map.entry(OPENAPI_NULLABLE_USE_PRESENT, true)
                ),
                codegenConfigurator ->
                        codegenConfigurator
                                .addTypeMapping("OffsetDateTime", "java.time.Instant"));

        if (springBootVersion == 4) {
            assertThat(files.get("pom.xml")).content()
                    .doesNotContain("jspecify")
                    .doesNotContain("findbugs");
        } else {
            assertThat(files.get("pom.xml")).content()
                    .contains(
                            "<groupId>org.jspecify</groupId>",
                            "<artifactId>jspecify</artifactId>",
                            "<version>1.0.0</version>")
                    .doesNotContain("findbugs");
        }
        JavaFileAssert.assertThat(files.get("Foo.java"))
                .assertTypeAnnotations().doesImportAnnotation("org.jspecify.annotations.Nullable").toType()
                .fileContains(
                        "private java.time.@Nullable Instant dt;",
                        "private org.springframework.core.io.@Nullable Resource binary",
                        "setBinary(org.springframework.core.io.@Nullable Resource binary)",
                        "Foo nullableDt(java.time.@Nullable Instant nullableDt) {",
                        "private @Nullable String color = \"red\";",
                        "public Foo color(@Nullable String color) {",
                        "public @Nullable String getColor() {",
                        "public Foo(java.time.@Nullable Instant dt, java.time.@Nullable Instant nullableDt, org.springframework.core.io.@Nullable Resource binary, org.springframework.core.io.@Nullable Resource nullableBinary, @Nullable List<java.time.Instant> listOfDt, @Nullable List<java.time.Instant> listMinIntems, @Nullable List<java.time.Instant> nullableListMinIntems, java.time.Instant requiredDt, @Nullable BigDecimal number, @Nullable BigDecimal nullableNumber, @Nullable String color, String requiredColor, @Nullable String nullableColor) {",
                        "Foo.Builder dt(java.time.@Nullable Instant dt)",
                        "Foo.Builder requiredDt(java.time.Instant requiredDt)",
                        "Foo.Builder nullableNumber(@Nullable BigDecimal nullableNumber)",
                        "Foo.Builder nullableNumber(JsonNullable<BigDecimal> nullableNumber)"
                ).fileDoesNotContain(
                        "javax.annotation.Nullable",
                        "jakarta.annotation.Nullable")
                .assertMethod("getRequiredDt").assertMethodAnnotations().containsWithName("NotNull").containsWithName("Valid");
        JavaFileAssert.assertThat(files.get("FooApi.java"))
                .assertTypeAnnotations().doesImportAnnotation("org.jspecify.annotations.Nullable").toType()
                .fileContains(
                        "java.time.@Nullable Instant dtParam",
                        "java.time.@Nullable Instant dtQuery",
                        "java.time.@Nullable Instant dtCookie"
                );
        JavaFileAssert.assertThat(files.get("RequiredAndNullable.java"))
                .fileContains(
                        "private JsonNullable<String> str = JsonNullable.<String>undefined();",
                        "private JsonNullable<List<String>> _list = JsonNullable.<List<String>>undefined();",
                        "RequiredAndNullable(@Nullable String str, org.springframework.core.io.@Nullable Resource file, @Nullable String color, String onlyRequired, @Nullable List<String> _list)",
                        "JsonNullable<String> getStr()",
                        "void setStr(JsonNullable<String> str)",
                        "RequiredAndNullable str(@Nullable String str)",
                        "RequiredAndNullable.Builder str(@Nullable String str)",
                        "@Present(payload = Unwrapping.Skip.class)"
                ).assertMethod("getStr").assertMethodAnnotations().doesNotContainWithName("NotNull");
        if (useJakarta) {
            JavaFileAssert.assertThat(files.get("RequiredAndNullable.java"))
                    .fileContains(
                            "import jakarta.validation.valueextraction.Unwrapping;",
                            "import org.openapitools.jackson.nullable.jakarta.Present;");
        } else {
            JavaFileAssert.assertThat(files.get("RequiredAndNullable.java"))
                    .fileContains(
                            "import javax.validation.valueextraction.Unwrapping;",
                            "import org.openapitools.jackson.nullable.javax.Present;");
        }
        JavaFileAssert.assertThat(files.get("api/package-info.java"))
                .fileContains("@org.jspecify.annotations.NullMarked");
        JavaFileAssert.assertThat(files.get("model/package-info.java"))
                .fileContains("@org.jspecify.annotations.NullMarked");

        if (SPRING_BOOT.equals(library)) {
            // Nullable annotation is not (yet) put on NativeWebRequest, but still present as import when useJspecify=true
            JavaFileAssert.assertThat(files.get("UploadApiController.java").toPath())
                    .assertTypeAnnotations()
                    .doesNotContainWithName("Nullable")
                    .doesImportAnnotation("org.jspecify.annotations.Nullable");
        }
    }

    @DataProvider(name = "jspecifyLibrariesUseOptional")
    public Object[][] jspecifyLibrariesUseOptional() {
        return new Object[][]{
                {SPRING_BOOT, 4, false},
                {SPRING_BOOT, 4, true},
                {SPRING_CLOUD_LIBRARY, 3, false},
                {SPRING_CLOUD_LIBRARY, 3, true},
                {SPRING_HTTP_INTERFACE, 4, false},
                {SPRING_HTTP_INTERFACE, 4, true}
        };
    }
    @Test(dataProvider = "jspecifyLibrariesUseOptional")
    public void testJspecify_useOptional(String library, int springBootVersion, boolean optionalAcceptNullable) throws IOException {
        String springVersionProperty = springBootVersion == 4? USE_SPRING_BOOT4: USE_SPRING_BOOT3;
        final Map<String, File> files = generateFromContract("src/test/resources/3_0/java/jspecify.yaml", library,
                Map.of(USE_JSPECIFY, true,
                        CONTAINER_DEFAULT_TO_NULL, true,
                        USE_BEANVALIDATION, true,
                        GENERATE_CONSTRUCTOR_WITH_ALL_ARGS, true,
                        GENERATE_CONSTRUCTOR_WITH_REQUIRED_ARGS, true,
                        SpringCodegen.USE_OPTIONAL, true,
                        OPTIONAL_ACCEPT_NULLABLE, optionalAcceptNullable,
                        INTERFACE_ONLY, false,
                        GENERATE_BUILDERS, true,
                        springVersionProperty, springBootVersion > 2
                ),
                codegenConfigurator ->
                        codegenConfigurator
                                .addTypeMapping("OffsetDateTime", "java.time.Instant"));

        if (springBootVersion == 4) {
            assertThat(files.get("pom.xml")).content()
                    .doesNotContain("jspecify")
                    .doesNotContain("findbugs");
        } else {
            assertThat(files.get("pom.xml")).content()
                    .contains(
                            "<groupId>org.jspecify</groupId>",
                            "<artifactId>jspecify</artifactId>",
                            "<version>1.0.0</version>")
                    .doesNotContain("findbugs");
        }
        JavaFileAssert fooAssert = JavaFileAssert.assertThat(files.get("Foo.java"));
        fooAssert
                .assertTypeAnnotations().doesImportAnnotation("org.jspecify.annotations.Nullable").toType()
                .fileContains(
                        "private Optional<java.time.Instant> dt = Optional.empty()",
                        "private JsonNullable<org.springframework.core.io.Resource> nullableBinary = JsonNullable.<org.springframework.core.io.Resource>undefined();",
                        "setBinary(Optional<org.springframework.core.io.Resource> binary)",
                        "public Foo(java.time.@Nullable Instant dt, java.time.@Nullable Instant nullableDt, org.springframework.core.io.@Nullable Resource binary, org.springframework.core.io.@Nullable Resource nullableBinary, @Nullable List<java.time.Instant> listOfDt, @Nullable List<java.time.Instant> listMinIntems, @Nullable List<java.time.Instant> nullableListMinIntems, java.time.Instant requiredDt, @Nullable BigDecimal number, @Nullable BigDecimal nullableNumber, @Nullable String color, String requiredColor, @Nullable String nullableColor) {",
                        "Foo.Builder requiredDt(java.time.Instant requiredDt)",
                        "Foo.Builder nullableNumber(JsonNullable<BigDecimal> nullableNumber)"
                ).fileDoesNotContain(
                        "javax.annotation.Nullable",
                        "jakarta.annotation.Nullable")
                .assertMethod("getRequiredDt").assertMethodAnnotations().containsWithName("NotNull").containsWithName("Valid");
        if (optionalAcceptNullable) {
            fooAssert.fileContains(
                    "Foo dt(java.time.@Nullable Instant dt) {\n    this.dt = Optional.ofNullable(dt);",
                    "Foo.Builder dt(java.time.@Nullable Instant dt) {");
        } else {
            fooAssert.fileContains(
                    "Foo dt(java.time.Instant dt) {\n    this.dt = Optional.of(dt);",
                    "Foo.Builder dt(java.time.Instant dt) {");
        }
        JavaFileAssert.assertThat(files.get("FooApi.java"))
                .assertTypeAnnotations().doesImportAnnotation("org.jspecify.annotations.Nullable").toType()
                .fileContains(
                        "Optional<java.time.Instant> dtParam",
                        "Optional<java.time.Instant> dtQuery",
                        "Optional<java.time.Instant> dtCookie"
                );
        JavaFileAssert.assertThat(files.get("RequiredAndNullable.java"))
                .fileContains(
                        "private JsonNullable<String> str = JsonNullable.<String>undefined();",
                        "RequiredAndNullable(@Nullable String str, org.springframework.core.io.@Nullable Resource file, @Nullable String color, String onlyRequired, @Nullable List<String> _list)",
                        "JsonNullable<String> getStr()",
                        "void setStr(JsonNullable<String> str)",
                        "RequiredAndNullable str(@Nullable String str)",
                        "RequiredAndNullable.Builder str(@Nullable String str)"
                ).assertMethod("getStr").assertMethodAnnotations().doesNotContainWithName("NotNull");
        JavaFileAssert.assertThat(files.get("api/package-info.java"))
                .fileContains("@org.jspecify.annotations.NullMarked");
        JavaFileAssert.assertThat(files.get("model/package-info.java"))
                .fileContains("@org.jspecify.annotations.NullMarked");

        if (SPRING_BOOT.equals(library)) {
            // Nullable annotation is not (yet) put on NativeWebRequest, but still present as import when useJspecify=true
            JavaFileAssert.assertThat(files.get("UploadApiController.java").toPath())
                    .assertTypeAnnotations()
                    .doesNotContainWithName("Nullable")
                    .doesImportAnnotation("org.jspecify.annotations.Nullable");
        }
    }

    // -------------------------------------------------------------------------
    // autoXSpringPaginated tests
    // -------------------------------------------------------------------------

    @Test
    public void autoXSpringPaginatedDetectsAllThreeParams() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-auto-paginated.yaml", SPRING_BOOT, props);

        // findPetsWithAutoDetect has page+size+sort → Pageable should be injected
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsWithAutoDetect")
                .assertParameter("pageable").hasType("Pageable");
    }

    @Test
    public void autoXSpringPaginatedResolvesOas31ReferencedParameters() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "true");
        props.put(SpringCodegen.GENERATE_PAGEABLE_CONSTRAINT_VALIDATION, "true");
        props.put(SpringCodegen.GENERATE_SORT_VALIDATION, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_1/spring/issue_24719.yaml", SPRING_BOOT, props);

        assertThat(files).containsKeys("ValidPageable.java", "ValidSort.java");
        JavaFileAssert.assertThat(files.get("ItemsApi.java"))
                .assertMethod("listItems")
                .doesNotHaveParameter("page")
                .doesNotHaveParameter("size")
                .doesNotHaveParameter("sort")
                .assertParameter("pageable")
                .hasType("Pageable");
        JavaFileAssert.assertThat(files.get("ItemsApi.java"))
                .fileContains("@PageableDefault(page = 0, size = 20)")
                .fileContains("@SortDefault.SortDefaults({@SortDefault(sort = {\"name\"}, direction = Sort.Direction.DESC)})")
                .fileContains("@ValidPageable(")
                .fileContains("maxSize = 100")
                .fileContains("minSize = 1")
                .fileContains("minPage = 0")
                .fileContains("@ValidSort(allowedValues = {\"name,asc\", \"name,desc\"})");
    }

    @Test
    public void autoXSpringPaginatedManualFalseTakesPrecedence() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-auto-paginated.yaml", SPRING_BOOT, props);

        // findPetsManualFalse has x-spring-paginated: false → Pageable must NOT be injected
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsManualFalse")
                .doesNotHaveParameter("pageable");
    }

    @Test
    public void autoXSpringPaginatedCaseSensitiveMatching() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-auto-paginated.yaml", SPRING_BOOT, props);

        // findPetsCaseSensitive uses Page/Size/Sort (capital) → must NOT auto-detect
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsCaseSensitive")
                .doesNotHaveParameter("pageable");
    }

    @Test
    public void autoXSpringPaginatedNoDetectionWhenMissingPage() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-auto-paginated.yaml", SPRING_BOOT, props);

        // findPetsMissingPage: missing 'page' param → Pageable must NOT be injected
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsMissingPage")
                .doesNotHaveParameter("pageable");
    }

    @Test
    public void autoXSpringPaginatedNoDetectionWhenMissingSize() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-auto-paginated.yaml", SPRING_BOOT, props);

        // findPetsMissingSize: missing 'size' param → Pageable must NOT be injected
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsMissingSize")
                .doesNotHaveParameter("pageable");
    }

    @Test
    public void autoXSpringPaginatedNoDetectionWhenMissingSort() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-auto-paginated.yaml", SPRING_BOOT, props);

        // findPetsMissingSort: missing 'sort' param → Pageable must NOT be injected
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsMissingSort")
                .doesNotHaveParameter("pageable");
    }

    @Test
    public void autoXSpringPaginatedWorksForSpringCloud_issue24720() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "true");

        // spring-cloud generates a Feign client — auto-detect must now apply there too (#24720)
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-auto-paginated.yaml", "spring-cloud", props);

        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsWithAutoDetect")
                .assertParameter("pageable").hasType("Pageable");
    }

    @Test
    public void explicitXSpringPaginatedHonoredForSpringCloud_issue24720() throws IOException {
        // Regression #24720: when x-spring-paginated: true is set explicitly in the spec and the
        // library is spring-cloud, the extension must be honored so the interface emits a Pageable
        // parameter (Feign supports it via PageableSpringEncoder), and the matching page/size/sort
        // query params (#8315) are removed.
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.DOCUMENTATION_PROVIDER, "springdoc");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-with-spring-pageable.yaml", "spring-cloud", props);

        JavaFileAssert petApi = JavaFileAssert.assertThat(files.get("PetApi.java"));

        // Pageable and its import are now present for spring-cloud
        petApi.hasImports("org.springframework.data.domain.Pageable");

        // findPetsByStatus gains a Pageable parameter alongside its 'status' param
        petApi.assertMethod("findPetsByStatus", "List<String>", "Pageable");

        // findPetsByTags: matching page/size/sort query params removed (#8315); header 'size' stays,
        // and a Pageable parameter is appended
        petApi.assertMethod("findPetsByTags", "List<String>", "String", "Pageable");
    }

    @Test
    public void autoXSpringPaginatedDisabledByDefault() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        // NOT setting AUTO_X_SPRING_PAGINATED (defaults to false)

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-auto-paginated.yaml", SPRING_BOOT, props);

        // findPetsWithAutoDetect: should NOT get Pageable when autoXSpringPaginated is not enabled
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsWithAutoDetect")
                .doesNotHaveParameter("pageable");
    }

    @Test
    public void autoXSpringPaginatedWorksWithManualTrue() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-auto-paginated.yaml", SPRING_BOOT, props);

        // findPetsManualTrue: explicit x-spring-paginated: true → Pageable must be injected
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsManualTrue")
                .assertParameter("pageable").hasType("Pageable");
    }

    @Test
    public void autoXSpringPaginatedNoParamsDoesNotDetect() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-auto-paginated.yaml", SPRING_BOOT, props);

        // findPetsNoParams: no params at all → Pageable must NOT be injected
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsNoParams")
                .doesNotHaveParameter("pageable");
    }

    @Test
    public void autoXSpringPaginatedPageSizeMode_detectsPageAndSizeOnlyOperation() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "page-size");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-auto-paginated.yaml", SPRING_BOOT, props);

        // findPetsMissingSort has only page+size (no sort) → 'page-size' mode must still inject Pageable
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsMissingSort")
                .doesNotHaveParameter("page")
                .doesNotHaveParameter("size")
                .assertParameter("pageable").hasType("Pageable");
    }

    @Test
    public void autoXSpringPaginatedPageSizeMode_alsoDetectsPageSizeAndSortOperation() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "page-size");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-auto-paginated.yaml", SPRING_BOOT, props);

        // findPetsWithAutoDetect has page+size+sort → 'page-size' mode must also detect it
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsWithAutoDetect")
                .assertParameter("pageable").hasType("Pageable");
    }

    @Test
    public void autoXSpringPaginatedSettersSupportStringModesAndLegacyBoolean() {
        SpringCodegen codegen = new SpringCodegen();

        codegen.setAutoXSpringPaginated("page-size");
        assertThat(codegen.getAutoXSpringPaginated()).isEqualTo("page-size");

        codegen.setAutoXSpringPaginated(true);
        assertThat(codegen.getAutoXSpringPaginated()).isEqualTo("page-size-sort");
    }

    @Test
    public void autoXSpringPaginatedUnsetDoesNotPopulateAdditionalProperties() {
        SpringCodegen codegen = new SpringCodegen();

        codegen.processOpts();

        assertThat(codegen.additionalProperties()).doesNotContainKey(SpringCodegen.AUTO_X_SPRING_PAGINATED);
    }

    @Test
    public void autoXSpringPaginatedLegacyTrue_logsDeprecationWarningOnce() {
        long deprecationWarnings = countDeprecationWarnings(() -> {
            SpringCodegen codegen = new SpringCodegen();
            codegen.additionalProperties().put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "true");
            codegen.processOpts();
        });
        assertThat(deprecationWarnings).isEqualTo(1);
    }

    @Test
    public void autoXSpringPaginatedUnset_logsNoDeprecationWarning() {
        long deprecationWarnings = countDeprecationWarnings(() -> new SpringCodegen().processOpts());
        assertThat(deprecationWarnings).isZero();
    }

    @Test
    public void autoXSpringPaginatedInvalidValue_isRejectedEvenForUnsupportedLibrary() {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SpringCodegen.SPRING_HTTP_INTERFACE);
        codegen.additionalProperties().put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "bogus");

        assertThatThrownBy(codegen::processOpts)
                .isInstanceOf(IllegalArgumentException.class)
                .hasMessageContaining("bogus");
    }

    @Test
    public void autoXSpringPaginatedValidValue_isNotWrittenBackForUnsupportedLibrary() {
        SpringCodegen codegen = new SpringCodegen();
        codegen.setLibrary(SpringCodegen.SPRING_HTTP_INTERFACE);
        codegen.additionalProperties().put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "true");

        codegen.processOpts();

        assertThat(codegen.additionalProperties().get(SpringCodegen.AUTO_X_SPRING_PAGINATED)).isEqualTo("true");
    }

    private static long countDeprecationWarnings(Runnable action) {
        return TestUtils.captureLogMessages(SpringPageableScanUtils.class, action).stream()
                .filter(message -> message.contains("autoXSpringPaginated") && message.contains("deprecated"))
                .count();
    }

    // -------------------------------------------------------------------------
    // generateSortValidation tests
    // -------------------------------------------------------------------------

    @Test
    public void generateSortValidationAddsAnnotationAndGeneratesFile() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.GENERATE_SORT_VALIDATION, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        // ValidSort.java must be generated
        assertThat(files).containsKey("ValidSort.java");

        // findPetsWithSortEnum has explicit x-spring-paginated + sort enum → @ValidSort applied with all 4 values
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .fileContains("@ValidSort(allowedValues = {")
                .fileContains("\"id,asc\"")
                .fileContains("\"id,desc\"")
                .fileContains("\"name,asc\"")
                .fileContains("\"name,desc\"");
    }

    @Test
    public void generateSortValidationUsesJavaArraySyntax() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.GENERATE_SORT_VALIDATION, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        // The generated API file must use Java {} array syntax (not Kotlin [])
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .fileContains("@ValidSort(allowedValues = {");
    }

    @Test
    public void generateSortValidationWithAutoDetect() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "true");
        props.put(SpringCodegen.GENERATE_SORT_VALIDATION, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        // findPetsAutoDetectedWithSort: auto-detected + sort enum → ValidSort applied with Java {} syntax
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .fileContains("@ValidSort(allowedValues = {")
                .fileContains("\"id,asc\"")
                .fileContains("\"id,desc\"");
    }

    @Test
    public void generateSortValidationNotAppliedWhenNoSortEnum() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.GENERATE_SORT_VALIDATION, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        // findPetsWithoutSortEnum: paginated but sort has no enum → no @ValidSort
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsWithoutSortEnum")
                .assertParameter("pageable")
                .assertParameterAnnotations()
                .doesNotContainWithName("ValidSort");
    }

    @Test
    public void generateSortValidationWorksForArraySortEnum() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.GENERATE_SORT_VALIDATION, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        // findPetsWithArraySortEnum: sort is type:array, items have inline enum → @ValidSort with Java {} syntax
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsWithArraySortEnum")
                .assertParameter("pageable")
                .assertParameterAnnotations()
                .containsWithName("ValidSort");

        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .fileContains("@ValidSort(allowedValues = {")
                .fileContains("\"id,asc\"")
                .fileContains("\"id,desc\"")
                .fileContains("\"name,asc\"")
                .fileContains("\"name,desc\"");
    }

    @Test
    public void generateSortValidationEmitsItemCountBounds() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.GENERATE_SORT_VALIDATION, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        String content = Files.readString(files.get("PetApi.java").toPath());
        String petSortValues = "{\"id,asc\", \"id,desc\", \"createdAt,asc\", \"createdAt,desc\"}";
        String inlineValues = "{\"id,asc\", \"id,desc\", \"name,asc\", \"name,desc\"}";

        // scalar enum sort → at most one sort order
        assertThat(sortMethodSignature(content, "findPetsWithSortEnum"))
                .contains("@ValidSort(allowedValues = " + inlineValues + ", maxItems = 1)");
        // scalar $ref enum sort → at most one sort order
        assertThat(sortMethodSignature(content, "findPetsWithRefSort"))
                .contains("@ValidSort(allowedValues = " + petSortValues + ", maxItems = 1)");
        // array sort with minItems/maxItems → both emitted
        assertThat(sortMethodSignature(content, "findPetsWithArraySortBounds"))
                .contains("@ValidSort(allowedValues = " + inlineValues + ", minItems = 1, maxItems = 2)");
        // array sort without bounds → no bound attributes
        assertThat(sortMethodSignature(content, "findPetsWithArraySortEnum"))
                .contains("@ValidSort(allowedValues = " + inlineValues + ")");
        // sort schema $ref-ing an array component with bounds
        assertThat(sortMethodSignature(content, "findPetsWithRefSortBounds"))
                .contains("@ValidSort(allowedValues = " + petSortValues + ", minItems = 1, maxItems = 3)");
        // array sort with only minItems → no maxItems attribute
        assertThat(sortMethodSignature(content, "findPetsWithMinSortBounds"))
                .contains("@ValidSort(allowedValues = " + inlineValues + ", minItems = 2)");
    }

    @Test
    public void generateSortValidationValidatorChecksItemCount() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.GENERATE_SORT_VALIDATION, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        JavaFileAssert.assertThat(files.get("ValidSort.java"))
                .fileContains("int minItems() default 0;")
                .fileContains("int maxItems() default Integer.MAX_VALUE;")
                .fileContains("count >= minItems && count <= maxItems")
                .fileContains("pageable == null || pageable.getSort().isUnsorted()")
                .fileContains("? \"at least \" + minItems", ": minItems == 0 ? \"at most \" + maxItems")
                .fileContains("+ \" [\" + escapeMessageTemplate(property) + \"]\"");
    }

    private static String sortMethodSignature(String content, String methodName) {
        int start = content.indexOf(" " + methodName + "(");
        assertThat(start).as(methodName + " should exist").isGreaterThanOrEqualTo(0);
        return content.substring(start, Math.min(content.length(), start + 800));
    }

    @Test
    public void generateSortValidationWorksForArraySortRefEnum() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.GENERATE_SORT_VALIDATION, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        // findPetsWithArraySortRefEnum: sort is type:array, items $ref to PetSort enum → @ValidSort with PetSort values
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsWithArraySortRefEnum")
                .assertParameter("pageable")
                .assertParameterAnnotations()
                .containsWithName("ValidSort");

        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .fileContains("\"id,asc\"")
                .fileContains("\"id,desc\"")
                .fileContains("\"createdAt,asc\"")
                .fileContains("\"createdAt,desc\"");
    }

    @Test
    public void generateSortValidationWorksForExternalParamRefArraySort() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.GENERATE_SORT_VALIDATION, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        // findPetsWithExternalParamRefArraySort: sort param $ref to external components file,
        // type:array with items $ref to PetSortEnum in the same external file
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsWithExternalParamRefArraySort")
                .assertParameter("pageable")
                .assertParameterAnnotations()
                .containsWithName("ValidSort");

        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .fileContains("\"name,asc\"")
                .fileContains("\"name,desc\"")
                .fileContains("\"id,asc\"")
                .fileContains("\"id,desc\"");
    }

    @Test
    public void generateSortValidationWorksForNonExplodedExternalParamRefArraySort() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.GENERATE_SORT_VALIDATION, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        // findPetsWithNonExplodedExternalParamRefArraySort: sort param $ref to external file,
        // explode: false — @ValidSort works identically since it validates the deserialized Pageable
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsWithNonExplodedExternalParamRefArraySort")
                .assertParameter("pageable")
                .assertParameterAnnotations()
                .containsWithName("ValidSort");

        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .fileContains("\"name,asc\"")
                .fileContains("\"name,desc\"")
                .fileContains("\"id,asc\"")
                .fileContains("\"id,desc\"");
    }

    // -------------------------------------------------------------------------
    // generatePageableConstraintValidation tests
    // -------------------------------------------------------------------------

    @Test
    public void generatePageableConstraintValidationAddsAnnotationAndGeneratesFile() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.GENERATE_PAGEABLE_CONSTRAINT_VALIDATION, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        // ValidPageable.java must be generated
        assertThat(files).containsKey("ValidPageable.java");

        // findPetsWithSizeConstraint: size maximum=100 → @ValidPageable(maxSize = 100)
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsWithSizeConstraint")
                .assertParameter("pageable")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("ValidPageable", Map.of("maxSize", "100"));
    }

    @Test
    public void generatePageableConstraintValidationWithBothConstraints() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.GENERATE_PAGEABLE_CONSTRAINT_VALIDATION, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        // findPetsWithPageAndSizeConstraint: page maximum=999, size maximum=50
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsWithPageAndSizeConstraint")
                .assertParameter("pageable")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("ValidPageable", Map.of("maxSize", "50", "maxPage", "999"));
    }

    @Test
    public void generatePageableConstraintValidationResolvesMaximumFromAllOfRef() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.GENERATE_PAGEABLE_CONSTRAINT_VALIDATION, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        // findPetsWithSizeConstraintFromAllOfRef: maximum: 75 is on the referenced schema only
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsWithSizeConstraintFromAllOfRef")
                .assertParameter("pageable")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("ValidPageable", Map.of("maxSize", "75"));
    }

    @Test
    public void generatePageableConstraintValidationResolvesMinimumFromAllOfRef() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.GENERATE_PAGEABLE_CONSTRAINT_VALIDATION, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        // findPetsWithMinSizeConstraintFromAllOfRef: minimum: 5 is on the referenced schema only
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsWithMinSizeConstraintFromAllOfRef")
                .assertParameter("pageable")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("ValidPageable", Map.of("minSize", "5"));
    }

    // -------------------------------------------------------------------------
    // @PageableDefault / @SortDefault tests
    // -------------------------------------------------------------------------

    @Test
    public void pageableDefaultAnnotationApplied() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        // findPetsWithPageSizeDefaultsOnly: page=0, size=25 → @PageableDefault(page = 0, size = 25)
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPetsWithPageSizeDefaultsOnly")
                .assertParameter("pageable")
                .assertParameterAnnotations()
                .containsWithNameAndAttributes("PageableDefault", Map.of("page", "0", "size", "25"));
    }

    @Test
    public void sortDefaultAnnotationApplied() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        // findPetsWithSortDefaultOnly: sort default "name,desc" → @SortDefault.SortDefaults generated
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .fileContains("@SortDefault.SortDefaults({@SortDefault(sort = {\"name\"}, direction = Sort.Direction.DESC)})");
    }

    @Test
    public void sortDefaultAndPageableDefaultBothApplied() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-sort-validation.yaml", SPRING_BOOT, props);

        // findPetsWithAllDefaults: page=0, size=10, sort=["name,desc","id,asc"]
        // → @PageableDefault + @SortDefault.SortDefaults both present
        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .fileContains("@PageableDefault(page = 0, size = 10)")
                .fileContains("@SortDefault.SortDefaults({@SortDefault(sort = {\"name\"}, direction = Sort.Direction.DESC), @SortDefault(sort = {\"id\"}, direction = Sort.Direction.ASC)})");
    }

    @Test
    public void pageableAnnotationsUseOriginalOperationId_issue24721() throws IOException {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.AUTO_X_SPRING_PAGINATED, "true");
        props.put(SpringCodegen.GENERATE_PAGEABLE_CONSTRAINT_VALIDATION, "true");
        props.put(SpringCodegen.GENERATE_SORT_VALIDATION, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/issue_24721.yaml", SPRING_BOOT, props);

        JavaFileAssert.assertThat(files.get("ItemsApi.java"))
                .assertMethod("listItems")
                .assertParameter("pageable")
                .hasType("Pageable")
                .assertParameterAnnotations()
                .containsWithName("ValidPageable")
                .containsWithName("ValidSort")
                .containsWithName("PageableDefault");

        JavaFileAssert.assertThat(files.get("ItemsApi.java"))
                .fileContains("@ValidPageable(maxSize = 100, maxPage = 50)")
                .fileContains("@ValidSort(allowedValues = {\"id,asc\", \"id,desc\", \"name,asc\", \"name,desc\"})")
                .fileContains("@PageableDefault(page = 0, size = 25)")
                .fileContains("@SortDefault.SortDefaults({@SortDefault(sort = {\"name\"}, direction = Sort.Direction.DESC)})");
    }

    // -------------------------------------------------------------------------
    // substituteGenericPagedModel tests
    // -------------------------------------------------------------------------

    @Test
    public void substituteGenericPagedModel_isDisabledByDefault() throws IOException {
        // Without the option the paged schemas are generated as-is
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        // NOT setting SUBSTITUTE_GENERIC_PAGED_MODEL

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, props);

        // UserPage and PageMeta must still be generated
        assertThat(files).containsKey("UserPage.java");
        assertThat(files).containsKey("PageMeta.java");
    }

    @Test
    public void substituteGenericPagedModel_keepsPagedSchemas() throws IOException {
        // Paged schema classes must still be generated — springdoc @ApiResponse annotations reference them
        Map<String, Object> props = commonPagedModelProps();

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, props);

        assertThat(files).containsKey("UserPage.java");
        assertThat(files).containsKey("OrderPage.java");
        assertThat(files).containsKey("PetPageAllOf.java");
    }

    @Test
    public void substituteGenericPagedModel_keepsPaginationMetadataSchema() throws IOException {
        // The shared pagination-metadata schema must also remain generated
        Map<String, Object> props = commonPagedModelProps();

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, props);

        assertThat(files).containsKey("PageMeta.java");
    }

    @Test
    public void substituteGenericPagedModel_keepsNonPagedSchemas() throws IOException {
        Map<String, Object> props = commonPagedModelProps();

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, props);

        // Plain domain schemas and non-paged wrappers must still be generated
        assertThat(files).containsKey("User.java");
        assertThat(files).containsKey("Pet.java");
        assertThat(files).containsKey("UserList.java");
        assertThat(files).containsKey("SearchResult.java");
        assertThat(files).containsKey("PetSort.java");
    }

    @Test
    public void substituteGenericPagedModel_replacesReturnTypeInOperation() throws IOException {
        Map<String, Object> props = commonPagedModelProps();

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, props);

        // listUsers returns UserPage → must be replaced with PagedModel<User>
        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .assertMethod("listUsers")
                .hasReturnType("ResponseEntity<PagedModel<User>>");
    }

    @Test
    public void substituteGenericPagedModel_replacesExternalRefPagedSchema() throws IOException {
        // OrderPage uses PageMetadata from an external file — must still be detected and return type replaced
        Map<String, Object> props = commonPagedModelProps();

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, props);

        JavaFileAssert.assertThat(files.get("OrderApi.java"))
                .assertMethod("listOrders")
                .hasReturnType("ResponseEntity<PagedModel<Order>>");
    }

    @Test
    public void substituteGenericPagedModel_replacesAllOfPagedSchema() throws IOException {
        // PetPageAllOf uses the allOf detection path
        Map<String, Object> props = commonPagedModelProps();

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, props);

        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("listPetsPaged")
                .hasReturnType("ResponseEntity<PagedModel<Pet>>");
    }

    @Test
    public void substituteGenericPagedModel_importsPagedModelAndItemTypeInApiFile() throws IOException {
        Map<String, Object> props = commonPagedModelProps();

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, props);

        // The api file must import both the generated PagedModel and the item type
        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .fileContains("import org.openapitools.configuration.PagedModel")
                .fileContains("import org.openapitools.model.User");
    }

    @Test
    public void substituteGenericPagedModel_doesNotReplaceNonPagedReturnType() throws IOException {
        // findPets returns a plain array — must not be replaced
        Map<String, Object> props = commonPagedModelProps();

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, props);

        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("findPets")
                .hasReturnType("ResponseEntity<List<Pet>>");
    }

    /** Common properties shared by all substituteGenericPagedModel tests. */
    private Map<String, Object> commonPagedModelProps() {
        Map<String, Object> props = new HashMap<>();
        props.put(INTERFACE_ONLY, "true");
        props.put(SpringCodegen.SKIP_DEFAULT_INTERFACE, "true");
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.SUBSTITUTE_GENERIC_PAGED_MODEL, "true");
        return props;
    }

    /** Properties with annotations disabled — triggers model suppression. */
    private Map<String, Object> noAnnotationPagedModelProps() {
        Map<String, Object> props = commonPagedModelProps();
        props.put(DOCUMENTATION_PROVIDER, "none");
        props.put(ANNOTATION_LIBRARY, "none");
        return props;
    }

    @Test
    public void substituteGenericPagedModel_suppressesPagedSchemasWhenNoAnnotations() throws IOException {
        // With annotationLibrary=none, @ApiResponse is not generated → paged schemas not referenced
        // → they should be suppressed to avoid generating unused classes
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, noAnnotationPagedModelProps());

        assertThat(files).doesNotContainKey("UserPage.java");
        assertThat(files).doesNotContainKey("OrderPage.java");
        assertThat(files).doesNotContainKey("PetPageAllOf.java");
    }

    @Test
    public void substituteGenericPagedModel_suppressesPageMetaWhenNoAnnotations() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, noAnnotationPagedModelProps());

        // PageMetadata is only referenced by OrderPage (which is suppressed) → suppressed
        assertThat(files).doesNotContainKey("PageMetadata.java");
        // PageMeta is referenced by SearchResult (a non-paged schema) → must be kept
        assertThat(files).containsKey("PageMeta.java");
    }

    @Test
    public void substituteGenericPagedModel_respectsSchemaMappingForItemType() throws IOException {
        // When the item schema (User) is mapped to an external FQN via schemaMappings,
        // the PagedModel type arg must use the mapped FQN, not the raw schema name.
        Map<String, Object> props = commonPagedModelProps();

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, props,
                configurator -> configurator.addSchemaMapping("User", "com.example.external.ExternalUser"));

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .assertMethod("listUsers")
                .hasReturnType("ResponseEntity<PagedModel<com.example.external.ExternalUser>>");
    }

    @Test
    public void substituteGenericPagedModel_respectsSchemaMappingWithImportMappingForItemType() throws IOException {
        // When the item schema (User) is mapped to an external FQN via schemaMappings,
        // the PagedModel type arg must use the mapped FQN, not the raw schema name.
        Map<String, Object> props = commonPagedModelProps();

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, props,
                configurator -> configurator
                        .addSchemaMapping("User", "ExternalUser")
                        .addImportMapping("ExternalUser", "com.example.external.ExternalUser"));

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .hasImports("com.example.external.ExternalUser")
                .assertMethod("listUsers")
                .hasReturnType("ResponseEntity<PagedModel<ExternalUser>>");
    }

    @Test
    public void substituteGenericPagedModel_generatesPagedModelSupportingFile() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, commonPagedModelProps());

        assertThat(files).containsKey("PagedModel.java");
    }

    @Test
    public void substituteGenericPagedModel_doesNotGeneratePagedModelFileWhenCustomMapping() throws IOException {
        Map<String, Object> props = commonPagedModelProps();

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, props,
                configurator -> configurator
                        .addImportMapping("PagedModel", "com.example.custom.MyPagedModel"));

        assertThat(files).doesNotContainKey("PagedModel.java");
    }

    @Test
    public void substituteGenericPagedModel_respectsCustomImportMappingClassName() throws IOException {
        // When the user remaps "PagedModel" to a FQN with a different simple class name,
        // the generated code must use that simple name (not "PagedModel") as the type token
        // and emit the correct import for the custom FQN.
        Map<String, Object> props = commonPagedModelProps();

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, props,
                configurator -> configurator
                        .addImportMapping("PagedModel", "com.example.custom.MyPagedModel"));

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .hasImports("com.example.custom.MyPagedModel")
                .assertMethod("listUsers")
                .hasReturnType("ResponseEntity<MyPagedModel<User>>");
    }

    // substituteGenericPagedModel — spring-http-interface
    // -------------------------------------------------------------------------

    @Test
    public void substituteGenericPagedModel_springHttpInterface_replacesReturnTypeInOperation() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_HTTP_INTERFACE,
                springHttpInterfacePagedModelProps());

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .assertMethod("listUsers")
                .hasReturnType("ResponseEntity<PagedModel<User>>");
    }

    @Test
    public void substituteGenericPagedModel_springHttpInterface_generatesPagedModelSupportingFile() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_HTTP_INTERFACE,
                springHttpInterfacePagedModelProps());

        assertThat(files).containsKey("PagedModel.java");
    }

    @Test
    public void substituteGenericPagedModel_springHttpInterface_doesNotGeneratePagedModelFileWhenCustomMapping() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_HTTP_INTERFACE,
                springHttpInterfacePagedModelProps(),
                configurator -> configurator.addImportMapping("PagedModel", "com.example.custom.MyPagedModel"));

        assertThat(files).doesNotContainKey("PagedModel.java");
    }

    @Test
    public void substituteGenericPagedModel_springHttpInterface_respectsCustomImportMappingClassName() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_HTTP_INTERFACE,
                springHttpInterfacePagedModelProps(),
                configurator -> configurator.addImportMapping("PagedModel", "com.example.custom.MyPagedModel"));

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .hasImports("com.example.custom.MyPagedModel")
                .assertMethod("listUsers")
                .hasReturnType("ResponseEntity<MyPagedModel<User>>");
    }

    /** Common properties for substituteGenericPagedModel tests using spring-http-interface. */
    private Map<String, Object> springHttpInterfacePagedModelProps() {
        Map<String, Object> props = new HashMap<>();
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.USE_SPRING_BOOT3, "true");
        props.put(SpringCodegen.SUBSTITUTE_GENERIC_PAGED_MODEL, "true");
        return props;
    }

    // -------------------------------------------------------------------------
    // substituteGenericPagedModel — spring-cloud
    // -------------------------------------------------------------------------

    @Test
    public void substituteGenericPagedModel_springCloud_replacesReturnTypeInOperation() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_CLOUD_LIBRARY,
                springCloudPagedModelProps());

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .assertMethod("listUsers")
                .hasReturnType("ResponseEntity<PagedModel<User>>");
    }

    @Test
    public void substituteGenericPagedModel_springCloud_generatesPagedModelSupportingFile() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_CLOUD_LIBRARY,
                springCloudPagedModelProps());

        assertThat(files).containsKey("PagedModel.java");
    }

    @Test
    public void substituteGenericPagedModel_springCloud_doesNotGeneratePagedModelFileWhenCustomMapping() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_CLOUD_LIBRARY,
                springCloudPagedModelProps(),
                configurator -> configurator.addImportMapping("PagedModel", "com.example.custom.MyPagedModel"));

        assertThat(files).doesNotContainKey("PagedModel.java");
    }

    @Test
    public void substituteGenericPagedModel_springCloud_respectsCustomImportMappingClassName() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_CLOUD_LIBRARY,
                springCloudPagedModelProps(),
                configurator -> configurator.addImportMapping("PagedModel", "com.example.custom.MyPagedModel"));

        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .hasImports("com.example.custom.MyPagedModel")
                .assertMethod("listUsers")
                .hasReturnType("ResponseEntity<MyPagedModel<User>>");
    }

    /** Common properties for substituteGenericPagedModel tests using spring-cloud. */
    private Map<String, Object> springCloudPagedModelProps() {
        Map<String, Object> props = new HashMap<>();
        props.put(SpringCodegen.USE_TAGS, "true");
        props.put(SpringCodegen.SUBSTITUTE_GENERIC_PAGED_MODEL, "true");
        return props;
    }


    // -------------------------------------------------------------------------
    // substituteGenericPagedModel — modelNameSuffix / modelNamePrefix
    // -------------------------------------------------------------------------

    @Test
    public void substituteGenericPagedModel_withModelNameSuffix_replacesReturnType() throws IOException {
        // When modelNameSuffix is set the returnBaseType includes the suffix,
        // so the registry lookup must also use the suffix-applied key.
        Map<String, Object> props = commonPagedModelProps();

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, props,
                configurator -> configurator.addAdditionalProperty("modelNameSuffix", "Dto"));

        // listUsers returns UserPage → suffix applied → UserPageDto → replaced with PagedModel<UserDto>
        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .assertMethod("listUsers")
                .hasReturnType("ResponseEntity<PagedModel<UserDto>>");
    }

    @Test
    public void substituteGenericPagedModel_withModelNamePrefix_replacesReturnType() throws IOException {
        // When modelNamePrefix is set the returnBaseType includes the prefix,
        // so the registry lookup must also use the prefix-applied key.
        Map<String, Object> props = commonPagedModelProps();

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, props,
                configurator -> configurator.addAdditionalProperty("modelNamePrefix", "My"));

        // listUsers returns UserPage → prefix applied → MyUserPage → replaced with PagedModel<MyUser>
        JavaFileAssert.assertThat(files.get("UserApi.java"))
                .assertMethod("listUsers")
                .hasReturnType("ResponseEntity<PagedModel<MyUser>>");
    }

    @Test
    public void substituteGenericPagedModel_withModelNameSuffix_suppressesPagedSchemasWhenNoAnnotations()
            throws IOException {
        // Verify schema suppression also works correctly under modelNameSuffix
        // (objs keys are suffix-applied, registry keys must match them).
        Map<String, Object> props = noAnnotationPagedModelProps();

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/petstore-paged-model.yaml", SPRING_BOOT, props,
                configurator -> configurator.addAdditionalProperty("modelNameSuffix", "Dto"));

        assertThat(files).doesNotContainKey("UserPageDto.java");
        assertThat(files).doesNotContainKey("OrderPageDto.java");
        assertThat(files).doesNotContainKey("PetPageAllOfDto.java");
    }


    @DataProvider(name = "replaceOneOf")
    public Object[][] replaceOneOf() {
        return new Object[][]{
                {"src/test/resources/3_0/oneOf_issue_23527.yaml"},
                {"src/test/resources/3_0/oneOf_issue_23527_1.yaml"},
                {"src/test/resources/3_0/oneOf_issue_23527_2.yaml"}
        };
    }

    @Test(dataProvider = "replaceOneOf" )
    void replaceOneOfByDiscriminatorMapping(String file) throws IOException {
        Map<String, File> files = generateFromContract(file, SPRING_BOOT,
                Map.of(GENERATE_MODEL_DOCS, false, GENERATE_APIS, false, INTERFACE_ONLY, true),
                codegen -> codegen.addOpenapiNormalizer("REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING", "true"));

        JavaFileAssert.assertThat(files.get("GeoJsonObject.java"))
                .isNormalClass()
                .doesNotExtendsClasses()
                .fileContains("String type")
                .fileDoesNotContain("coordinates")
                .assertTypeAnnotations()
                .containsWithNameAndAttributes("JsonTypeInfo", Map.of("include", "JsonTypeInfo.As.PROPERTY", "property", "\"type\""))
                .containsWithName("JsonSubTypes")
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "MultiPolygon.class", "name", "\"MultiPolygon\""))
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "Polygon.class", "name", "\"Polygon\""));
        ;

        JavaFileAssert.assertThat(files.get("Polygon.java"))
                .extendsClass("GeoJsonObject")
                .fileDoesNotContain(" type;")
                .doesNotImplementInterfaces("GeoJsonObject")
                .fileContains("List<Double> coordinates")
                .fileDoesNotContain("@JsonSubTypes");
    }

    @Test
    void oneOf_issue_19261() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/3_0/oneOf_issue_19261.yaml", SPRING_BOOT,
                Map.of(GENERATE_MODEL_DOCS, false, GENERATE_APIS, false, INTERFACE_ONLY, true),
                codegen -> codegen.addOpenapiNormalizer("REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING", "true"));
        JavaFileAssert.assertThat(files.get("Product.java"))
                .isNormalClass()
                .doesNotExtendsClasses()
                .fileContains("AboType type")
                .assertTypeAnnotations()
                .containsWithNameAndAttributes("JsonTypeInfo", Map.of("include", "JsonTypeInfo.As.PROPERTY", "property", "\"type\""))
                .containsWithName("JsonSubTypes")
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "HomeProduct.class", "name", "\"home\""))
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "InternetProduct.class", "name", "\"internet\""));
        JavaFileAssert.assertThat(files.get("InternetProduct.java"))
                .extendsClass("Product");
    }

    @Test
    void oneOf_issue_22013() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/3_0/oneOf_issue_22013.yaml", SPRING_BOOT,
                Map.of(GENERATE_MODEL_DOCS, false, GENERATE_APIS, false, INTERFACE_ONLY, true),
                codegen -> codegen.addOpenapiNormalizer("REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING", "true"));
        JavaFileAssert.assertThat(files.get("Main.java"))
                .isNormalClass()
                .doesNotExtendsClasses()
                .fileDoesNotContain("String jobType")
                .assertTypeAnnotations()
                .containsWithNameAndAttributes("JsonTypeInfo", Map.of("include", "JsonTypeInfo.As.PROPERTY", "property", "\"jobType\""))
                .containsWithName("JsonSubTypes")
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "A.class", "name", "\"A\""))
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "B.class", "name", "\"B\""));
        JavaFileAssert.assertThat(files.get("B.java"))
                .extendsClass("Main")
                .fileContains("String jobType;");
    }

    @Test
    void oneOf_issue_23577() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/3_0/oneOf_issue_23577.yaml", SPRING_BOOT,
                Map.of(GENERATE_MODEL_DOCS, false, GENERATE_APIS, false, INTERFACE_ONLY, true),
                codegen -> codegen.addOpenapiNormalizer("REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING", "true"));
        JavaFileAssert.assertThat(files.get("Event.java"))
                .isNormalClass()
                .doesNotExtendsClasses()
                .fileDoesNotContain("String type")
                .assertTypeAnnotations()
                .containsWithNameAndAttributes("JsonTypeInfo", Map.of("include", "JsonTypeInfo.As.PROPERTY", "property", "\"type\""))
                .containsWithName("JsonSubTypes")
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "CreatedEvent.class", "name", "\"created\""))
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "UpdatedEvent.class", "name", "\"updated\""));
        JavaFileAssert.assertThat(files.get("CreatedEvent.java"))
                .extendsClass("Event")
                .implementsInterfaces("com.example.Notification")
                .fileContains("String type;");
    }

    @Test
    void oneOf_issue_23577_userDefinedXImplements() throws IOException {
        // Default oneOf-interface generation (without REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING):
        // a member schema that already declares its own x-implements must still be able to
        // receive the oneOf interface, i.e. the user-supplied x-implements value must remain mutable.
        Map<String, File> files = generateFromContract("src/test/resources/3_0/oneOf_issue_23577.yaml", SPRING_BOOT,
                Map.of(GENERATE_MODEL_DOCS, false, GENERATE_APIS, false, INTERFACE_ONLY, true));
        JavaFileAssert.assertThat(files.get("CreatedEvent.java"))
                .implementsInterfaces("com.example.Notification", "Event");
        JavaFileAssert.assertThat(files.get("UpdatedEvent.java"))
                .implementsInterfaces("Event");
    }

    @Test
    void oneof_polymorphism_and_inheritance() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/3_0/oneof_polymorphism_and_inheritance.yaml", SPRING_BOOT,
                Map.of(MODEL_NAME_SUFFIX, "Dto",
                        GENERATE_MODEL_DOCS, false, GENERATE_APIS, false, INTERFACE_ONLY, true),
                codegen -> codegen.addOpenapiNormalizer("REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING", "true"));
        JavaFileAssert.assertThat(files.get("FruitDto.java"))
                .isNormalClass()
                .assertTypeAnnotations().containsWithName("JsonSubTypes")
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "AppleDto.class", "name", "\"APPLE\""))
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "BananaDto.class", "name", "\"BANANA\""));

        JavaFileAssert.assertThat(files.get("BananaDto.java"))
                .isNormalClass()
                .extendsClass("FruitDto");
    }

    @Test
    void oneOf_issue_14769() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/3_0/oneOf_issue_14769.yaml", SPRING_BOOT,
                Map.of(MODEL_NAME_SUFFIX, "Dto",
                        GENERATE_MODEL_DOCS, false, GENERATE_APIS, false, INTERFACE_ONLY, true),
                codegen -> codegen.addOpenapiNormalizer("REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING", "true"));

        JavaFileAssert.assertThat(files.get("VehicleDto.java"))
                .isNormalClass()
                .assertTypeAnnotations().containsWithName("JsonSubTypes")
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "CarDto.class", "name", "\"car\""))
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "PlaneDto.class", "name", "\"plane\""));

        JavaFileAssert.assertThat(files.get("CarDto.java"))
                .isNormalClass()
                .extendsClass("VehicleDto");
    }

    @Test
    void oneOf_single_alternative_with_description_is_removed_with_default_normalization() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/3_0/oneOf_single_alternative_normalization.yaml", SPRING_BOOT,
                Map.of(GENERATE_MODEL_DOCS, false, GENERATE_APIS, false, INTERFACE_ONLY, true));

        assertThat(files).doesNotContainKey("Shape.java");
        assertThat(files).containsKeys("Circle.java");
        JavaFileAssert.assertThat(files.get("Circle.java")).fileContains("class Circle", "kind", "radius")
                .fileDoesNotContain("description = \"A shape to draw.\"");
        assertThat(files).containsKeys("NullableShape.java");
        JavaFileAssert.assertThat(files.get("NullableShape.java")).fileContains("description = \"A shape to draw.\"");
    }

    @Test
    void disableDiscriminatorJsonIgnorePropertiesIsTrueThenJsonIgnorePropertiesShouldBeNotAdded() throws IOException {
        final Map<String, File> files = generateFromContract("src/test/resources/3_0/java/issue12777.yaml", SPRING_BOOT,
            Map.of(DISABLE_DISCRIMINATOR_JSON_IGNORE_PROPERTIES, "true"));
        JavaFileAssert.assertThat(files.get("BaseConfiguration.java"))
            .assertTypeAnnotations().doesNotContainWithName("JsonIgnoreProperties");
        JavaFileAssert.assertThat(files.get("BaseConfiguration.java"))
            .assertMethod("getType").hasAnnotation("NotNull");
    }

    @Test
    void disableDiscriminatorJsonIgnorePropertiesIsFalseThenJsonIgnorePropertiesShouldBeAdded() throws IOException {
        final Map<String, File> files = generateFromContract("src/test/resources/3_0/java/issue12777.yaml", SPRING_BOOT,
            Map.of(DISABLE_DISCRIMINATOR_JSON_IGNORE_PROPERTIES, "false"));
        JavaFileAssert.assertThat(files.get("BaseConfiguration.java"))
            .assertTypeAnnotations().containsWithName("JsonIgnoreProperties");
        JavaFileAssert.assertThat(files.get("BaseConfiguration.java"))
            .assertMethod("getType").doesNotHaveAnnotation("NotNull");
    }

    // useEnumValueInterface tests
    // -------------------------------------------------------------------------

    @Test
    public void useEnumValueInterface_isDisabledByDefault() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/enum-value-interface.yaml", SPRING_BOOT, new HashMap<>());

        assertThat(files).doesNotContainKey("ValuedEnum.java");
        JavaFileAssert.assertThat(files.get("OrderStatus.java"))
                .fileDoesNotContain("implements ValuedEnum");
    }

    @Test
    public void useEnumValueInterface_generatesInterface() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/enum-value-interface.yaml", SPRING_BOOT,
                Map.of(USE_ENUM_VALUE_INTERFACE, "true"));

        assertThat(files).containsKey("ValuedEnum.java");
        JavaFileAssert.assertThat(files.get("ValuedEnum.java"))
                .isInterface()
                .fileContains("interface ValuedEnum<T>")
                .hasImports("jakarta.annotation.Generated");
    }

    @Test
    public void useEnumValueInterface_topLevelEnumImplementsInterface() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/enum-value-interface.yaml", SPRING_BOOT,
                Map.of(USE_ENUM_VALUE_INTERFACE, "true"));

        JavaFileAssert.assertThat(files.get("OrderStatus.java"))
                .fileContains("implements ValuedEnum<String>")
                .hasImports("org.openapitools.configuration.ValuedEnum");
    }

    @Test
    public void useEnumValueInterface_inlineEnumImplementsInterface() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/enum-value-interface.yaml", SPRING_BOOT,
                Map.of(USE_ENUM_VALUE_INTERFACE, "true"));

        JavaFileAssert.assertThat(files.get("Order.java"))
                .fileContains("implements ValuedEnum<String>")
                .hasImports("org.openapitools.configuration.ValuedEnum");
    }

    @Test
    public void useEnumValueInterface_noFileGeneratedWithCustomImportMapping() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/enum-value-interface.yaml", SPRING_BOOT,
                Map.of(USE_ENUM_VALUE_INTERFACE, "true"),
                configurator -> configurator
                        .addImportMapping("ValuedEnum", "com.example.custom.ValuedEnum"));

        assertThat(files).doesNotContainKey("ValuedEnum.java");
    }

    @Test
    public void useEnumValueInterface_customImportMappingUsedInGeneratedCode() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/enum-value-interface.yaml", SPRING_BOOT,
                Map.of(USE_ENUM_VALUE_INTERFACE, "true"),
                configurator -> configurator
                        .addImportMapping("ValuedEnum", "com.example.custom.ValuedEnum"));

        JavaFileAssert.assertThat(files.get("OrderStatus.java"))
                .fileContains("implements ValuedEnum<String>")
                .hasImports("com.example.custom.ValuedEnum");
    }

    @Test
    void schemaMappingWithNullableAllOfRendersNullableJavaProperty() throws IOException {
        // When a schema is substituted via schemaMapping and a property wraps it with
        // "nullable: true + allOf: [$ref]", the Java Spring generator must render the
        // property with the mapped FQN inside JsonNullable<T>.
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/schema-mapping-nullable-allof.yaml",
                SPRING_BOOT,
                new HashMap<>(),
                configurator -> configurator.addSchemaMapping("ExternalModel", "com.example.ExternalModel"));

        JavaFileAssert.assertThat(files.get("MyObject.java"))
                .assertProperty("optionalRef").withType("JsonNullable<com.example.ExternalModel>");
    }

    @Test
    public void shouldPassXSpringProvideArgsToOverridableMethodWithApiInterfaceRequestMapping() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec(
                "src/test/resources/3_0/spring/x-spring-provide-args-api-interface.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setLibrary(SPRING_BOOT);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(REQUEST_MAPPING_OPTION, SpringCodegen.RequestMappingMode.api_interface.name());

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/FooApi.java"))
                .fileContains("default ResponseEntity<Void> _foo(")
                .fileContains("@Parameter(hidden = true) @Size(max = 64) String providedArg")
                .fileContains("return foo(providedArg);")
                .fileContains("default  ResponseEntity<Void> foo(String providedArg)");
    }

    @Test
    public void shouldIncludeXSpringProvideArgsInDelegateWithApiInterfaceRequestMapping() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec(
                "src/test/resources/3_0/spring/x-spring-provide-args-api-interface.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setLibrary(SPRING_BOOT);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(REQUEST_MAPPING_OPTION, SpringCodegen.RequestMappingMode.api_interface.name());

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/FooApi.java"))
                .fileContains("@Parameter(hidden = true) @Size(max = 64) String providedArg")
                .fileContains("return getDelegate().foo(providedArg);");
        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/FooApiDelegate.java"))
                .fileContains("default ResponseEntity<Void> foo(String providedArg)");
    }

    @Test
    public void shouldPassXSpringProvideArgsFromControllerToDelegate() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec(
                "src/test/resources/3_0/spring/x-spring-provide-args-api-interface.yaml");
        final SpringCodegen codegen = new SpringCodegen() {
            @Override
            public void processOpts() {
                super.processOpts();
                additionalProperties().put("_api_controller_impl_", true);
            }

            @Override
            public OperationsMap postProcessOperationsWithModels(OperationsMap objs, List<ModelMap> allModels) {
                OperationsMap operations = super.postProcessOperationsWithModels(objs, allModels);
                operations.put("_api_controller_impl_", true);
                return operations;
            }
        };
        codegen.setOpenAPI(openAPI);
        codegen.setLibrary(SPRING_BOOT);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/FooApiController.java"))
                .fileContains("@Parameter(hidden = true) @Size(max = 64) String providedArg")
                .fileContains("return delegate.foo(providedArg);");
        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/FooApiDelegate.java"))
                .fileContains("default ResponseEntity<Void> foo(String providedArg)");
    }

    @Test
    public void shouldIncludeXSpringProvideArgsWithInterfaceOnlyWithoutDelegatePattern() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec(
                "src/test/resources/3_0/spring/x-spring-provide-args-api-interface.yaml");
        final SpringCodegen codegen = new SpringCodegen();
        codegen.setOpenAPI(openAPI);
        codegen.setLibrary(SPRING_BOOT);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(INTERFACE_ONLY, "true");
        codegen.additionalProperties().put(DELEGATE_PATTERN, "false");
        codegen.additionalProperties().put(REQUEST_MAPPING_OPTION, SpringCodegen.RequestMappingMode.api_interface.name());

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/FooApi.java"))
                .fileContains("default ResponseEntity<Void> foo(")
                .fileContains("@Parameter(hidden = true) @Size(max = 64) String providedArg")
                .fileDoesNotContain("default ResponseEntity<Void> _foo(")
                .fileDoesNotContain("return foo(providedArg);");
    }

    @DataProvider(name = "reactiveWithoutPageableWithAndWithoutProvidedArgs")
    public Object[][] reactiveWithoutPageableWithAndWithoutProvidedArgs() {
        return new Object[][]{
                {"src/test/resources/3_0/spring/x-spring-provide-args-api-interface.yaml", true, true,
                        "return getDelegate().foo(exchange, providedArg);",
                        "default Mono<ResponseEntity<Void>> foo(ServerWebExchange exchange, String providedArg)"},
                {"src/test/resources/3_0/spring/x-spring-no-provide-args-api-interface.yaml", false, true,
                        "return getDelegate().foo(exchange);",
                        "default Mono<ResponseEntity<Void>> foo(ServerWebExchange exchange)"},
                {"src/test/resources/3_0/spring/x-spring-provide-args-api-interface.yaml", true, false,
                        "return getDelegate().foo(providedArg);",
                        "default Mono<ResponseEntity<Void>> foo(String providedArg)"},
                {"src/test/resources/3_0/spring/x-spring-no-provide-args-api-interface.yaml", false, false,
                        "return getDelegate().foo();",
                        "default Mono<ResponseEntity<Void>> foo()"}
        };
    }

    @Test(dataProvider = "reactiveWithoutPageableWithAndWithoutProvidedArgs")
    public void shouldGenerateReactiveWithoutPageableWithAndWithoutXSpringProvidedArgs(
            String spec,
            boolean hasProvidedArgs,
            boolean includeHttpRequestContext,
            String expectedDelegateCall,
            String expectedApiDelegateMethodSignature) throws IOException {
        Map<String, File> files = generateFromContract(
                spec,
                SPRING_BOOT,
                Map.of(DELEGATE_PATTERN, "true",
                        REACTIVE, "true",
                        INCLUDE_HTTP_REQUEST_CONTEXT, Boolean.toString(includeHttpRequestContext)));

        JavaFileAssert.assertThat(files.get("FooApi.java"))
                .fileContains(expectedDelegateCall)
                .fileDoesNotContain("foo(,", "exchangenull", "exchangeprovidedArg", "exchange, );");
        JavaFileAssert.assertThat(files.get("FooApiDelegate.java"))
                .fileContains(expectedApiDelegateMethodSignature)
                .fileDoesNotContain("foo(,", "exchangeprovidedArg");
        if (hasProvidedArgs) {
            JavaFileAssert.assertThat(files.get("FooApi.java"))
                    .fileContains("@Parameter(hidden = true) @Size(max = 64) String providedArg");
        } else {
            JavaFileAssert.assertThat(files.get("FooApi.java"))
                    .fileDoesNotContain("providedArg");
        }
    }

    @DataProvider(name = "requestContextReactiveAndDelegateArgs")
    public Object[][] requestContextReactiveAndDelegateArgs() {
        return new Object[][]{
                {false, false, "return getDelegate().findFoo(pageable, providedArg);"},
                {false, true, "return getDelegate().findFoo(servletRequest, pageable, providedArg);"},
                {true, false, "return getDelegate().findFoo(pageable, providedArg);"},
                {true, true, "return getDelegate().findFoo(exchange, pageable, providedArg);"}
        };
    }

    @Test(dataProvider = "requestContextReactiveAndDelegateArgs")
    public void shouldSeparatePageableAndXSpringProvideArgsForRequestContextAndReactiveCombinations(
            boolean reactive,
            boolean includeHttpRequestContext,
            String expectedDelegateCall) throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/x-spring-provide-args-pageable.yaml",
                SPRING_BOOT,
                Map.of(DELEGATE_PATTERN, "true",
                        REACTIVE, Boolean.toString(reactive),
                        INCLUDE_HTTP_REQUEST_CONTEXT, Boolean.toString(includeHttpRequestContext)));

        JavaFileAssert.assertThat(files.get("FooApi.java"))
                .fileContains(expectedDelegateCall)
                .fileDoesNotContain("findFoo(,", "servletRequestpageable", "exchangepageable");
        JavaFileAssert.assertThat(files.get("FooApiDelegate.java"))
                .fileContains(expectedApiDelegateMethodSignature(reactive, includeHttpRequestContext))
                .fileDoesNotContain("findFoo(,", "servletRequestpageable", "exchangepageable");
    }

    private String expectedApiDelegateMethodSignature(boolean reactive, boolean includeHttpRequestContext) {
        String returnType = reactive ? "Mono<ResponseEntity<Void>>" : "ResponseEntity<Void>";
        String contextParameter = "";
        if (includeHttpRequestContext) {
            contextParameter = reactive ? "ServerWebExchange exchange, " : "HttpServletRequest servletRequest, ";
        }
        return "default " + returnType + " findFoo(" + contextParameter + "final Pageable pageable, String providedArg)";
    }

    @Test(dataProvider = "requestContextReactiveAndDelegateArgs")
    public void shouldSeparatePageableAndXSpringProvideArgsForApiInterfaceDelegateMethodCombinations(
            boolean reactive,
            boolean includeHttpRequestContext,
            String expectedDelegateCall) throws IOException {
        String expectedOverrideCall = expectedDelegateCall.replace("getDelegate().findFoo", "findFoo");
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/x-spring-provide-args-pageable.yaml",
                SPRING_BOOT,
                Map.of(INTERFACE_ONLY, "true",
                        DELEGATE_PATTERN, "true",
                        REQUEST_MAPPING_OPTION, SpringCodegen.RequestMappingMode.api_interface.name(),
                        REACTIVE, Boolean.toString(reactive),
                        INCLUDE_HTTP_REQUEST_CONTEXT, Boolean.toString(includeHttpRequestContext)));

        JavaFileAssert.assertThat(files.get("FooApi.java"))
                .fileContains(expectedOverrideCall)
                .fileDoesNotContain("findFoo(,", "servletRequestpageable", "exchangepageable");
    }

    @Test
    public void shouldSeparatePageableAndXSpringProvideArgsInReactiveControllerImplementation() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        String outputPath = output.getAbsolutePath().replace('\\', '/');

        final OpenAPI openAPI = TestUtils.parseFlattenSpec(
                "src/test/resources/3_0/spring/x-spring-provide-args-pageable.yaml");
        final SpringCodegen codegen = new SpringCodegen() {
            @Override
            public void processOpts() {
                super.processOpts();
                additionalProperties().put("_api_controller_impl_", true);
            }

            @Override
            public OperationsMap postProcessOperationsWithModels(OperationsMap objs, List<ModelMap> allModels) {
                OperationsMap operations = super.postProcessOperationsWithModels(objs, allModels);
                operations.put("_api_controller_impl_", true);
                return operations;
            }
        };
        codegen.setOpenAPI(openAPI);
        codegen.setLibrary(SPRING_BOOT);
        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(DELEGATE_PATTERN, "true");
        codegen.additionalProperties().put(REACTIVE, "true");
        codegen.additionalProperties().put(USE_RESPONSE_ENTITY, "false");

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGenerateMetadata(false);
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");

        generator.opts(input).generate();

        JavaFileAssert.assertThat(Paths.get(outputPath + "/src/main/java/org/openapitools/api/FooApiController.java"))
                .fileContains("return delegate.findFoo(pageable, providedArg);")
                .fileDoesNotContain("findFoo(,", "delegate.findFoo(,");
    }

    @Test
    void issue24003() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/issue_24003.yaml", SPRING_BOOT,
                Map.of(USE_SPRING_BOOT4, true, MODEL_NAME_SUFFIX, "DTO", INTERFACE_ONLY, "true"));
        JavaFileAssert.assertThat(files.get("BrLockDTO.java")).isInterface()
                .assertTypeAnnotations()
                .containsWithNameAndAttributes("JsonTypeInfo", Map.of("use", "JsonTypeInfo.Id.NAME", "include", "JsonTypeInfo.As.PROPERTY", "property", "\"lockType\"", "visible", "true"))
                .containsWithName("JsonSubTypes")
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "ComponentBrLockDTO.class", "name", "\"COMPONENT\""))
                .recursivelyContainsWithNameAndAttributes("JsonSubTypes.Type", Map.of("value", "UserBrLockDTO.class", "name", "\"USER\""));
        JavaFileAssert.assertThat(files.get("ComponentBrLockDTO.java")).implementsInterfaces("BrLockDTO")
                .fileDoesNotContain("@JsonTypeName");
        JavaFileAssert.assertThat(files.get("UserBrLockDTO.java")).implementsInterfaces("BrLockDTO")
                .fileDoesNotContain("@JsonTypeName");
    }

    // ========== x-jackson-default-impl / typeInfoDefaultImpls tests ==========

    @Test(description = "x-jackson-default-impl on deduction schema emits defaultImpl in @JsonTypeInfo")
    public void xJacksonDefaultImplOnDeductionSchemaEmitsDefaultImpl() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(USE_DEDUCTION_FOR_ONE_OF_INTERFACES, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/jackson-default-impl.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("Animal.java"))
                .fileContains("@JsonTypeInfo(use = JsonTypeInfo.Id.DEDUCTION, defaultImpl = Dog.class)");
    }

    @Test(description = "typeInfoDefaultImpls config option on deduction schema emits defaultImpl in @JsonTypeInfo")
    public void typeInfoDefaultImplsConfigOptionOnDeductionSchemaEmitsDefaultImpl() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(USE_DEDUCTION_FOR_ONE_OF_INTERFACES, "true");
        additionalProperties.put(TYPE_INFO_DEFAULT_IMPLS, Map.of("Animal", "Dog"));

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/oneof_polymorphism_and_inheritance.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("Animal.java"))
                .fileContains("@JsonTypeInfo(use = JsonTypeInfo.Id.DEDUCTION, defaultImpl = Dog.class)");
    }

    @Test(description = "typeInfoDefaultImpls overrides x-jackson-default-impl on deduction schema")
    public void typeInfoDefaultImplsOverridesSchemaAnnotationOnDeductionSchema() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(USE_DEDUCTION_FOR_ONE_OF_INTERFACES, "true");
        // Override x-jackson-default-impl: Dog (set in YAML) with Cat via config option
        additionalProperties.put(TYPE_INFO_DEFAULT_IMPLS, Map.of("Animal", "Cat"));

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/jackson-default-impl.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("Animal.java"))
                .fileContains("defaultImpl = Cat.class")
                .fileDoesNotContain("defaultImpl = Dog.class");
    }

    @Test(description = "x-jackson-default-impl on discriminator schema emits defaultImpl in @JsonTypeInfo")
    public void xJacksonDefaultImplOnDiscriminatorSchemaEmitsDefaultImpl() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/jackson-default-impl.yaml", SPRING_BOOT, new HashMap<>());

        JavaFileAssert.assertThat(files.get("Fruit.java"))
                .fileContains("defaultImpl = Apple.class");
    }

    @Test(description = "no defaultImpl when neither x-jackson-default-impl nor typeInfoDefaultImpls is set")
    public void noDefaultImplWhenNeitherSourceIsSet() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(USE_DEDUCTION_FOR_ONE_OF_INTERFACES, "true");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/oneof_polymorphism_and_inheritance.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("Animal.java"))
                .fileDoesNotContain("defaultImpl");
    }

    @Test(description = "typeInfoDefaultImpls applies model name suffix to resolved default impl")
    public void typeInfoDefaultImplsAppliesModelNameSuffix() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(USE_DEDUCTION_FOR_ONE_OF_INTERFACES, "true");
        additionalProperties.put(TYPE_INFO_DEFAULT_IMPLS, Map.of("Animal", "Dog"));
        additionalProperties.put(MODEL_NAME_SUFFIX, "Dto");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/oneof_polymorphism_and_inheritance.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("AnimalDto.java"))
                .fileContains("defaultImpl = DogDto.class");
    }

    /**
     * Issue #24401: the {@code @JsonInclude(NON_ABSENT)} annotation must no longer be emitted for
     * {@code JsonNullable<T>} fields, as the JsonNullable module already governs their inclusion.
     */
    @Test
    void optionalNullableField_withOpenApiNullable_hasNoJsonIncludeAnnotation() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/kotlin/required-nullable-4-states.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.OPENAPI_NULLABLE, "true"));

        Path modelFile = files.get("TestModel.java").toPath();
        assertFileNotContains(modelFile, "@JsonInclude(JsonInclude.Include.NON_ABSENT)");
        JavaFileAssert.assertThat(files.get("TestModel.java"))
                .assertProperty("optionalNullable").withType("JsonNullable<String>")
                .assertPropertyAnnotations().doesNotContainWithName("JsonInclude");
    }

    /**
     * Issue #24401 (safe-but-noisy): with no flags set, the generator defaults to weak/7.23.0 behavior —
     * NO policy {@code @JsonInclude} or {@code @JsonSetter(nulls)} annotations are emitted, deferring
     * entirely to the global ObjectMapper.
     */
    @Test
    void jsonInclude_unset_emitsNoPolicyAnnotations() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/kotlin/required-nullable-4-states.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.OPENAPI_NULLABLE, "true"));

        Path modelFile = files.get("TestModel.java").toPath();
        assertFileNotContains(modelFile, "@JsonInclude(");
        assertFileNotContains(modelFile, "@JsonSetter(");
    }

    /**
     * Issue #24401: default matrix for JAVA-SPRING when {@code generateJsonIncludeAnnotations=true}
     * (openApiNullable=true). required non-nullable -> NON_NULL, required nullable -> ALWAYS,
     * optional non-nullable -> NON_NULL (default policy), optional nullable -> no annotation.
     */
    @Test
    void jsonInclude_defaultMatrix() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/kotlin/required-nullable-4-states.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.OPENAPI_NULLABLE, "true",
                        CodegenConstants.GENERATE_JSON_INCLUDE_ANNOTATIONS, "true"));

        JavaFileAssert.assertThat(files.get("TestModel.java"))
                .assertProperty("requiredNonNullable").assertPropertyAnnotations()
                .containsWithNameAndAttributes("JsonInclude", Map.of("value", "JsonInclude.Include.NON_NULL")).toProperty().toType()
                .assertProperty("requiredNullable").assertPropertyAnnotations()
                .containsWithNameAndAttributes("JsonInclude", Map.of("value", "JsonInclude.Include.ALWAYS")).toProperty().toType()
                .assertProperty("optionalNonNullable").assertPropertyAnnotations()
                .containsWithNameAndAttributes("JsonInclude", Map.of("value", "JsonInclude.Include.NON_NULL")).toProperty().toType()
                .assertProperty("optionalNullable").assertPropertyAnnotations()
                .doesNotContainWithName("JsonInclude");
    }

    /**
     * Issue #24401 (safe-but-noisy): {@code generateJsonSetterNullsAnnotations=true} emits
     * {@code @JsonSetter(nulls = Nulls.SKIP)} on optional non-nullable fields (openApiNullable=false);
     * leaving it unset emits none.
     */
    @Test
    void jsonSetterNulls_generateFlag_controlsEmission() throws IOException {
        Map<String, File> withFlag = generateFromContract(
                "src/test/resources/3_0/spring/issue_24401_json_include_per_schema.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.OPENAPI_NULLABLE, "false",
                        CodegenConstants.GENERATE_JSON_SETTER_NULLS_ANNOTATIONS, "true"));
        assertFileContains(withFlag.get("OptionalNonNullable.java").toPath(), "@JsonSetter(nulls = Nulls.SKIP)");

        Map<String, File> unset = generateFromContract(
                "src/test/resources/3_0/spring/issue_24401_json_include_per_schema.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.OPENAPI_NULLABLE, "false"));
        assertFileNotContains(unset.get("OptionalNonNullable.java").toPath(), "@JsonSetter(");
    }

    /**
     * Issue #24401 regression: when Lombok generates the setter ({@code lombok.Setter}), the manual
     * setter method (and the {@code @JsonSetter} annotation that used to live only on it) is skipped
     * entirely. {@code @JsonSetter(nulls = Nulls.SKIP)} must be emitted on the field itself so it is
     * still honored by Jackson even though no explicit setter method is generated.
     */
    @Test
    void jsonSetterNulls_generateFlag_appliesWithLombokSetter() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(CodegenConstants.OPENAPI_NULLABLE, "false");
        additionalProperties.put(CodegenConstants.GENERATE_JSON_SETTER_NULLS_ANNOTATIONS, "true");
        additionalProperties.put(AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@lombok.Getter;@lombok.Setter");

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/issue_24401_json_include_per_schema.yaml",
                SPRING_BOOT,
                additionalProperties);

        JavaFileAssert.assertThat(files.get("OptionalNonNullable.java"))
                .hasNoMethod("setOptionalNonNullable");
        assertFileContains(files.get("OptionalNonNullable.java").toPath(), "@JsonSetter(nulls = Nulls.SKIP)");
    }

    /**
     * Issue #24491: {@code optionalNonNullPropertyJsonSetterNulls} decouples the SKIP/FAIL choice from
     * {@code openApiNullable} on spring. With {@code openApiNullable=true} the default emits no
     * {@code @JsonSetter}; SKIP and FAIL are now both reachable (FAIL via the new template branch).
     */
    @Test
    void jsonSetterNulls_option_decouplesFromOpenApiNullable() throws IOException {
        // openApiNullable=true + SKIP (previously unreachable): tolerate an explicit null
        Map<String, File> skip = generateFromContract(
                "src/test/resources/3_0/spring/issue_24401_json_include_per_schema.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.OPENAPI_NULLABLE, "true",
                        CodegenConstants.GENERATE_JSON_INCLUDE_ANNOTATIONS, "true",
                        CodegenConstants.GENERATE_JSON_SETTER_NULLS_ANNOTATIONS, "true",
                        CodegenConstants.OPTIONAL_NON_NULL_PROPERTY_JSON_SETTER_NULLS, "SKIP"));
        assertFileContains(skip.get("OptionalNonNullable.java").toPath(), "@JsonSetter(nulls = Nulls.SKIP)");
        assertFileNotContains(skip.get("OptionalNonNullable.java").toPath(), "@JsonSetter(nulls = Nulls.FAIL)");
        // @JsonInclude is still emitted independently
        assertFileContains(skip.get("OptionalNonNullable.java").toPath(), "@JsonInclude(JsonInclude.Include.NON_NULL)");

        // openApiNullable=true + FAIL: reject an explicit null (uses the new -fail template branch)
        Map<String, File> fail = generateFromContract(
                "src/test/resources/3_0/spring/issue_24401_json_include_per_schema.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.OPENAPI_NULLABLE, "true",
                        CodegenConstants.GENERATE_JSON_SETTER_NULLS_ANNOTATIONS, "true",
                        CodegenConstants.OPTIONAL_NON_NULL_PROPERTY_JSON_SETTER_NULLS, "FAIL"));
        assertFileContains(fail.get("OptionalNonNullable.java").toPath(), "@JsonSetter(nulls = Nulls.FAIL)");

        // openApiNullable=false + FAIL: overrides the SKIP default
        Map<String, File> failNoNullable = generateFromContract(
                "src/test/resources/3_0/spring/issue_24401_json_include_per_schema.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.OPENAPI_NULLABLE, "false",
                        CodegenConstants.GENERATE_JSON_SETTER_NULLS_ANNOTATIONS, "true",
                        CodegenConstants.OPTIONAL_NON_NULL_PROPERTY_JSON_SETTER_NULLS, "FAIL"));
        assertFileContains(failNoNullable.get("OptionalNonNullable.java").toPath(), "@JsonSetter(nulls = Nulls.FAIL)");
        assertFileNotContains(failNoNullable.get("OptionalNonNullable.java").toPath(), "@JsonSetter(nulls = Nulls.SKIP)");
    }

    /**
     * Issue #24491: an invalid {@code optionalNonNullPropertyJsonSetterNulls} value fails fast with an
     * actionable error naming the option and allowed values.
     */
    @Test
    void jsonSetterNulls_option_invalidValueFailsFast() {
        try {
            generateFromContract(
                    "src/test/resources/3_0/spring/issue_24401_json_include_per_schema.yaml",
                    SPRING_BOOT,
                    Map.of(CodegenConstants.GENERATE_JSON_SETTER_NULLS_ANNOTATIONS, "true",
                            CodegenConstants.OPTIONAL_NON_NULL_PROPERTY_JSON_SETTER_NULLS, "BOGUS"));
            org.assertj.core.api.Assertions.fail("expected an IllegalArgumentException for an invalid optionalNonNullPropertyJsonSetterNulls value");
        } catch (Exception e) {
            Throwable root = e;
            while (root.getCause() != null) {
                root = root.getCause();
            }
            assertThat(root).isInstanceOf(IllegalArgumentException.class);
            assertThat(root.getMessage()).contains("optionalNonNullPropertyJsonSetterNulls").contains("[SKIP, FAIL]");
        }
    }

    /**
     * Issue #24491: the per-property {@code x-jackson-json-setter-nulls} vendor extension overrides the
     * mode precisely per field (SKIP/FAIL/NONE), winning over the option and unconditionally applying
     * even to a required property.
     */
    @Test
    void jsonSetterNulls_perPropertyExtension() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/issue_24401_json_include_per_schema.yaml",
                SPRING_BOOT,
                // openApiNullable=true + option SKIP: the extension must still win per property
                Map.of(CodegenConstants.OPENAPI_NULLABLE, "true",
                        CodegenConstants.GENERATE_JSON_SETTER_NULLS_ANNOTATIONS, "true",
                        CodegenConstants.OPTIONAL_NON_NULL_PROPERTY_JSON_SETTER_NULLS, "SKIP"));

        assertFileContains(files.get("SetterNullsManualSkip.java").toPath(), "@JsonSetter(nulls = Nulls.SKIP)");
        assertFileContains(files.get("SetterNullsManualFail.java").toPath(), "@JsonSetter(nulls = Nulls.FAIL)");
        assertFileNotContains(files.get("SetterNullsManualNone.java").toPath(), "@JsonSetter(");
        // forced FAIL on a required property is honored unconditionally
        assertFileContains(files.get("SetterNullsForcedOnRequired.java").toPath(), "@JsonSetter(nulls = Nulls.FAIL)");
    }

    /**
     * Issue #24491: the per-property {@code x-jackson-json-setter-nulls} override is honored even when
     * {@code generateJsonSetterNullsAnnotations} is not enabled (mirrors the JsonInclude manual override).
     */
    @Test
    void jsonSetterNulls_perPropertyExtension_honoredWhenFlagDisabled() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/issue_24401_json_include_per_schema.yaml",
                SPRING_BOOT,
                Map.of());
        assertFileContains(files.get("SetterNullsManualFail.java").toPath(), "@JsonSetter(nulls = Nulls.FAIL)");
        assertFileContains(files.get("SetterNullsManualFail.java").toPath(),
                "com.fasterxml.jackson.annotation.JsonSetter", "com.fasterxml.jackson.annotation.Nulls");
    }

    /**
     * Issue #24401: {@code optionalNonNullPropertyJsonInclude} changes the policy emitted for
     * optional non-nullable properties (when {@code generateJsonIncludeAnnotations=true}).
     */
    @Test
    void jsonInclude_optionalNonNullPolicy_nonEmpty() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/kotlin/required-nullable-4-states.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.OPENAPI_NULLABLE, "true",
                        CodegenConstants.GENERATE_JSON_INCLUDE_ANNOTATIONS, "true",
                        CodegenConstants.OPTIONAL_NON_NULL_PROPERTY_JSON_INCLUDE, "NON_EMPTY"));

        JavaFileAssert.assertThat(files.get("TestModel.java"))
                .assertProperty("optionalNonNullable").assertPropertyAnnotations()
                .containsWithNameAndAttributes("JsonInclude", Map.of("value", "JsonInclude.Include.NON_EMPTY")).toProperty().toType()
                // required-field protection is unaffected by the optional policy
                .assertProperty("requiredNonNullable").assertPropertyAnnotations()
                .containsWithNameAndAttributes("JsonInclude", Map.of("value", "JsonInclude.Include.NON_NULL"));
    }

    /**
     * Issue #24401: {@code optionalNonNullPropertyJsonInclude=NONE} emits no annotation on optional
     * non-nullable properties, deferring to the global ObjectMapper. Required-field protection stays.
     */
    @Test
    void jsonInclude_optionalNonNullPolicy_none() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/kotlin/required-nullable-4-states.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.OPENAPI_NULLABLE, "true",
                        CodegenConstants.GENERATE_JSON_INCLUDE_ANNOTATIONS, "true",
                        CodegenConstants.OPTIONAL_NON_NULL_PROPERTY_JSON_INCLUDE, "NONE"));

        JavaFileAssert.assertThat(files.get("TestModel.java"))
                .assertProperty("optionalNonNullable").assertPropertyAnnotations()
                .doesNotContainWithName("JsonInclude").toProperty().toType()
                .assertProperty("requiredNonNullable").assertPropertyAnnotations()
                .containsWithNameAndAttributes("JsonInclude", Map.of("value", "JsonInclude.Include.NON_NULL"));
    }

    /**
     * Issue #24401: {@code generateJsonIncludeAnnotations=false} removes ALL policy @JsonInclude
     * annotations, including the required-field protection, letting the global ObjectMapper win.
     */
    @Test
    void jsonInclude_generateJsonIncludeAnnotations_false() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/kotlin/required-nullable-4-states.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.OPENAPI_NULLABLE, "true",
                        CodegenConstants.GENERATE_JSON_INCLUDE_ANNOTATIONS, "false"));

        Path modelFile = files.get("TestModel.java").toPath();
        assertFileNotContains(modelFile, "@JsonInclude(");
    }

    /**
     * Issue #24401: a manual per-property {@code x-jackson-json-include-policy} vendor extension
     * always overrides the automatic behavior, even when {@code generateJsonIncludeAnnotations=false}.
     */
    @Test
    void jsonInclude_manualOverride_winsOverGenerateFlag() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/issue_24401_json_include_override.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.GENERATE_JSON_INCLUDE_ANNOTATIONS, "false"));

        JavaFileAssert.assertThat(files.get("TestModel.java"))
                .assertProperty("overridden").assertPropertyAnnotations()
                .containsWithNameAndAttributes("JsonInclude", Map.of("value", "JsonInclude.Include.NON_EMPTY")).toProperty().toType()
                // no automatic annotation on the non-overridden optional field
                .assertProperty("plain").assertPropertyAnnotations()
                .doesNotContainWithName("JsonInclude");
    }

    /**
     * Issue #24401: with one property per schema, each generated model must import exactly the
     * Jackson annotations its single property needs — no more, no less.
     */
    @Test
    void jsonInclude_perSchemaImports() throws IOException {
        final String jsonInclude = "com.fasterxml.jackson.annotation.JsonInclude";
        final String jsonSetter = "com.fasterxml.jackson.annotation.JsonSetter";
        final String nulls = "com.fasterxml.jackson.annotation.Nulls";
        final String jsonNullable = "org.openapitools.jackson.nullable.JsonNullable";

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/issue_24401_json_include_per_schema.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.OPENAPI_NULLABLE, "true",
                        CodegenConstants.GENERATE_JSON_INCLUDE_ANNOTATIONS, "true"));

        // required non-nullable -> @JsonInclude(NON_NULL); no setter machinery
        JavaFileAssert.assertThat(files.get("RequiredNonNullable.java"))
                .hasImports(jsonInclude).hasNoImports(jsonSetter, nulls);
        // required nullable -> @JsonInclude(ALWAYS)
        JavaFileAssert.assertThat(files.get("RequiredNullable.java"))
                .hasImports(jsonInclude).hasNoImports(jsonSetter, nulls);
        // optional non-nullable with openApiNullable=true -> @JsonInclude(NON_NULL), no @JsonSetter
        JavaFileAssert.assertThat(files.get("OptionalNonNullable.java"))
                .hasImports(jsonInclude).hasNoImports(jsonSetter, nulls);
        // optional nullable with openApiNullable=true -> JsonNullable<T>, NO @JsonInclude
        JavaFileAssert.assertThat(files.get("OptionalNullable.java"))
                .hasImports(jsonNullable).hasNoImports(jsonInclude, jsonSetter, nulls);
    }

    /**
     * Issue #24401: with openApiNullable=false, optional non-nullable adds @JsonSetter(Nulls.SKIP);
     * optional nullable is a plain type needing none of the Jackson import machinery.
     */
    @Test
    void jsonInclude_perSchemaImports_withoutOpenApiNullable() throws IOException {
        final String jsonInclude = "com.fasterxml.jackson.annotation.JsonInclude";
        final String jsonSetter = "com.fasterxml.jackson.annotation.JsonSetter";
        final String nulls = "com.fasterxml.jackson.annotation.Nulls";
        final String jsonNullable = "org.openapitools.jackson.nullable.JsonNullable";

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/issue_24401_json_include_per_schema.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.OPENAPI_NULLABLE, "false",
                        CodegenConstants.GENERATE_JSON_INCLUDE_ANNOTATIONS, "true",
                        CodegenConstants.GENERATE_JSON_SETTER_NULLS_ANNOTATIONS, "true"));

        // optional non-nullable -> @JsonInclude(NON_NULL) + @JsonSetter(Nulls.SKIP)
        JavaFileAssert.assertThat(files.get("OptionalNonNullable.java"))
                .hasImports(jsonInclude, jsonSetter, nulls).hasNoImports(jsonNullable);
        // optional nullable (plain String) -> no policy annotation, no import machinery
        JavaFileAssert.assertThat(files.get("OptionalNullable.java"))
                .hasNoImports(jsonInclude, jsonSetter, nulls, jsonNullable);
    }

    /**
     * Issue #24401: even with {@code generateJsonIncludeAnnotations=false}, a manual per-property
     * vendor extension must still emit its annotation AND the JsonInclude import must be present.
     */
    @Test
    void jsonInclude_manualOverride_emitsImport_whenAnnotationsDisabled() throws IOException {
        final String jsonInclude = "com.fasterxml.jackson.annotation.JsonInclude";

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/issue_24401_json_include_per_schema.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.GENERATE_JSON_INCLUDE_ANNOTATIONS, "false"));

        JavaFileAssert.assertThat(files.get("ManualOverride.java"))
                .hasImports(jsonInclude)
                .assertProperty("value").assertPropertyAnnotations()
                .containsWithNameAndAttributes("JsonInclude", Map.of("value", "JsonInclude.Include.NON_EMPTY"));
        // A schema without the override must not import JsonInclude when annotations are disabled
        JavaFileAssert.assertThat(files.get("OptionalNonNullable.java")).hasNoImports(jsonInclude);
    }

    /**
     * Issue #24401: a forced override on an optional+nullable ({@code JsonNullable<T>}) property must be
     * respected — the annotation is emitted and the JsonInclude import is added, even though the
     * automatic path emits nothing for JsonNullable fields.
     */
    @Test
    void jsonInclude_forcedOverride_onJsonNullable_emitsAnnotationAndImport() throws IOException {
        final String jsonInclude = "com.fasterxml.jackson.annotation.JsonInclude";

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/issue_24401_json_include_per_schema.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.OPENAPI_NULLABLE, "true"));

        JavaFileAssert.assertThat(files.get("ForcedOnJsonNullable.java"))
                .hasImports(jsonInclude)
                .assertProperty("value").withType("JsonNullable<String>").assertPropertyAnnotations()
                .containsWithNameAndAttributes("JsonInclude", Map.of("value", "JsonInclude.Include.NON_NULL"));
    }

    /**
     * Issue #24401: a manual per-property override of {@code NONE} means "emit no annotation". Neither the
     * {@code @JsonInclude} annotation nor its import may be generated, otherwise the output fails to compile.
     */
    @Test
    void jsonInclude_manualOverride_none_emitsNoAnnotationOrImport() throws IOException {
        final String jsonInclude = "com.fasterxml.jackson.annotation.JsonInclude";

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/issue_24401_json_include_per_schema.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.GENERATE_JSON_INCLUDE_ANNOTATIONS, "true"));

        JavaFileAssert.assertThat(files.get("ManualNone.java"))
                .hasNoImports(jsonInclude)
                .assertProperty("value").assertPropertyAnnotations()
                .doesNotContainWithName("JsonInclude");
    }

    /**
     * Issue #24401: a whitespace-padded {@code NONE} override must be treated identically to a bare
     * {@code NONE} — the sentinel comparison must trim before checking, otherwise it falls through to
     * validation and generation fails for a value that should simply suppress the annotation.
     */
    @Test
    void jsonInclude_manualOverride_paddedNone_emitsNoAnnotationOrImport() throws IOException {
        final String jsonInclude = "com.fasterxml.jackson.annotation.JsonInclude";

        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/issue_24401_json_include_per_schema.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.GENERATE_JSON_INCLUDE_ANNOTATIONS, "true"));

        JavaFileAssert.assertThat(files.get("ManualNonePadded.java"))
                .hasNoImports(jsonInclude)
                .assertProperty("value").assertPropertyAnnotations()
                .doesNotContainWithName("JsonInclude");
    }

    /**
     * Issue #24401: an invalid manual per-property override must fail fast with an actionable error
     * during generation rather than emitting uncompilable Java.
     */
    @Test
    void jsonInclude_manualOverride_invalid_failsWithActionableError() {
        org.assertj.core.api.Assertions.assertThatThrownBy(() -> generateFromContract(
                "src/test/resources/3_0/spring/issue_24401_json_include_invalid_override.yaml",
                SPRING_BOOT,
                Map.of(CodegenConstants.GENERATE_JSON_INCLUDE_ANNOTATIONS, "true")))
                .hasStackTraceContaining("x-jackson-json-include-policy")
                .hasStackTraceContaining("NOT_A_REAL_POLICY");
    }

    @Test
    void testStringQuotesInTags_Issue22629() throws IOException {
        File output = java.nio.file.Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new io.swagger.parser.OpenAPIParser()
                .readLocation("src/test/resources/3_0/issue_22629.yaml", null, new io.swagger.v3.parser.core.models.ParseOptions()).getOpenAPI();

        SpringCodegen codegen = new SpringCodegen();
        codegen.setOutputDir(output.getAbsolutePath());

        ClientOptInput input = new ClientOptInput();
        input.openAPI(openAPI);
        input.config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        generator.setGeneratorPropertyDefault(CodegenConstants.MODELS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_TESTS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.MODEL_DOCS, "false");
        generator.setGeneratorPropertyDefault(CodegenConstants.APIS, "true");
        generator.setGenerateMetadata(false);
        List<File> generatedFiles = generator.opts(input).generate();

        File endpoint1ApiFile = generatedFiles.stream()
                .filter(f -> f.getName().endsWith("Endpoint1Api.java"))
                .findFirst()
                .orElseThrow(() -> new IllegalStateException("Endpoint1Api file not generated"));

        File endpoint2ApiFile = generatedFiles.stream()
                .filter(f -> f.getName().endsWith("Endpoint2Api.java"))
                .findFirst()
                .orElseThrow(() -> new IllegalStateException("Endpoint2Api file not generated"));

        File endpoint3ApiFile = generatedFiles.stream()
                .filter(f -> f.getName().endsWith("Endpoint3Api.java"))
                .findFirst()
                .orElseThrow(() -> new IllegalStateException("Endpoint3Api file not generated"));

        // 1. Verify the @Tag annotations have escaped double quotes, backslashes, and newlines
        assertFileContains(endpoint1ApiFile.toPath(), "name = \"My \\\"quoted\\\" api\"");
        assertFileContains(endpoint2ApiFile.toPath(), "name = \"My\\\\backslash\\\\api\"");
        assertFileContains(endpoint3ApiFile.toPath(), "name = \"My newline api\"");

        // 2. Verify the @Operation tags attributes have escaped double quotes, backslashes, and newlines
        assertFileContains(endpoint1ApiFile.toPath(), "tags = { \"My \\\"quoted\\\" api\" }");
        assertFileContains(endpoint2ApiFile.toPath(), "tags = { \"My\\\\backslash\\\\api\" }");
        assertFileContains(endpoint3ApiFile.toPath(), "tags = { \"My newline api\" }");
    }

    @Test
    public void testReactiveSpringSupportListOfStringReturnType() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(CodegenConstants.API_PACKAGE, "xyz.abcdef.api");
        properties.put(SpringCodegen.REACTIVE, true);


        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("spring")
                .setLibrary(SPRING_BOOT)
                .setAdditionalProperties(properties)
                .setInputSpec("src/test/resources/bugs/issue_7118.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        validateJavaSourceFiles(files);

        Path userApi = Paths.get(output + "/src/main/java/xyz/abcdef/api/UsersApi.java");

        TestUtils.assertFileContains(userApi,
                // list of string
                "Mono<ResponseEntity<List<String>>> getUserIdList",
                // set of string
                "Mono<ResponseEntity<Set<String>>> getUserIdSet"
        );
    }

    @Test
    public void testReactiveSpringSupportListOfStringReturnTypeNoResponseEntity() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(CodegenConstants.API_PACKAGE, "xyz.abcdef.api");
        properties.put(SpringCodegen.REACTIVE, true);
        properties.put(USE_RESPONSE_ENTITY, false);


        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("spring")
                .setLibrary(SPRING_BOOT)
                .setAdditionalProperties(properties)
                .setInputSpec("src/test/resources/bugs/issue_7118.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        validateJavaSourceFiles(files);

        Path userApi = Paths.get(output + "/src/main/java/xyz/abcdef/api/UsersApi.java");

        TestUtils.assertFileContains(userApi,
                // list of string
                "Mono<List<String>> getUserIdList",
                // set of string
                "Mono<Set<String>> getUserIdSet"
        );
    }

    @Test
    public void testReactiveSpringHttpInterfaceSupportListOfStringReturnType() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(CodegenConstants.API_PACKAGE, "xyz.abcdef.api");
        properties.put(SpringCodegen.REACTIVE, true);


        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("spring")
                .setLibrary(SPRING_HTTP_INTERFACE)
                .setAdditionalProperties(properties)
                .setInputSpec("src/test/resources/bugs/issue_7118.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        validateJavaSourceFiles(files);

        Path userApi = Paths.get(output + "/src/main/java/xyz/abcdef/api/UsersApi.java");

        TestUtils.assertFileContains(userApi,
                // list of string
                "Mono<ResponseEntity<List<String>>> getUserIdList",
                // set of string
                "Mono<ResponseEntity<Set<String>>> getUserIdSet"
        );
    }

    @Test
    public void testReactiveSpringHttpInterfaceSupportListOfStringReturnTypeNoResponseEntity() throws IOException {
        Map<String, Object> properties = new HashMap<>();
        properties.put(CodegenConstants.API_PACKAGE, "xyz.abcdef.api");
        properties.put(SpringCodegen.REACTIVE, true);
        properties.put(USE_RESPONSE_ENTITY, false);


        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("spring")
                .setLibrary(SPRING_HTTP_INTERFACE)
                .setAdditionalProperties(properties)
                .setInputSpec("src/test/resources/bugs/issue_7118.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        validateJavaSourceFiles(files);

        Path userApi = Paths.get(output + "/src/main/java/xyz/abcdef/api/UsersApi.java");

        TestUtils.assertFileContains(userApi,
                // list of string
                "Mono<List<String>> getUserIdList",
                // set of string
                "Mono<Set<String>> getUserIdSet"
        );
    }

    @Test
    public void issue_24232() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/spring/issue_24232.yaml", SPRING_BOOT,
                Map.of(USE_SPRING_BOOT4, true),
                codegenConfigurator ->
                        codegenConfigurator
                                .addTypeMapping("string+custom", "MyCustomId")
                                .addSchemaMapping("MyKey", "MyCustomKey")
                                .addImportMapping("MyCustomId", "org.myorg.MyCustomId")
                                .addImportMapping("MyCustomKey", "org.myorg.MyCustomKey"));

        JavaFileAssert.assertThat(files.get("SomeApi.java"))
                .assertMethod("getDummy", "MyCustomId", "MyCustomKey")
                .toFileAssert()
                .fileContains("import org.myorg.MyCustomId;", "import org.myorg.MyCustomKey;");

        JavaFileAssert.assertThat(files.get("Dummy.java"))
                .fileContains("import org.myorg.MyCustomId;", "import org.myorg.MyCustomKey;");
    }

    @Test
    public void issue_24769() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/oneOf_issue_24769.yaml", SPRING_BOOT,
                Map.of(USE_SPRING_BOOT4, true)
        );

        JavaFileAssert.assertThat(files.get("Dog.java"))
                .fileContains("public enum TypeEnum {",
                        "DOG(\"DOG\");");
        JavaFileAssert.assertThat(files.get("Cat.java"))
                .fileContains("public enum TypeEnum {",
                        "CAT(\"CAT\");");
        JavaFileAssert.assertThat(files.get("Pet.java"))
                .fileDoesNotContain("public enum TypeEnum {")
                .fileContains("public Enum getType();");

        JavaFileAssert.assertThat(files.get("PetInteger.java"))
                .fileContains("public Integer getIntType();");

        JavaFileAssert.assertThat(files.get("PetEnumRef.java"))
                .fileContains("public PetEnumType getEnumRefType();");

        JavaFileAssert.assertThat(files.get("PetWithParent.java"))
                .fileContains("public PetEnumType getPetType();");

        JavaFileAssert.assertThat(files.get("PetWithAllOf.java"))
                .fileContains("public PetEnumType getTypeAllOf()");

        JavaFileAssert.assertThat(files.get("PetWithEnum.java"))
                .fileContains("public Enum getEnumType()");
        JavaFileAssert.assertThat(files.get("CatWithEnum.java"))
                .fileContains("public enum EnumTypeEnum {",
                        "CAT(\"CAT\");");


        JavaFileAssert.assertThat(files.get("PetNoMapping.java"))
                .fileContains("public Enum getType();");

    }

    @DataProvider(name = "oneOfDiscriminatorType")
    public Object[][] oneOfDiscriminatorType() {
        return new Object[][]{
                {"/3_0/oneOf_issue_19194.yaml", true, "CargoInterface.java", "public CargoGeneralParameterUnit getUnit();"},
                {"/3_0/oneOf_issue_19194.yaml", false, "CargoInterface.java", "public Enum getUnit();"},
                {"/3_0/oneOf_issue_19194_v2.yaml", false, "CargoParent.java", "public Object getUnit()"},
                {"/3_0/oneof_polymorphism_and_inheritance.yaml", false, "FooRefOrValue.java", "public String getAtType()"}
        };
    }

    @Test(dataProvider = "oneOfDiscriminatorType")
    public void oneOfDiscriminatorType(String filename, boolean resolveInlineEnum, String fileToCheck, String expectedContains) throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources" + filename, SPRING_BOOT,
                Map.of(USE_SPRING_BOOT4, true), configurator->
                        configurator.addInlineSchemaOption("RESOLVE_INLINE_ENUMS", Boolean.toString(resolveInlineEnum))
        );
        JavaFileAssert.assertThat(files.get(fileToCheck))
                .fileContains(expectedContains);
    }

    @Test
    void listItems_annotated_with_x_field_extra_annotation() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/3_0/issue_23705.yaml", SPRING_BOOT,
                Map.of(USE_BEANVALIDATION, "true", USE_SPRING_BOOT3, "true"));

        JavaFileAssert.assertThat(files.get("SampleModel.java"))
                .fileContains(
                        "private List<@NotNull @Size(max=50) String> listString",
                        "private List<@Min(0) Integer> listInteger",
                        "private List<@Size(max=10) String> listCode",
                        "private List<@NotEmpty @Valid Stubb> listRef",
                        "private List<@NotEmpty @Valid SampleModelListInlineInner>"
                );
    }

    @Test
    void listItems_with_additionalItemsAnnotations() throws IOException {
        Map<String, File> files = generateFromContract("src/test/resources/3_0/issue_23705.yaml", SPRING_BOOT,
                Map.of(USE_BEANVALIDATION, "true", USE_SPRING_BOOT3, "true",
                        ADDITIONAL_ITEMS_ANNOTATIONS, "@NotNull"
                        ));

        JavaFileAssert.assertThat(files.get("SampleModel.java")).fileContains(
                "private List<@NotNull @Size(max=50) String> listString",
                "private List<@Size(max=50) String> listStringNullable",
                "private List<@NotNull @Valid Stubb> listSample",
                "private List<@NotNull @Min(0) Integer> listInteger",
                "private List<@NotNull @Size(max=10) String> listCode",
                "private List<@NotNull @NotEmpty @Valid Stubb> listRef",
                "private List<@NotNull @NotEmpty @Valid SampleModelListInlineInner>");
    }

    private static final String RECORDS_SPEC = "src/test/resources/3_0/spring/records.yaml";
    private static final String ADDITIONAL_PROPERTIES_ON_SPRING_BOOT_3 = "it has additionalProperties, which a record receives "
            + "only through Jackson 2.18 or later, and Spring Boot 3 brings Jackson 2.17 (use useSpringBoot4)";
    private static final String RECORDS_FIELDS_SPEC = "src/test/resources/3_0/spring/records-fields.yaml";
    private static final String RECORDS_BUILDERS_SPEC = "src/test/resources/3_0/spring/records-builders.yaml";

    private Map<String, File> generateRecords(String spec, Map<String, Object> extraProperties) throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(USE_RECORDS, "true");
        additionalProperties.putAll(extraProperties);
        return generateFromContract(spec, SPRING_BOOT, additionalProperties);
    }

    private static String sourceOf(File file) throws IOException {
        return Files.readString(file.toPath());
    }

    private static org.assertj.core.api.AbstractStringAssert<?> assertSource(Map<String, File> files, String name) throws IOException {
        // JavaFileAssert parses with the shared JavaParser language level, which cannot read records
        assertThat(files).containsKey(name);
        return assertThat(sourceOf(files.get(name)));
    }

    @Test
    public void useRecordsOffGeneratesClasses() throws IOException {
        Map<String, File> files = generateFromContract(RECORDS_SPEC, SPRING_BOOT);

        JavaFileAssert.assertThat(files.get("Pet.java"))
                .isNormalClass()
                .fileContains("public class Pet {", "private JsonNullable<String> nickname = JsonNullable.<String>undefined();")
                .fileDoesNotContain("public record Pet(");
    }

    @Test
    public void useRecordsGeneratesPlainModelsAsRecords() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_SPEC, Map.of(GENERATE_JSON_INCLUDE_ANNOTATIONS, "true"));

        assertSource(files, "Pet.java")
                .contains(
                        "public record Pet(",
                        "@NotNull @Size(min = 2)",
                        "@Schema(name = \"name\", requiredMode = Schema.RequiredMode.REQUIRED)",
                        "@JsonProperty(\"name\")",
                        "String name,",
                        "@JsonInclude(JsonInclude.Include.NON_NULL)",
                        "@Nullable String tag,",
                        "@Schema(name = \"nickname\", requiredMode = Schema.RequiredMode.NOT_REQUIRED, nullable = true)",
                        "JsonNullable<String> nickname,",
                        "Integer age,",
                        "@Valid",
                        "@Nullable Owner owner,",
                        "@DateTimeFormat(iso = DateTimeFormat.ISO.DATE_TIME)",
                        "@Nullable OffsetDateTime born",
                        "* @param name Get name",
                        "@Schema(name = \"Pet\", description = \"A pet with an owner\")")
                .doesNotContain("public class Pet", "public Pet()", "setName(", "getName(", "toIndentedString",
                        "serialVersionUID");
        assertSource(files, "Owner.java")
                .contains("public record Owner(", "@jakarta.validation.constraints.Email", "Long id,");
        // enums are not touched
        JavaFileAssert.assertThat(files.get("PetKind.java")).fileContains("public enum PetKind");
        // the nested inline enum stays inside the record
        assertSource(files, "Pet.java")
                .contains("public enum StatusEnum {", "StatusEnum status,");
    }

    @Test
    public void useRecordsCompactConstructorMirrorsFieldInitialisers() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_FIELDS_SPEC, Map.of());
        String defaults = sourceOf(files.get("Defaults.java"));

        // every branch of the field declaration in pojo.mustache, as the compact constructor line
        Map<String, String> expected = new java.util.LinkedHashMap<>();
        expected.put("reqString", "reqString = \"x\";");
        expected.put("reqNullable", "reqNullable = JsonNullable.<String>undefined();");
        expected.put("reqList", "reqList = new ArrayList<>();");
        expected.put("optInt", "optInt = 7;");
        expected.put("optLong", "optLong = 8l;");
        expected.put("optBool", "optBool = true;");
        expected.put("optDouble", "optDouble = 1.5d;");
        expected.put("optDecimal", "optDecimal = new BigDecimal(\"2.5\");");
        expected.put("optString", "optString = \"abc\";");
        expected.put("optDate", "optDate = LocalDate.parse(");
        expected.put("optInline", "optInline = OptInlineEnum.TWO;");
        expected.put("nullablePlain", "nullablePlain = JsonNullable.<String>undefined();");
        expected.put("nullableDefault", "nullableDefault = JsonNullable.<String>undefined();");
        expected.put("nullableList", "nullableList = JsonNullable.<List<String>>undefined();");
        expected.put("listPlain", "listPlain = new ArrayList<>();");
        expected.put("listDefault", "listDefault = new ArrayList<>(Arrays.asList(\"a\", \"b\"));");
        expected.put("listEmptyDefault", "listEmptyDefault = new ArrayList<>();");
        expected.put("setUnique", "setUnique = new LinkedHashSet<>();");
        expected.put("mapPlain", "mapPlain = new HashMap<>();");
        expected.put("inlineEnumList", "inlineEnumList = new ArrayList<>();");
        expected.forEach((name, line) -> {
            assertThat(defaults).as(name).contains("if (" + name + " == null) {");
            assertThat(defaults).as(name).contains("      " + line);
        });
        // no initialiser in the class: no branch in the record
        assertThat(defaults).doesNotContain("if (plain == null)", "if (optColor == null)");
        assertThat(defaults).contains("implements Marker {");
        // the setter annotation of the class moves to the component
        assertThat(defaults).contains("@JsonDeserialize(as = LinkedHashSet.class)");
    }

    @Test
    public void useRecordsContainerDefaultToNull() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_FIELDS_SPEC, Map.of(CONTAINER_DEFAULT_TO_NULL, "true"));
        String defaults = sourceOf(files.get("Defaults.java"));

        assertThat(defaults).doesNotContain("if (listPlain == null)", "if (setUnique == null)", "if (mapPlain == null)");
        assertThat(defaults).contains("if (listDefault == null)", "listDefault = new ArrayList<>(Arrays.asList(\"a\", \"b\"));");
        assertThat(defaults).contains("if (nullableList == null)");
    }

    @Test
    public void useRecordsWithoutOpenApiNullable() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_SPEC, Map.of(CodegenConstants.OPENAPI_NULLABLE, "false"));

        assertSource(files, "Pet.java")
                .contains("@Nullable String nickname,", "if (age == null) {")
                .doesNotContain("JsonNullable", "if (nickname == null)");
    }

    @Test
    public void useRecordsWithoutBeanValidationHasNoNotNullAnnotationNorImport_issue23751() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_SPEC, Map.of(SpringCodegen.USE_BEANVALIDATION, "false"));

        assertSource(files, "Pet.java")
                .contains("public record Pet(", "String name,")
                .doesNotContain("@NotNull", "@Size", "validation.constraints");
        assertSource(files, "Owner.java")
                .doesNotContain("@NotNull", "validation.constraints");
    }

    @Test
    public void useRecordsWithoutBeanValidationHasNoRequiredNullableMarker_issue23751() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_FIELDS_SPEC, Map.of(SpringCodegen.USE_BEANVALIDATION, "false"));

        assertSource(files, "Defaults.java")
                .contains("public record Defaults(", "JsonNullable<String> reqNullable,")
                .doesNotContain("@NotNull", "@Present", "validation.constraints");
    }

    @Test
    public void useRecordsWithBeanValidationKeepsNotNullAndItsImport() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_SPEC, Map.of(SpringCodegen.USE_BEANVALIDATION, "true"));

        assertSource(files, "Pet.java")
                .contains("@NotNull @Size(min = 2)", "import jakarta.validation.constraints.*;");
    }

    @Test
    public void useRecordsHasOnlyTheCanonicalConstructor() throws IOException {
        for (Map<String, Object> options : List.<Map<String, Object>>of(
                Map.of(),
                Map.of(GENERATE_CONSTRUCTOR_WITH_REQUIRED_ARGS, "true", GENERATE_CONSTRUCTOR_WITH_ALL_ARGS, "true"),
                Map.of(GENERATE_CONSTRUCTOR_WITH_REQUIRED_ARGS, "false", GENERATE_CONSTRUCTOR_WITH_ALL_ARGS, "false"))) {
            Map<String, File> files = generateRecords(RECORDS_FIELDS_SPEC, options);
            for (String name : List.of("Defaults.java", "AllRequired.java", "NoneRequired.java")) {
                assertThat(sourceOf(files.get(name)))
                        .as(name + " with " + options)
                        .doesNotContain("Constructor with only required parameters", "Constructor with all args")
                        .doesNotContainPattern("public " + name.replace(".java", "") + "\\(");
            }
            assertThat(sourceOf(generateRecords(RECORDS_SPEC, options).get("Pet.java")))
                    .doesNotContainPattern("public Pet\\(");
        }
    }

    private static String specWithProperties(int count) {
        StringBuilder spec = new StringBuilder("openapi: 3.0.3\ninfo:\n  title: many\n  version: 1.0.0\n"
                + "paths:\n  /many:\n    post:\n      operationId: many\n      requestBody:\n"
                + "        content:\n          application/json:\n            schema:\n"
                + "              $ref: '#/components/schemas/Many'\n      responses:\n        '200':\n          description: ok\n"
                + "components:\n  schemas:\n    Many:\n      type: object\n      properties:\n");
        for (int i = 0; i < count; i++) {
            spec.append("        p").append(i).append(":\n          type: string\n");
        }
        return spec.toString();
    }

    @Test
    public void useRecordsLimitsTheNumberOfComponents() throws IOException {
        Path spec = Files.createTempFile("many", ".yaml");
        Files.writeString(spec, specWithProperties(250));
        assertThat(sourceOf(generateRecords(spec.toString(), Map.of()).get("Many.java"))).contains("public record Many(");

        Files.writeString(spec, specWithProperties(251));
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                assertThat(sourceOf(generateRecords(spec.toString(), Map.of()).get("Many.java")))
                        .contains("public class Many {").doesNotContain("record");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });
        assertThat(messages).contains("useRecords: model 'Many' is generated as a class: it has more than 250 properties");
    }

    @Test
    public void useRecordsFollowsAliasesOfParameterSchemas() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords("src/test/resources/3_0/spring/records-aliases.yaml", Map.of());
                // direct alias, two-link chain, content and allOf member of a query parameter are bound by name,
                // and so is the model with the array property
                for (String name : List.of("RA", "RB", "RE", "RG", "ParamModel")) {
                    assertThat(sourceOf(files.get(name + ".java"))).contains("public record " + name + "(");
                }
                // converted from one string: array items, map value, header, additional properties and the alias
                // of an array alias
                for (String name : List.of("RC", "RD", "RF", "RI", "RJ")) {
                    JavaFileAssert.assertThat(files.get(name + ".java")).isNormalClass();
                }
                // the item of an array property of a parameter object stays a class
                JavaFileAssert.assertThat(files.get("RH.java")).isNormalClass();
                // same shape, reachable only through a request body
                assertThat(sourceOf(files.get("Ctl.java"))).contains("public record Ctl(");
                // aliases are not models: no file
                assertThat(files).doesNotContainKeys("AliasA.java", "AliasB1.java", "AliasB2.java", "ArrAliasJ.java");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).contains(
                "useRecords: model 'RC' is generated as a class: it is bound from request parameters",
                "useRecords: model 'RD' is generated as a class: it is bound from request parameters",
                "useRecords: model 'RF' is generated as a class: it is bound from request parameters",
                "useRecords: model 'RI' is generated as a class: it is bound from request parameters",
                "useRecords: model 'RJ' is generated as a class: it is bound from request parameters",
                "useRecords: model 'RH' is generated as a class: it is a list or map element inside a parameter object");
        assertThat(messages).noneMatch(m -> m.contains("model 'RA'") || m.contains("model 'RB'")
                || m.contains("model 'ParamModel'"));
        // aliases get no decision and no log line
        assertThat(messages).noneMatch(m -> m.contains("model 'Alias") || m.contains("model 'ArrAlias")
                || m.contains("model 'ArrBase") || m.contains("model 'ApHolder") || m.contains("model 'Ctl'"));
    }

    @Test
    public void useRecordsKeepsModelsWithTheFailNullPolicyAsClasses() throws IOException {
        // from the option: every optional non-nullable property gets FAIL
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_FIELDS_SPEC, Map.of(
                        GENERATE_JSON_SETTER_NULLS_ANNOTATIONS, "true",
                        OPTIONAL_NON_NULL_PROPERTY_JSON_SETTER_NULLS, "FAIL"));
                JavaFileAssert.assertThat(files.get("Defaults.java")).isNormalClass();
                // the explicit per-property SKIP wins over the option
                assertThat(sourceOf(files.get("SkipExt.java"))).contains("public record SkipExt(", "@JsonSetter(nulls = Nulls.SKIP)");
                JavaFileAssert.assertThat(files.get("FailExt.java")).isNormalClass();
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });
        assertThat(messages).contains(
                "useRecords: model 'FailExt' is generated as a class: property 's' uses the FAIL null policy");
        assertThat(messages).anyMatch(m -> m.startsWith("useRecords: model 'Defaults' is generated as a class: property '")
                && m.endsWith("' uses the FAIL null policy"));

        // from the per-property extension alone
        Map<String, File> files = generateRecords(RECORDS_FIELDS_SPEC, Map.of());
        JavaFileAssert.assertThat(files.get("FailExt.java")).isNormalClass();
        assertThat(sourceOf(files.get("Defaults.java"))).contains("public record Defaults(");

        // SKIP from the option keeps records
        Map<String, File> skip = generateRecords(RECORDS_FIELDS_SPEC, Map.of(
                GENERATE_JSON_SETTER_NULLS_ANNOTATIONS, "true",
                OPTIONAL_NON_NULL_PROPERTY_JSON_SETTER_NULLS, "SKIP"));
        assertThat(sourceOf(skip.get("Defaults.java"))).contains("public record Defaults(", "@JsonSetter(nulls = Nulls.SKIP)");
    }

    private static final String RECORDS_ANNOTATION_CLASH_SPEC = "src/test/resources/3_0/spring/records-annotation-clash.yaml";

    @Test
    public void useRecordsKeepsModelsWhoseAnnotationsWouldClashOnAComponentAsClasses() throws IOException {
        // a class spreads the annotations over a field, a getter and a setter; a record has one component
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_ANNOTATION_CLASH_SPEC, Map.of());
                for (String name : List.of("ClashViews", "ClashJsonProperty", "ClashSchema", "ClashDeserialize",
                        "ClashDeprecated", "ClashValidation", "NullableOptional", "ClashListAndQualified", "ClashParam", "ClashInner",
                        "Argument", "NestedArgument")) {
                    JavaFileAssert.assertThat(files.get(name + ".java")).isNormalClass();
                }
                // an annotation that clashes with nothing and text that is no annotation at all leave the model
                // a record; a name inside an argument or a string counts as written, which keeps the model a class
                assertThat(sourceOf(files.get("Quiet.java"))).contains("public record Quiet(");
                // an @ inside a string argument is read as a name too; no clash here, and the text stays as written
                assertThat(sourceOf(files.get("Literal.java"))).contains("public record Literal(", "@Tagged(\"a@b.c\")", "@Mailed(to = \"x@y.z\")");
                assertThat(sourceOf(files.get("Odd.java"))).contains("public record Odd(");
                // a repeatable constraint written twice compiles; @Nullable is written on an optional property only
                assertThat(sourceOf(files.get("Repeatable.java"))).contains("public record Repeatable(");
                assertThat(sourceOf(files.get("NullableRequired.java"))).contains("public record NullableRequired(");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });
        assertThat(messages).contains(
                "useRecords: model 'ClashViews' is generated as a class: property 'p': x-setter-extra-annotation repeats @JsonView on one record component",
                "useRecords: model 'ClashJsonProperty' is generated as a class: property 'p': x-field-extra-annotation repeats @JsonProperty on one record component",
                "useRecords: model 'ClashSchema' is generated as a class: property 'p': x-field-extra-annotation repeats @Schema on one record component",
                "useRecords: model 'ClashDeserialize' is generated as a class: property 'p': x-setter-extra-annotation repeats @JsonDeserialize on one record component",
                "useRecords: model 'ClashDeprecated' is generated as a class: property 'p': x-field-extra-annotation repeats @Deprecated on one record component",
                "useRecords: model 'ClashValidation' is generated as a class: property 'p': x-field-extra-annotation repeats @Valid on one record component",
                "useRecords: model 'ClashListAndQualified' is generated as a class: property 'p': x-extra-annotation repeats @Masked on one record component",
                "useRecords: model 'ClashParam' is generated as a class: property 'p': x-setter-extra-annotation repeats @JsonView on one record component",
                "useRecords: model 'NullableOptional' is generated as a class: property 'p': x-field-extra-annotation repeats @Nullable on one record component",
                "useRecords: model 'ClashInner' is generated as a class: it is nested in 'ClashParam', a parameter object that is a class",
                "useRecords: model 'Argument' is generated as a class: property 'q': x-extra-annotation repeats @Masked on one record component",
                "useRecords: model 'NestedArgument' is generated as a class: property 's': x-extra-annotation repeats @Masked on one record component");
        assertThat(messages).noneMatch(m -> m.contains("model 'Quiet'") || m.contains("model 'Odd'") || m.contains("model 'Literal'")
                || m.contains("model 'Repeatable'") || m.contains("model 'NullableRequired'"));
    }

    @Test
    public void useRecordsReadsAVeryLongAnnotationNameWithoutOverflowingTheStack() throws IOException {
        // the first pattern recursed once per dotted segment: about 3000 segments overflowed the stack
        File spec = Files.createTempFile("long-annotation-name", ".yaml").toFile();
        Files.writeString(spec.toPath(), "openapi: 3.0.3\ninfo:\n  title: t\n  version: 1.0.0\npaths: {}\ncomponents:\n  schemas:\n    Dotted:\n"
                + "      type: object\n      properties:\n        p:\n          type: string\n"
                + "          x-extra-annotation: '@" + "a.".repeat(5000) + "b'\n");
        Map<String, File> files = generateRecords(spec.getAbsolutePath(), Map.of());
        assertThat(sourceOf(files.get("Dotted.java"))).contains("public record Dotted(");
    }

    @Test
    public void useRecordsComparesAnnotationsOnlyWithWhatTheOptionsWrite() throws IOException {
        // the bean validation annotations and @Schema are written only when their options are on
        Map<String, File> files = generateRecords(RECORDS_ANNOTATION_CLASH_SPEC, Map.of(
                SpringCodegen.USE_BEANVALIDATION, "false",
                DocumentationProviderFeatures.ANNOTATION_LIBRARY, "none",
                DocumentationProviderFeatures.DOCUMENTATION_PROVIDER, "none"));
        assertThat(sourceOf(files.get("ClashValidation.java"))).contains("public record ClashValidation(");
        assertThat(sourceOf(files.get("ClashSchema.java"))).contains("public record ClashSchema(");
        // the annotations of two extensions clash whatever the options are
        JavaFileAssert.assertThat(files.get("ClashViews.java")).isNormalClass();
    }

    @Test
    public void useRecordsMakesParameterObjectsRecordsExceptListAndMapElements() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords("src/test/resources/3_0/spring/records-parameters.yaml", Map.of());
                // direct, nested, deep, component, content, path-level and used as a body too
                for (String name : List.of("QDirect", "QNested", "QDeep", "QComponent", "QContent", "QPathLevel", "Both")) {
                    assertThat(sourceOf(files.get(name + ".java"))).contains("public record " + name + "(");
                }
                // the item of an array parameter and the schema of a header are converted from one string
                for (String name : List.of("QItem", "QWrapped")) {
                    JavaFileAssert.assertThat(files.get(name + ".java")).isNormalClass();
                }
                // the item of an array property and the value of a map property of a parameter object
                for (String name : List.of("QInArray", "QInMap")) {
                    JavaFileAssert.assertThat(files.get(name + ".java")).isNormalClass();
                }
                assertThat(sourceOf(files.get("BodyOnly.java"))).contains("public record BodyOnly(");
                assertThat(sourceOf(files.get("BodySub.java"))).contains("public record BodySub(");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).contains(
                "useRecords: model 'QInArray' is generated as a class: it is a list or map element inside a parameter object",
                "useRecords: model 'QInMap' is generated as a class: it is a list or map element inside a parameter object");
        assertThat(messages).contains(
                "useRecords: model 'QItem' is generated as a class: it is bound from request parameters",
                "useRecords: model 'QWrapped' is generated as a class: it is bound from request parameters");
        assertThat(messages).noneMatch(m -> m.contains("model 'BodyOnly'")
                || m.contains("model 'BodySub'") || m.contains("model 'QDirect'") || m.contains("model 'Both'"));
    }

    private static final String RECORDS_PARAMETER_NAMES_SPEC = "src/test/resources/3_0/spring/records-parameter-names.yaml";
    private static final String RECORDS_PARAMETER_GRAPH_SPEC = "src/test/resources/3_0/spring/records-parameter-graph.yaml";
    private static final String RECORDS_PARAMETER_CAUSES_SPEC = "src/test/resources/3_0/spring/records-parameter-causes.yaml";
    private static final String BIND_PARAM = "@org.springframework.web.bind.annotation.BindParam(";

    private static void assertBindParam(String source, String baseName, String componentName) {
        assertThat(source).containsPattern(Pattern.quote(BIND_PARAM + "\"" + baseName + "\")") + "[^,]*\\b" + componentName + ",?\\s");
    }

    @Test
    public void useRecordsBindsParameterObjectComponentsByTheirDocumentedNames() throws IOException {
        for (Map<String, Object> options : List.of(Map.<String, Object>of(),
                Map.<String, Object>of(USE_SPRING_BOOT4, "true", USE_JACKSON_3, "true"))) {
            Map<String, File> files = generateRecords(RECORDS_PARAMETER_NAMES_SPEC, options);

            String names = sourceOf(files.get("PoNames.java"));
            assertThat(names).contains("public record PoNames(");
            assertBindParam(names, "class", "propertyClass");
            assertBindParam(names, "default", "_default");
            assertBindParam(names, "my-name", "myName");
            assertBindParam(names, "a.b", "aB");
            assertBindParam(names, "1st", "_1st");
            assertBindParam(names, "x[y]", "xY");
            assertBindParam(names, "_under", "under");
            // the other components are bound under their own names
            assertThat(names).doesNotContain("BindParam(\"plain\")", "BindParam(\"userId\")");
            assertThat(occurrences(names, "BindParam(")).isEqualTo(7);
            // written fully qualified, so there is no import to add
            assertThat(names).doesNotContain("import org.springframework.web.bind.annotation.BindParam");

            // a model nested in a parameter object is bound by name as well
            assertThat(sourceOf(files.get("PoOuter.java"))).contains("public record PoOuter(").doesNotContain("BindParam");
            String inner = sourceOf(files.get("PoInner.java"));
            assertThat(inner).contains("public record PoInner(");
            assertBindParam(inner, "sort-order", "sortOrder");
            assertThat(occurrences(inner, "BindParam(")).isEqualTo(1);

            // used as a query object and as a body: the annotation does not change what Jackson reads
            String dual = sourceOf(files.get("Dual.java"));
            assertThat(dual).contains("public record Dual(", "@JsonProperty(\"sort-order\")");
            assertBindParam(dual, "sort-order", "sortOrder");
        }
    }

    @Test
    public void useRecordsKeepsModelsConvertedFromOneStringAsClassesAndBodyModelsRecords() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_PARAMETER_NAMES_SPEC, Map.of());
                // the item of an array parameter and the schema of a header, a cookie and a path parameter
                for (String name : List.of("LItem", "LHeader", "LCookie", "LPath")) {
                    assertThat(sourceOf(files.get(name + ".java"))).contains("public class " + name + " {")
                            .doesNotContain("record", "BindParam");
                }
                // read from a body only
                for (String name : List.of("BodyOnly", "BodySub")) {
                    assertThat(sourceOf(files.get(name + ".java"))).contains("public record " + name + "(")
                            .doesNotContain("BindParam");
                }
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });
        assertThat(messages).contains(
                "useRecords: model 'LItem' is generated as a class: it is bound from request parameters",
                "useRecords: model 'LHeader' is generated as a class: it is bound from request parameters",
                "useRecords: model 'LCookie' is generated as a class: it is bound from request parameters",
                "useRecords: model 'LPath' is generated as a class: it is bound from request parameters");
        assertThat(messages).noneMatch(m -> m.contains("model 'BodyOnly'") || m.contains("model 'BodySub'"));
    }

    @Test
    public void useRecordsKeepsAModelInBothAQueryObjectAndAHeaderAClass() throws IOException {
        String spec = "openapi: 3.0.3\ninfo: {title: both, version: 1.0.0}\npaths:\n  /q:\n    get:\n      operationId: q\n"
                + "      parameters:\n"
                + "        - {name: q, in: query, schema: {$ref: '#/components/schemas/Shared'}}\n"
                + "        - {name: X-H, in: header, schema: {$ref: '#/components/schemas/Shared'}}\n"
                + "      responses:\n        '200': {description: ok}\n"
                + "components:\n  schemas:\n    Shared:\n      type: object\n      properties:\n        value: {type: string}\n";
        File specFile = File.createTempFile("records-both", ".yaml");
        specFile.deleteOnExit();
        Files.writeString(specFile.toPath(), spec);

        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                assertSource(generateRecords(specFile.getAbsolutePath(), Map.of()), "Shared.java")
                        .contains("public class Shared {").doesNotContain("record");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });
        assertThat(messages).contains("useRecords: model 'Shared' is generated as a class: it is bound from request parameters");
    }

    @Test
    public void useRecordsWritesTheDocumentedNameAsAJavaStringLiteralInBindParam() throws IOException {
        String spec = "openapi: 3.0.3\ninfo: {title: literals, version: 1.0.0}\npaths:\n  /q:\n    get:\n      operationId: q\n"
                + "      parameters:\n        - {name: q, in: query, schema: {$ref: '#/components/schemas/Literals'}}\n"
                + "      responses:\n        '200': {description: ok}\n"
                + "components:\n  schemas:\n    Literals:\n      type: object\n      properties:\n"
                + "        'a\"b': {type: string}\n        'a\\b': {type: string}\n"
                + "        'a/*b': {type: string}\n        'c*/d': {type: string}\n        '\u00E9-x': {type: string}\n";
        File specFile = File.createTempFile("records-literals", ".yaml");
        specFile.deleteOnExit();
        Files.writeString(specFile.toPath(), spec);

        Map<String, File> files = generateRecords(specFile.getAbsolutePath(), Map.of(
                DOCUMENTATION_PROVIDER, "none", ANNOTATION_LIBRARY, "none", USE_BEANVALIDATION, "false"));
        assertSource(files, "Literals.java").contains("public record Literals(",
                BIND_PARAM + "\"a\\\"b\")",
                BIND_PARAM + "\"a\\\\b\")",
                // a comment marker is a plain character in a string literal, a non-ASCII letter is the same string
                BIND_PARAM + "\"a/*b\")",
                BIND_PARAM + "\"c*/d\")",
                BIND_PARAM + "\"\\u00E9-x\")");
    }

    @Test
    public void useRecordsKeepsParameterObjectsThatSpringCannotFillAsClasses() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_PARAMETER_CAUSES_SPEC, Map.of());
                // a model, an array and a map under a renamed name; a nullable model and a nullable container
                for (String name : List.of("RenamedModel", "RenamedArray", "RenamedMap", "NullableModel", "NullableContainer")) {
                    JavaFileAssert.assertThat(files.get(name + ".java")).isNormalClass();
                }
                // a plain array with an initial value is fine, and what it holds is a record
                assertThat(sourceOf(files.get("PlainContainer.java"))).contains("public record PlainContainer(");
                assertThat(sourceOf(files.get("BelowPlainContainer.java"))).contains("public record BelowPlainContainer(");
                // everything below a class stays a class
                for (String name : List.of("BelowRenamedModel", "DeeperRenamedModel", "BelowRenamedArray", "BelowRenamedMap",
                        "BelowNullableModel", "BelowNullableContainer")) {
                    JavaFileAssert.assertThat(files.get(name + ".java")).isNormalClass();
                }
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        String differs = "' is a model or a container whose documented name differs from its Java name";
        assertThat(messages).contains(
                "useRecords: model 'RenamedModel' is generated as a class: property 'mySub" + differs,
                "useRecords: model 'RenamedArray' is generated as a class: property 'myList" + differs,
                "useRecords: model 'RenamedMap' is generated as a class: property 'myMap" + differs,
                "useRecords: model 'NullableModel' is generated as a class: property 'inner' is a nullable model or container",
                "useRecords: model 'NullableContainer' is generated as a class: property 'values' is a nullable model or container",
                "useRecords: model 'BelowRenamedModel' is generated as a class: it is nested in 'RenamedModel', a parameter object that is a class",
                "useRecords: model 'DeeperRenamedModel' is generated as a class: it is nested in 'RenamedModel', a parameter object that is a class",
                "useRecords: model 'BelowRenamedArray' is generated as a class: it is nested in 'RenamedArray', a parameter object that is a class",
                "useRecords: model 'BelowRenamedMap' is generated as a class: it is nested in 'RenamedMap', a parameter object that is a class",
                "useRecords: model 'BelowNullableModel' is generated as a class: it is nested in 'NullableModel', a parameter object that is a class",
                "useRecords: model 'BelowNullableContainer' is generated as a class: it is nested in 'NullableContainer', a parameter object that is a class");
        assertThat(messages).noneMatch(m -> m.contains("model 'PlainContainer'") || m.contains("model 'BelowPlainContainer'"));
    }

    @Test
    public void useRecordsKeepsParameterObjectsWithWrappedOrUntypedComponentsAsClasses() throws IOException {
        List<String> wrapped = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_PARAMETER_CAUSES_SPEC, Map.of());
                for (String name : List.of("WrappedScalar", "AnyType", "FreeForm")) {
                    JavaFileAssert.assertThat(files.get(name + ".java")).isNormalClass();
                }
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });
        assertThat(wrapped).contains(
                // a scalar the record would wrap in JsonNullable, and a property of any type (JsonNullable<Object>)
                "useRecords: model 'WrappedScalar' is generated as a class: property 'name' is wrapped in JsonNullable",
                "useRecords: model 'AnyType' is generated as a class: property 'anyType' is wrapped in JsonNullable",
                // a free-form object is an Object
                "useRecords: model 'FreeForm' is generated as a class: property 'free' has no fixed type");

        // without the wrapper a nullable scalar is a plain component
        Map<String, File> plain = generateRecords(RECORDS_PARAMETER_CAUSES_SPEC, Map.of(SpringCodegen.OPENAPI_NULLABLE, "false"));
        assertThat(sourceOf(plain.get("WrappedScalar.java"))).contains("public record WrappedScalar(");
        JavaFileAssert.assertThat(plain.get("FreeForm.java")).isNormalClass();
    }

    @Test
    public void useRecordsKeepsParameterObjectsOfScalarsRecordsAndRenamesOnlyThemWithBindParam() throws IOException {
        Map<String, File> files = generateRecords("src/test/resources/3_0/spring/records-parameter-scalars.yaml", Map.of());

        String scalars = sourceOf(files.get("Scalars.java"));
        assertThat(scalars).contains("public record Scalars(");
        // string, integer, number, boolean, date, date-time, uuid, uri, an enum by reference and an inline enum
        for (String name : List.of("text", "count", "ratio", "flag", "day", "moment", "id", "link", "color", "size")) {
            assertBindParam(scalars, "my-" + name, "my" + name.substring(0, 1).toUpperCase(java.util.Locale.ROOT) + name.substring(1));
            assertThat(scalars).doesNotContain(BIND_PARAM + "\"" + name + "\")");
        }
        assertThat(occurrences(scalars, "BindParam(")).isEqualTo(10);
    }

    @Test
    public void useRecordsDoesNotBindAQueryParameterThatIsAOneOfOrAnAnyOfByName() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords("src/test/resources/3_0/spring/records-parameter-composed.yaml", Map.of());
                // a oneOf (through an alias) and an anyOf: the members and what they hold keep step 3's result
                for (String name : List.of("Cat2", "Dog2", "Toy", "Bird", "Fish")) {
                    JavaFileAssert.assertThat(files.get(name + ".java")).isNormalClass();
                }
                // an allOf with one $ref is bound by name, and so are the members of an allOf of two objects
                for (String name : List.of("Single", "Part", "PartA", "PartB")) {
                    assertThat(sourceOf(files.get(name + ".java"))).contains("public record " + name + "(");
                }
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });
        assertThat(messages).contains(
                "useRecords: model 'Cat2' is generated as a class: it is bound from request parameters",
                "useRecords: model 'Dog2' is generated as a class: it is bound from request parameters",
                "useRecords: model 'Toy' is generated as a class: it is bound from request parameters",
                "useRecords: model 'Bird' is generated as a class: it is bound from request parameters",
                "useRecords: model 'Fish' is generated as a class: it is bound from request parameters");
        assertThat(messages).noneMatch(m -> m.contains("model 'Single'") || m.contains("model 'PartA'"));
    }

    @Test
    public void useRecordsKeepsAContainerWithoutAnInitialValueAsAClass() throws IOException {
        // without openApiNullable a nullable container has no initial value
        List<String> nullable = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_PARAMETER_CAUSES_SPEC, Map.of(SpringCodegen.OPENAPI_NULLABLE, "false"));
                JavaFileAssert.assertThat(files.get("NullableContainer.java")).isNormalClass();
                JavaFileAssert.assertThat(files.get("BelowNullableContainer.java")).isNormalClass();
                // a nullable model is a plain component then
                assertThat(sourceOf(files.get("NullableModel.java"))).contains("public record NullableModel(");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });
        assertThat(nullable).contains(
                "useRecords: model 'NullableContainer' is generated as a class: property 'values' is a container without an initial value",
                "useRecords: model 'BelowNullableContainer' is generated as a class: it is nested in 'NullableContainer', a parameter object that is a class");
        assertThat(nullable).noneMatch(m -> m.contains("model 'NullableModel'"));

        // a container that defaults to null
        List<String> toNull = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_PARAMETER_CAUSES_SPEC,
                        Map.of(AbstractJavaCodegen.CONTAINER_DEFAULT_TO_NULL, "true"));
                JavaFileAssert.assertThat(files.get("PlainContainer.java")).isNormalClass();
                JavaFileAssert.assertThat(files.get("BelowPlainContainer.java")).isNormalClass();
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });
        assertThat(toNull).contains(
                "useRecords: model 'PlainContainer' is generated as a class: property 'values' is a container without an initial value",
                "useRecords: model 'BelowPlainContainer' is generated as a class: it is nested in 'PlainContainer', a parameter object that is a class");
    }

    @Test
    public void useRecordsKeepsEverythingBelowAParameterObjectThatIsAClassAsClasses() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_PARAMETER_GRAPH_SPEC, Map.of());
                // the holder is a record, it holds a model that stays a class, and that model's own model is a class
                for (String kind : List.of("Parent", "Additional", "Fail")) {
                    assertThat(sourceOf(files.get("Holder" + kind + ".java"))).contains("public record Holder" + kind + "(");
                    JavaFileAssert.assertThat(files.get("Kid" + kind + ".java")).isNormalClass();
                    JavaFileAssert.assertThat(files.get("Grand" + kind + ".java")).isNormalClass();
                }
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).contains(
                "useRecords: model 'KidParent' is generated as a class: its family, with the parent 'Base', cannot be records: "
                        + "model 'Base' is bound from request parameters",
                "useRecords: model 'KidAdditional' is generated as a class: " + ADDITIONAL_PROPERTIES_ON_SPRING_BOOT_3,
                "useRecords: model 'KidFail' is generated as a class: property 's' uses the FAIL null policy",
                "useRecords: model 'GrandParent' is generated as a class: it is nested in 'KidParent', a parameter object that is a class",
                "useRecords: model 'GrandAdditional' is generated as a class: it is nested in 'KidAdditional', a parameter object that is a class",
                "useRecords: model 'GrandFail' is generated as a class: it is nested in 'KidFail', a parameter object that is a class");
        assertThat(messages).noneMatch(m -> m.contains("model 'Holder"));
    }

    @Test
    public void useRecordsKeepsTheModelsOfAParameterObjectWithMoreThanTheLimitAsClasses() throws IOException {
        StringBuilder many = new StringBuilder();
        for (int i = 0; i < 251; i++) {
            many.append("        p").append(i).append(": {type: string}\n");
        }
        String spec = "openapi: 3.0.3\ninfo: {title: nested, version: 1.0.0}\npaths:\n  /q:\n    get:\n      operationId: q\n"
                + "      parameters:\n        - {name: q, in: query, schema: {$ref: '#/components/schemas/Holder'}}\n"
                + "      responses:\n        '200': {description: ok}\n"
                + "components:\n  schemas:\n"
                + "    Holder:\n      type: object\n      properties:\n        kid: {$ref: '#/components/schemas/Kid'}\n"
                + "    Kid:\n      type: object\n      properties:\n        grand: {$ref: '#/components/schemas/Grand'}\n" + many
                + "    Grand:\n      type: object\n      properties:\n        value: {type: string}\n";
        File specFile = File.createTempFile("records-nested-limit", ".yaml");
        specFile.deleteOnExit();
        Files.writeString(specFile.toPath(), spec);

        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(specFile.getAbsolutePath(), Map.of());
                assertSource(files, "Holder.java").contains("public record Holder(");
                assertSource(files, "Kid.java").contains("public class Kid {").doesNotContain("record");
                assertSource(files, "Grand.java").contains("public class Grand {").doesNotContain("record");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });
        assertThat(messages).contains(
                "useRecords: model 'Kid' is generated as a class: it has more than 250 properties",
                "useRecords: model 'Grand' is generated as a class: it is nested in 'Kid', a parameter object that is a class");
    }

    @Test
    public void useRecordsKeepsListAndMapElementsOfParameterObjectsAsClasses() throws IOException {
        for (Map<String, Object> options : List.of(Map.<String, Object>of(),
                Map.<String, Object>of(USE_SPRING_BOOT4, "true", USE_JACKSON_3, "true"))) {
            List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
                try {
                    Map<String, File> files = generateRecords(RECORDS_PARAMETER_GRAPH_SPEC, options);
                    // the holder and a plain model property stay records
                    for (String name : List.of("HolderLists", "Plain", "HolderAlias")) {
                        assertThat(sourceOf(files.get(name + ".java"))).contains("public record " + name + "(");
                    }
                    // the item of an array property, the value of a map property, the item of an array alias, and
                    // the model below an element
                    for (String name : List.of("Element", "MapValue", "Tag", "ElementInner")) {
                        JavaFileAssert.assertThat(files.get(name + ".java")).isNormalClass();
                    }
                } catch (IOException e) {
                    throw new IllegalStateException(e);
                }
            });

            assertThat(messages).contains(
                    "useRecords: model 'Element' is generated as a class: it is a list or map element inside a parameter object",
                    "useRecords: model 'MapValue' is generated as a class: it is a list or map element inside a parameter object",
                    "useRecords: model 'Tag' is generated as a class: it is a list or map element inside a parameter object",
                    "useRecords: model 'ElementInner' is generated as a class: it is nested in 'Element', a parameter object that is a class");
            assertThat(messages).noneMatch(m -> m.contains("model 'Plain'") || m.contains("model 'Holder"));
        }
    }

    @Test
    public void useRecordsKeepsADiscriminatorBaseUsedAsAParameterObjectAsAClass() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_PARAMETER_GRAPH_SPEC, Map.of());
                JavaFileAssert.assertThat(files.get("Base.java")).isNormalClass();
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });
        assertThat(messages).contains("useRecords: model 'Base' is generated as a class: it is the parent of a family that cannot be records: "
                + "model 'Base' is bound from request parameters");
    }

    @Test
    public void useRecordsOffKeepsParameterObjectsAsClassesWithoutBindParam() throws IOException {
        for (String spec : List.of(RECORDS_PARAMETER_NAMES_SPEC, RECORDS_PARAMETER_GRAPH_SPEC,
                "src/test/resources/3_0/spring/records-parameters.yaml", "src/test/resources/3_0/spring/records-aliases.yaml")) {
            Map<String, File> files = generateFromContract(spec, SPRING_BOOT);
            for (Map.Entry<String, File> file : files.entrySet()) {
                if (file.getKey().endsWith(".java") && file.getValue().getPath().contains("/model/")) {
                    assertThat(sourceOf(file.getValue())).as(spec + " " + file.getKey())
                            .doesNotContain("public record ", "BindParam");
                }
            }
        }
    }

    @Test
    public void useRecordsMakesTheVehicleFamilyOfTheSampleSpecAnInterfaceAndRecords() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_SPEC, Map.of(USE_SEALED, "true", GENERATE_BUILDERS, "true"));

        assertSource(files, "Vehicle.java")
                .contains("public sealed interface Vehicle permits Bike, Car {", "String type();", "Integer wheels();",
                        "FuelEnum fuel();", "public enum FuelEnum {")
                .doesNotContain("Builder");
        assertSource(files, "Car.java")
                .contains("public record Car(", ") implements Vehicle {", "    String type,", "    @Nullable Integer wheels,",
                        "    FuelEnum fuel,", "    @Nullable Integer doors", "public Car.Builder fuel(FuelEnum fuel) {")
                .doesNotContain("enum FuelEnum");
    }

    @Test
    public void useRecordsFamilyInterfaceCarriesNoCascadeMarkerWhileTheChildRecordsKeepIt() throws IOException {
        // Hibernate Validator rejects a cascade marker on a method return value that is also marked in the
        // implementing class (HV000131), so only the records cascade
        for (String spring : List.of("false", "true")) {
            Map<String, File> files = generateRecords(RECORDS_SPEC,
                    Map.of(USE_SPRING_BOOT4, spring, USE_SEALED, "true", GENERATE_BUILDERS, "true",
                            DISABLE_DISCRIMINATOR_JSON_IGNORE_PROPERTIES, "true"));

            assertSource(files, "Vehicle.java")
                    .contains("Owner owner();", "List<Owner> previousOwners();", "OffsetDateTime registeredAt();",
                            "@NotNull \n  @Schema(name = \"type\"", "@JsonProperty(\"owner\")")
                    .doesNotContain("@Valid");
            String car = sourceOf(files.get("Car.java"));
            assertThat(car).containsPattern("@Valid\\s+@Schema\\(name = \"owner\".*\\s+@JsonProperty\\(\"owner\"\\)\\s+@Nullable Owner owner,");
            assertThat(car).contains("List<@Valid Owner> previousOwners,");
            assertThat(car).containsPattern("@Valid\\s+@Schema\\(name = \"registeredAt\".*\\s+@JsonProperty\\(\"registeredAt\"\\)\\s+@Nullable OffsetDateTime registeredAt,");
        }
    }

    @Test
    public void useRecordsKeepsOtherModelsAsClasses() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_SPEC, Map.of());
                JavaFileAssert.assertThat(files.get("Counters.java")).isNormalClass();
                JavaFileAssert.assertThat(files.get("Shape.java")).isInterface();
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).contains(
                "useRecords: model 'Counters' is generated as a class: " + ADDITIONAL_PROPERTIES_ON_SPRING_BOOT_3);
        assertThat(messages).noneMatch(m -> m.contains("model 'Pet'") || m.contains("model 'Owner'")
                || m.contains("model 'Circle'") || m.contains("model 'Square'") || m.contains("model 'Car'")
                || m.contains("model 'Vehicle'"));
    }

    @Test
    public void useRecordsKeepsByteArrayAndReservedNameModelsAsClasses() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_FIELDS_SPEC, Map.of());
                JavaFileAssert.assertThat(files.get("Blob.java")).isNormalClass();
                JavaFileAssert.assertThat(files.get("Reserved.java")).isNormalClass();
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).contains(
                "useRecords: model 'Blob' is generated as a class: property 'data' is a byte[]",
                "useRecords: model 'Reserved' is generated as a class: property 'hashCode' cannot be a record component name");
    }

    @Test
    public void useRecordsKeepsModelsWithGetterLikePropertyNamesAsClasses() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords("src/test/resources/3_0/spring/records-getter-names.yaml", Map.of());
                JavaFileAssert.assertThat(files.get("Getter.java")).isNormalClass();
                JavaFileAssert.assertThat(files.get("Tiny.java")).isNormalClass();
                JavaFileAssert.assertThat(files.get("Upper.java")).isNormalClass();
                // names that do not look like a getter to the bean validator stay records
                assertSource(files, "Working.java").contains("public record Working(", "String geT,", "String isActive,", "String hasX,", "String setY,", "String GET")
                        .doesNotContain("public class Working");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).contains(
                "useRecords: model 'Getter' is generated as a class: property 'getName' has a Java name that starts with 'get'",
                "useRecords: model 'Tiny' is generated as a class: property 'get' has a Java name that starts with 'get'",
                "useRecords: model 'Upper' is generated as a class: property 'get' has a Java name that starts with 'get'");
        assertThat(messages).noneMatch(m -> m.contains("model 'Working'"));
    }

    @Test
    public void useRecordsCarriesTheAnnotationsOnListItemsLikeTheClassField() throws IOException {
        Map<String, File> files = generateRecords("src/test/resources/3_0/issue_23705.yaml",
                Map.of(USE_BEANVALIDATION, "true"));

        // the type arguments are rendered by the same code as the class's field, including x-items-x-field-extra-annotation
        assertSource(files, "SampleModel.java").contains(
                "public record SampleModel(",
                "List<@NotNull @Size(max=50) String> listString,",
                "List<@Min(0) Integer> listInteger,",
                "List<@Valid Stubb> listSample,",
                "List<@Size(max=10) String> listCode,",
                "List<@NotEmpty @Valid Stubb> listRef,",
                "List<@NotEmpty @Valid SampleModelListInlineInner> listInline");
    }

    @Test
    public void useRecordsMasksPasswordInToString() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_SPEC, Map.of());

        assertSource(files, "Account.java")
                .contains("public record Account(", "public String toString() {",
                        "+ \", password=\" + \"*\"", "+ \"username=\" + username");
        // no override when there is no password
        assertSource(files, "Owner.java").doesNotContain("toString");
    }

    @Test
    public void useRecordsSerializableModel() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_SPEC, Map.of(SERIALIZABLE_MODEL, "true"));

        assertSource(files, "Owner.java")
                .contains(") implements Serializable {", "private static final long serialVersionUID = 1L;");
    }

    @Test
    public void useRecordsWithJspecify() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_SPEC,
                Map.of(USE_SPRING_BOOT4, "true", USE_JSPECIFY, "true"));

        assertSource(files, "Owner.java")
                .contains("public record Owner(", "@Nullable String email")
                .contains("import org.jspecify.annotations.Nullable;");
    }

    @Test
    public void useRecordsWithSpringBoot4AndJackson3() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_SPEC, Map.of(USE_SPRING_BOOT4, "true", USE_JACKSON_3, "true"));

        assertSource(files, "Pet.java")
                .contains("public record Pet(", "nickname = JsonNullable.<String>undefined();")
                .contains("import jakarta.validation.Valid;");
    }

    private static final Pattern BUILDER_METHOD = Pattern.compile(
            "^\\s*public\\s+(?:static\\s+)?([\\w.<>]+)\\s+(\\w+)\\(([^)]*)\\)\\s*\\{", Pattern.MULTILINE);

    /** The public methods of the nested Builder and the static builder() / toBuilder() of a generated model, as text. */
    private static SortedSet<String> builderSurface(String source) {
        int start = source.indexOf("public static class Builder");
        assertThat(start).as("a nested Builder").isGreaterThanOrEqualTo(0);
        SortedSet<String> signatures = new TreeSet<>();
        Matcher matcher = BUILDER_METHOD.matcher(source.substring(start));
        while (matcher.find()) {
            if (matcher.group(2).equals("toString")) {
                continue;
            }
            signatures.add(matcher.group(1) + " " + matcher.group(2) + "(" + matcher.group(3).replaceAll("\\s+", " ").trim() + ")");
        }
        return signatures;
    }

    @Test
    public void useRecordsWithGenerateBuildersGivesRecordsABuilder() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_SPEC, Map.of(GENERATE_BUILDERS, "true"));

        String pet = sourceOf(files.get("Pet.java"));
        assertThat(pet)
                .contains(
                        "public record Pet(",
                        "public static class Builder {",
                        "private String name;",
                        "private JsonNullable<String> nickname;",
                        "private List<String> labels;",
                        "private StatusEnum status;",
                        "public Pet.Builder name(String name) {",
                        "public Pet.Builder nickname(String nickname) {",
                        "this.nickname = JsonNullable.of(nickname);",
                        "public Pet.Builder nickname(JsonNullable<String> nickname) {",
                        "this.nickname = nickname;",
                        "public Pet.Builder status(StatusEnum status) {",
                        "public Pet build() {",
                        "return new Pet(this.name, this.tag, this.nickname, this.age, this.kind, this.status, this.labels, "
                                + "this.colors, this.aliases, this.owner, this.born);",
                        "public static Pet.Builder builder() {",
                        "public Pet.Builder toBuilder() {",
                        "return new Pet.Builder().copyOf(this);",
                        "this.aliases = value.aliases();")
                .doesNotContain("private Pet instance", "this.instance", "toString() {\n      return getClass()", "not reusable");
        // the builder starts empty: initial values come from the compact constructor
        assertThat(pet).doesNotContain("private Integer age = 1", "private List<String> labels = new");
        // only one nickname overload takes a JsonNullable, and only nullable components have it
        assertThat(pet.split("Builder nickname\\(JsonNullable<String> nickname\\)", -1)).hasSize(2);
        assertThat(pet).doesNotContain("Builder name(JsonNullable", "Builder age(JsonNullable");
        // the builder has no toString of its own; the record keeps its generated one
        assertThat(builderSurface(pet)).noneMatch(m -> m.contains(" toString("));
        assertThat(sourceOf(files.get("Account.java")))
                .contains("public record Account(", "public Account.Builder password(String password) {")
                .containsOnlyOnce("public String toString()");
    }

    @Test
    public void useRecordsWithoutGenerateBuildersHasNoBuilder() throws IOException {
        for (Map<String, Object> options : List.<Map<String, Object>>of(Map.of(), Map.of(GENERATE_BUILDERS, "false"))) {
            Map<String, File> files = generateRecords(RECORDS_SPEC, options);

            assertThat(sourceOf(files.get("Pet.java")))
                    .contains("public record Pet(")
                    .doesNotContain("Builder", "builder()");
        }
    }

    @Test
    public void useRecordsBuilderKeepsTheClassBuilderForFallbackClasses() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_SPEC, Map.of(GENERATE_BUILDERS, "true"));

        assertThat(sourceOf(files.get("Counters.java")))
                .contains("public class Counters", "private Counters instance;", "The builder is not reusable");
        assertThat(sourceOf(files.get("Pet.java"))).doesNotContain("private Pet instance");
    }

    @Test
    public void useRecordsBuilderHandlesDeprecatedContainersEnumsAndNullables() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_BUILDERS_SPEC, Map.of(GENERATE_BUILDERS, "true"));

        assertThat(sourceOf(files.get("Gadget.java"))).contains(
                "public record Gadget(",
                "private Long id;",
                "private JsonNullable<String> maybe;",
                "private Set<String> tags;",
                "private JsonNullable<List<String>> nullableTags;",
                "private KindEnum kind;",
                "public Gadget.Builder maybe(String maybe) {",
                "public Gadget.Builder maybe(JsonNullable<String> maybe) {",
                "public Gadget.Builder nullableTags(List<String> nullableTags) {",
                "public Gadget.Builder nullableTags(JsonNullable<List<String>> nullableTags) {",
                "this.nullableTags = JsonNullable.of(nullableTags);",
                "public Gadget.Builder tags(Set<String> tags) {",
                "public Gadget.Builder kind(KindEnum kind) {",
                "@Deprecated\n    public Gadget.Builder old(String old) {");
        assertThat(sourceOf(files.get("Gadget.java"))).doesNotContain("private Gadget instance");
    }

    @Test
    public void useRecordsBuilderWithoutOpenApiNullableTakesPlainValues() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_SPEC,
                Map.of(GENERATE_BUILDERS, "true", CodegenConstants.OPENAPI_NULLABLE, "false"));

        assertThat(sourceOf(files.get("Pet.java")))
                .contains("private String nickname;", "public Pet.Builder nickname(String nickname) {", "this.nickname = nickname;")
                .doesNotContain("JsonNullable");
    }

    @Test
    public void useRecordsBuilderKeepsModelsWithClashingComponentNamesAsClasses() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_BUILDERS_SPEC, Map.of(GENERATE_BUILDERS, "true"));
                JavaFileAssert.assertThat(files.get("Named.java")).isNormalClass();
                // without builders the same names are fine
                assertThat(sourceOf(generateRecords(RECORDS_BUILDERS_SPEC, Map.of()).get("Named.java")))
                        .contains("public record Named(");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).contains(
                "useRecords: model 'Named' is generated as a class: property 'builder' clashes with a method of the record's builder");
    }

    @Test
    public void useRecordsBuilderWithJspecifyAndSpringBoot4() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_SPEC,
                Map.of(GENERATE_BUILDERS, "true", USE_SPRING_BOOT4, "true", USE_JSPECIFY, "true"));

        assertThat(sourceOf(files.get("Owner.java")))
                .contains("public record Owner(", "public Owner.Builder email(@Nullable String email) {", "private String email;");
    }

    @Test
    public void useRecordsBuilderMirrorsTheMethodsOfTheClassBuilder() throws IOException {
        Map<String, Object> builders = Map.of(GENERATE_BUILDERS, "true");
        for (Map<String, Object> extra : List.<Map<String, Object>>of(
                Map.of(),
                Map.of(CodegenConstants.OPENAPI_NULLABLE, "false"),
                Map.of(USE_SPRING_BOOT4, "true", USE_JSPECIFY, "true"))) {
            Map<String, Object> options = new HashMap<>(builders);
            options.putAll(extra);
            for (String spec : List.of(RECORDS_SPEC, RECORDS_FIELDS_SPEC, RECORDS_BUILDERS_SPEC)) {
                Map<String, File> records = generateRecords(spec, options);
                Map<String, Object> classOptions = new HashMap<>(options);
                Map<String, File> classes = generateFromContract(spec, SPRING_BOOT, classOptions);
                int compared = 0;
                for (Map.Entry<String, File> entry : records.entrySet()) {
                    if (!entry.getKey().endsWith(".java") || !sourceOf(entry.getValue()).contains("public record ")
                            || !sourceOf(entry.getValue()).contains("public static class Builder")) {
                        continue;
                    }
                    String classSource = sourceOf(classes.get(entry.getKey()));
                    assertThat(builderSurface(sourceOf(entry.getValue())))
                            .as(entry.getKey() + " with " + options + " from " + spec)
                            .isEqualTo(builderSurface(classSource));
                    compared++;
                }
                assertThat(compared).as("records compared in " + spec).isGreaterThan(0);
            }
        }
    }

    private static final String RECORDS_ONEOF_SPEC = "src/test/resources/3_0/spring/records-oneof.yaml";

    private Map<String, File> generateOneOfRecords(Map<String, Object> extraProperties) throws IOException {
        Map<String, Object> options = new HashMap<>();
        options.put(USE_SEALED, "true");
        options.putAll(extraProperties);
        return generateRecords(RECORDS_ONEOF_SPEC, options);
    }

    private static int occurrences(String source, String part) {
        return source.split(Pattern.quote(part), -1).length - 1;
    }

    @Test
    public void useRecordsMakesOneOfMembersRecordsThatImplementTheInterface() throws IOException {
        Map<String, File> files = generateOneOfRecords(Map.of());

        assertSource(files, "Dog.java")
                .contains("public record Dog(", ") implements Pet {")
                .doesNotContain("public class Dog", "final class");
        assertSource(files, "Pet.java")
                .contains("public sealed interface Pet permits Cat, Dog {", "public String getPetType();",
                        "@JsonTypeInfo(use = JsonTypeInfo.Id.NAME, include = JsonTypeInfo.As.PROPERTY, property = \"petType\", visible = true)",
                        "@JsonSubTypes.Type(value = Dog.class, name = \"dog\")");
        // the mapping suppresses @JsonTypeName; the members carry no type annotation of their own
        assertSource(files, "Dog.java").doesNotContain("@JsonTypeName", "@JsonSubTypes");
    }

    @Test
    public void useRecordsGivesTheDiscriminatorAnAccessorNamedAsTheInterfaceGetter() throws IOException {
        Map<String, File> files = generateOneOfRecords(Map.of());

        // discriminator first, last, with and without a mapping
        assertSource(files, "Dog.java")
                .contains("  public String getPetType() {\n    return petType;\n  }")
                .containsOnlyOnce("getPetType()");
        assertSource(files, "Alpha.java")
                .contains("public record Alpha(", ") implements Kind {", "  public String getKind() {\n    return kind;\n  }");
        assertSource(files, "Kind.java").contains("public String getKind();");
        // the accessor carries exactly the class getter's @JsonProperty with the JSON name; @JsonIgnore on it breaks Jackson 3
        for (String name : List.of("Dog.java", "Alpha.java", "Beta.java", "Cat.java", "Circle.java", "Apple.java")) {
            String source = sourceOf(files.get(name));
            assertThat(source).doesNotContain("@JsonIgnore\n  public", "@Override\n  public")
                    .containsPattern("\\n  @JsonProperty\\(\"\\w+\"\\)\\n  public \\w+ get\\w+\\(\\) \\{")
                    .doesNotContainPattern("\\n  @\\w+[^\\n]*\\n  @\\w+[^\\n]*\\n  public \\w+ get\\w+\\(\\) \\{");
        }
        assertSource(files, "Dog.java").contains("  @JsonProperty(\"petType\")\n  public String getPetType() {");
    }

    @Test
    public void useRecordsNamesTheAccessorForJacksonAfterTheJsonNameNotTheMethod() throws IOException {
        Map<String, File> files = generateOneOfRecords(Map.of());

        // Jackson 2 derives "type" from getTYPE(): without the annotation the discriminator is written twice
        assertSource(files, "UpperA.java")
                .contains("String TYPE", "  @JsonProperty(\"TYPE\")\n  public String getTYPE() {\n    return TYPE;\n  }");
        assertSource(files, "Upper.java").contains("public String getTYPE();");
    }

    @Test
    public void useRecordsKeepsMembersWithANullableDiscriminatorAsClassesUnderOpenApiNullable() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateOneOfRecords(Map.of());

                // the class's getter returns JsonNullable<String> and does not implement String getKn() either
                assertSource(files, "NullishA.java").contains("public final class NullishA implements Nullish")
                        .doesNotContain("record");
                assertSource(files, "Nullish.java").contains("public String getKn();");
                assertSource(files, "OptionalA.java").contains("public record OptionalA(", "String getKo()");
                assertSource(files, "OptionalB.java").contains("public record OptionalB(", "String getKo()");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).contains(
                "useRecords: model 'NullishA' is generated as a class: its discriminator property 'kn' for the oneOf interface Nullish is nullable",
                "useRecords: model 'NullishB' is generated as a class: its discriminator property 'kn' for the oneOf interface Nullish is nullable");
        assertThat(messages).noneMatch(m -> m.contains("model 'OptionalA'") || m.contains("model 'OptionalB'"));

        // without openApiNullable the property is a plain String and the member is a record again
        assertSource(generateOneOfRecords(Map.of("openApiNullable", "false")), "NullishA.java")
                .contains("public record NullishA(", "  public String getKn() {\n    return kn;\n  }");
    }

    @Test
    public void useRecordsKeepsMembersWithADiscriminatorNamedLikeAGetterAsClasses() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateOneOfRecords(Map.of());

                // the general rule for getter-like property names decides first (Jackson would read the record's
                // accessor getKind() and the explicit getGetKind() as two getters of "getKind")
                assertSource(files, "GettyA.java").contains("public final class GettyA implements Getty")
                        .doesNotContain("record");
                // "get" itself is in the failing set (the bean validator reads its accessor as a getter), isKind is not
                assertSource(files, "IsyA.java").contains("public record IsyA(", "public String getIsKind() {");
                assertSource(files, "GettA.java").contains("public final class GettA implements Gett").doesNotContain("record");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).contains(
                "useRecords: model 'GettyA' is generated as a class: property 'getKind' has a Java name that starts with 'get'",
                "useRecords: model 'GettyB' is generated as a class: property 'getKind' has a Java name that starts with 'get'",
                "useRecords: model 'GettA' is generated as a class: property 'get' has a Java name that starts with 'get'");
        assertThat(messages).noneMatch(m -> m.contains("model 'IsyA'"));
    }

    @Test
    public void useRecordsKeepsAMemberWhoseInterfacesDeclareOneGetterForTwoProperties() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateOneOfRecords(Map.of());

                // pet-type and pet_type both give getPetType(), for two different components of Both
                assertSource(files, "Both.java").contains("public final class Both implements ClashDash, ClashUnder")
                        .doesNotContain("record");
                assertSource(files, "DashOnly.java").contains("public record DashOnly(", "getPetType()");
                assertSource(files, "UnderOnly.java").contains("public record UnderOnly(", "getPetType()");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).contains("useRecords: model 'Both' is generated as a class: the oneOf interfaces "
                + "ClashDash and ClashUnder both declare getPetType() for different properties");
    }

    @Test
    public void useRecordsTypesTheAccessorAsTheComponentForAnEnumDiscriminator() throws IOException {
        Map<String, File> files = generateOneOfRecords(Map.of());

        assertSource(files, "Circle.java")
                .contains("public record Circle(", "ShapeType shapeType", ") implements Shape {",
                        "  public ShapeType getShapeType() {\n    return shapeType;\n  }");
        assertSource(files, "Shape.java").contains("public ShapeType getShapeType();");
        // the mapping keys differ from the model names, the subtypes keep them
        assertSource(files, "Shape.java").contains("@JsonSubTypes.Type(value = Circle.class, name = \"circ\")");
    }

    @Test
    public void useRecordsAddsTheDiscriminatorTheInterfaceAddsToItsMembers() throws IOException {
        Map<String, File> files = generateOneOfRecords(Map.of());

        // Banana declares no fruitType, the interface adds it as the last component
        assertSource(files, "Banana.java")
                .contains("public record Banana(", "Integer length,", "FruitType fruitType\n) implements Fruit {",
                        "  public FruitType getFruitType() {\n    return fruitType;\n  }");
        assertSource(files, "Apple.java").contains("Integer seeds,", "FruitType fruitType\n) implements Fruit {");
    }

    @Test
    public void useRecordsWithDeductionAndWithoutDiscriminatorNeedNoAccessor() throws IOException {
        for (Map<String, Object> options : List.<Map<String, Object>>of(Map.of(),
                Map.of(USE_DEDUCTION_FOR_ONE_OF_INTERFACES, "true"))) {
            Map<String, File> files = generateOneOfRecords(options);

            assertSource(files, "Ball.java")
                    .contains("public record Ball(", ") implements Toy {")
                    .doesNotContain("get");
            assertSource(files, "Hamster.java").contains("public record Hamster(", ") implements Domestic {");
            assertSource(files, "Rope.java").doesNotContain("get");
        }
        assertSource(generateOneOfRecords(Map.of(USE_DEDUCTION_FOR_ONE_OF_INTERFACES, "true")), "Toy.java")
                .contains("JsonTypeInfo.Id.DEDUCTION", "public sealed interface Toy permits Ball, Rope {")
                .doesNotContain("get");
    }

    @Test
    public void useRecordsMemberInSeveralInterfacesGetsEachDistinctGetterOnce() throws IOException {
        Map<String, File> files = generateOneOfRecords(Map.of());

        // Cat is in Pet and PetAgain (same discriminator property, one getter), in Tagged (another) and in Domestic (none)
        String cat = sourceOf(files.get("Cat.java"));
        assertThat(cat).contains("public record Cat(", ") implements Domestic, Pet, PetAgain, Tagged {");
        assertThat(occurrences(cat, "public String getPetType() {")).isEqualTo(1);
        assertThat(occurrences(cat, "public String getSpecies() {")).isEqualTo(1);
        assertThat(cat).contains("return petType;", "return species;");
        assertSource(files, "Bird.java").contains("public record Bird(", ") implements PetAgain {", "getPetType()");
        assertSource(files, "Fish.java").contains("public record Fish(", ") implements Tagged {", "getSpecies()");
    }

    @Test
    public void useRecordsMakesAOneOfMemberThatExtendsAParentARecordOfAllItsProperties() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateOneOfRecords(Map.of());

                assertSource(files, "Vehicle.java").contains("public sealed interface Vehicle permits Van, Truck, Moped {");
                assertSource(files, "Van.java").contains("public record Van(", ") implements Vehicle {",
                        "public String getVkind()");
                assertSource(files, "Moped.java").contains("public record Moped(", ") implements Vehicle {");
                // a member that extends a parent is a record of all its properties and implements the parent and the oneOf
                assertSource(files, "Truck.java").contains("public record Truck(", ") implements VehicleBase, Vehicle {",
                        "    String vkind,", "    @Nullable String plate,", "    @Nullable Integer payload", "public String getVkind()")
                        .doesNotContain("extends");
                assertSource(files, "VehicleBase.java").contains("public sealed interface VehicleBase permits Truck {", "String vkind();");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).noneMatch(m -> m.contains("model 'Truck'") || m.contains("model 'VehicleBase'"));
    }

    @Test
    public void useRecordsKeepsOneOfMembersAsClassesForTheOtherReasons() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateOneOfRecords(Map.of(GENERATE_BUILDERS, "true"));

                assertSource(files, "Mixed.java").contains("public sealed interface Mixed permits Blob, Reserved, Bound, Named, Fine {");
                for (String name : List.of("Blob.java", "Reserved.java", "Named.java")) {
                    assertSource(files, name).contains("public final class").contains("implements Mixed").doesNotContain("record");
                }
                // a parameter object is a record like any other member
                assertSource(files, "Bound.java").contains("public record Bound(", ") implements Mixed {");
                assertSource(files, "Fine.java").contains("public record Fine(", ") implements Mixed {");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).contains(
                "useRecords: model 'Blob' is generated as a class: property 'data' is a byte[]",
                "useRecords: model 'Reserved' is generated as a class: property 'hashCode' cannot be a record component name",
                "useRecords: model 'Named' is generated as a class: property 'builder' clashes with a method of the record's builder");
        assertThat(messages).noneMatch(m -> m.contains("model 'Fine'") || m.contains("model 'Bound'"));
    }

    @Test
    public void useRecordsKeepsAOneOfMemberWithoutTheDiscriminatorPropertyAsAClass() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateOneOfRecords(Map.of());

                assertSource(files, "LostA.java").contains("public record LostA(", ") implements Lost {", "getLostType()");
                assertSource(files, "LostB.java").contains("public final class LostB implements Lost").doesNotContain("record");
                assertSource(files, "Lost.java").contains("public sealed interface Lost permits LostA, LostB {");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).contains("useRecords: model 'LostB' is generated as a class: it has no property 'lostType', "
                + "the discriminator of the oneOf interface Lost");
        assertThat(messages).noneMatch(m -> m.contains("model 'LostA'"));
    }

    @Test
    public void useRecordsCountsTheComponentsTheInterfaceAddsToTheLimit() throws IOException {
        StringBuilder exact = new StringBuilder();
        StringBuilder over = new StringBuilder();
        for (int i = 0; i < 249; i++) {
            exact.append("        p").append(i).append(": {type: string}\n");
        }
        for (int i = 0; i < 250; i++) {
            over.append("        p").append(i).append(": {type: string}\n");
        }
        String spec = "openapi: 3.0.3\ninfo: {title: limit, version: 1.0.0}\npaths: {}\ncomponents:\n  schemas:\n"
                + "    Declared:\n      oneOf: [{$ref: '#/components/schemas/Exact'}, {$ref: '#/components/schemas/Other'}]\n      discriminator: {propertyName: t}\n"
                + "    Added:\n      type: object\n      required: [t]\n      properties:\n        t: {type: string}\n"
                + "      oneOf: [{$ref: '#/components/schemas/Over'}, {$ref: '#/components/schemas/Other'}]\n      discriminator: {propertyName: t}\n"
                + "    Other:\n      type: object\n      properties:\n        p0: {type: string}\n"
                + "    Exact:\n      type: object\n      required: [t]\n      properties:\n        t: {type: string}\n" + exact
                + "    Over:\n      type: object\n      properties:\n" + over;
        File specFile = File.createTempFile("records-limit", ".yaml");
        specFile.deleteOnExit();
        Files.writeString(specFile.toPath(), spec);

        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(specFile.getAbsolutePath(), Map.of());

                assertSource(files, "Exact.java").contains("public record Exact(", "getT()");
                // 250 declared components plus the discriminator the interface adds: 251
                assertSource(files, "Over.java").contains("public class Over implements Added").doesNotContain("record");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).contains("useRecords: model 'Over' is generated as a class: it has more than 250 properties");
        assertThat(messages).noneMatch(m -> m.contains("model 'Exact'"));
    }

    @Test
    public void useRecordsWithoutOneOfInterfacesDoesNotChangeTheMembers() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_ONEOF_SPEC, Map.of(USE_ONE_OF_INTERFACES, "false"));

        assertSource(files, "Dog.java")
                .contains("public record Dog(")
                .doesNotContain("implements", "getPetType");
        assertSource(files, "Pet.java").contains("public class Pet {").doesNotContain("record Pet");
    }

    @Test
    public void useRecordsOneOfMembersWithAndWithoutUseSealed() throws IOException {
        for (String sealed : List.of("true", "false")) {
            Map<String, File> files = generateRecords(RECORDS_ONEOF_SPEC, Map.of(USE_SEALED, sealed));

            assertSource(files, "Dog.java").contains("public record Dog(", ") implements Pet {", "getPetType()");
            assertSource(files, "Pet.java")
                    .contains("true".equals(sealed) ? "public sealed interface Pet permits Cat, Dog {" : "public interface Pet {");
            if ("false".equals(sealed)) {
                assertSource(files, "Pet.java").doesNotContain("sealed", "permits");
                assertSource(files, "Truck.java").contains("public record Truck(", ") implements VehicleBase, Vehicle {");
            }
        }
    }

    private static final String RECORDS_ONEOF_NESTED_SPEC = "src/test/resources/3_0/spring/records-oneof-nested.yaml";
    private static final String POWERSHELL_SPEC =
            "src/test/resources/3_0/powershell/petstore-with-fake-endpoints-models-for-testing-with-http-signature.yaml";

    @Test
    public void useRecordsGivesAMemberOfNestedInterfacesTheGettersOfBothDiscriminators() throws IOException {
        for (String sealed : List.of("false", "true")) {
            Map<String, File> files = generateRecords(RECORDS_ONEOF_NESTED_SPEC, Map.of(USE_SEALED, sealed));

            assertSource(files, "Inner.java").contains("interface Inner extends Outer");
            for (String name : List.of("Cat.java", "Kitten.java")) {
                assertSource(files, name)
                        .contains("public record " + name.replace(".java", "") + "(", ") implements Inner {",
                                "  @JsonProperty(\"quadType\")\n  public String getQuadType() {\n    return quadType;\n  }",
                                "  @JsonProperty(\"shapeType\")\n  public String getShapeType() {\n    return shapeType;\n  }")
                        .containsOnlyOnce("getQuadType()")
                        .containsOnlyOnce("getShapeType()");
            }
            assertSource(files, "Dog.java")
                    .contains("public record Dog(", ") implements Outer {")
                    .containsOnlyOnce("getShapeType()")
                    .doesNotContain("getQuadType");
        }
    }

    @Test
    public void useRecordsGivesAMemberOfNestedInterfacesTheGettersOnSpringBoot4AndJackson3() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_ONEOF_NESTED_SPEC,
                Map.of(USE_SEALED, "true", USE_SPRING_BOOT4, "true", USE_JACKSON_3, "true"));

        assertSource(files, "Cat.java")
                .contains("public record Cat(", ") implements Inner {", "public String getQuadType() {",
                        "public String getShapeType() {");
    }

    @Test
    public void useRecordsGivesAMemberTheGetterOfAnOuterInterfaceWhenTheInnerOneHasNoDiscriminator() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_ONEOF_NESTED_SPEC, Map.of());

        assertSource(files, "MInner.java").contains("interface MInner extends MOuter");
        for (String name : List.of("MCat.java", "MKitten.java")) {
            assertSource(files, name)
                    .contains("public record " + name.replace(".java", "") + "(", ") implements MInner {",
                            "  @JsonProperty(\"shapeType\")\n  public String getShapeType() {\n    return shapeType;\n  }")
                    .containsOnlyOnce("getShapeType()");
        }
    }

    @Test
    public void useRecordsGivesAMemberOfThreeNestedInterfacesTheGetterOfEachLevel() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_ONEOF_NESTED_SPEC, Map.of(USE_SEALED, "true"));

        assertSource(files, "L3.java").contains("interface L3 extends L2");
        assertSource(files, "L2.java").contains("interface L2 extends L1");
        for (String name : List.of("A.java", "B.java")) {
            assertSource(files, name)
                    .contains("public record " + name.replace(".java", "") + "(", ") implements L3 {")
                    .containsOnlyOnce("getL3()")
                    .containsOnlyOnce("getL2()")
                    .containsOnlyOnce("getL1()");
        }
        assertSource(files, "C.java")
                .contains("public record C(", ") implements L2 {")
                .containsOnlyOnce("getL2()").containsOnlyOnce("getL1()").doesNotContain("getL3");
        assertSource(files, "D.java")
                .contains("public record D(", ") implements L1 {")
                .containsOnlyOnce("getL1()").doesNotContain("getL2", "getL3");
    }

    @Test
    public void useRecordsKeepsAMemberWithoutTheOuterDiscriminatorPropertyAsAClass() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_ONEOF_NESTED_SPEC, Map.of());

                assertSource(files, "XCat.java").contains("public record XCat(", ") implements XInner {",
                        "getxQuad()", "getxShape()");
                assertSource(files, "XKitten.java").contains("implements XInner").doesNotContain("record");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).contains("useRecords: model 'XKitten' is generated as a class: it has no property 'xShape', "
                + "the discriminator of the oneOf interface XOuter");
        assertThat(messages).noneMatch(m -> m.contains("model 'XCat'"));
    }

    @Test
    public void useRecordsGivesNestedInterfacesThatShareOneDiscriminatorNameOneAccessor() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_ONEOF_NESTED_SPEC, Map.of());

        for (String name : List.of("SCat.java", "SKitten.java")) {
            assertSource(files, name)
                    .contains("public record " + name.replace(".java", "") + "(", ") implements SInner {",
                            "  @JsonProperty(\"kind\")\n  public String getKind() {\n    return kind;\n  }")
                    .containsOnlyOnce("getKind()");
        }
    }

    @Test
    public void useRecordsDeclaresTheGettersOfEveryInterfaceInTheChainOnTheRepositorySpec() throws IOException {
        Map<String, File> files = generateRecords(POWERSHELL_SPEC, Map.of(USE_SEALED, "true"));

        Pattern interfaceDeclaration = Pattern.compile("(?m)^public (?:sealed )?interface (\\w+)(?: extends ([\\w, ]+?))? (?:permits [\\w, ]+ )?\\{");
        Pattern getterDeclaration = Pattern.compile("(?m)^\\s+public [^\\n(=]+ (get\\w+)\\(\\);");
        Map<String, List<String>> parents = new HashMap<>();
        Map<String, List<String>> getters = new HashMap<>();
        for (Map.Entry<String, File> entry : files.entrySet()) {
            if (!entry.getKey().endsWith(".java")) {
                continue;
            }
            String source = sourceOf(entry.getValue());
            Matcher declaration = interfaceDeclaration.matcher(source);
            if (declaration.find()) {
                parents.put(declaration.group(1), declaration.group(2) == null ? List.of() : List.of(declaration.group(2).split(",\\s*")));
                List<String> names = new ArrayList<>();
                Matcher getter = getterDeclaration.matcher(source);
                while (getter.find()) {
                    names.add(getter.group(1));
                }
                getters.put(declaration.group(1), names);
            }
        }
        assertThat(parents).as("the spec has nested oneOf interfaces").containsKeys("NullableShape", "Shape");

        Pattern recordDeclaration = Pattern.compile("(?s)public record (\\w+)\\(.*?\\) implements ([\\w, ]+) \\{");
        int nestedRecords = 0;
        for (Map.Entry<String, File> entry : files.entrySet()) {
            if (!entry.getKey().endsWith(".java")) {
                continue;
            }
            String source = sourceOf(entry.getValue());
            Matcher declaration = recordDeclaration.matcher(source);
            if (!declaration.find()) {
                continue;
            }
            Set<String> chain = new LinkedHashSet<>();
            Deque<String> pending = new ArrayDeque<>(List.of(declaration.group(2).split(",\\s*")));
            while (!pending.isEmpty()) {
                String next = pending.pop();
                if (parents.containsKey(next) && chain.add(next)) {
                    pending.addAll(parents.get(next));
                }
            }
            if (chain.size() > 1) {
                nestedRecords++;
            }
            for (String oneOfInterface : chain) {
                for (String getter : getters.get(oneOfInterface)) {
                    assertThat(source).as("%s implements %s", declaration.group(1), oneOfInterface)
                            .containsPattern("\\n  public [^\\n(]+ " + getter + "\\(\\) \\{");
                }
            }
        }
        assertThat(nestedRecords).as("records below a nested interface").isGreaterThan(0);
        assertSource(files, "ComplexQuadrilateral.java").contains("public record ComplexQuadrilateral(", "implements Quadrilateral", "getShapeType()");
    }

    @Test
    public void useRecordsOffKeepsOneOfMembersAsClasses() throws IOException {
        Map<String, File> files = generateFromContract(RECORDS_ONEOF_SPEC, SPRING_BOOT, Map.of(USE_SEALED, "true"));

        JavaFileAssert.assertThat(files.get("Dog.java")).isNormalClass().implementsInterfaces("Pet")
                .fileDoesNotContain("record");
        JavaFileAssert.assertThat(files.get("Cat.java")).isNormalClass();
    }

    @Test
    public void useRecordsOneOfMembersWithSpringBoot4AndJackson3() throws IOException {
        Map<String, File> files = generateOneOfRecords(Map.of(USE_SPRING_BOOT4, "true", USE_JACKSON_3, "true"));

        assertSource(files, "Dog.java")
                .contains("public record Dog(", ") implements Pet {", "public String getPetType() {")
                .contains("import jakarta.validation.Valid;");
        assertSource(files, "Pet.java")
                .contains("public sealed interface Pet permits Cat, Dog {", "public String getPetType();");
    }

    @Test
    public void useRecordsIsRefusedWithSpringBoot2() {
        SpringCodegen codegen = new SpringCodegen();
        codegen.additionalProperties().put(USE_RECORDS, "true");
        codegen.additionalProperties().put(USE_SPRING_BOOT3, "false");

        assertThatThrownBy(codegen::processOpts)
                .isInstanceOf(IllegalArgumentException.class)
                .hasMessageContaining("useRecords requires Spring Boot 3 or 4");
    }

    @DataProvider(name = "useRecordsRefusedCombinations")
    public Object[][] useRecordsRefusedCombinations() {
        return new Object[][]{
                {HATEOAS, "true", "hateoas"},
                {CodegenConstants.WITH_XML, "true", "withXml"},
                {USE_OPTIONAL, "true", "useOptional"},
        };
    }

    @Test(dataProvider = "useRecordsRefusedCombinations")
    public void useRecordsIsRefusedWith(String option, String value, String messagePart) {
        SpringCodegen codegen = new SpringCodegen();
        codegen.additionalProperties().put(USE_RECORDS, "true");
        codegen.additionalProperties().put(option, value);

        assertThatThrownBy(codegen::processOpts)
                .isInstanceOf(IllegalArgumentException.class)
                .hasMessageContaining("useRecords cannot be combined with")
                .hasMessageContaining(messagePart);
    }

    @Test
    public void useRecordsIsRefusedWithLombok() {
        SpringCodegen codegen = new SpringCodegen();
        codegen.additionalProperties().put(USE_RECORDS, "true");
        codegen.additionalProperties().put(AbstractJavaCodegen.ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "@lombok.Data");

        assertThatThrownBy(codegen::processOpts)
                .isInstanceOf(IllegalArgumentException.class)
                .hasMessageContaining("useRecords cannot be combined with Lombok");
    }

    @Test
    public void useRecordsIsAnOptionOfSpringButNotOfJavaCamel() {
        assertThat(new SpringCodegen().cliOptions()).anyMatch(o -> USE_RECORDS.equals(o.getOpt()));
        assertThat(new org.openapitools.codegen.languages.JavaCamelServerCodegen().cliOptions())
                .noneMatch(o -> USE_RECORDS.equals(o.getOpt()));
    }

    @Test
    public void useRecordsIsRefusedByJavaCamel() {
        org.openapitools.codegen.languages.JavaCamelServerCodegen codegen =
                new org.openapitools.codegen.languages.JavaCamelServerCodegen();
        codegen.additionalProperties().put(USE_RECORDS, "true");

        assertThatThrownBy(codegen::processOpts)
                .isInstanceOf(IllegalArgumentException.class)
                .hasMessageContaining("useRecords is not supported by the java-camel generator");
    }

    @Test
    public void javaCamelStillGeneratesClasses() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("java-camel")
                .setValidateSpec(false)
                .setInputSpec(RECORDS_SPEC)
                .setOutputDir(output.getAbsolutePath());

        Map<String, File> files = new DefaultGenerator().opts(configurator.toClientOptInput()).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity(), (a, b) -> a));

        JavaFileAssert.assertThat(files.get("Pet.java")).isNormalClass().fileDoesNotContain("record");
    }

    private static final String RECORDS_PARAMETER_DEFAULTS_SPEC = "src/test/resources/3_0/spring/records-parameter-defaults.yaml";

    @Test
    public void useRecordsKeepsAParameterObjectWithAModelDefaultAsAClass() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_PARAMETER_DEFAULTS_SPEC, Map.of());
                // a default with a value and an empty one: the binder fills the default's object in place only in a class
                for (String name : List.of("Holder", "EmptyHolder", "Top", "EmptyTop")) {
                    JavaFileAssert.assertThat(files.get(name + ".java")).isNormalClass();
                }
                // the same shape used only as a JSON body, and a model component without a default
                assertThat(sourceOf(files.get("BodyHolder.java"))).contains("public record BodyHolder(");
                assertThat(sourceOf(files.get("PlainHolder.java"))).contains("public record PlainHolder(");
                assertThat(sourceOf(files.get("Plain.java"))).contains("public record Plain(");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        String reason = "property 'top' is a model with a default, which the data binder fills in place only in a class";
        assertThat(messages).contains(
                "useRecords: model 'Holder' is generated as a class: " + reason,
                "useRecords: model 'EmptyHolder' is generated as a class: " + reason,
                "useRecords: model 'Top' is generated as a class: the default of property 'top' in model 'Holder' constructs it with new Top()",
                "useRecords: model 'EmptyTop' is generated as a class: the default of property 'top' in model 'EmptyHolder' constructs it with new EmptyTop()");
        assertThat(messages).noneMatch(m -> m.startsWith("useRecords: model 'BodyHolder' is generated as a class")
                || m.startsWith("useRecords: model 'PlainHolder' is generated as a class")
                || m.startsWith("useRecords: model 'Plain' is generated as a class"));
    }

    private static final String RECORDS_MODEL_DEFAULTS_SPEC = "src/test/resources/3_0/spring/records-model-defaults.yaml";

    @Test
    public void useRecordsKeepsModelConstructedByDefaultAsClass() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_MODEL_DEFAULTS_SPEC, Map.of());

        assertSource(files, "Sub.java").contains("public class Sub {").doesNotContain("public record Sub(");
        assertSource(files, "Holder.java").contains("public record Holder(", "      inner = new Sub();");
    }

    @Test
    public void useRecordsLogsWhyModelConstructedByDefaultIsAClass() {
        List<String> messages = captureLogMessages(SpringCodegen.class, () -> {
            try {
                generateRecords(RECORDS_MODEL_DEFAULTS_SPEC, Map.of());
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        });

        assertThat(messages).contains(
                "useRecords: model 'Sub' is generated as a class: the default of property 'inner' in model 'Holder' constructs it with new Sub()");
    }

    @Test
    public void useRecordsKeepsModelWithNonEmptyDefaultAsClass() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_MODEL_DEFAULTS_SPEC, Map.of());

        assertSource(files, "Named.java").contains("public class Named {");
        assertSource(files, "Holder.java").contains("      named = new Named().x(\"a\");");
    }

    @Test
    public void useRecordsKeepsEveryModelOfNestedDefaultAsClass() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_MODEL_DEFAULTS_SPEC, Map.of());

        assertSource(files, "Outer.java").contains("public class Outer {");
        assertSource(files, "Leaf.java").contains("public class Leaf {");
        assertSource(files, "Holder.java").contains("new Outer().inner(new Leaf().v(\"r\"))");
    }

    @Test
    public void useRecordsKeepsModelInListAndSetDefaultAsClass() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_MODEL_DEFAULTS_SPEC, Map.of());

        assertSource(files, "ListItem.java").contains("public class ListItem {");
        assertSource(files, "SetItem.java").contains("public class SetItem {");
        assertSource(files, "Holder.java").contains(
                "      items = new ArrayList<>(Arrays.asList(new ListItem()));",
                "      uniqueItems = new LinkedHashSet<>(Arrays.asList(new SetItem()));");
    }

    @Test
    public void useRecordsKeepsModelWithoutPropertiesAsRecord() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_MODEL_DEFAULTS_SPEC, Map.of());

        assertSource(files, "Hollow.java").contains("public record Hollow(");
        assertSource(files, "Holder.java").contains("      hollow = new Hollow();");
    }

    private static final String RECORDS_ADDITIONAL_PROPERTIES_SPEC = "src/test/resources/3_0/spring/records-additional-properties.yaml";

    @Test
    public void useRecordsKeepsModelsWithAdditionalPropertiesAsClassesOnSpringBoot3() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_ADDITIONAL_PROPERTIES_SPEC, Map.of());
                for (String name : List.of("Tagged", "Loose", "Typed", "Lists")) {
                    assertSource(files, name + ".java").contains("public class " + name + " {", "@JsonAnySetter")
                            .doesNotContain("public record");
                }
                assertSource(files, "Item.java").contains("public record Item(");
                assertSource(files, "Holder.java").contains("public record Holder(");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        for (String name : List.of("Tagged", "Loose", "Typed", "Lists")) {
            assertThat(messages).contains("useRecords: model '" + name + "' is generated as a class: "
                    + ADDITIONAL_PROPERTIES_ON_SPRING_BOOT_3);
        }
    }

    @Test
    public void useRecordsKeepsAModelWithAdditionalPropertiesBoundFromRequestParametersAsAClass() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords("src/test/resources/3_0/spring/records-additional-properties-query.yaml",
                        Map.of(USE_SPRING_BOOT4, "true"));
                assertSource(files, "QueryWithExtras.java").contains("public class QueryWithExtras {");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).contains(
                "useRecords: model 'QueryWithExtras' is generated as a class: it has additionalProperties and is bound from request parameters");
    }

    @Test
    public void useRecordsReceivesAdditionalPropertiesInAComponentOnSpringBoot4() throws IOException {
        for (Map<String, Object> options : List.of(Map.<String, Object>of(USE_SPRING_BOOT4, "true"),
                Map.<String, Object>of(USE_SPRING_BOOT4, "true", USE_JACKSON_3, "true"))) {
            Map<String, File> files = generateRecords(RECORDS_ADDITIONAL_PROPERTIES_SPEC, options);

            assertSource(files, "Tagged.java")
                    .contains(
                            "public record Tagged(",
                            "String name,",
                            "Integer count,",
                            "String secret,",
                            "    @JsonAnySetter\n    @JsonAnyGetter\n    Map<String, String> additionalProperties\n) {",
                            "if (additionalProperties == null) {",
                            "additionalProperties = new LinkedHashMap<>();",
                            "public String getAdditionalProperty(String key) {",
                            " * @param additionalProperties the additional (undeclared) properties, by name",
                            "import com.fasterxml.jackson.annotation.JsonAnyGetter;",
                            "import com.fasterxml.jackson.annotation.JsonAnySetter;")
                    .doesNotContain("public class", "putAdditionalProperty", "Builder");
            assertSource(files, "Loose.java").contains("public record Loose(", "Map<String, Object> additionalProperties");
            assertSource(files, "Typed.java").contains("public record Typed(", "Map<String, Item> additionalProperties");
            assertSource(files, "Lists.java").contains("public record Lists(", "Map<String, List> additionalProperties");
        }
    }

    @Test
    public void useRecordsCountsTheAdditionalPropertiesComponentAndLogsEachClassThatRemains() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_ADDITIONAL_PROPERTIES_SPEC, Map.of(USE_SPRING_BOOT4, "true"));
                // the allOf child is a flat record of the parent's property; the generator drops the child's own
                // additionalProperties for the class as well
                assertSource(files, "Child.java").contains("public record Child(", ") implements Base {");
                assertSource(files, "Base.java").contains("public interface Base {");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });

        assertThat(messages).noneMatch(m -> m.contains("model 'Child'") || m.contains("model 'Base'")
                || m.contains("model 'Tagged'") || m.contains("model 'Loose'")
                || m.contains("model 'Typed'") || m.contains("model 'Holder'"));
    }

    @Test
    public void useRecordsKeepsAModelWithAPropertyNamedAdditionalPropertiesAsAClass() throws IOException {
        Path spec = Files.createTempFile("named-additional", ".yaml");
        Files.writeString(spec, Files.readString(Path.of(RECORDS_ADDITIONAL_PROPERTIES_SPEC))
                + "    Named:\n      type: object\n      properties:\n        additionalProperties:\n          type: string\n"
                + "      additionalProperties:\n        type: string\n");
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                assertSource(generateRecords(spec.toString(), Map.of(USE_SPRING_BOOT4, "true")), "Named.java")
                        .contains("public class Named {");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });
        assertThat(messages).contains(
                "useRecords: model 'Named' is generated as a class: property 'additionalProperties' clashes with the additionalProperties component");
    }

    @Test
    public void useRecordsLimitsComponentsIncludingTheAdditionalPropertiesComponent() throws IOException {
        Path spec = Files.createTempFile("many-additional", ".yaml");
        String extra = "      additionalProperties:\n        type: string\n      properties:";
        // 249 properties and the map are 250 components
        Files.writeString(spec, specWithProperties(249).replace("      properties:", extra));
        assertSource(generateRecords(spec.toString(), Map.of(USE_SPRING_BOOT4, "true")), "Many.java")
                .contains("public record Many(");

        Files.writeString(spec, specWithProperties(250).replace("      properties:", extra));
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                assertSource(generateRecords(spec.toString(), Map.of(USE_SPRING_BOOT4, "true")), "Many.java")
                        .contains("public class Many {");
            } catch (IOException e) {
                throw new IllegalStateException(e);
            }
        });
        assertThat(messages).contains("useRecords: model 'Many' is generated as a class: it has more than 250 properties");
    }

    @Test
    public void useRecordsBuilderOfARecordWithAdditionalPropertiesHoldsTheMap() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_ADDITIONAL_PROPERTIES_SPEC,
                Map.of(USE_SPRING_BOOT4, "true", GENERATE_BUILDERS, "true"));

        assertSource(files, "Tagged.java")
                .contains(
                        "private Map<String, String> additionalProperties;",
                        "this.additionalProperties = value.additionalProperties() == null ? null : new LinkedHashMap<>(value.additionalProperties());",
                        "public Tagged.Builder additionalProperties(Map<String, String> additionalProperties) {",
                        "return new Tagged(this.name, this.count, this.note, this.secret, this.additionalProperties);");
        assertSource(files, "Loose.java")
                .contains("return new Loose(this.id, this.additionalProperties);");
    }

    @Test
    public void useRecordsMasksThePasswordAndPrintsTheAdditionalProperties() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_ADDITIONAL_PROPERTIES_SPEC, Map.of(USE_SPRING_BOOT4, "true"));

        assertSource(files, "Tagged.java").contains(
                "+ \", secret=\" + \"*\"",
                "+ \", additionalProperties=\" + additionalProperties");
    }

    @Test
    public void useRecordsOffKeepsTheAdditionalPropertiesClassOnSpringBoot4() throws IOException {
        Map<String, File> files = generateFromContract(RECORDS_ADDITIONAL_PROPERTIES_SPEC, SPRING_BOOT,
                Map.of(USE_SPRING_BOOT4, "true"));

        assertSource(files, "Tagged.java").contains("public class Tagged {", "public Tagged putAdditionalProperty(String key, String value)")
                .doesNotContain("public record");
    }

    @Test
    public void useRecordsKeepsOriginalReasonOfModelThatAlreadyStaysClass() {
        List<String> messages = captureLogMessages(SpringCodegen.class, () -> {
            try {
                generateRecords(RECORDS_MODEL_DEFAULTS_SPEC, Map.of());
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        });

        assertThat(messages).contains("useRecords: model 'LooseSub' is generated as a class: " + ADDITIONAL_PROPERTIES_ON_SPRING_BOOT_3);
        assertThat(messages).noneMatch(m -> m.contains("model 'LooseSub'") && m.contains("constructs it"));
    }

    @Test
    public void useRecordsIgnoresStringDefaultThatLooksLikeConstructor() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_MODEL_DEFAULTS_SPEC, Map.of());

        assertSource(files, "Untouched.java").contains("public record Untouched(");
        assertSource(files, "Holder.java").contains("      text = \"new Untouched()\";");
    }

    @Test
    public void useRecordsOffKeepsModelDefaultsAsClasses() throws IOException {
        Map<String, File> files = generateFromContract(RECORDS_MODEL_DEFAULTS_SPEC, SPRING_BOOT);

        JavaFileAssert.assertThat(files.get("Holder.java"))
                .isNormalClass()
                .fileContains("private Sub inner = new Sub();", "private Named named = new Named().x(\"a\");");
        JavaFileAssert.assertThat(files.get("Untouched.java")).isNormalClass();
    }

    @Test
    public void useRecordsKeepsNullableModelWithDefaultAsRecord() throws IOException {
        List<String> messages = captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_MODEL_DEFAULTS_SPEC, Map.of());
                assertSource(files, "Quiet.java").contains("public record Quiet(");
                assertSource(files, "QuietItem.java").contains("public record QuietItem(");
                assertSource(files, "Holder.java").contains(
                        "      quiet = JsonNullable.<Quiet>undefined();",
                        "      quietItems = JsonNullable.<List<@Valid QuietItem>>undefined();");
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        });

        assertThat(messages).noneMatch(m -> m.contains("model 'Quiet'") || m.contains("model 'QuietItem'"));
    }

    @Test
    public void useRecordsKeepsModelInNullableContainerDefaultAsClassWithoutOpenApiNullable() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_MODEL_DEFAULTS_SPEC, Map.of(CodegenConstants.OPENAPI_NULLABLE, "false"));

        // a nullable property that is not a container is initialised with null, a nullable container with its default
        assertSource(files, "Quiet.java").contains("public record Quiet(");
        assertSource(files, "QuietItem.java").contains("public class QuietItem {");
        assertSource(files, "Holder.java").contains("      quietItems = new ArrayList<>(Arrays.asList(new QuietItem()));");
    }

    @Test
    public void useRecordsLogsNoModelThatHasNoFile() throws IOException {
        List<String> messages = captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords("src/test/resources/3_0/spring/records-model-defaults-jdk-names.yaml", Map.of());
                assertThat(files).doesNotContainKey("URI.java");
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        });

        assertThat(messages).noneMatch(m -> m.contains("model 'URI'"));
    }

    @Test
    public void implicitHeadersRegexMatchesHeaderNamesCaseInsensitively_issue25475() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(AbstractJavaCodegen.IMPLICIT_HEADERS_REGEX, "API_KEY");
        Map<String, File> files = generateFromContract("src/test/resources/3_0/petstore.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("deletePet", "Long");
    }

    @Test
    public void implicitHeadersRegexKeepsHeadersItDoesNotMatch() throws IOException {
        Map<String, Object> additionalProperties = new HashMap<>();
        additionalProperties.put(AbstractJavaCodegen.IMPLICIT_HEADERS_REGEX, "API_KEY_2");
        Map<String, File> files = generateFromContract("src/test/resources/3_0/petstore.yaml", SPRING_BOOT, additionalProperties);

        JavaFileAssert.assertThat(files.get("PetApi.java"))
                .assertMethod("deletePet", "Long", "String");
    }

    @Test
    public void allOfMemberAdditionalPropertiesAreRenderedAsMapOnSpringClass() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/allof-member-additional-properties.yaml", SPRING_BOOT, Map.of(USE_RECORDS, "false"));

        JavaFileAssert.assertThat(files.get("FlatInlineTrue.java"))
                .isNormalClass()
                .fileContains(
                        "private Map<String, Object> additionalProperties;",
                        "@JsonAnySetter",
                        "public FlatInlineTrue putAdditionalProperty(String key, Object value)");
    }

    @Test
    public void allOfChildDoesNotRedeclareAdditionalPropertiesOfItsParent() throws IOException {
        Map<String, File> files = generateFromContract(
                "src/test/resources/3_0/allof-member-additional-properties.yaml", SPRING_BOOT, Map.of(USE_RECORDS, "false"));

        JavaFileAssert.assertThat(files.get("MapParent.java"))
                .fileContains("private Map<String, String> additionalProperties;");
        // the child inherits the map of its parent whatever value type its own member declares (none, integer, string)
        for (String child : List.of("MapChild", "MapChildInt", "MapChildStr")) {
            JavaFileAssert.assertThat(files.get(child + ".java"))
                    .fileContains("public class " + child + " extends MapParent")
                    .fileDoesNotContain("additionalProperties", "@JsonAnySetter");
        }
    }

    private static final String RECORDS_ALLOF_SPEC = "src/test/resources/3_0/spring/records-allof.yaml";

    @Test
    public void useRecordsMakesTheParentOfAnAllOfFamilyAnInterfaceAndTheChildrenFlatRecords() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_ALLOF_SPEC, Map.of(USE_SEALED, "true"));

        // the parent keeps the type-info block it has as a class, lists the children only, and has no record of its own
        assertSource(files, "Pet.java")
                .contains("public sealed interface Pet permits Cat, Dog, Plain {",
                        "@JsonTypeInfo(use = JsonTypeInfo.Id.NAME, include = JsonTypeInfo.As.PROPERTY, property = \"petType\", visible = true)",
                        "@JsonSubTypes.Type(value = Cat.class, name = \"cat\")",
                        "@JsonSubTypes.Type(value = Dog.class, name = \"dog\")",
                        "@JsonSubTypes.Type(value = Plain.class, name = \"plain\")",
                        "  @NotNull @Size(max = 10) \n  @Schema(name = \"name\", requiredMode = Schema.RequiredMode.REQUIRED)\n  @JsonProperty(\"name\")\n  String name();",
                        "  @Min(value = 1) \n  @Schema(name = \"weight\", requiredMode = Schema.RequiredMode.NOT_REQUIRED)\n  @JsonProperty(\"weight\")\n  Integer weight();",
                        "  JsonNullable<String> nick();",
                        "  List<String> tags();",
                        "  StatusEnum status();")
                .doesNotContain("record Pet", "class Pet", "PetImpl");
        // one accessor for each of the seven properties and nothing else
        assertThat(occurrences(sourceOf(files.get("Pet.java")), "();")).isEqualTo(7);
        // a child lists all properties in the class's order, the parent's first, and implements the parent and its oneOf
        assertSource(files, "Cat.java")
                .contains("public record Cat(", ") implements Pet, PetPick {",
                        "    String petType,", "    String name,", "    Integer weight,", "    List<String> tags,",
                        "    JsonNullable<String> nick,", "    StatusEnum status,", "    @Nullable String secret,", "    Integer lives",
                        "  public Cat {", "      weight = 5;", "      status = StatusEnum.ACTIVE;", "  public String getPetType() {")
                .doesNotContain("extends", "enum StatusEnum", "class Cat");
        assertThat(sourceOf(files.get("Cat.java")).indexOf("String petType,"))
                .isLessThan(sourceOf(files.get("Cat.java")).indexOf("Integer lives"));
        // a child with no property of its own is a record of the parent's properties; one that is not a oneOf member
        // implements only the parent
        assertSource(files, "Plain.java")
                .contains("public record Plain(", ") implements Pet {", "    String petType,", "    @Nullable String secret")
                .doesNotContain("getPetType");
    }

    @Test
    public void useRecordsGivesAFamilyChildTheInlineEnumsOfItsOwnAndInheritsThoseOfTheParent() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_ALLOF_SPEC, Map.of());

        // the enum of the parent is a member of the interface that the record inherits
        assertSource(files, "Pet.java").contains("public enum StatusEnum {", "StatusEnum status();");
        assertSource(files, "Dog.java")
                .contains("    StatusEnum status,", "public enum SizeEnum {", "    @Nullable SizeEnum size")
                .doesNotContain("enum StatusEnum");
        assertThat(occurrences(sourceOf(files.get("Dog.java")), "enum ")).isEqualTo(1);
    }

    @Test
    public void useRecordsWithoutUseSealedLeavesTheFamilyInterfaceOpen() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_ALLOF_SPEC, Map.of());

        assertSource(files, "Pet.java").contains("public interface Pet {").doesNotContain("sealed", "permits");
        assertSource(files, "Cat.java").contains(") implements Pet, PetPick {");
    }

    @Test
    public void useRecordsFamilyBuildersCoverEveryComponentIncludingTheParents() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_ALLOF_SPEC, Map.of(GENERATE_BUILDERS, "true"));

        assertSource(files, "Cat.java")
                .contains("public Cat.Builder petType(String petType) {", "public Cat.Builder name(String name) {",
                        "public Cat.Builder lives(Integer lives) {", "public Cat.Builder nick(JsonNullable<String> nick) {",
                        "return new Cat(this.petType, this.name, this.weight, this.tags, this.nick, this.status, this.secret, this.lives);",
                        "this.secret = value.secret();");
        assertSource(files, "Plain.java")
                .contains("return new Plain(this.petType, this.name, this.weight, this.tags, this.nick, this.status, this.secret);");
        assertSource(files, "Pet.java").doesNotContain("Builder");
    }

    @Test
    public void useRecordsMasksTheParentsPasswordInTheToStringOfAFamilyChild() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_ALLOF_SPEC, Map.of());

        assertSource(files, "Cat.java").contains("+ \", secret=\" + \"*\"").doesNotContain("+ \", secret=\" + secret");
        assertSource(files, "Plain.java").contains("+ \", secret=\" + \"*\"");
    }

    @Test
    public void useRecordsNamesTheChildrenOfAFamilyWithoutMappingByTheirSchemaNames() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_ALLOF_SPEC, Map.of());

        assertSource(files, "Gadget.java")
                .contains("public interface Gadget {", "@JsonSubTypes.Type(value = Phone.class, name = \"Phone\")",
                        "@JsonSubTypes.Type(value = Watch.class, name = \"Watch\")", "String gadgetType();", "String serial();")
                .doesNotContain("Gadget.class");
        assertSource(files, "Phone.java")
                .contains("public record Phone(", "    String gadgetType,", "    @Nullable String serial,", "    @Nullable String number",
                        ") implements Gadget {");
    }

    @Test
    public void useRecordsFamilyMembersKeepTheirUsesAsTypes() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_ALLOF_SPEC, Map.of());

        assertSource(files, "Holder.java").contains("public record Holder(", "Pet pet,", "List<@Valid Pet> pets,", "Cat cat");
        assertSource(files, "PetPick.java").contains("public interface PetPick {", "public String getPetType();");
    }

    @Test
    public void useRecordsMakesAnAllOfWithoutDiscriminatorARecordLikeAnyOtherModel() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_ALLOF_SPEC, Map.of());

                // merged into flat properties by the generator: no extends, no interface, nothing to say about it
                assertSource(files, "FlatChild.java")
                        .contains("public record FlatChild(", "    Long id,", "    @Nullable String name,", "    @Nullable String extra")
                        .doesNotContain("implements", "extends");
                assertSource(files, "FlatBase.java").contains("public record FlatBase(");
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        });

        assertThat(messages).noneMatch(m -> m.contains("model 'FlatChild'") || m.contains("model 'FlatBase'"));
    }

    @Test
    public void useRecordsKeepsAFamilyThatDoesNotQualifyAsClassesAndNamesTheParentAndTheCause() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords(RECORDS_ALLOF_SPEC, Map.of());

                for (String name : List.of("Chain", "ChainMid", "ChainLeaf", "Over", "OverChild", "Marked", "MarkedChild",
                        "SelfRef", "SelfChild", "OpenBase", "OpenChild", "MemberBase", "MemberChild", "BlobBase",
                        "BlobChild", "GetBase", "GetChild", "Filter", "NarrowFilter")) {
                    assertSource(files, name + ".java").contains("public class " + name).doesNotContain("record ", "interface ");
                }
                assertSource(files, "ChainLeaf.java").contains("public class ChainLeaf extends ChainMid");
                assertSource(files, "Over.java").contains("public class Over");
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        });

        String parent = "it is the parent of a family that cannot be records: ";
        Map<String, String> causes = new LinkedHashMap<>();
        causes.put("Chain", "the hierarchy is deeper than one level ('ChainLeaf' extends 'ChainMid')");
        causes.put("Over", "'OverChild' redeclares the property 'name' of the parent");
        causes.put("Marked", "the parent has no discriminator of its own");
        causes.put("SelfRef", "the discriminator mapping names the parent itself ('base')");
        causes.put("OpenBase", "the parent has additionalProperties");
        causes.put("MemberBase", "the parent is a member of the oneOf interface Either");
        causes.put("BlobBase", "model 'BlobChild': property 'data' is a byte[]");
        causes.put("GetBase", "model 'GetBase': property 'getName' has a Java name that starts with 'get'");
        causes.put("Filter", "model 'Filter' is bound from request parameters");
        Map<String, List<String>> membersOf = Map.of("Chain", List.of("ChainMid", "ChainLeaf"), "Over", List.of("OverChild"),
                "Marked", List.of("MarkedChild"), "SelfRef", List.of("SelfChild"), "OpenBase", List.of("OpenChild"),
                "MemberBase", List.of("MemberChild"), "BlobBase", List.of("BlobChild"), "GetBase", List.of("GetChild"),
                "Filter", List.of("NarrowFilter"));
        for (Map.Entry<String, String> cause : causes.entrySet()) {
            String familyParent = cause.getKey();
            assertThat(messages).contains(
                    "useRecords: model '" + familyParent + "' is generated as a class: " + parent + cause.getValue());
            for (String member : membersOf.get(familyParent)) {
                assertThat(messages).contains("useRecords: model '" + member + "' is generated as a class: "
                        + "its family, with the parent '" + familyParent + "', cannot be records: " + cause.getValue());
            }
        }
        // nothing of the qualifying families is reported
        assertThat(messages).noneMatch(m -> m.contains("model 'Pet'") || m.contains("model 'Cat'") || m.contains("model 'Dog'")
                || m.contains("model 'Plain'") || m.contains("model 'Gadget'") || m.contains("model 'Phone'")
                || m.contains("model 'Watch'") || m.contains("model 'Holder'"));
    }

    @Test
    public void useRecordsKeepsAFamilyWhoseParentIsTheJacksonDefaultImplementationAsClasses() throws IOException {
        String spec = "src/test/resources/3_0/spring/records-allof-default-impl.yaml";
        String cause = "the parent is the Jackson default implementation of its own discriminator (defaultImpl would name an interface)";
        // by the vendor extension, by the option, and with a model name prefix on the extension
        List<Map<String, Object>> runs = List.of(Map.of(), Map.of(TYPE_INFO_DEFAULT_IMPLS, Map.of("OptParent", "OptParent")),
                Map.of("modelNamePrefix", "Api"));
        List<String> prefixes = List.of("", "", "Api");
        List<String> parents = List.of("ExtParent", "OptParent", "ExtParent");
        List<String> children = List.of("ExtChild", "OptChild", "ExtChild");
        for (int i = 0; i < runs.size(); i++) {
            String parent = prefixes.get(i) + parents.get(i);
            String child = prefixes.get(i) + children.get(i);
            Map<String, Object> run = runs.get(i);
            List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
                try {
                    Map<String, File> files = generateRecords(spec, run);
                    assertSource(files, parent + ".java").contains("public class " + parent).doesNotContain("record ", "interface ");
                    assertSource(files, child + ".java").contains("public class " + child + " extends " + parent)
                            .doesNotContain("record ", "interface ");
                } catch (IOException e) {
                    throw new RuntimeException(e);
                }
            });
            assertThat(messages).contains("useRecords: model '" + parent + "' is generated as a class: "
                    + "it is the parent of a family that cannot be records: " + cause);
            assertThat(messages).contains("useRecords: model '" + child + "' is generated as a class: "
                    + "its family, with the parent '" + parent + "', cannot be records: " + cause);
        }
    }

    @Test
    public void useRecordsKeepsAFamilyAsAnInterfaceAndRecordsWhenTheDefaultImplementationIsAChild() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords("src/test/resources/3_0/spring/records-allof-default-impl.yaml", Map.of());
                assertSource(files, "KeepParent.java").contains("public interface KeepParent", "defaultImpl = KeepCat.class");
                assertSource(files, "KeepCat.java").contains("record KeepCat(");
                assertSource(files, "KeepDog.java").contains("record KeepDog(");
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        });
        assertThat(messages).noneMatch(m -> m.contains("model 'KeepParent'") || m.contains("model 'KeepCat'")
                || m.contains("model 'KeepDog'"));
    }

    @Test
    public void useRecordsFamilyInterfaceListsOnlyTheChildrenAndHasNoDefaultImplementationSoItsOwnNameIsRejected() throws IOException {
        Map<String, File> files = generateRecords("src/test/resources/3_0/spring/records-allof-own-name.yaml", Map.of());

        // the spec maps robot and drone only; the parent's own name, Gadget, is not a discriminator value Jackson can resolve
        String gadget = sourceOf(files.get("Gadget.java"));
        assertSource(files, "Gadget.java")
                .contains("public interface Gadget {",
                        "@JsonSubTypes.Type(value = Robot.class, name = \"robot\")",
                        "@JsonSubTypes.Type(value = Drone.class, name = \"drone\")")
                // no entry for the parent itself, and no fallback type for a value that matches no entry
                .doesNotContain("Gadget.class", "defaultImpl");
        assertThat(occurrences(gadget, "@JsonSubTypes.Type(")).isEqualTo(2);
        assertThat(occurrences(gadget, "@JsonTypeInfo(")).isEqualTo(1);
    }

    @Test
    public void useRecordsKeepsAFieldExtraAnnotationOffTheParentInterfaceAccessorAndOnTheChildComponents() throws IOException {
        Map<String, File> files = generateRecords("src/test/resources/3_0/spring/records-allof-field-annotation.yaml", Map.of());

        // x-field-extra-annotation is bound to a field: an interface has none, so the accessor is a method and cannot take it
        assertSource(files, "Pet.java")
                .contains("public interface Pet {", "String name();", "Integer weight();", "@example.OnGetter")
                .doesNotContain("@example.FieldOnly", "@example.FieldAndMethod");
        // the record component can carry it, as the class's field does
        for (String child : List.of("Cat", "Dog")) {
            assertSource(files, child + ".java")
                    .contains("public record " + child + "(", "@example.FieldOnly", "@example.FieldAndMethod", "@example.OnGetter");
        }
    }

    @Test
    public void useRecordsKeepsAFamilyAsClassesWhenAChildPropertyHasTheJavaNameOfAParentProperty() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords("src/test/resources/3_0/spring/records-allof-java-name.yaml", Map.of());

                for (String name : List.of("Shade", "DarkShade")) {
                    assertSource(files, name + ".java").contains("public class " + name).doesNotContain("record ", "interface ");
                }
                assertSource(files, "DarkShade.java").contains("public class DarkShade extends Shade");
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        });

        String cause = "'DarkShade' has the property 'myColor' with the Java name 'myColor' of the parent's property 'my_color'";
        assertThat(messages).contains(
                "useRecords: model 'Shade' is generated as a class: it is the parent of a family that cannot be records: " + cause,
                "useRecords: model 'DarkShade' is generated as a class: its family, with the parent 'Shade', cannot be records: " + cause);
    }

    @Test
    public void useRecordsKeepsAFamilyWithAMiddleModelAsClassesAndNamesTheMiddleModel() throws IOException {
        List<String> messages = TestUtils.captureLogMessages(SpringCodegen.class, () -> {
            try {
                Map<String, File> files = generateRecords("src/test/resources/3_0/spring/records-allof-middle.yaml", Map.of());

                for (String name : List.of("Top", "Mid", "Leaf", "AloneTop", "AloneMid", "PlainTop", "PlainMid", "PlainLeaf")) {
                    assertSource(files, name + ".java").contains("public class " + name).doesNotContain("record ", "interface ");
                }
                assertSource(files, "Mid.java").contains("public class Mid extends Top");
                assertSource(files, "Leaf.java").contains("public class Leaf extends Mid");
                assertSource(files, "PlainLeaf.java").contains("public class PlainLeaf extends PlainMid");
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        });

        String parent = "it is the parent of a family that cannot be records: ";
        String cause = "'Mid' has child models of its own";
        assertThat(messages).contains("useRecords: model 'Top' is generated as a class: " + parent + cause);
        assertThat(messages).contains("useRecords: model 'Mid' is generated as a class: its family, with the parent 'Top', cannot be records: " + cause);
        // a middle model with a discriminator of its own and no children
        String own = "'AloneMid' has a discriminator of its own";
        assertThat(messages).contains("useRecords: model 'AloneTop' is generated as a class: " + parent + own);
        assertThat(messages).contains("useRecords: model 'AloneMid' is generated as a class: its family, with the parent 'AloneTop', cannot be records: " + own);
        // Leaf is in no family of Top; the child of a class keeps its parent a class
        assertThat(messages).anyMatch(m -> m.startsWith("useRecords: model 'Leaf' is generated as a class: "));
        // a middle model with children but no discriminator of its own: the codegen's walk reaches the leaf from the top
        String plainCause = "the hierarchy is deeper than one level ('PlainLeaf' extends 'PlainMid')";
        assertThat(messages).anyMatch(m -> m.startsWith("useRecords: model 'PlainTop' is generated as a class: ")
                && m.contains(parent) && m.contains(plainCause));
        assertThat(messages).anyMatch(m -> m.startsWith("useRecords: model 'PlainMid' is generated as a class: ")
                && m.contains("the parent 'PlainTop'") && m.contains(plainCause));
    }

    @Test
    public void useRecordsOffKeepsTheFamilyAsClasses() throws IOException {
        Map<String, File> files = generateFromContract(RECORDS_ALLOF_SPEC, SPRING_BOOT);

        JavaFileAssert.assertThat(files.get("Pet.java")).isNormalClass();
        JavaFileAssert.assertThat(files.get("Cat.java")).isNormalClass().extendsClass("Pet");
        JavaFileAssert.assertThat(files.get("Plain.java")).isNormalClass().extendsClass("Pet");
    }

    @Test
    public void useRecordsFamiliesWithSpringBoot4AndJackson3() throws IOException {
        Map<String, File> files = generateRecords(RECORDS_ALLOF_SPEC,
                Map.of(USE_SPRING_BOOT4, "true", USE_JACKSON_3, "true", USE_SEALED, "true", GENERATE_BUILDERS, "true"));

        assertSource(files, "Pet.java").contains("public sealed interface Pet permits Cat, Dog, Plain {", "String petType();");
        assertSource(files, "Cat.java").contains("public record Cat(", ") implements Pet, PetPick {", "public Cat.Builder lives(Integer lives) {");
    }
}
