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

package org.openapitools.codegen.php;

import io.swagger.parser.OpenAPIParser;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.media.DateTimeSchema;
import io.swagger.v3.oas.models.media.ObjectSchema;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.media.StringSchema;
import io.swagger.v3.parser.core.models.ParseOptions;
import org.openapitools.codegen.*;
import org.openapitools.codegen.languages.PhpClientCodegen;
import org.testng.Assert;
import org.testng.annotations.BeforeMethod;
import org.testng.annotations.Test;

import java.io.File;
import java.nio.file.Files;
import java.util.List;
import java.util.Map;
import java.util.function.Function;
import java.util.stream.Collectors;

import static org.openapitools.codegen.php.PhpTestSupport.extractMethodLines;

public class PhpClientCodegenTest {

    protected PhpClientCodegen codegen;

    @BeforeMethod
    public void before() {
        codegen = new PhpClientCodegen();
    }

    @Test
    public void testInitialConfigValues() throws Exception {
        final PhpClientCodegen codegen = new PhpClientCodegen();
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.TRUE);
        Assert.assertEquals(codegen.isHideGenerationTimestamp(), true);
        Assert.assertEquals(codegen.modelPackage(), "OpenAPI\\Client\\Model");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.MODEL_PACKAGE), "OpenAPI\\Client\\Model");
        Assert.assertEquals(codegen.apiPackage(), "OpenAPI\\Client\\Api");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.API_PACKAGE), "OpenAPI\\Client\\Api");
        Assert.assertEquals(codegen.getInvokerPackage(), "OpenAPI\\Client");
    }

    @Test
    public void testSettersForConfigValues() throws Exception {
        final PhpClientCodegen codegen = new PhpClientCodegen();
        codegen.setHideGenerationTimestamp(false);
        codegen.setModelPackage("My\\Client\\Model");
        codegen.setApiPackage("My\\Client\\Api");
        codegen.setInvokerPackage("My\\Client\\Invoker");
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.FALSE);
        Assert.assertEquals(codegen.isHideGenerationTimestamp(), false);
        Assert.assertEquals(codegen.modelPackage(), "My\\Client\\Model");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.MODEL_PACKAGE), "My\\Client\\Model");
        Assert.assertEquals(codegen.apiPackage(), "My\\Client\\Api");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.API_PACKAGE), "My\\Client\\Api");
        Assert.assertEquals(codegen.getInvokerPackage(), "My\\Client\\Invoker");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.INVOKER_PACKAGE), "My\\Client\\Invoker");
    }

    @Test
    public void testAdditionalPropertiesPutForConfigValues() throws Exception {
        final PhpClientCodegen codegen = new PhpClientCodegen();
        codegen.additionalProperties().put(CodegenConstants.HIDE_GENERATION_TIMESTAMP, false);
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "Xmodel");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "Xapi");
        codegen.additionalProperties().put(CodegenConstants.INVOKER_PACKAGE, "Xinvoker");
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.FALSE);
        Assert.assertEquals(codegen.isHideGenerationTimestamp(), false);
        Assert.assertEquals(codegen.modelPackage(), "Xinvoker\\Xmodel");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.MODEL_PACKAGE), "Xinvoker\\Xmodel");
        Assert.assertEquals(codegen.apiPackage(), "Xinvoker\\Xapi");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.API_PACKAGE), "Xinvoker\\Xapi");
        Assert.assertEquals(codegen.getInvokerPackage(), "Xinvoker");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.INVOKER_PACKAGE), "Xinvoker");
    }

    @Test(description = "convert a model with dollar signs")
    public void modelTest() {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/dollar-in-names-pull14359.yaml");
        final PhpClientCodegen codegen = new PhpClientCodegen();

        codegen.setOpenAPI(openAPI);
        final CodegenModel simpleName = codegen.fromModel("$DollarModel$", openAPI.getComponents().getSchemas().get("$DollarModel$"));
        Assert.assertEquals(simpleName.name, "$DollarModel$");
        Assert.assertEquals(simpleName.classname, "DollarModel");
        Assert.assertEquals(simpleName.classVarName, "dollar_model");
    }

    @Test
    public void testEnumUnknownDefaultCaseDeserializationEnabled() throws Exception {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/bugs/issue_20593.yaml", null, new ParseOptions()).getOpenAPI();

        codegen.setOutputDir(output.getAbsolutePath());
        codegen.additionalProperties().put(CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE, "true");

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        List<String> modelContent = Files
                .readAllLines(files.get("Pet.php").toPath())
                .stream()
                .map(String::trim)
                .collect(Collectors.toList());

        Assert.assertListContains(modelContent, a -> a.equals("$color = self::COLOR_UNKNOWN_DEFAULT_OPEN_API;"), "");
        Assert.assertListNotContains(modelContent, a -> a.equals("\"Invalid value '%s' for 'color', must be one of '%s'\","), "");
        Assert.assertListContains(modelContent, a -> a.equals("fn($value) => in_array($value, $allowedValues, true) ? $value : self::COLORS_UNKNOWN_DEFAULT_OPEN_API,"),
                "Enum array setters must map unknown items to the unknown default case");
        Assert.assertListNotContains(modelContent, a -> a.equals("\"Invalid value for 'colors', must be one of '%s'\","), "");

        List<String> serializerContent = Files
                .readAllLines(files.get("ObjectSerializer.php").toPath())
                .stream()
                .map(String::trim)
                .collect(Collectors.toList());

        Assert.assertListContains(serializerContent, a -> a.equals("if (defined(\"$class::UNKNOWN_DEFAULT_OPEN_API\")) {"), "");
        Assert.assertListContains(serializerContent, a -> a.equals("return constant(\"$class::UNKNOWN_DEFAULT_OPEN_API\");"), "");
    }

    @Test
    public void testEnumUnknownDefaultCaseDeserializationDisabled() throws Exception {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/bugs/issue_20593.yaml", null, new ParseOptions()).getOpenAPI();

        codegen.setOutputDir(output.getAbsolutePath());

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        List<String> modelContent = Files
                .readAllLines(files.get("Pet.php").toPath())
                .stream()
                .map(String::trim)
                .collect(Collectors.toList());

        Assert.assertListNotContains(modelContent, a -> a.equals("$color = self::COLOR_UNKNOWN_DEFAULT_OPEN_API;"), "");
        Assert.assertListContains(modelContent, a -> a.equalsIgnoreCase("\"Invalid value '%s' for 'color', must be one of '%s'\","), "");
        Assert.assertListNotContains(modelContent, a -> a.startsWith("fn($value) => in_array("), "");
        Assert.assertListContains(modelContent, a -> a.equals("\"Invalid value for 'colors', must be one of '%s'\","), "");

        List<String> serializerContent = Files
                .readAllLines(files.get("ObjectSerializer.php").toPath())
                .stream()
                .map(String::trim)
                .collect(Collectors.toList());

        Assert.assertListNotContains(serializerContent, a -> a.equals("return constant(\"$class::UNKNOWN_DEFAULT_OPEN_API\");"), "");
    }
    @Test
    public void testDateTimeLengthValidationIsNotGenerated() throws Exception {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        ObjectSchema model = new ObjectSchema();
        model.addProperties("startsAt", new DateTimeSchema().minLength(20).maxLength(25));
        model.addProperties("title", new StringSchema().minLength(2).maxLength(10));

        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("ProductDeal", model);
        codegen.setOutputDir(output.getAbsolutePath());

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        String modelPhp = String.join("\n", Files.readAllLines(files.get("ProductDeal.php").toPath()));

        Assert.assertFalse(modelPhp.contains("mb_strlen($this->container['starts_at'])"), modelPhp);
        Assert.assertFalse(modelPhp.contains("mb_strlen($starts_at)"), modelPhp);
        Assert.assertTrue(modelPhp.contains("mb_strlen($this->container['title']) > 10"), modelPhp);
        Assert.assertTrue(modelPhp.contains("mb_strlen($title) > 10"), modelPhp);
    }

    @Test
    public void testQueryParametersAreAppendedToQueryStringInPath() throws Exception {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/php/query-string-in-path.yaml", null, new ParseOptions()).getOpenAPI();

        codegen.setOutputDir(output.getAbsolutePath());

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        String apiContent = Files.readString(files.get("DefaultApi.php").toPath());

        // "/index.php?action=listResources" already has a query string, so further parameters must be appended with "&"
        Map<String, String> resourcePathByRequestMethod = Map.of(
                "listResourcesRequest", "/index.php?action=listResources",
                "getResourcesRequest", "/resources");
        for (Map.Entry<String, String> entry : resourcePathByRequestMethod.entrySet()) {
            String requestMethod = entry.getKey();
            String resourcePath = entry.getValue();
            List<String> requestLines = extractMethodLines(apiContent, requestMethod);

            Assert.assertListContains(requestLines,
                    a -> a.equals("$resourcePath = '" + resourcePath + "';"),
                    requestMethod + " must keep the resource path " + resourcePath);
            Assert.assertListContains(requestLines,
                    a -> a.equals("$querySeparator = str_contains($resourcePath, '?') ? '&' : '?';"),
                    requestMethod + " must append query parameters with \"&\" if the path already contains a query string");
            Assert.assertListContains(requestLines,
                    a -> a.equals("$operationHost . $resourcePath . ($query ? $querySeparator . $query : ''),"),
                    requestMethod + " must use the query separator to build the URI");
            Assert.assertListNotContains(requestLines,
                    a -> a.contains("\"?{$query}\""),
                    requestMethod + " must not always append query parameters with \"?\"");
        }
    }

    @Test
    public void testQueryParametersAreAppendedToQueryStringInPathWithPsr18() throws Exception {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/php/query-string-in-path.yaml", null, new ParseOptions()).getOpenAPI();

        codegen.setOutputDir(output.getAbsolutePath());
        codegen.setLibrary("psr-18");

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        String apiContent = Files.readString(files.get("DefaultApi.php").toPath());

        // the request passes the resource path including its query string to createUri()
        List<String> requestLines = extractMethodLines(apiContent, "listResourcesRequest");
        Assert.assertListContains(requestLines,
                a -> a.equals("$resourcePath = '/index.php?action=listResources';"),
                "listResourcesRequest must keep the resource path /index.php?action=listResources");
        Assert.assertListContains(requestLines,
                a -> a.equals("$uri = $this->createUri($operationHost, $resourcePath, $queryParams);"),
                "listResourcesRequest must build its URI with createUri");

        // the query string of "/index.php?action=listResources" must be kept instead of being replaced by the query parameters
        List<String> createUriLines = extractMethodLines(apiContent, "createUri");
        Assert.assertListNotContains(createUriLines,
                a -> a.equals("->withQuery(ObjectSerializer::buildQuery($queryParams));"),
                "createUri must not replace the query string in the path with the query parameters");
        Assert.assertListContains(createUriLines,
                a -> a.equals("$query = $uri->getQuery() . '&' . $query;"),
                "createUri must append query parameters to the query string in the path");
    }

    @Test(description = "Issue #25574")
    public void testNullableRefTypeHelperKeepsModelNamespace() {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_1/php/issue_25574.yaml");
        codegen.setOpenAPI(openAPI);

        Schema thing = openAPI.getComponents().getSchemas().get("Thing");
        CodegenModel cm = codegen.fromModel("Thing", thing);
        Map<String, CodegenProperty> vars = cm.vars.stream()
                .collect(Collectors.toMap(v -> v.baseName, v -> v));

        // a nullable reference (oneOf/anyOf with the OAS 3.1 'null' type) used as a map
        // value or array item keeps the fully qualified name (the composed alias model
        // name), unlike a bare model name without separators. The array items reference
        // another model than the map values: the inline schema resolver reuses an
        // existing schema for structurally equal inline schemas, so the array items would
        // otherwise resolve to the map value alias instead of their own array item alias.
        Assert.assertEquals(vars.get("one_of_map").dataType, "array<string,\\OpenAPI\\Client\\Model\\ThingOneOfMapValue>");
        Assert.assertEquals(vars.get("one_of_list").dataType, "\\OpenAPI\\Client\\Model\\ThingOneOfListInner[]");
        Assert.assertEquals(vars.get("any_of_map").dataType, "array<string,\\OpenAPI\\Client\\Model\\ThingAnyOfMapValue>");
        Assert.assertEquals(vars.get("any_of_list").dataType, "\\OpenAPI\\Client\\Model\\ThingAnyOfListInner[]");
        Assert.assertEquals(vars.get("all_of_map").dataType, "array<string,\\OpenAPI\\Client\\Model\\Inner>");
        Assert.assertEquals(vars.get("all_of_list").dataType, "\\OpenAPI\\Client\\Model\\Other[]");

        // the same reference without nullability is unchanged
        Assert.assertEquals(vars.get("plain_map").dataType, "array<string,\\OpenAPI\\Client\\Model\\Inner>");
        Assert.assertEquals(vars.get("plain_list").dataType, "\\OpenAPI\\Client\\Model\\Inner[]");
        Assert.assertEquals(vars.get("plain_single").dataType, "\\OpenAPI\\Client\\Model\\Inner");
    }

    @Test(description = "Issue #25574")
    public void testNullableRefTypeHelperKeepsModelNamespaceOas30() {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/php/issue_25574.yaml");
        codegen.setOpenAPI(openAPI);

        Schema thing = openAPI.getComponents().getSchemas().get("Thing");
        CodegenModel cm = codegen.fromModel("Thing", thing);
        Map<String, CodegenProperty> vars = cm.vars.stream()
                .collect(Collectors.toMap(v -> v.baseName, v -> v));

        // a nullable reference (OAS 3.0 allOf-wrapped $ref with nullable: true) used as a
        // map value or array item keeps the fully qualified name, unlike a bare model
        // name without separators
        Assert.assertEquals(vars.get("all_of_map").dataType, "array<string,\\OpenAPI\\Client\\Model\\Inner>");
        Assert.assertEquals(vars.get("all_of_list").dataType, "\\OpenAPI\\Client\\Model\\Other[]");

        // the same reference without nullability is unchanged
        Assert.assertEquals(vars.get("plain_map").dataType, "array<string,\\OpenAPI\\Client\\Model\\Inner>");
        Assert.assertEquals(vars.get("plain_list").dataType, "\\OpenAPI\\Client\\Model\\Inner[]");
        Assert.assertEquals(vars.get("plain_single").dataType, "\\OpenAPI\\Client\\Model\\Inner");
    }

    @Test(description = "Issue #25574")
    public void testNullableRefContainersGenerateFqcnInOpenAPITypes() throws Exception {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_1/php/issue_25574.yaml", null, new ParseOptions()).getOpenAPI();

        codegen.setOutputDir(output.getAbsolutePath());

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        List<String> modelContent = Files
                .readAllLines(files.get("Thing.php").toPath())
                .stream()
                .map(String::trim)
                .collect(Collectors.toList());

        // oneOf/anyOf with the OAS 3.1 null type, in a map value and in an array item
        Assert.assertListContains(modelContent, a -> a.equals("'one_of_map' => 'array<string,\\OpenAPI\\Client\\Model\\Inner>',"), "");
        Assert.assertListContains(modelContent, a -> a.equals("'one_of_list' => '\\OpenAPI\\Client\\Model\\Other[]',"), "");
        Assert.assertListContains(modelContent, a -> a.equals("'any_of_map' => 'array<string,\\OpenAPI\\Client\\Model\\Inner>',"), "");
        Assert.assertListContains(modelContent, a -> a.equals("'any_of_list' => '\\OpenAPI\\Client\\Model\\Other[]',"), "");

        // controls
        Assert.assertListContains(modelContent, a -> a.equals("'plain_map' => 'array<string,\\OpenAPI\\Client\\Model\\Inner>',"), "");
        Assert.assertListContains(modelContent, a -> a.equals("'plain_list' => '\\OpenAPI\\Client\\Model\\Inner[]',"), "");
        Assert.assertListContains(modelContent, a -> a.equals("'plain_single' => '\\OpenAPI\\Client\\Model\\Inner'"), "");
    }

    @Test(description = "Issue #25574")
    public void testNullableRefContainersGenerateFqcnInOpenAPITypesOas30() throws Exception {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = new OpenAPIParser()
                .readLocation("src/test/resources/3_0/php/issue_25574.yaml", null, new ParseOptions()).getOpenAPI();

        codegen.setOutputDir(output.getAbsolutePath());

        ClientOptInput input = new ClientOptInput()
                .openAPI(openAPI)
                .config(codegen);

        DefaultGenerator generator = new DefaultGenerator();
        Map<String, File> files = generator.opts(input).generate().stream()
                .collect(Collectors.toMap(File::getName, Function.identity()));

        List<String> modelContent = Files
                .readAllLines(files.get("Thing.php").toPath())
                .stream()
                .map(String::trim)
                .collect(Collectors.toList());

        // OAS 3.0 spelling: allOf-wrapped $ref with nullable: true, in a map value and
        // in an array item
        Assert.assertListContains(modelContent, a -> a.equals("'all_of_map' => 'array<string,\\OpenAPI\\Client\\Model\\Inner>',"), "");
        Assert.assertListContains(modelContent, a -> a.equals("'all_of_list' => '\\OpenAPI\\Client\\Model\\Other[]',"), "");

        // controls
        Assert.assertListContains(modelContent, a -> a.equals("'plain_map' => 'array<string,\\OpenAPI\\Client\\Model\\Inner>',"), "");
        Assert.assertListContains(modelContent, a -> a.equals("'plain_list' => '\\OpenAPI\\Client\\Model\\Inner[]',"), "");
        Assert.assertListContains(modelContent, a -> a.equals("'plain_single' => '\\OpenAPI\\Client\\Model\\Inner'"), "");
    }
}