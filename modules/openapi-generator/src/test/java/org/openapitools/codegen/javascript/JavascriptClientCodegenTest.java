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

package org.openapitools.codegen.javascript;

import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.media.Schema;
import org.openapitools.codegen.*;
import org.openapitools.codegen.languages.JavascriptClientCodegen;
import org.testng.Assert;
import org.testng.annotations.Test;

import java.util.Map;

public class JavascriptClientCodegenTest {

    @Test
    public void testApiImportsRelativeToApiPackage() throws java.io.IOException {
        for (String library : new String[]{JavascriptClientCodegen.LIBRARY_JAVASCRIPT, JavascriptClientCodegen.LIBRARY_APOLLO}) {
            for (Map.Entry<String, String> entry : Map.of("", ".", "api", "..", "nested/api", "../..").entrySet()) {
                JavascriptClientCodegen codegen = new JavascriptClientCodegen();
                codegen.setLibrary(library);
                codegen.setApiPackage(entry.getKey());
                java.nio.file.Path output = java.nio.file.Files.createTempDirectory("javascript-api-package");
                codegen.setOutputDir(output.toString());
                new DefaultGenerator().opts(new ClientOptInput().config(codegen).openAPI(
                        TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore.yaml"))).generate();
                TestUtils.assertFileContains(output.resolve("src").resolve(entry.getKey()).resolve("PetApi.js"),
                        "import ApiClient from \"" + entry.getValue() + "/ApiClient\";",
                        "import Pet from '" + entry.getValue() + "/model/Pet';");
            }
        }
    }

    @Test
    public void testEnumValuesAreValidated() throws java.io.IOException {
        JavascriptClientCodegen codegen = new JavascriptClientCodegen();
        java.nio.file.Path output = java.nio.file.Files.createTempDirectory("javascript-enum");
        codegen.setOutputDir(output.toString());
        codegen.openapiNormalizer().put("SIMPLIFY_BOOLEAN_ENUM", "false");
        new DefaultGenerator().opts(new ClientOptInput().config(codegen).openAPI(
                TestUtils.parseFlattenSpec("src/test/resources/3_0/javascript/oneof-enum.yaml"))).generate();
        TestUtils.assertFileContains(output.resolve("src/model/FileVariant.js"),
                "![\"file\"].includes(data['kind'] instanceof String ? data['kind'].valueOf() : data['kind'])");
        TestUtils.assertFileContains(output.resolve("src/model/OptionalValues.js"),
                "data['nullable'] !== undefined && data['nullable'] !== null",
                "![0, 1].includes(data['number'])",
                "![true].includes(data['trueOnly'])",
                "![false].includes(data['falseOnly'])",
                "![\"a\\\"b\", \"c\\\\d\"].includes(");
    }

    @Test
    public void testJsonContentHeadersAndGeneratorReuse() throws java.io.IOException {
        JavascriptClientCodegen codegen = new JavascriptClientCodegen();
        java.nio.file.Path output = java.nio.file.Files.createTempDirectory("javascript-json-header");
        codegen.setOutputDir(output.toString());
        new DefaultGenerator().opts(new ClientOptInput().config(codegen).openAPI(
                TestUtils.parseFlattenSpec("src/test/resources/3_0/javascript/json-content-headers.yaml"))).generate();
        TestUtils.assertFileContains(output.resolve("src/api/FakeApi.js"),
                "'X-Json': this.apiClient.paramToJsonHeader(xJson)",
                "'X-Vendor-Json': this.apiClient.paramToJsonHeader(opts['xVendorJson'])",
                "'X-Plain': xPlain");
        TestUtils.assertFileContains(output.resolve("src/ApiClient.js"), "paramToJsonHeader(param)",
                "replace(/[\\u007f-\\uffff]/g", "char.charCodeAt(0).toString(16)", ".slice(-4)");

        java.nio.file.Path plainOutput = java.nio.file.Files.createTempDirectory("javascript-no-json-header");
        codegen.setOutputDir(plainOutput.toString());
        new DefaultGenerator().opts(new ClientOptInput().config(codegen).openAPI(
                TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore.yaml"))).generate();
        TestUtils.assertFileNotContains(plainOutput.resolve("src/ApiClient.js"), "paramToJsonHeader(param)");

        JavascriptClientCodegen apollo = new JavascriptClientCodegen();
        apollo.setLibrary(JavascriptClientCodegen.LIBRARY_APOLLO);
        apollo.setOutputDir(java.nio.file.Files.createTempDirectory("apollo-json-header").toString());
        new DefaultGenerator().opts(new ClientOptInput().config(apollo).openAPI(
                TestUtils.parseFlattenSpec("src/test/resources/3_0/javascript/json-content-headers.yaml"))).generate();
        Assert.assertFalse(apollo.additionalProperties().containsKey("x-js-has-json-header"));
    }

    @Test
    public void testSelectedBinaryResponseAndLibraryScope() throws java.io.IOException {
        for (String library : new String[]{JavascriptClientCodegen.LIBRARY_JAVASCRIPT, JavascriptClientCodegen.LIBRARY_APOLLO}) {
            JavascriptClientCodegen codegen = new JavascriptClientCodegen();
            codegen.setLibrary(library);
            java.nio.file.Path output = java.nio.file.Files.createTempDirectory("javascript-binary-selection");
            codegen.setOutputDir(output.toString());
            new DefaultGenerator().opts(new ClientOptInput().config(codegen).openAPI(
                    TestUtils.parseFlattenSpec("src/test/resources/3_0/javascript/binary-responses.yaml"))).generate();
            String api = java.nio.file.Files.readString(output.resolve("src/api/DefaultApi.js"));
            Assert.assertEquals(api.split("let returnType = JsonPayload;", -1).length - 1, 2);
            if (library.equals(JavascriptClientCodegen.LIBRARY_JAVASCRIPT)) {
                Assert.assertEquals(api.split("let returnType = 'Blob';", -1).length - 1, 2);
                Assert.assertFalse(api.contains("let returnType = File;"));
                Assert.assertTrue(api.contains("Returns a Blob in browsers or a Buffer in Node.js."));
                TestUtils.assertFileContains(output.resolve("docs/DefaultApi.md"), "Blob in browsers or a Buffer in Node.js");
            } else {
                Assert.assertEquals(api.split("let returnType = File;", -1).length - 1, 2);
                Assert.assertFalse(api.contains("let returnType = 'Blob';"));
            }
        }
    }

    @Test
    public void testBinaryResponsesUseBlobTransport() throws java.io.IOException {
        JavascriptClientCodegen codegen = new JavascriptClientCodegen();
        java.nio.file.Path output = java.nio.file.Files.createTempDirectory("javascript-binary");
        codegen.setOutputDir(output.toString());
        new DefaultGenerator().opts(new ClientOptInput().config(codegen).openAPI(
                TestUtils.parseFlattenSpec("src/test/resources/3_0/javascript/petstore-with-fake-endpoints-models-for-testing.yaml"))).generate();
        TestUtils.assertFileContains(output.resolve("src/api/FakeApi.js"), "let returnType = 'Blob';");
        TestUtils.assertFileNotContains(output.resolve("src/api/FakeApi.js"), "let returnType = File;");
    }

    @Test
    public void testInitialConfigValues() throws Exception {
        final JavascriptClientCodegen codegen = new JavascriptClientCodegen();
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.TRUE);
        Assert.assertEquals(codegen.isHideGenerationTimestamp(), true);
        Assert.assertEquals(codegen.modelPackage(), "model");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.MODEL_PACKAGE), null);
        Assert.assertEquals(codegen.apiPackage(), "api");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.API_PACKAGE), null);
        Assert.assertEquals(codegen.getInvokerPackage(), null);
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.INVOKER_PACKAGE), null);
    }

    @Test
    public void testSettersForConfigValues() throws Exception {
        final JavascriptClientCodegen codegen = new JavascriptClientCodegen();
        codegen.setHideGenerationTimestamp(false);
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.FALSE);
        Assert.assertEquals(codegen.isHideGenerationTimestamp(), false);
    }

    @Test
    public void testAdditionalPropertiesPutForConfigValues() throws Exception {
        final JavascriptClientCodegen codegen = new JavascriptClientCodegen();
        codegen.additionalProperties().put(CodegenConstants.HIDE_GENERATION_TIMESTAMP, false);
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.FALSE);
        Assert.assertEquals(codegen.isHideGenerationTimestamp(), false);
    }

    @Test(description = "test defaultValueWithParam for model's properties")
    public void bodyParameterTest() {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore.yaml");
        final JavascriptClientCodegen codegen = new JavascriptClientCodegen();
        final Schema pet = openAPI.getComponents().getSchemas().get("Pet");
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("Pet", pet);

        Assert.assertEquals(cm.name, "Pet");
        Assert.assertEquals(cm.classname, "Pet");
        Assert.assertEquals(cm.description, "A pet for sale in the pet store");
        Assert.assertEquals(cm.vars.size(), 6);

        // category (property)
        final CodegenProperty property1 = cm.vars.get(1);
        Assert.assertEquals(property1.baseName, "category");
        Assert.assertEquals(property1.dataType, "Category");
        Assert.assertEquals(property1.name, "category");
        Assert.assertEquals(property1.baseType, "Category");
        Assert.assertEquals(property1.defaultValueWithParam, " = Category.constructFromObject(data['category']);");
        Assert.assertFalse(property1.required);
        Assert.assertFalse(property1.isContainer);

        // name (property)
        final CodegenProperty property2 = cm.vars.get(2);
        Assert.assertEquals(property2.baseName, "name");
        Assert.assertEquals(property2.dataType, "String");
        Assert.assertEquals(property2.name, "name");
        Assert.assertEquals(property2.baseType, "String");
        Assert.assertEquals(property2.defaultValueWithParam, " = ApiClient.convertToType(data['name'], 'String');");
        Assert.assertTrue(property2.required); // test required
        Assert.assertFalse(property2.isContainer);
    }

    @Test(description = "test isDefault in the response")
    public void testResponseIsDefault() throws Exception {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore.yaml");
        final DefaultCodegen codegen = new DefaultCodegen();
        codegen.setOpenAPI(openAPI);

        Operation textOperation = openAPI.getPaths().get("/user").getPost();
        CodegenOperation coText = codegen.fromOperation("/user", "post", textOperation, null);

        for (CodegenResponse cr : coText.responses) {
            Assert.assertTrue(cr.isDefault);
        }

        Assert.assertEquals(coText.responses.size(), 1);

    }

    @Test(description = "test multiple file upload collection is correct")
    public void testMultipleFileUpload() throws Exception {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/form-multipart-binary-array.yaml");
        final JavascriptClientCodegen codegen = new JavascriptClientCodegen();
        codegen.setOpenAPI(openAPI);

        final String requestPath = "/multipart-array";
        Operation textOperation = openAPI.getPaths().get(requestPath).getPost();
        CodegenOperation operation = codegen.fromOperation(requestPath, "post", textOperation, null);
        CodegenParameter codegenParameter = operation.allParams.get(0);

        Assert.assertEquals(codegenParameter.collectionFormat, "passthrough");
    }

    @Test(description = "test isJson, isXml")
    public void testIsJsonIsXmlInConsumes() throws Exception {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore.yaml");
        final DefaultCodegen codegen = new DefaultCodegen();
        codegen.setOpenAPI(openAPI);

        Operation textOperation = openAPI.getPaths().get("/pet").getPost();
        CodegenOperation coText = codegen.fromOperation("/user", "post", textOperation, null);

        for (Map<String, String> consume : coText.consumes) {
            if ("application/json".equals(consume.get("mediaType"))) {
                Assert.assertEquals(consume.get("isJson"), "true");
            }

            if ("application/xml".equals(consume.get("mediaType"))) {
                Assert.assertEquals(consume.get("isXml"), "true");
            }
        }
    }

    @Test(description = "test isJson, isXml")
    public void testIsJsonIsXmlInProduces() throws Exception {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore.yaml");
        final DefaultCodegen codegen = new DefaultCodegen();
        codegen.setOpenAPI(openAPI);

        Operation textOperation = openAPI.getPaths().get("/pet/{petId}").getGet();
        CodegenOperation coText = codegen.fromOperation("/user", "get", textOperation, null);

        for (Map<String, String> consume : coText.produces) {
            if ("application/json".equals(consume.get("mediaType"))) {
                Assert.assertEquals(consume.get("isJson"), "true");
            }

            if ("application/xml".equals(consume.get("mediaType"))) {
                Assert.assertEquals(consume.get("isXml"), "true");
            }
        }
    }

    @Test(description = "test additional properties for code generation")
    public void testAdditionalProperties() throws Exception {
        final JavascriptClientCodegen codegen = new JavascriptClientCodegen();
        codegen.additionalProperties().put("customProperty", "customValue");
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get("customProperty"), "customValue");
    }

}
