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

import io.swagger.v3.oas.models.media.ArraySchema;
import io.swagger.v3.oas.models.media.MapSchema;
import io.swagger.v3.oas.models.media.ObjectSchema;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.media.StringSchema;
import io.swagger.v3.oas.models.parameters.Parameter;
import org.openapitools.codegen.CodegenParameter;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.languages.AbstractPhpCodegen;
import org.openapitools.codegen.languages.PhpClientCodegen;
import org.openapitools.codegen.languages.PhpNextgenClientCodegen;
import org.testng.Assert;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.util.HashSet;
import java.util.List;

public class PhpClientExampleTest {
    @Test(description = "sets example value")
    public void exampleValueTest() {
        PhpClientCodegen clientCodegen = new PhpClientCodegen();
        CodegenParameter p = new CodegenParameter();
        p.baseType = "object";

        clientCodegen.setParameterExampleValue(p);
        Assert.assertEquals(p.example, "new \\stdClass");
    }

    @DataProvider
    public Object[][] mixedExamples() {
        return new Object[][] {
            {null, null, false, false, "NULL"},
            {"42", null, false, false, "42"},
            {"42", "7", false, false, "7"},
            {"42", null, true, false, "array(42)"},
            {"42", null, false, true, "array('key' => 42)"},
        };
    }

    @Test(dataProvider = "mixedExamples")
    public void mixedExampleDoesNotWarn(String example, String defaultValue, boolean isArray, boolean isMap,
                                         String expectedExample) {
        PhpClientCodegen clientCodegen = new PhpClientCodegen();
        CodegenParameter p = new CodegenParameter();
        p.baseType = "mixed";
        p.example = example;
        p.defaultValue = defaultValue;
        p.isArray = isArray;
        p.isMap = isMap;

        List<String> messages = TestUtils.captureLogMessages(AbstractPhpCodegen.class,
                () -> clientCodegen.setParameterExampleValue(p));

        Assert.assertEquals(p.example, expectedExample);
        Assert.assertFalse(messages.contains("Type mixed not handled properly in setParameterExampleValue"),
                messages.toString());
    }

    @DataProvider
    public Object[][] modelExamples() {
        Schema<?> pet = new Schema<>().$ref("#/components/schemas/Pet");
        Schema<?> pets = new ArraySchema().items(pet);
        Schema<?> petMap = new MapSchema().additionalProperties(pet);
        return new Object[][] {
            {new PhpClientCodegen(), pet, "new \\OpenAPI\\Client\\Model\\Pet()"},
            {new PhpClientCodegen(), pets, "array(new \\OpenAPI\\Client\\Model\\Pet())"},
            {new PhpClientCodegen(), petMap, "array('key' => new \\OpenAPI\\Client\\Model\\Pet())"},
            {new PhpNextgenClientCodegen(), pet, "new \\OpenAPI\\Client\\Model\\Pet()"},
            {new PhpNextgenClientCodegen(), pets, "array(new \\OpenAPI\\Client\\Model\\Pet())"},
            {new PhpNextgenClientCodegen(), petMap, "array('key' => new \\OpenAPI\\Client\\Model\\Pet())"},
        };
    }

    @Test(dataProvider = "modelExamples")
    public void modelExampleContainsNamespaceOnce(AbstractPhpCodegen codegen, Schema<?> schema, String expectedExample) {
        codegen.setOpenAPI(TestUtils.createOpenAPIWithOneSchema("Pet",
                new ObjectSchema().addProperty("name", new StringSchema())));
        codegen.processOpts();

        CodegenParameter p = codegen.fromParameter(
                new Parameter().name("pet").in("query").schema(schema), new HashSet<>());

        Assert.assertEquals(p.example, expectedExample);
    }
}
