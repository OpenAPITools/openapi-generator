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

package org.openapitools.codegen.r;

import io.swagger.v3.oas.models.OpenAPI;
import org.apache.commons.io.FileUtils;
import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.languages.RClientCodegen;
import org.testng.Assert;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.regex.Pattern;

public class RClientCodegenTest {

    private Path generateModels(String spec) throws IOException {
        Path output = Files.createTempDirectory("r-client");
        RClientCodegen codegen = new RClientCodegen();
        codegen.setOutputDir(output.toString());
        OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/" + spec);
        new DefaultGenerator().opts(new ClientOptInput().config(codegen).openAPI(openAPI)).generate();
        FileUtils.forceDeleteOnExit(output.toFile());
        return output.resolve("R");
    }

    @Test
    public void testEchoArrayDefaults() throws IOException {
        Path models = generateModels("echo_api.yaml");
        // The same default reaches the generator directly and through allOf.
        String outcomes = "`outcomes` = list(\"SUCCESS\", \"FAILURE\")";
        TestUtils.assertFileContains(models.resolve("query.R"), outcomes);
        TestUtils.assertFileContains(models.resolve("data_query.R"), outcomes);
        TestUtils.assertFileContains(models.resolve("default_value.R"),
                "`array_string_enum_ref_default` = list(StringEnumRef$new(\"success\"), StringEnumRef$new(\"failure\"))",
                "`array_string_enum_default` = list(\"success\", \"failure\")",
                "`array_string_default` = list(\"failure\", \"skipped\")",
                "`array_integer_default` = list(1, 3)",
                ", `array_string` = NULL");
    }

    @Test
    public void testArrayDefaultLiterals() throws IOException {
        Path arrays = generateModels("r/array-defaults.yaml").resolve("arrays.R");
        TestUtils.assertFileContains(arrays,
                "`enabled` = list(TRUE, FALSE)",
                "`weights` = list(1.5)",
                "`labels` = list()",
                "`escaped` = list(\"say \\\"hi\\\"\", \"a\\\\b\", \"first\\nsecond\")");
    }

    @Test
    public void testArrayItemValidation() throws IOException {
        Path arrays = generateModels("r/array-defaults.yaml").resolve("arrays.R");
        TestUtils.assertFileContains(arrays,
                "sapply(`counts`, function(x) stopifnot(is.numeric(x)",
                "x == trunc(x)",
                "sapply(`flags`, function(x) stopifnot(is.logical(x)",
                "sapply(`weights`, function(x) stopifnot(is.numeric(x)",
                "sapply(`states`, function(x) stopifnot(R6::is.R6(x)",
                "sapply(input_json$`counts`, function(x) stopifnot(is.numeric(x)",
                "sapply(input_json$`flags`, function(x) stopifnot(is.logical(x)",
                "sapply(input_json$`states`, function(x) stopifnot(is.character(x)");
    }

    @Test
    public void testArrayLengthValidation() throws IOException {
        Path arrays = generateModels("r/array-defaults.yaml").resolve("arrays.R");
        TestUtils.assertFileNotContains(arrays, "length(`labels`) != 0", "length(input_json$`flags`) != 0");
        TestUtils.assertFileContains(arrays,
                "length(`counts`) >= 1", "length(`counts`) <= 2",
                "length(input_json$`counts`) >= 1", "length(input_json$`counts`) <= 2",
                "unique(`counts`)");
    }

    @Test
    public void testInitialConfigValues() throws Exception {
        final RClientCodegen codegen = new RClientCodegen();
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.TRUE);
        Assert.assertEquals(codegen.isHideGenerationTimestamp(), true);
    }

    @Test
    public void testSettersForConfigValues() throws Exception {
        final RClientCodegen codegen = new RClientCodegen();
        codegen.setHideGenerationTimestamp(false);
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.FALSE);
        Assert.assertEquals(codegen.isHideGenerationTimestamp(), false);
    }

    @Test
    public void testAdditionalPropertiesPutForConfigValues() throws Exception {
        final RClientCodegen codegen = new RClientCodegen();
        codegen.additionalProperties().put(CodegenConstants.HIDE_GENERATION_TIMESTAMP, false);
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.FALSE);
        Assert.assertEquals(codegen.isHideGenerationTimestamp(), false);
    }

    @Test
    public void testNullCheckOnEnumValues() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        final DefaultGenerator defaultGenerator = new DefaultGenerator();

        RClientCodegen rClientCodegen = new RClientCodegen();
        rClientCodegen.setOutputDir(output.getAbsolutePath());

        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/bugs/issue_18016.yaml");
        final ClientOptInput clientOptInput = new ClientOptInput();
        clientOptInput.openAPI(openAPI);
        clientOptInput.config(rClientCodegen);
        defaultGenerator.opts(clientOptInput);

        var petsApi = defaultGenerator.generate().stream()
                .filter(file -> "pets_api.R".equals(file.getName())).findFirst();
        if (petsApi.isEmpty()) {
            Assert.fail("`pets_api.R` have not been generated");
        }
        var isIfCondition = Pattern.compile("^\\s*(?!<#)\\s*if.*\\s%in%\\s.*").asPredicate();
        var containsNullCheck = Pattern.compile("![(\\s]*is\\.null").asPredicate();
        var hit = false;
        for (var line : Files.readAllLines(Paths.get(petsApi.get().getAbsolutePath()))) {
            if (isIfCondition.test(line)) {
                hit = true;
                Assert.assertTrue(containsNullCheck.test(line), "Null check is missing in line: " + line);
            }
        }
        Assert.assertTrue(hit, "No if statement for enum found");
    }
}
