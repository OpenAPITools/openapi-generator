/*
 * Copyright 2026 OpenAPI-Generator Contributors (https://openapi-generator.tech)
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
package org.openapitools.codegen.java.helidon;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.Test;

import java.nio.file.Path;

public class JavaHelidonServerCodegenTest {

    private Path generateBoundsService(String version) {
        Path output = TestUtils.newTempFolder();
        CodegenConfigurator config = new CodegenConfigurator()
                .setGeneratorName("java-helidon-server")
                .setLibrary("se")
                .setInputSpec("src/test/resources/3_0/helidon/numeric-bounds.yaml")
                .addAdditionalProperty("helidonVersion", version)
                .addAdditionalProperty("useAbstractClass", true)
                .addAdditionalProperty("fullProject", false)
                .setOutputDir(output.toString());
        new DefaultGenerator().opts(config.toClientOptInput()).generate();
        return output.resolve("src/main/java/org/openapitools/server/api/BoundsService.java");
    }

    @Test
    public void helidon3PassesInclusiveBounds() {
        TestUtils.assertFileContains(generateBoundsService("3.2.7"),
                "if (count != null) {",
                "ValidatorUtils.validateMin(new java.math.BigDecimal(count.toString()), \"0\", true);",
                "ValidatorUtils.validateMax(new java.math.BigDecimal(count.toString()), \"10\", false);",
                "ValidatorUtils.validateMin(new java.math.BigDecimal(offset.toString()), \"2147483648\", false);",
                "ValidatorUtils.validateMax(new java.math.BigDecimal(offset.toString()), \"4294967296\", true);",
                "ValidatorUtils.validateMin(new java.math.BigDecimal(ratio.toString()), \"0.1\", false);",
                "ValidatorUtils.validateMax(new java.math.BigDecimal(ratio.toString()), \"0.9\", true);",
                "ValidatorUtils.validateMin(new java.math.BigDecimal(score.toString()), \"0.1\", true);",
                "ValidatorUtils.validateMax(new java.math.BigDecimal(score.toString()), \"0.9\", false);",
                "ValidatorUtils.validateMin(price, \"1.5\", false);",
                "ValidatorUtils.validateMax(price, \"2.5\", true);");
    }

    @Test
    public void helidon4PassesExclusiveBounds() {
        TestUtils.assertFileContains(generateBoundsService("4.0.11"),
                "validator.validateMin(\"count\", count, 0, false);",
                "validator.validateMax(\"count\", count, 10, true);",
                "validator.validateMin(\"offset\", offset, 2147483648L, true);",
                "validator.validateMax(\"offset\", offset, 4294967296L, false);",
                "validator.validateMin(\"ratio\", ratio, 0.1f, true);",
                "validator.validateMax(\"ratio\", ratio, 0.9f, false);",
                "validator.validateMin(\"score\", score, 0.1d, false);",
                "validator.validateMax(\"score\", score, 0.9d, true);",
                "validator.validateMin(\"price\", price, \"1.5\", true);",
                "validator.validateMax(\"price\", price, \"2.5\", false);");
    }
}
