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

package org.openapitools.codegen;

import io.swagger.v3.oas.models.OpenAPI;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashSet;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static org.testng.Assert.*;

public class ResponseHeaderContentTest {
    @DataProvider
    public Object[][] generators() {
        return new Object[][] {{"go", "HeaderResult"}, {"python", "HeaderResult"},
                {"csharp", "HeaderResult"}, {"java", "HeaderResult"},
                {"typescript-fetch", "HeaderResult"}, {"rust", "models::HeaderResult"}};
    }

    @Test(dataProvider = "generators")
    public void testJsonContentHeaderRetainsModelType(String generator, String expectedType) {
        OpenAPI openAPI = TestUtils.parseFlattenSpec(
                "src/test/resources/3_1/response-headers/typed-response-headers.yaml");
        DefaultCodegen codegen = (DefaultCodegen) CodegenConfigLoader.forName(generator);
        codegen.setOpenAPI(openAPI);
        CodegenOperation operation = codegen.fromOperation("/download", "GET",
                openAPI.getPaths().get("/download").getGet(), null);
        CodegenResponse response = operation.responses.stream()
                .filter(r -> "200".equals(r.code)).findFirst().orElseThrow();
        for (String name : new String[]{"X-Json-Result", "X-Vendor-Json-Result"}) {
            CodegenProperty property = response.headers.stream()
                    .filter(h -> name.equals(h.baseName)).findFirst().orElseThrow();
            assertFalse(property.isString, generator + ": " + name + " must retain the content schema");
            assertEquals(property.dataType, expectedType);
        }
        for (String name : new String[]{"X-Json-Result", "X-Vendor-Json-Result"}) {
            CodegenProperty property = operation.responseHeaders.stream()
                    .filter(h -> name.equals(h.baseName)).findFirst().orElseThrow();
            assertFalse(property.isString);
            assertEquals(property.dataType, expectedType);
        }
        assertTrue(response.headers.stream().filter(h -> "X-Count".equals(h.baseName))
                .findFirst().orElseThrow().isLong);
        assertTrue(response.headers.stream().filter(h -> "X-Trace".equals(h.baseName))
                .findFirst().orElseThrow().isString);
        assertTrue(response.headers.stream().filter(h -> "X-Tags".equals(h.baseName))
                .findFirst().orElseThrow().isArray);
        CodegenResponse notFound = operation.responses.stream()
                .filter(r -> "404".equals(r.code)).findFirst().orElseThrow();
        assertTrue(notFound.headers.get(0).isString);

        CodegenOperation headersOnly = codegen.fromOperation("/headers-only", "GET",
                openAPI.getPaths().get("/headers-only").getGet(), null);
        CodegenProperty header = headersOnly.responses.get(0).headers.get(0);
        assertFalse(header.isString);
        assertEquals(header.dataType, expectedType);
    }

    @DataProvider
    public Object[][] scalaGenerators() {
        return new Object[][] {{"scala-akka"}, {"scala-pekko"}};
    }

    @Test(dataProvider = "scalaGenerators")
    public void testScalaHeaderAccessorsUseSupportedMethods(String generator) throws IOException {
        Path output = Files.createTempDirectory("response-header-accessors");
        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(generator)
                .setInputSpec("src/test/resources/3_1/response-headers/typed-response-headers.yaml")
                .setOutputDir(output.toString());
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate();

        Path sources = output.resolve("src/main/scala/org/openapitools/client");
        String api = Files.readString(sources.resolve("api/DefaultApi.scala"));
        String support = Files.readString(sources.resolve("core/requests.scala"));
        Set<String> supported = new HashSet<>();
        Matcher definitions = Pattern.compile("\\bdef\\s+(get\\w+Header)\\(").matcher(support);
        while (definitions.find()) {
            supported.add(definitions.group(1));
        }
        Matcher calls = Pattern.compile("\\br\\.(get\\w+Header)\\(").matcher(api);
        assertTrue(calls.find(), "expected generated response-header accessors");
        do {
            assertTrue(supported.contains(calls.group(1)),
                    generator + " emits an undefined header getter: " + calls.group(1));
        } while (calls.find());
        assertTrue(api.contains("r.getLongHeader(\"X-Count\")"));
    }

}
