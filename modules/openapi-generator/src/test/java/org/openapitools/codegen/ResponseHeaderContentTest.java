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
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static org.testng.Assert.*;

public class ResponseHeaderContentTest {
    @Test
    public void testInlineResponseHeaderContent() {
        OpenAPI api = TestUtils.parseSpec("src/test/resources/3_1/response-headers/inline-content.yaml");
        new OpenAPINormalizer(api, Map.of("NORMALIZE_31SPEC", "true")).normalize();
        new InlineModelResolver().flatten(api);

        var headers = api.getPaths().get("/read").getGet().getResponses().get("200").getHeaders();
        var choice = headers.get("X-Choice").getContent().get("application/json").getSchema();
        assertEquals(choice.get$ref(), "#/components/schemas/read_200_response_X_Choice_header");
        assertEquals(api.getComponents().getSchemas().get("read_200_response_X_Choice_header").getOneOf().size(), 2);
        assertEquals(headers.get("X-Shared").get$ref(), "#/components/headers/Shared");
        var shared = api.getComponents().getHeaders().get("Shared").getContent().get("application/vnd.example+json").getSchema();
        assertEquals(shared.get$ref(), "#/components/schemas/Shared_header");
        var model = api.getComponents().getSchemas().get("Shared_header");
        assertTrue(model.getNullable());
        assertEquals(model.getAnyOf().size(), 2);
        var only = headers.get("X-Only").getContent().get("application/json").getSchema();
        assertEquals(only.getTypes(), Set.of("null"));
    }

    @DataProvider
    public Object[][] nullableHeaders() {
        return new Object[][] {{"X-Anything", true, false}, {"X-Free", true, false}, {"X-Repeat", true, true},
                {"X-Only-Ref", true, true}, {"X-Any", true, false}, {"X-One", true, false},
                {"X-Blocked", false, false}, {"X-Blocked-One", false, false}};
    }

    @Test(dataProvider = "nullableHeaders")
    public void testJsonResponseHeaderNullability(String name, boolean nullable, boolean nullOnly) {
        for (boolean normalize : new boolean[] {false, true}) {
            OpenAPI api = TestUtils.parseSpec("src/test/resources/3_1/response-headers/inline-content.yaml");
            if (normalize) {
                new OpenAPINormalizer(api, Map.of("NORMALIZE_31SPEC", "true")).normalize();
            }
            new InlineModelResolver().flatten(api);
            var response = api.getPaths().get("/read").getGet().getResponses().get("200");
            DefaultCodegen codegen = new DefaultCodegen();
            codegen.setOpenAPI(api);
            var header = codegen.fromResponse("200", response).headers.stream()
                    .filter(h -> name.equals(h.baseName)).findFirst().orElseThrow();
            codegen.prepareJsonResponseHeader(response, header);
            assertEquals(header.isNullable, nullable, name + " normalize=" + normalize);
            assertEquals(header.isNull, nullOnly, name + " normalize=" + normalize);
        }
    }

    @Test
    public void testJsonResponseHeaderMediaTypes() {
        OpenAPI api = TestUtils.parseSpec("src/test/resources/3_1/response-headers/inline-content.yaml");
        DefaultCodegen codegen = new DefaultCodegen();
        codegen.setOpenAPI(api);
        CodegenOperation op = codegen.fromOperation("/read", "GET", api.getPaths().get("/read").getGet(), null);
        Set<String> jsonHeaders = new HashSet<>();
        for (CodegenParameter header : op.responses.get(0).getResponseHeaders()) {
            if (header.headerIsJsonMimeType) {
                jsonHeaders.add(header.baseName);
            }
        }
        assertEquals(jsonHeaders, Set.of("X-Choice", "X-Problem", "X-Shared", "X-Only",
                "X-Anything", "X-Free", "X-Repeat", "X-Map", "X-Only-Ref", "X-Any", "X-One",
                "X-Blocked", "X-Blocked-One"));
    }

    @Test
    public void testSchemalessHeaderContent() {
        OpenAPI api = TestUtils.parseSpec("src/test/resources/3_1/response-headers/inline-content.yaml");
        var operation = api.getPaths().get("/read").getGet();
        DefaultCodegen codegen = new DefaultCodegen();
        codegen.setOpenAPI(api);
        var op = codegen.fromOperation("/read", "GET", operation, null);
        var headers = op.responses.get(0).getResponseHeaders();
        var json = headers.stream().filter(h -> "X-Free".equals(h.baseName)).findFirst().orElseThrow();
        assertTrue(json.isAnyType);
        assertEquals(json.contentType, "application/json");
        for (String name : new String[]{"X-Plain", "Content-Type"}) {
            var header = headers.stream().filter(h -> name.equals(h.baseName)).findFirst().orElseThrow();
            assertTrue(header.isString, name);
            assertFalse(header.headerIsJsonMimeType);
        }
        assertEquals(op.headerParams.size(), 2);
        for (CodegenParameter arg : op.headerParams) {
            assertTrue(arg.isAnyType, arg.baseName);
            assertTrue(arg.headerIsJsonMimeType, arg.baseName);
        }
    }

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

    @Test
    public void testHeaderAttributesAreIsolatedAcrossResponses() {
        OpenAPI openAPI = TestUtils.parseFlattenSpec(
                "src/test/resources/3_1/response-headers/typed-response-headers.yaml");
        var requiredResponse = openAPI.getPaths().get("/download").getGet().getResponses().get("200");
        var optionalResponse = openAPI.getPaths().get("/headers-only").getGet().getResponses().get("204");
        requiredResponse.getHeaders().get("X-When").required(true).description("Required content header");
        optionalResponse.getHeaders().get("X-When").required(false).description("Optional ordinary header");
        DefaultCodegen codegen = new DefaultCodegen();
        codegen.setOpenAPI(openAPI);

        CodegenProperty required = codegen.fromResponse("200", requiredResponse).headers.stream()
                .filter(header -> "X-When".equals(header.baseName)).findFirst().orElseThrow();
        CodegenProperty optional = codegen.fromResponse("204", optionalResponse).headers.stream()
                .filter(header -> "X-When".equals(header.baseName)).findFirst().orElseThrow();
        assertTrue(required.required);
        assertFalse(optional.required);
        assertEquals(required.description, "Required content header");
        assertEquals(optional.description, "Optional ordinary header");
        assertNotSame(required, optional);

        codegen.fromResponse("200", requiredResponse);
        assertFalse(optional.required);
        assertEquals(optional.description, "Optional ordinary header");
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
        assertTrue(api.contains("def xWhen(r: ApiReturnWithHeaders) = r.getStringHeader(\"X-When\")"));
        assertTrue(api.contains("def xPlainWhen(r: ApiReturnWithHeaders) = r.getOffsetDateTimeHeader(\"X-Plain-When\")"));
        assertTrue(Pattern.compile("object GetHeaderMetadataHeaders \\{[^}]*"
                + "def xWhen\\(r: ApiReturnWithHeaders\\) = r.getOffsetDateTimeHeader\\(\"X-When\"\\)", Pattern.DOTALL)
                .matcher(api).find());
    }

    @DataProvider
    public Object[][] rustServerGenerators() {
        return new Object[][] {
                {"rust-server", "src/lib.rs", "src/client/mod.rs"},
                {"rust-server-deprecated", "src/lib.rs", "src/client/mod.rs"},
                {"rust-axum", "src/apis/default.rs", null}
        };
    }

    @Test(dataProvider = "rustServerGenerators")
    public void testRustServerContentHeadersRemainRaw(String generator, String apiPath, String clientPath) throws IOException {
        Path output = Files.createTempDirectory("response-header-rust-server");
        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName(generator)
                .setInputSpec("src/test/resources/3_1/response-headers/typed-response-headers.yaml")
                .setOutputDir(output.toString());
        ClientOptInput input = configurator.toClientOptInput();
        new DefaultGenerator().opts(input).generate();
        CodegenResponse metadata = ((DefaultCodegen) input.getConfig()).fromResponse("200",
                input.getOpenAPI().getPaths().get("/download").getGet().getResponses().get("200"));
        CodegenProperty declaredHeader = metadata.headers.stream()
                .filter(header -> "X-Json-Result".equals(header.baseName)).findFirst().orElseThrow();
        assertEquals(declaredHeader.dataType, "models::HeaderResult");
        assertFalse(declaredHeader.isString);

        String client = clientPath == null ? null : Files.readString(output.resolve(clientPath));
        String api = Files.readString(output.resolve(apiPath));
        for (String name : new String[]{"x-json-result", "x-vendor-json-result", "x-id", "x-ratio"}) {
            if (client != null) {
                String marker = "HeaderName::from_static(\"" + name + "\")";
                int start = client.indexOf(marker);
                assertTrue(start >= 0, "expected response header " + name);
                do {
                    String conversion = client.substring(start, client.indexOf("::try_into", start));
                    assertTrue(conversion.contains("IntoHeaderValue<String>"),
                            generator + ": " + name + " must not use a form-style model parser");
                    start = client.indexOf(marker, start + marker.length());
                } while (start >= 0);
            }
            Matcher fields = Pattern.compile(name.replace('-', '_') + "\\s*:\\s*Option<\\s*([^>]+)>")
                    .matcher(api);
            assertTrue(fields.find(), "expected response field " + name);
            do {
                assertEquals(fields.group(1).trim(), "String");
            } while (fields.find());
        }

        Matcher whenFields = Pattern.compile("x_when\\s*:\\s*Option<\\s*([^>]+)>").matcher(api);
        assertTrue(whenFields.find());
        assertEquals(whenFields.group(1).trim(), "String");
        assertTrue(whenFields.find());
        assertTrue(whenFields.group(1).trim().startsWith("chrono::DateTime"));
        assertTrue(Pattern.compile("x_count\\s*:\\s*Option<\\s*i64\\s*>").matcher(api).find());
        if (client != null) {
            int count = client.indexOf("HeaderName::from_static(\"x-count\")");
            assertTrue(count >= 0);
            assertTrue(client.substring(count, client.indexOf("::try_into", count))
                    .contains("IntoHeaderValue<i64>"));
        }
    }

}
