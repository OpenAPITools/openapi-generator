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

package org.openapitools.codegen.yaml;

import com.fasterxml.jackson.databind.JsonNode;
import io.swagger.v3.core.util.Yaml;
import io.swagger.v3.core.util.Yaml31;
import io.swagger.v3.oas.models.Components;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.SpecVersion;
import io.swagger.v3.oas.models.media.JsonSchema;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.parameters.Parameter;
import org.apache.commons.io.FileUtils;
import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.OpenAPIYamlGenerator;
import org.testng.Assert;
import org.testng.annotations.Test;

import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;

public class YamlGeneratorTest {

    @Test
    public void preservesOpenApi30NullableProperty() throws Exception {
        Path output = Files.createTempDirectory("openapi30-nullable");
        try {
            CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("openapi-yaml")
                    .setInputSpec("src/test/resources/3_0/nullable-bundle.yaml")
                    .setOutputDir(output.toString());

            new DefaultGenerator().opts(configurator.toClientOptInput()).generate();

            JsonNode bundle = Yaml.mapper().readTree(output.resolve("openapi/openapi.yaml").toFile());
            Assert.assertEquals(bundle.path("openapi").asText(), "3.0.3");
            JsonNode property = bundle.at("/components/schemas/InlineRecord/properties/name");
            Assert.assertEquals(property.path("type").asText(), "string");
            Assert.assertTrue(property.path("nullable").asBoolean());
        } finally {
            FileUtils.deleteDirectory(output.toFile());
        }
    }

    @Test
    public void preservesOpenApi31NullableTypes() throws Exception {
        Path output = Files.createTempDirectory("openapi31-nullable");
        try {
            CodegenConfigurator configurator = new CodegenConfigurator()
                    .setGeneratorName("openapi-yaml")
                    .setInputSpec("src/test/resources/3_1/nullable-bundle.yaml")
                    .setOutputDir(output.toString());

            new DefaultGenerator().opts(configurator.toClientOptInput()).generate();

            JsonNode bundle = Yaml31.mapper().readTree(output.resolve("openapi/openapi.yaml").toFile());
            Assert.assertEquals(bundle.path("openapi").asText(), "3.1.0");
            for (String schema : List.of("InlineRecord", "ExternalRecord")) {
                JsonNode property = bundle.at("/components/schemas/" + schema + "/properties/name");
                Assert.assertEquals(property.path("type"), Yaml31.mapper().readTree("[string, 'null']"));
                Assert.assertFalse(property.has("nullable"));
            }
        } finally {
            FileUtils.deleteDirectory(output.toFile());
        }
    }

    @Test
    public void usesDeclaredOpenApiVersionForProgrammaticInput() throws Exception {
        Schema<?> nullableString = new JsonSchema().types(new LinkedHashSet<>(List.of("string", "null")));
        OpenAPI spec = new OpenAPI().openapi("3.1.0")
                .components(new Components().addSchemas("NullableString", nullableString));
        Assert.assertEquals(spec.getSpecVersion(), SpecVersion.V30);

        Map<String, Object> data = new HashMap<>();
        data.put("openAPI", spec);
        new OpenAPIYamlGenerator().generateYAMLSpecFile(data);

        JsonNode bundle = Yaml31.mapper().readTree((String) data.get("openapi-yaml"));
        Assert.assertEquals(bundle.at("/components/schemas/NullableString/type"),
                Yaml31.mapper().readTree("[string, 'null']"));
    }

    @Test
    public void testGeneratePing() throws Exception {
        Map<String, Object> properties = new HashMap<>();

        File output = Files.createTempDirectory("test").toFile();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("openapi-yaml")
                .setAdditionalProperties(properties)
                .setInputSpec("src/test/resources/3_0/ping.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(clientOptInput).generate();
        Assert.assertEquals(files.size(), 5);
        TestUtils.ensureContainsFile(files, output, "openapi/openapi.yaml");
        TestUtils.ensureContainsFile(files, output, "README.md");
        TestUtils.ensureContainsFile(files, output, ".openapi-generator-ignore");
        TestUtils.ensureContainsFile(files, output, ".openapi-generator/FILES");
        TestUtils.ensureContainsFile(files, output, ".openapi-generator/VERSION");

        output.deleteOnExit();
    }


    @Test
    public void testGeneratePingOtherOutputFile() throws Exception {
        Map<String, Object> properties = new HashMap<>();
        properties.put(OpenAPIYamlGenerator.OUTPUT_NAME, "ping.yaml");

        File output = Files.createTempDirectory("test").toFile();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("openapi-yaml")
                .setAdditionalProperties(properties)
                .setInputSpec("src/test/resources/3_0/ping.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(clientOptInput).generate();

        Assert.assertEquals(files.size(), 5);
        TestUtils.ensureContainsFile(files, output, "ping.yaml");
        TestUtils.ensureContainsFile(files, output, "README.md");
        TestUtils.ensureContainsFile(files, output, ".openapi-generator-ignore");
        TestUtils.ensureContainsFile(files, output, ".openapi-generator/FILES");
        TestUtils.ensureContainsFile(files, output, ".openapi-generator/VERSION");

        output.deleteOnExit();
    }

    @Test
    public void testIssue9086() throws Exception {
        Map<String, Object> properties = new HashMap<>();
        properties.put(OpenAPIYamlGenerator.OUTPUT_NAME, "issue_9086.yaml");

        File output = Files.createTempDirectory("issue_9086").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("openapi-yaml")
                .setAdditionalProperties(properties)
                .setInputSpec("src/test/resources/2_0/issue_9086.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(clientOptInput).generate();
        Assert.assertEquals(files.size(), 5);
        TestUtils.ensureContainsFile(files, output, "issue_9086.yaml");

        TestUtils.ensureContainsFile(files, output, "README.md");
        TestUtils.ensureContainsFile(files, output, ".openapi-generator-ignore");
        TestUtils.ensureContainsFile(files, output, ".openapi-generator/FILES");
        TestUtils.ensureContainsFile(files, output, ".openapi-generator/VERSION");

        OpenAPI actual = TestUtils.parseSpec("src/test/resources/2_0/issue_9086.yaml");
        OpenAPI expected = TestUtils.parseSpec("src/test/resources/2_0/issue_9086_expected.yaml");

        // use #toString because the equals methods is a little stricter than necessary for this test
        Assert.assertEquals(actual.getComponents().getSchemas().get("bar2").getAdditionalProperties(),
                expected.getComponents().getSchemas().get("bar2").getAdditionalProperties());
        Assert.assertEquals(actual.getPaths().get("/foo/bar").getPost().getResponses().get("200").getContent().get("*/*").getSchema().getAdditionalProperties(),
                expected.getComponents().getSchemas().get("_foo_bar_post_200_response").getAdditionalProperties());
    }

    @Test
    public void testIssue18622() throws Exception {
        Map<String, Object> properties = new HashMap<>();
        properties.put(OpenAPIYamlGenerator.OUTPUT_NAME, "issue_18622.yaml");

        File output = Files.createTempDirectory("issue_18622").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("openapi-yaml")
                .setAdditionalProperties(properties)
                .setInputSpec("src/test/resources/2_0/issue_18622.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(clientOptInput).generate();
        Assert.assertEquals(files.size(), 5);
        TestUtils.ensureContainsFile(files, output, "issue_18622.yaml");

        OpenAPI expected = TestUtils.parseSpec("src/test/resources/2_0/issue_18622_expected.yaml");
        OpenAPI actual = TestUtils.parseSpec(Path.of(output.getAbsolutePath(), "issue_18622.yaml").toString());

        Assert.assertEquals(actual.getComponents().getSchemas().get("myresponse").getExample(),
                expected.getComponents().getSchemas().get("myresponse").getExample());
    }

    @Test
    public void testIssue19929() throws Exception {
        Map<String, Object> properties = new HashMap<>();
        properties.put(OpenAPIYamlGenerator.OUTPUT_NAME, "issue_19929.yaml");

        File output = Files.createTempDirectory("issue_19929").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("openapi-yaml")
                .setAdditionalProperties(properties)
                .setInputSpec("src/test/resources/3_0/issue_19929.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        final ClientOptInput clientOptInput = configurator.toClientOptInput();
        DefaultGenerator generator = new DefaultGenerator();
        generator.opts(clientOptInput).generate();

        Path generated = Path.of(output.getAbsolutePath(), "issue_19929.yaml");
        String generatedYaml = new String(Files.readAllBytes(generated), StandardCharsets.UTF_8);

        Assert.assertFalse(generatedYaml.contains("!!binary"),
                "openapi-yaml output must not emit !!binary for format: byte examples. Output was:\n" + generatedYaml);
        Assert.assertTrue(generatedYaml.contains("aGVsbG8K"),
                "openapi-yaml output should preserve the original base64 example. Output was:\n" + generatedYaml);

        OpenAPI roundTripped = TestUtils.parseSpec(generated.toString());
        Parameter coordinates = roundTripped.getPaths().get("/operationsTest/").getGet().getParameters().get(0);
        Schema<?> dataSchema = (Schema<?>) coordinates.getContent().get("application/json").getSchema().getProperties().get("data");
        byte[] exampleBytes = (byte[]) dataSchema.getExample();
        Assert.assertEquals(new String(exampleBytes, StandardCharsets.UTF_8), "aGVsbG8K");
    }

    @Test
    public void testSortOutput() throws Exception {
        File output = Files.createTempDirectory("test-sort-yaml").toFile();
        output.deleteOnExit();

        Map<String, Object> properties = new HashMap<>();
        properties.put(OpenAPIYamlGenerator.OUTPUT_NAME, "sorted.yaml");
        properties.put(OpenAPIYamlGenerator.SORT_OUTPUT, "true");

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("openapi-yaml")
                .setAdditionalProperties(properties)
                .setInputSpec("src/test/resources/3_0/sort-output-test.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"));

        new DefaultGenerator().opts(configurator.toClientOptInput()).generate();

        String yaml = Files.readString(Path.of(output.getAbsolutePath(), "sorted.yaml"));

        // Paths alphabetical: /animals, /mammals, /zebra
        int idxAnimals = yaml.indexOf("/animals:");
        int idxMammals = yaml.indexOf("/mammals:");
        int idxZebra = yaml.indexOf("/zebra:");
        Assert.assertTrue(idxAnimals != -1 && idxMammals != -1 && idxZebra != -1, "Expected schemas must be present in output");
        Assert.assertTrue(idxAnimals < idxMammals, "/animals must come before /mammals");
        Assert.assertTrue(idxMammals < idxZebra, "/mammals must come before /zebra");

        // Schemas alphabetical: AnimalModel, MammalModel, ZebraModel
        int idxAnimal = yaml.indexOf("AnimalModel:");
        int idxMammal = yaml.indexOf("MammalModel:");
        int idxZebraM = yaml.indexOf("ZebraModel:");
        Assert.assertTrue(idxAnimal != -1 && idxMammal != -1 && idxZebraM != -1, "Expected schemas must be present in output");
        Assert.assertTrue(idxAnimal < idxMammal, "AnimalModel must come before MammalModel");
        Assert.assertTrue(idxMammal < idxZebraM, "MammalModel must come before ZebraModel");

        // Parameters alphabetical: aFilter, mPage, zLimit
        int idxAFilter = yaml.indexOf("aFilter:");
        int idxMPage = yaml.indexOf("mPage:");
        int idxZLimit = yaml.indexOf("zLimit:");
        Assert.assertTrue(idxAFilter != -1 && idxMPage != -1 && idxZLimit != -1, "Expected parameters must be present in output");
        Assert.assertTrue(idxAFilter < idxMPage, "aFilter must come before mPage");
        Assert.assertTrue(idxMPage < idxZLimit, "mPage must come before zLimit");

        // HTTP method order — GET before POST in /zebra (spec has POST first)
        int zebraBlock = yaml.indexOf("/zebra:");
        int zebraGet = yaml.indexOf("get:", zebraBlock);
        int zebraPost = yaml.indexOf("post:", zebraBlock);
        Assert.assertTrue(zebraGet != -1 && zebraPost != -1, "Expected HTTP methods must be present within /zebra");
        Assert.assertTrue(zebraGet < zebraPost, "GET must appear before POST within /zebra");

        // HTTP method order — GET before DELETE in /mammals (spec has DELETE first)
        int mammalsBlock = yaml.indexOf("/mammals:");
        int mammalsGet = yaml.indexOf("get:", mammalsBlock);
        int mammalsDelete = yaml.indexOf("delete:", mammalsBlock);
        Assert.assertTrue(mammalsGet != -1 && mammalsDelete != -1, "Expected HTTP methods must be present within /mammals");
        Assert.assertTrue(mammalsGet < mammalsDelete, "GET must appear before DELETE within /mammals");
    }
}
