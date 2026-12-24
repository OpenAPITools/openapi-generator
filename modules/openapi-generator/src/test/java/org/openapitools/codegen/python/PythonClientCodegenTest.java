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

package org.openapitools.codegen.python;

import com.google.common.collect.Sets;
import io.swagger.parser.OpenAPIParser;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.media.*;
import io.swagger.v3.oas.models.parameters.QueryParameter;
import io.swagger.v3.parser.core.models.ParseOptions;
import io.swagger.v3.parser.util.SchemaTypeUtil;
import org.openapitools.codegen.*;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.config.GlobalSettings;
import org.openapitools.codegen.languages.PythonClientCodegen;
import org.openapitools.codegen.languages.features.CXFServerFeatures;
import org.testng.Assert;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.*;
import java.util.concurrent.TimeUnit;
import java.util.function.Function;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.openapitools.codegen.TestUtils.assertFileContains;
import static org.openapitools.codegen.TestUtils.assertFileExists;

public class PythonClientCodegenTest {

    @DataProvider(name = "pythonNativeLazyOptions")
    public Object[][] pythonNativeLazyOptions() {
        List<Object[]> options = new ArrayList<>();
        for (String library : List.of("urllib3", "asyncio", "httpx", "httpx2")) {
            for (boolean poetry1 : List.of(false, true)) {
                options.add(new Object[] {library, poetry1});
            }
        }
        return options.toArray(new Object[0][]);
    }

    @Test(dataProvider = "pythonNativeLazyOptions")
    public void testPythonNativeLazyOptions(String library, boolean poetry1) throws Exception {
        PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.setLibrary(library);
        codegen.additionalProperties().put(PythonClientCodegen.LAZY_NATIVE_IMPORT, "true");
        // Exercise both packaging formats, and the sync operation decorators too.
        codegen.additionalProperties().put(PythonClientCodegen.POETRY1_FALLBACK, poetry1);
        if ("httpx".equals(library) || "httpx2".equals(library)) {
            codegen.additionalProperties().put(PythonClientCodegen.SUPPORT_HTTPX_SYNC, true);
        }
        Path output = Paths.get(generateFiles(codegen, "src/test/resources/3_1/python/lazy-imports.yaml"));
        Path api = output.resolve("openapi_client/api/parents_api.py");
        assertFileContains(api, "from pydantic import validate_call", "from openapi_client.api_client import ApiClient");
        assertFileContains(api, "@validate_call\n");
        Path exports = output.resolve("openapi_client/__init__.py");
        assertFileContains(output.resolve(".gitlab-ci.yml"), "pytest-3.15:", "image: python:3.15-alpine");
        assertFileContains(output.resolve(".travis.yml"), "  - \"3.15\"");
        assertFileContains(output.resolve(".github/workflows/python.yml"), "python-version: [\"3.15\"]");
        for (String version : List.of("3.11", "3.12", "3.13", "3.14")) {
            Assert.assertFalse(Files.readString(output.resolve(".gitlab-ci.yml")).contains("pytest-" + version + ":"));
            Assert.assertFalse(Files.readString(output.resolve(".travis.yml")).contains("  - \"" + version + "\""));
        }
        assertFileContains(api, "lazy from openapi_client.models.parent import Parent");
        assertFileContains(exports, "lazy from openapi_client.api.parents_api import ParentsApi",
                "lazy from openapi_client.models.parent import Parent", "from openapi_client.api_client import ApiClient");
        TestUtils.assertFileNotContains(exports, "def __getattr__");
        assertFileContains(output.resolve("openapi_client/api/__init__.py"), "lazy from openapi_client.api.parents_api");
        assertFileContains(output.resolve("openapi_client/models/__init__.py"), "lazy from openapi_client.models.parent");
        assertFileContains(output.resolve("openapi_client/models/parent.py"), "lazy from openapi_client.models.child");
        assertFileContains(output.resolve("openapi_client/models/choice.py"), "lazy from openapi_client.models.child");
        assertFileContains(output.resolve("openapi_client/models/any_choice.py"), "lazy from openapi_client.models.child");
        assertFileContains(output.resolve("openapi_client/models/left.py"), "lazy from openapi_client.models.right");
        assertFileContains(output.resolve("setup.py"), "PYTHON_REQUIRES = \">= 3.15\"", "python_requires=PYTHON_REQUIRES", "pydantic >= 2.14");
        assertFileContains(output.resolve("requirements.txt"), "pydantic >= 2.14");
        assertFileContains(output.resolve("pyproject.toml"), poetry1 ? "python = \"^3.15\"" : "requires-python = \">=3.15\"");
        assertFileContains(output.resolve("pyproject.toml"), poetry1 ? "pydantic = \">= 2.14\"" : "pydantic (>=2.14)");
        assertFileContains(output.resolve("README.md"), "Python 3.15+", "Native lazy imports");

        // Optional runtime checks use an interpreter with installed client dependencies.
        // The Python suite skips native imports below Python 3.15 before loading generated code.
        String python = System.getProperty("pythonExecutable");
        if (python != null) {
            Path log = Files.createTempFile("python-lazy-runtime-", ".log");
            log.toFile().deleteOnExit();
            Process process = new ProcessBuilder(python, "src/test/resources/3_1/python/lazy_imports_runtime.py",
                    output.toString(), library)
                    .redirectErrorStream(true).redirectOutput(log.toFile()).start();
            if (!process.waitFor(30, TimeUnit.SECONDS)) {
                process.destroyForcibly();
                Assert.fail("Python native lazy imports runtime check timed out: " + log);
            }
            Assert.assertEquals(process.exitValue(), 0, Files.readString(log));
        }
    }

    @Test
    public void testLazyImportStrategiesAreMutuallyExclusive() {
        for (Object enabled : List.of(true, "true")) {
            PythonClientCodegen codegen = new PythonClientCodegen();
            codegen.additionalProperties().put(PythonClientCodegen.LAZY_IMPORTS, enabled);
            codegen.additionalProperties().put(PythonClientCodegen.LAZY_NATIVE_IMPORT, enabled);
            IllegalArgumentException exception = Assert.expectThrows(IllegalArgumentException.class, codegen::processOpts);
            Assert.assertTrue(exception.getMessage().contains("cannot be combined"));
        }
    }

    @Test
    public void testNativeLazySourceOnlyWithCustomPackage() throws IOException {
        PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.setLazyNativeImport(true);
        codegen.additionalProperties().put(CodegenConstants.PACKAGE_NAME, "nested.client");
        codegen.additionalProperties().put(CodegenConstants.SOURCE_FOLDER, "src");
        codegen.additionalProperties().put(CodegenConstants.SOURCECODEONLY_GENERATION, true);
        Path output = Paths.get(generateFiles(codegen, "src/test/resources/3_1/python/lazy-imports.yaml"));
        assertFileContains(output.resolve("src/nested/client/api/parents_api.py"),
                "lazy from nested.client.models.parent import Parent", "@validate_call\n");
        assertFileContains(output.resolve("src/nested/client/models/parent.py"), "lazy from nested.client.models.child");
        assertFileContains(output.resolve("nested/client_README.md"), "Python 3.15+", "pydantic >= 2.14",
                "Native lazy imports");
        Assert.assertFalse(Files.exists(output.resolve("pyproject.toml")));
    }

    @DataProvider(name = "pythonPackagingOptions")
    public Object[][] pythonPackagingOptions() {
        List<Object[]> options = new ArrayList<>();
        for (String library : List.of("urllib3", "httpx", "httpx2", "asyncio")) {
            for (Object poetry1 : Arrays.asList(null, false, "false", true, "true")) {
                options.add(new Object[] {library, poetry1});
            }
        }
        return options.toArray(new Object[0][]);
    }

    @Test(dataProvider = "pythonPackagingOptions")
    public void testPythonPackagingModes(String library, Object poetry1) throws IOException {
        PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.setLibrary(library);
        if (poetry1 != null) {
            codegen.additionalProperties().put("poetry1", poetry1);
        }
        String output = generateFiles(codegen, "src/test/resources/3_0/generic.yaml");
        Path pyproject = Paths.get(output, "pyproject.toml");
        String content = Files.readString(pyproject);
        boolean legacy = Boolean.parseBoolean(String.valueOf(poetry1));
        if (legacy) {
            assertFileContains(pyproject, "[tool.poetry.dev-dependencies]", "Deprecated by Poetry");
            Assert.assertFalse(content.contains("[project]"));
            Assert.assertFalse(content.contains("[dependency-groups]"));
        } else {
            assertFileContains(pyproject, "[project]", "[dependency-groups]", "pytest>=9.0.3");
            Assert.assertFalse(content.contains("[tool.poetry"));
        }
        if ("httpx2".equals(library)) {
            assertFileContains(pyproject, legacy
                    ? "httpx2 = \">= 2.13.0, < 3\""
                    : "httpx2 (>=2.13.0,<3)");
        }
    }

    @DataProvider(name = "httpx2Options")
    public Object[][] httpx2Options() {
        return new Object[][] {
                {false, null, "setuptools"}, {true, null, "hatchling"},
                {false, false, "hatchling"}, {true, false, "setuptools"},
                {false, "false", "setuptools"}, {true, "false", "hatchling"}
        };
    }

    @Test(dataProvider = "httpx2Options")
    public void testHttpx2Generation(boolean sync, Object poetry1, String backend) throws IOException {
        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.setLibrary("httpx2");
        codegen.additionalProperties().put(PythonClientCodegen.SUPPORT_HTTPX_SYNC, sync);
        codegen.additionalProperties().put("licenseInfo", "Apache 2.0");
        if (poetry1 != null) {
            codegen.additionalProperties().put("poetry1", poetry1);
        }
        codegen.additionalProperties().put("buildSystem", backend);
        final String output = generateFiles(codegen, "src/test/resources/3_0/generic.yaml");
        final Path rest = Paths.get(output, "openapi_client/rest.py");
        assertFileContains(rest, "import httpx2", "httpx2.AsyncClient", "httpx2.Response",
                "httpx2.Proxy", "httpx2.Limits");
        Assert.assertFalse(Files.readString(rest).contains("import httpx\n"));
        assertFileContains(Paths.get(output, "requirements.txt"), "httpx2 >= 2.13.0, < 3");
        assertFileContains(Paths.get(output, "setup.py"), "httpx2 >= 2.13.0, < 3");
        assertFileContains(Paths.get(output, "pyproject.toml"),
                "name = \"openapi_client\"", "license = { text = \"Apache 2.0\" }",
                "httpx2 (>=2.13.0,<3)", "[project]", "[dependency-groups]");
        final Path pyproject = Paths.get(output, "pyproject.toml");
        Assert.assertFalse(Files.readString(pyproject).contains("[tool.poetry"));
        assertFileContains(pyproject, "requires = [\"" + backend + "\"]");
        Assert.assertFalse(Files.readString(pyproject).contains("[tool.hatch.build.targets.wheel]"));
        Assert.assertFalse(Files.readString(pyproject).contains("[tool.setuptools.packages.find]"));
        assertFileContains(Paths.get(output, "openapi_client/configuration.py"), "retries: Optional[int]");
        assertFileContains(Paths.get(output, "openapi_client/api/default_api.py"), "async def ");
        Assert.assertEquals(Files.exists(Paths.get(output, "openapi_client/sync_helper.py")), sync);
        Assert.assertEquals(Files.readString(Paths.get(output, "openapi_client/api/default_api.py"))
                .contains("_sync_with_http_info("), sync);
        Assert.assertFalse(Files.readString(Paths.get(output, "requirements.txt")).contains("httpx >="));
    }

    @Test
    public void testJsonImportOnlyGeneratedForJsonHeaderContent() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("python")
                .setInputSpec("src/test/resources/3_0/petstore.yaml")
                .setOutputDir(output.getAbsolutePath());

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path api = Paths.get(
                output.getAbsolutePath(),
                "openapi_client",
                "api",
                "pet_api.py");

        TestUtils.assertFileNotContains(api, "import json");
    }

    @Test
    public void testJsonContentHeaderUsesJsonSerialization() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("python")
                .setInputSpec("src/test/resources/3_1/python/json-header-content.yaml")
                .setOutputDir(output.getAbsolutePath());

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path api = Paths.get(
                output.getAbsolutePath(),
                "openapi_client",
                "api",
                "default_api.py");

        TestUtils.assertFileContains(
                api,
                "import json",
                "self.api_client._set_header(_header_params, 'X-Json-Arg', json.dumps(",
                "self.api_client.sanitize_for_serialization(x_json_arg)",
                "self.api_client._set_header(_header_params, 'X-Plain-Arg', x_plain_arg)");

        TestUtils.assertFileNotContains(
                api,
                "_header_params['X-Json-Arg'] = x_json_arg",
                "_header_params['X-Plain-Arg'] = json.dumps(");
    }

    @DataProvider(name = "webhookNativeLazyOptions")
    public Object[][] webhookNativeLazyOptions() {
        return new Object[][] {{false}, {true}};
    }

    @Test(dataProvider = "webhookNativeLazyOptions")
    public void testWebhookParametersAndJsonHeaderContent(boolean lazyNativeImport) throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("python")
                .setInputSpec("src/test/resources/3_1/python/webhooks.yaml")
                .setOutputDir(output.getAbsolutePath());
        if (lazyNativeImport) {
            configurator.addAdditionalProperty(PythonClientCodegen.LAZY_NATIVE_IMPORT, true);
        }

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path api = Paths.get(
                output.getAbsolutePath(),
                "openapi_client",
                "api",
                "hooks_api.py");

        TestUtils.assertFileContains(
                api,
                "filter: StrictStr,",
                "x_json_arg: HeaderArg,",
                "self.api_client._set_header(_header_params, 'X-Json-Arg', json.dumps(");

        List<String> lines = Files.readAllLines(api);
        String modelImport = "from openapi_client.models.header_arg import HeaderArg";
        String lazyModelImport = "lazy " + modelImport;
        Assert.assertTrue(lines.contains("import json"), "webhook API should import json directly");
        Assert.assertTrue(lines.contains(lazyNativeImport ? lazyModelImport : modelImport),
                "webhook model import should match lazyNativeImport=" + lazyNativeImport);
        Assert.assertFalse(lines.contains(lazyNativeImport ? modelImport : lazyModelImport),
                "webhook API should not emit both forms of the model import");

        TestUtils.assertFileNotContains(
                api,
                "filter: ,",
                "x_json_arg: ,");
    }

    @Test
    public void testWebhookIndependentImplicitClientLifecycleOperationNames() throws IOException {
        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.additionalProperties().put(
                PythonClientCodegen.USE_INDEPENDENT_IMPLICIT_CLIENTS, true);
        final String outputPath = generateFiles(codegen, "src/test/resources/3_1/python/webhooks.yaml");
        final Path api = Paths.get(outputPath + "openapi_client/api/hooks_api.py");

        assertFileContains(
                api,
                "def close(self) -> None:",
                "def call_close(");
        List<String> methodNames = Files.readAllLines(api).stream()
                .filter(line -> line.startsWith("    def "))
                .map(line -> line.substring(
                        line.indexOf("def ") + 4, line.indexOf('(')))
                .collect(Collectors.toList());
        Assert.assertEquals(
                methodNames.stream().distinct().count(),
                methodNames.size(),
                "generated webhook API method names must be unique");
    }

    @Test
    public void testInitialConfigValues() throws Exception {
        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.TRUE);
        Assert.assertEquals(
                codegen.additionalProperties().get(
                        PythonClientCodegen.USE_INDEPENDENT_IMPLICIT_CLIENTS),
                Boolean.FALSE);
        Assert.assertEquals(codegen.isHideGenerationTimestamp(), true);
        Assert.assertNull(codegen.additionalProperties().get(CodegenConstants.SOURCE_FOLDER));
        Assert.assertEquals(codegen.additionalProperties().get(PythonClientCodegen.LAZY_NATIVE_IMPORT), Boolean.FALSE);
        Assert.assertEquals(codegen.generatorLanguageVersion(), "3.11+");
    }

    @Test
    public void testOneOfNotEnumValidation() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("python")
                .setInputSpec("src/test/resources/3_1/python/oneof-not-enum.yaml")
                .setOutputDir(output.getAbsolutePath());

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path other = Paths.get(
                output.getAbsolutePath(),
                "openapi_client",
                "models",
                "other.py");

        String otherContent = Files.readString(other);

        Assert.assertTrue(otherContent.contains(
                "if value in set([\"known\", \"reserved\"]):"));
        Assert.assertTrue(otherContent.contains(
                "raise ValueError(\"must not be one of excluded enum values\")"));
        Assert.assertTrue(otherContent.contains("@field_validator('kind')"));

        Assert.assertEquals(
                otherContent.split("def kind_validate_not_enum", -1).length - 1,
                1);
    }

    @Test
    public void testRegexWithEscapedDoubleQuote() throws IOException {
        String output = generateFiles(new PythonClientCodegen(),
                "src/test/resources/3_0/python/regex-escaped-quote.yaml");
        Path model = Paths.get(output, "openapi_client", "models", "pattern_model.py");
        String pattern = "[^\\/:?*<>\\\"|]*";
        assertFileContains(model,
                "re.match(r\"" + pattern + "\", value)",
                "raise ValueError(r\"must validate the regular expression /" + pattern + "/\")");

        String modelContent = Files.readString(model);
        Map<String, String> expectedPatterns = Map.of(
                "unescaped_quote", "^a\\\"b$",
                "already_escaped_quote", "^a\\\"b$",
                "even_backslashes", "^a\\\\\\\"b$",
                "odd_backslashes", "^a\\\\\\\"b$",
                "trailing_backslashes", "a\\\\",
                "trailing_four_backslashes", "a\\\\\\\\");
        expectedPatterns.forEach((field, expectedPattern) -> {
            int start = modelContent.indexOf("def " + field + "_validate_regular_expression");
            Assert.assertTrue(start >= 0, field);
            int next = modelContent.indexOf("\n    @field_validator", start);
            String validator = modelContent.substring(start, next < 0 ? modelContent.length() : next);
            Assert.assertTrue(validator.contains("re.match(r\"" + expectedPattern + "\", value)"), field);
        });
    }

    @DataProvider(name = "regexQuoteEscaping")
    public Object[][] regexQuoteEscaping() {
        return new Object[][] {
                {"^a\"b$", "^a\\\"b$"},
                {"^a\\\"b$", "^a\\\"b$"},
                {"^a\\\\\"b$", "^a\\\\\\\"b$"},
                {"^a\\\\\\\"b$", "^a\\\\\\\"b$"},
                {"a\\\\", "a\\\\"},
                {"a\\\\\\\\", "a\\\\\\\\"}
        };
    }

    @Test(dataProvider = "regexQuoteEscaping")
    public void testRegexQuoteEscaping(String pattern, String expectedRegex) {
        Map<String, Object> vendorExtensions = new HashMap<>();
        new PythonClientCodegen().postProcessPattern(pattern, vendorExtensions);
        Assert.assertEquals(vendorExtensions.get(CodegenConstants.X_REGEX), expectedRegex);
        Assert.assertEquals(vendorExtensions.get(CodegenConstants.X_PATTERN), "/" + expectedRegex + "/");
    }

    @Test
    public void testSettersForConfigValues() throws Exception {
        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.setHideGenerationTimestamp(false);
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.FALSE);
        Assert.assertEquals(codegen.isHideGenerationTimestamp(), false);
    }

    @Test
    public void testAdditionalPropertiesPutForConfigValues() throws Exception {
        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.additionalProperties().put(CodegenConstants.HIDE_GENERATION_TIMESTAMP, false);
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.FALSE);
        Assert.assertEquals(codegen.isHideGenerationTimestamp(), false);
    }

    @Test(description = "test enum null/nullable patterns")
    public void testEnumNull() {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/issue_1997.yaml");

        StringSchema prop = (StringSchema) openAPI.getComponents().getSchemas().get("Type").getProperties().get("prop");
        ArrayList<Object> expected = new ArrayList<>(Arrays.asList("A", "B", "C"));
        assert prop.getNullable();
        assert prop.getEnum().equals(expected);
    }

    @Test(description = "test regex patterns")
    public void testRegularExpressionOpenAPISchemaVersion3() {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/issue_1517.yaml");
        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.setOpenAPI(openAPI);
        final String path = "/ping";
        final Operation p = openAPI.getPaths().get(path).getGet();
        final CodegenOperation op = codegen.fromOperation(path, "get", p, null);
        // pattern_no_forward_slashes '^pattern$'
        Assert.assertEquals(op.allParams.get(0).pattern, "/^pattern$/");
        // pattern_two_slashes '/^pattern$/'
        Assert.assertEquals(op.allParams.get(1).pattern, "/^pattern$/");
        // pattern_dont_escape_backslash '/^pattern\d{3}$/'
        Assert.assertEquals(op.allParams.get(2).pattern, "/^pattern\\d{3}$/");
        // pattern_dont_escape_escaped_forward_slash '/^pattern\/\d{3}$/'
        Assert.assertEquals(op.allParams.get(3).pattern, "/^pattern\\/\\d{3}$/");
        // pattern_escape_unescaped_forward_slash '^pattern/\d{3}$'
        Assert.assertEquals(op.allParams.get(4).pattern, "/^pattern\\/\\d{3}$/");
        // pattern_with_modifiers '/^pattern\d{3}$/i
        Assert.assertEquals(op.allParams.get(5).pattern, "/^pattern\\d{3}$/i");
        // pattern_with_backslash_after_bracket '/^[\pattern\d{3}$/i'
        // added to test fix for issue #6675
        // removed because "/^[\\pattern\\d{3}$/i" is invalid regex because [ is not escaped and there is no closing ]
        // Assert.assertEquals(op.allParams.get(6).pattern, "/^[\\pattern\\d{3}$/i");
        // alternation_with_forward_slash '/ax$|/bx$'
        Assert.assertEquals(op.allParams.get(7).pattern, "/\\/ax$|\\/bx$/");
        Assert.assertEquals(op.allParams.get(7).vendorExtensions.get("x-regex"), "\\/ax$|\\/bx$");
        Assert.assertEquals(op.allParams.get(7).vendorExtensions.get("x-modifiers"), Collections.emptyList());
    }

    @Test(description = "test regex patterns starting with forward slash (e.g. URL paths)")
    public void testRegularExpressionStartingWithSlash() {
        final PythonClientCodegen codegen = new PythonClientCodegen();

        Schema<?> singleSlashSchema = new StringSchema().pattern("/v1");
        CodegenProperty singleSlash = codegen.fromProperty("single_slash", singleSlashSchema, false);
        codegen.postProcessModelProperty(null, singleSlash);
        Assert.assertEquals(singleSlash.pattern, "/\\/v1/");
        Assert.assertEquals(singleSlash.vendorExtensions.get("x-regex"), "\\/v1");
        Assert.assertEquals(singleSlash.vendorExtensions.get("x-modifiers"), Collections.emptyList());

        Schema<?> pathSchema = new StringSchema().pattern("/health_question_definition/[0-9]+");
        CodegenProperty pathProp = codegen.fromProperty("path_pattern", pathSchema, false);
        codegen.postProcessModelProperty(null, pathProp);
        Assert.assertEquals(pathProp.pattern, "/\\/health_question_definition\\/[0-9]+/");
        Assert.assertEquals(pathProp.vendorExtensions.get("x-regex"), "\\/health_question_definition\\/[0-9]+");
        Assert.assertEquals(pathProp.vendorExtensions.get("x-modifiers"), Collections.emptyList());

        Schema<?> multiSlashWithModifierLetters = new StringSchema().pattern("/api/v1/users");
        CodegenProperty multiSlashPath = codegen.fromProperty("multi_slash_path", multiSlashWithModifierLetters, false);
        codegen.postProcessModelProperty(null, multiSlashPath);
        Assert.assertEquals(multiSlashPath.pattern, "/\\/api\\/v1\\/users/");
        Assert.assertEquals(multiSlashPath.vendorExtensions.get("x-regex"), "\\/api\\/v1\\/users");
        Assert.assertEquals(multiSlashPath.vendorExtensions.get("x-modifiers"), Collections.emptyList());

        Schema<?> perlModifierSchema = new StringSchema().pattern("/^image_\\d{1,3}$/i");
        CodegenProperty perlModifierProp = codegen.fromProperty("perl_modifier", perlModifierSchema, false);
        codegen.postProcessModelProperty(null, perlModifierProp);
        Assert.assertEquals(perlModifierProp.pattern, "/^image_\\d{1,3}$/i");
        Assert.assertEquals(perlModifierProp.vendorExtensions.get("x-regex"), "^image_\\d{1,3}$");
        Assert.assertEquals(perlModifierProp.vendorExtensions.get("x-modifiers"), Collections.singletonList("IGNORECASE"));

        Schema<?> perlGlobalSchema = new StringSchema().pattern("/[0-9]{10}/g");
        CodegenProperty perlGlobalProp = codegen.fromProperty("perl_global", perlGlobalSchema, false);
        codegen.postProcessModelProperty(null, perlGlobalProp);
        Assert.assertEquals(perlGlobalProp.pattern, "/[0-9]{10}/g");
        Assert.assertEquals(perlGlobalProp.vendorExtensions.get("x-regex"), "[0-9]{10}");
        Assert.assertEquals(perlGlobalProp.vendorExtensions.get("x-modifiers"), Collections.emptyList());

        Schema<?> escapedBackslashBeforeSlashSchema = new StringSchema().pattern("a\\\\/b");
        CodegenProperty escapedBackslashProp = codegen.fromProperty("escaped_backslash", escapedBackslashBeforeSlashSchema, false);
        codegen.postProcessModelProperty(null, escapedBackslashProp);
        Assert.assertEquals(escapedBackslashProp.pattern, "/a\\\\\\/b/");
        Assert.assertEquals(escapedBackslashProp.vendorExtensions.get("x-regex"), "a\\\\\\/b");
        Assert.assertEquals(escapedBackslashProp.vendorExtensions.get("x-modifiers"), Collections.emptyList());

        Assert.assertEquals(codegen.patternCorrection("/health_question_definition/[0-9]+"), "/health_question_definition/[0-9]+");
        Assert.assertEquals(codegen.patternCorrection("/api/v1/"), "/api/v1/");
        Assert.assertEquals(codegen.patternCorrection("/^image_\\d{1,3}$/i"), "^image_\\d{1,3}$");
    }


    @Test(description = "test generated example values for string properties")
    public void testGeneratedExampleValues() {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/examples.yaml");
        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.setOpenAPI(openAPI);
        final Schema dummyUserSchema = openAPI.getComponents().getSchemas().get("DummyUser");
        final Schema nameSchema = (Schema) dummyUserSchema.getProperties().get("name");
        final Schema numberSchema = (Schema) dummyUserSchema.getProperties().get("number");
        final Schema addressSchema = (Schema) dummyUserSchema.getProperties().get("address");
        final String namePattern = codegen.patternCorrection(nameSchema.getPattern());
        final String numberPattern = codegen.patternCorrection(numberSchema.getPattern());
        final String addressPattern = codegen.patternCorrection(addressSchema.getPattern());
        Assert.assertTrue(codegen.escapeQuotationMark(codegen.toExampleValue(nameSchema)).matches(namePattern));
        Assert.assertTrue(codegen.escapeQuotationMark(codegen.toExampleValue(numberSchema)).matches(numberPattern));
        Assert.assertTrue(codegen.escapeQuotationMark(codegen.toExampleValue(addressSchema)).matches(addressPattern));
    }

    @Test(description = "boolean parameter examples use Python literals (#22240)")
    public void testBooleanParameterExamples() {
        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.setOpenAPI(new OpenAPI());

        Assert.assertEquals(codegen.fromParameter(
                new QueryParameter().name("active").schema(new BooleanSchema()).example(true), new HashSet<>()).example, "True");
        Assert.assertEquals(codegen.fromParameter(
                new QueryParameter().name("deleted").schema(new BooleanSchema()).example(false), new HashSet<>()).example, "False");
        Assert.assertEquals(codegen.fromParameter(
                new QueryParameter().name("raw").schema(new StringSchema()).example("false"), new HashSet<>()).example, "'false'");
    }

    @Test(description = "sibling properties that share a model are not treated as a cycle (#25047)")
    public void testExampleValueForSiblingsSharingAModel() {
        final Schema shared = new ObjectSchema().addProperty("prop", new StringSchema());
        final Schema holder = new ObjectSchema()
                .addProperty("prop1", new Schema<>().$ref("#/components/schemas/Shared"))
                .addProperty("prop2", new Schema<>().$ref("#/components/schemas/Shared"))
                .addProperty("prop3", new Schema<>().$ref("#/components/schemas/Shared"));
        holder.setTitle("Holder");
        final OpenAPI openAPI = new OpenAPI().components(new io.swagger.v3.oas.models.Components()
                .addSchemas("Shared", shared)
                .addSchemas("Holder", holder));
        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.setOpenAPI(openAPI);

        final String example = codegen.toExampleValue(holder);

        Assert.assertFalse(example.matches("(?s).*=\\s*,.*"), "empty example value in:\n" + example);
        for (String prop : Arrays.asList("prop1", "prop2", "prop3")) {
            Assert.assertTrue(example.contains(prop + " = openapi_client.models.shared.Shared("),
                    prop + " missing its example in:\n" + example);
        }
    }

    @Test(description = "inline object examples use the generated module and class names")
    public void testExampleValueForInlineObjects() {
        // The inline model resolver names this schema _holder_child; the generated file is
        // holder_child.py with class HolderChild, so the example must use those names.
        final Schema child = new ObjectSchema().addProperty("prop", new StringSchema());
        child.setTitle("_holder_child");
        final Schema holder = new ObjectSchema()
                .addProperty("child", child)
                // a free-form object has no model at all, it is a plain dict
                .addProperty("aProperty", new ObjectSchema());
        holder.setTitle("Holder");
        final OpenAPI openAPI = new OpenAPI().components(new io.swagger.v3.oas.models.Components()
                .addSchemas("Holder", holder));
        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.setOpenAPI(openAPI);

        final String example = codegen.toExampleValue(holder);

        Assert.assertTrue(example.contains("child = openapi_client.models.holder_child.HolderChild("),
                "inline model path wrong in:\n" + example);
        Assert.assertTrue(example.contains("a_property = { }"),
                "free-form object should be a dict in:\n" + example);
        Assert.assertFalse(example.contains("models.a_property."), "free-form object got a model path in:\n" + example);

        // the same holds for a free-form object that never got a title, e.g. bare array items
        Assert.assertEquals(codegen.toExampleValue(new ObjectSchema()), "{ }");
    }

    @Test(description = "test single quotes escape")
    public void testSingleQuotes() {
        final PythonClientCodegen codegen = new PythonClientCodegen();
        StringSchema schema = new StringSchema();
        schema.setDefault("Text containing 'single' quote");
        String defaultValue = codegen.toDefaultValue(schema);
        Assert.assertEquals("'Text containing \\'single\\' quote'", defaultValue);
    }

    @Test(description = "test backslash default")
    public void testBackslashDefault() {
        final PythonClientCodegen codegen = new PythonClientCodegen();
        StringSchema schema = new StringSchema();
        schema.setDefault("\\");
        String defaultValue = codegen.toDefaultValue(schema);
        Assert.assertEquals("'\\\\'", defaultValue);
    }

    @Test(description = "test string enum default is quoted")
    public void testStringEnumDefaultIsQuoted() {
        final PythonClientCodegen codegen = new PythonClientCodegen();
        StringSchema schema = new StringSchema();
        schema.setEnum(Arrays.asList("uploadTime", "duration", "fileSize"));
        schema.setDefault("uploadTime");
        String defaultValue = codegen.toDefaultValue(schema);
        Assert.assertEquals("'uploadTime'", defaultValue);
    }

    @Test(description = "test string enum default with special chars is quoted")
    public void testStringEnumDefaultFalseIsQuoted() {
        final PythonClientCodegen codegen = new PythonClientCodegen();
        StringSchema schema = new StringSchema();
        schema.setEnum(Arrays.asList("true", "false"));
        schema.setDefault("false");
        String defaultValue = codegen.toDefaultValue(schema);
        Assert.assertEquals("'false'", defaultValue);
    }

    /**
     * Exposes protected helpers for unit tests without setAccessible() (forbiddenapis).
     */
    private static final class TestablePythonClientCodegen extends PythonClientCodegen {
        String unwrapPythonStringLiteralForTest(String value) {
            return unwrapPythonStringLiteral(value);
        }

        String getEnumDefaultValueForTest(String defaultValue, String dataType) {
            return getEnumDefaultValue(defaultValue, dataType);
        }
    }

    @Test(description = "multiline string enum default with apostrophe/backslash is quoted and unwraps for enum matching")
    public void testMultilineStringEnumDefaultUnwrapsEscapes() {
        final TestablePythonClientCodegen codegen = new TestablePythonClientCodegen();
        // Multiline forces triple quotes; apostrophe/backslash are escaped by formatPythonStringLiteral.
        final String multilineDefault = "line1\\it's\nline2";
        StringSchema schema = new StringSchema();
        schema.setEnum(Arrays.asList(multilineDefault, "other"));
        schema.setDefault(multilineDefault);

        String defaultValue = codegen.toDefaultValue(schema);
        Assert.assertEquals("'''line1\\\\it\\'s\nline2'''", defaultValue);

        // Triple-quoted unwrap must reverse the same escapes as the single-quoted path so
        // getEnumDefaultValue() can match against enumVars (see issue review on #23774).
        Assert.assertEquals(multilineDefault, codegen.unwrapPythonStringLiteralForTest(defaultValue));
        Assert.assertEquals(
                codegen.toEnumValue(multilineDefault, "str"),
                codegen.getEnumDefaultValueForTest(defaultValue, "str"));
    }

    @Test(description = "convert a python model with dots")
    public void modelTest() {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/v1beta3.yaml");
        final DefaultCodegen codegen = new PythonClientCodegen();
        codegen.setOpenAPI(openAPI);

        codegen.setOpenAPI(openAPI);
        final CodegenModel simpleName = codegen.fromModel("v1beta3.Binding", openAPI.getComponents().getSchemas().get("v1beta3.Binding"));
        Assert.assertEquals(simpleName.name, "v1beta3.Binding");
        Assert.assertEquals(simpleName.classname, "V1beta3Binding");
        Assert.assertEquals(simpleName.classVarName, "v1beta3_binding");

        codegen.setOpenAPI(openAPI);
        final CodegenModel compoundName = codegen.fromModel("v1beta3.ComponentStatus", openAPI.getComponents().getSchemas().get("v1beta3.ComponentStatus"));
        Assert.assertEquals(compoundName.name, "v1beta3.ComponentStatus");
        Assert.assertEquals(compoundName.classname, "V1beta3ComponentStatus");
        Assert.assertEquals(compoundName.classVarName, "v1beta3_component_status");

        final String path = "/api/v1beta3/namespaces/{namespaces}/bindings";
        final Operation operation = openAPI.getPaths().get(path).getPost();
        final CodegenOperation codegenOperation = codegen.fromOperation(path, "get", operation, null);
        Assert.assertEquals(codegenOperation.returnType, "V1beta3Binding");
        Assert.assertEquals(codegenOperation.returnBaseType, "V1beta3Binding");
    }

    @Test(description = "convert a simple java model")
    public void simpleModelTest() {
        final Schema schema = new Schema()
                .description("a sample model")
                .addProperties("id", new IntegerSchema().format(SchemaTypeUtil.INTEGER64_FORMAT))
                .addProperties("name", new StringSchema())
                .addProperties("createdAt", new DateTimeSchema())
                .addRequiredItem("id")
                .addRequiredItem("name");
        final DefaultCodegen codegen = new PythonClientCodegen();
        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", schema);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("sample", schema);

        Assert.assertEquals(cm.name, "sample");
        Assert.assertEquals(cm.classname, "Sample");
        Assert.assertEquals(cm.description, "a sample model");
        Assert.assertEquals(cm.vars.size(), 3);

        final CodegenProperty property1 = cm.vars.get(0);
        Assert.assertEquals(property1.baseName, "id");
        Assert.assertEquals(property1.dataType, "int");
        Assert.assertEquals(property1.name, "id");
        Assert.assertNull(property1.defaultValue);
        Assert.assertEquals(property1.baseType, "int");
        Assert.assertTrue(property1.required);
        Assert.assertTrue(property1.isPrimitiveType);

        final CodegenProperty property2 = cm.vars.get(1);
        Assert.assertEquals(property2.baseName, "name");
        Assert.assertEquals(property2.dataType, "str");
        Assert.assertEquals(property2.name, "name");
        Assert.assertNull(property2.defaultValue);
        Assert.assertEquals(property2.baseType, "str");
        Assert.assertTrue(property2.required);
        Assert.assertTrue(property2.isPrimitiveType);

        final CodegenProperty property3 = cm.vars.get(2);
        Assert.assertEquals(property3.baseName, "createdAt");
        Assert.assertEquals(property3.dataType, "datetime");
        Assert.assertEquals(property3.name, "created_at");
        Assert.assertNull(property3.defaultValue);
        Assert.assertEquals(property3.baseType, "datetime");
        Assert.assertFalse(property3.required);
    }

    @Test(description = "convert a model with list property")
    public void listPropertyTest() {
        final Schema model = new Schema()
                .description("a sample model")
                .addProperties("id", new IntegerSchema().format(SchemaTypeUtil.INTEGER64_FORMAT))
                .addProperties("urls", new ArraySchema()
                        .items(new StringSchema()))
                .addRequiredItem("id");
        final DefaultCodegen codegen = new PythonClientCodegen();
        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", model);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("sample", model);

        Assert.assertEquals(cm.name, "sample");
        Assert.assertEquals(cm.classname, "Sample");
        Assert.assertEquals(cm.description, "a sample model");
        Assert.assertEquals(cm.vars.size(), 2);

        final CodegenProperty property1 = cm.vars.get(0);
        Assert.assertEquals(property1.baseName, "id");
        Assert.assertEquals(property1.dataType, "int");
        Assert.assertEquals(property1.name, "id");
        Assert.assertNull(property1.defaultValue);
        Assert.assertEquals(property1.baseType, "int");
        Assert.assertTrue(property1.required);
        Assert.assertTrue(property1.isPrimitiveType);

        final CodegenProperty property2 = cm.vars.get(1);
        Assert.assertEquals(property2.baseName, "urls");
        Assert.assertEquals(property2.dataType, "List[str]");
        Assert.assertEquals(property2.name, "urls");
        Assert.assertNull(property2.defaultValue);
        Assert.assertEquals(property2.baseType, "List");
        Assert.assertEquals(property2.containerType, "array");
        Assert.assertFalse(property2.required);
        Assert.assertTrue(property2.isPrimitiveType);
        Assert.assertTrue(property2.isContainer);
    }

    @Test(description = "convert a model with a map property")
    public void mapPropertyTest() {
        final Schema model = new Schema()
                .description("a sample model")
                .addProperties("translations", new MapSchema()
                        .additionalProperties(new StringSchema()))
                .addRequiredItem("id");
        final DefaultCodegen codegen = new PythonClientCodegen();
        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", model);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("sample", model);

        Assert.assertEquals(cm.name, "sample");
        Assert.assertEquals(cm.classname, "Sample");
        Assert.assertEquals(cm.description, "a sample model");
        Assert.assertEquals(cm.vars.size(), 1);

        final CodegenProperty property1 = cm.vars.get(0);
        Assert.assertEquals(property1.baseName, "translations");
        Assert.assertEquals(property1.dataType, "Dict[str, str]");
        Assert.assertEquals(property1.name, "translations");
        Assert.assertEquals(property1.baseType, "Dict");
        Assert.assertEquals(property1.containerType, "map");
        Assert.assertFalse(property1.required);
        Assert.assertTrue(property1.isContainer);
        Assert.assertTrue(property1.isPrimitiveType);
    }

    @Test(description = "convert a model with complex property")
    public void complexPropertyTest() {
        final Schema model = new Schema()
                .description("a sample model")
                .addProperties("children", new Schema().$ref("#/definitions/Children"));
        final DefaultCodegen codegen = new PythonClientCodegen();
        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", model);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("sample", model);

        Assert.assertEquals(cm.name, "sample");
        Assert.assertEquals(cm.classname, "Sample");
        Assert.assertEquals(cm.description, "a sample model");
        Assert.assertEquals(cm.vars.size(), 1);

        final CodegenProperty property1 = cm.vars.get(0);
        Assert.assertEquals(property1.baseName, "children");
        Assert.assertEquals(property1.dataType, "Children");
        Assert.assertEquals(property1.name, "children");
        Assert.assertEquals(property1.baseType, "Children");
        Assert.assertFalse(property1.required);
        Assert.assertFalse(property1.isContainer);
    }

    @Test(description = "convert a model with complex list property")
    public void complexListPropertyTest() {
        final Schema model = new Schema()
                .description("a sample model")
                .addProperties("children", new ArraySchema()
                        .items(new Schema().$ref("#/definitions/Children")));
        final DefaultCodegen codegen = new PythonClientCodegen();
        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", model);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("sample", model);

        Assert.assertEquals(cm.name, "sample");
        Assert.assertEquals(cm.classname, "Sample");
        Assert.assertEquals(cm.description, "a sample model");
        Assert.assertEquals(cm.vars.size(), 1);

        final CodegenProperty property1 = cm.vars.get(0);
        Assert.assertEquals(property1.baseName, "children");
        Assert.assertEquals(property1.complexType, "Children");
        Assert.assertEquals(property1.dataType, "List[Children]");
        Assert.assertEquals(property1.name, "children");
        Assert.assertEquals(property1.baseType, "List");
        Assert.assertEquals(property1.containerType, "array");
        Assert.assertFalse(property1.required);
        Assert.assertTrue(property1.isContainer);
    }

    @Test(description = "convert a model with complex map property")
    public void complexMapPropertyTest() {
        final Schema model = new Schema()
                .description("a sample model")
                .addProperties("children", new MapSchema()
                        .additionalProperties(new Schema().$ref("#/definitions/Children")));
        final DefaultCodegen codegen = new PythonClientCodegen();
        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", model);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("sample", model);

        Assert.assertEquals(cm.name, "sample");
        Assert.assertEquals(cm.classname, "Sample");
        Assert.assertEquals(cm.description, "a sample model");
        Assert.assertEquals(cm.vars.size(), 1);
        Assert.assertEquals(Sets.intersection(cm.imports, Sets.newHashSet("Children")).size(), 1);

        final CodegenProperty property1 = cm.vars.get(0);
        Assert.assertEquals(property1.baseName, "children");
        Assert.assertEquals(property1.complexType, "Children");
        Assert.assertEquals(property1.dataType, "Dict[str, Children]");
        Assert.assertEquals(property1.name, "children");
        Assert.assertEquals(property1.baseType, "Dict");
        Assert.assertEquals(property1.containerType, "map");
        Assert.assertFalse(property1.required);
        Assert.assertTrue(property1.isContainer);
    }


    // should not start with 'null'. need help from the community to investigate further
    @Test(description = "convert an array model")
    public void arrayModelTest() {
        final Schema model = new ArraySchema()
                //.description()
                .items(new Schema().$ref("#/definitions/Children"))
                .description("an array model");
        final DefaultCodegen codegen = new PythonClientCodegen();
        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", model);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("sample", model);

        Assert.assertEquals(cm.name, "sample");
        Assert.assertEquals(cm.classname, "Sample");
        Assert.assertEquals(cm.description, "an array model");
        Assert.assertEquals(cm.vars.size(), 0);
        Assert.assertEquals(cm.parent, "null<Children>");
        Assert.assertEquals(cm.imports.size(), 1);
        Assert.assertEquals(Sets.intersection(cm.imports, Sets.newHashSet("Children")).size(), 1);
    }

    // should not start with 'null'. need help from the community to investigate further
    @Test(description = "convert a map model")
    public void mapModelTest() {
        final Schema model = new Schema()
                .description("a map model")
                .additionalProperties(new Schema().$ref("#/definitions/Children"));
        final DefaultCodegen codegen = new PythonClientCodegen();
        OpenAPI openAPI = TestUtils.createOpenAPIWithOneSchema("sample", model);
        codegen.setOpenAPI(openAPI);
        final CodegenModel cm = codegen.fromModel("sample", model);

        Assert.assertEquals(cm.name, "sample");
        Assert.assertEquals(cm.classname, "Sample");
        Assert.assertEquals(cm.description, "a map model");
        Assert.assertEquals(cm.vars.size(), 0);
        Assert.assertEquals(cm.parent, null);
        Assert.assertEquals(cm.imports.size(), 0);
    }

    @Test(description = "check API example has input param(configuration) when it creates api_client")
    public void apiExampleDocTest() throws Exception {
        final DefaultCodegen codegen = new PythonClientCodegen();
        final String outputPath = generateFiles(codegen, "src/test/resources/3_0/generic.yaml");
        final Path p = Paths.get(outputPath + "docs/DefaultApi.md");

        assertFileExists(p);
        assertFileContains(p, "openapi_client.ApiClient(configuration) as api_client");
    }

    // Helper function, intended to reduce boilerplate
    static private String generateFiles(DefaultCodegen codegen, String filePath) throws IOException {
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
        final List<File> files = generator.opts(input).generate();

        Assert.assertTrue(files.size() > 0);
        return outputPath + "/";
    }

    private static void addModelAttributeNameMappings(DefaultCodegen codegen) {
        codegen.nameMapping().put("continue", "_continue");
        codegen.nameMapping().put("schema", "schema");
        codegen.nameMapping().put("ordinary", "renamed");
        codegen.nameMapping().put("underscore", "_value");
        codegen.nameMapping().put("importCollision", "AliasChoices");
        codegen.nameMapping().put("dateTimeCollision", "datetime");
        codegen.nameMapping().put("kind", "_kind");
        codegen.nameMapping().put("model_dump", "var_model_dump");
        codegen.nameMapping().put("to_dict", "var_to_dict");
    }

    private static Throwable rootCause(Throwable throwable) {
        while (throwable.getCause() != null) {
            throwable = throwable.getCause();
        }
        return throwable;
    }

    private static Throwable expectModelNameMappingFailure(DefaultCodegen codegen) {
        RuntimeException exception = Assert.expectThrows(
                RuntimeException.class,
                () -> generateFiles(codegen,
                        "src/test/resources/3_0/python/model-attribute-alias.yaml"));
        return rootCause(exception);
    }

    @Test(description = "test containerType in parameters")
    public void testContainerType() {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore.yaml");
        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.setOpenAPI(openAPI);
        // path parameter
        String path = "/store/order/{orderId}";
        Operation p = openAPI.getPaths().get(path).getGet();
        CodegenOperation op = codegen.fromOperation(path, "get", p, null);
        Assert.assertEquals(op.allParams.get(0).containerType, null);
        Assert.assertEquals(op.allParams.get(0).baseName, "orderId");

        // query parameter
        path = "/user/login";
        p = openAPI.getPaths().get(path).getGet();
        op = codegen.fromOperation(path, "get", p, null);
        Assert.assertEquals(op.allParams.get(0).containerType, null);
        Assert.assertEquals(op.allParams.get(0).baseName, "username");
        Assert.assertEquals(op.allParams.get(1).containerType, null);
        Assert.assertEquals(op.allParams.get(1).baseName, "password");

        // body parameter
        path = "/user/createWithList";
        p = openAPI.getPaths().get(path).getPost();
        op = codegen.fromOperation(path, "post", p, null);
        Assert.assertEquals(op.allParams.get(0).baseName, "User");
        Assert.assertEquals(op.allParams.get(0).containerType, "array");
        Assert.assertEquals(op.allParams.get(0).containerTypeMapped, "List");

        path = "/pet";
        p = openAPI.getPaths().get(path).getPost();
        op = codegen.fromOperation(path, "post", p, null);
        Assert.assertEquals(op.allParams.get(0).baseName, "Pet");
        Assert.assertEquals(op.allParams.get(0).containerType, null);
        Assert.assertEquals(op.allParams.get(0).containerTypeMapped, null);

    }

    @Test(description = "test containerType (dict) in parameters")
    public void testContainerTypeForDict() {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/dict_query_parameter.yaml");
        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.setOpenAPI(openAPI);
        // query parameter
        String path = "/query_parameter_dict";
        Operation p = openAPI.getPaths().get(path).getGet();
        CodegenOperation op = codegen.fromOperation(path, "get", p, null);
        Assert.assertEquals(op.allParams.get(0).containerType, "map");
        Assert.assertEquals(op.allParams.get(0).containerTypeMapped, "Dict");
        Assert.assertEquals(op.allParams.get(0).baseName, "dict_string_integer");
    }

    @Test(description = "convert a model with dollar signs")
    public void modelTestDollarSign() {
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/dollar-in-names-pull14359.yaml");
        final DefaultCodegen codegen = new PythonClientCodegen();

        codegen.setOpenAPI(openAPI);
        final CodegenModel simpleName = codegen.fromModel("$DollarModel$", openAPI.getComponents().getSchemas().get("$DollarModel$"));
        Assert.assertEquals(simpleName.name, "$DollarModel$");
        Assert.assertEquals(simpleName.classname, "DollarModel");
        Assert.assertEquals(simpleName.classVarName, "dollar_model");

        List<CodegenProperty> vars = simpleName.getVars();
        Assert.assertEquals(vars.size(), 1);
        CodegenProperty property = vars.get(0);
        Assert.assertEquals(property.name, "dollar_value");
    }

    @Test
    public void testHandleConstantParams() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/java/autoset_constant.yaml");
        final DefaultGenerator defaultGenerator = new DefaultGenerator();
        final ClientOptInput clientOptInput = new ClientOptInput();
        clientOptInput.openAPI(openAPI);
        PythonClientCodegen pythonClientCodegen = new PythonClientCodegen();
        pythonClientCodegen.setOutputDir(output.getAbsolutePath());
        pythonClientCodegen.additionalProperties().put(CodegenConstants.AUTOSET_CONSTANTS, "true");
        pythonClientCodegen.setAutosetConstants(true);
        clientOptInput.config(pythonClientCodegen);
        defaultGenerator.opts(clientOptInput);

        Map<String, File> files = defaultGenerator.generate().stream()
                .collect(Collectors.toMap(File::getPath, Function.identity()));

        File apiFile = files
                .get(Paths.get(output.getAbsolutePath(), "openapi_client", "api", "hello_example_api.py").toString());
        assertNotNull(apiFile);
        assertFileContains(apiFile.toPath(), "self.api_client._set_header(_header_params, 'X-CUSTOM_CONSTANT_HEADER', 'CONSTANT_VALUE')");
        assertFileContains(apiFile.toPath(), "_query_params.append(('CONSTANT_QUERY_STRING_KEY', 'CONSTANT_QUERY_STRING_VALUE'))");
    }

    @Test(description = "Enum value with quotes (#17582)")
    public void testEnumPropertyWithQuotes() {
        final PythonClientCodegen codegen = new PythonClientCodegen();

        Assert.assertEquals(codegen.toEnumValue("enum-value", "string"), "'enum-value'");
        Assert.assertEquals(codegen.toEnumValue("won't fix", "string"), "'won\\'t fix'");
        Assert.assertEquals(codegen.toEnumValue("\"", "string"), "'\\\"'");
        Assert.assertEquals(codegen.toEnumValue("1.0", "float"), "1.0");
        Assert.assertEquals(codegen.toEnumValue("1", "int"), "1");
    }

    @Test
    public void testHandleNoApis() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/no_apis.yaml");
        final DefaultGenerator defaultGenerator = new DefaultGenerator();
        final ClientOptInput clientOptInput = new ClientOptInput();
        clientOptInput.openAPI(openAPI);
        PythonClientCodegen pythonClientCodegen = new PythonClientCodegen();
        pythonClientCodegen.setOutputDir(output.getAbsolutePath());
        clientOptInput.config(pythonClientCodegen);
        defaultGenerator.opts(clientOptInput);

        Map<String, File> files = defaultGenerator.generate().stream().collect(Collectors.toMap(File::getPath, Function.identity()));

        File apiFile = files.get(Paths.get(output.getAbsolutePath(), "openapi_client", "api", "hello_example_api.py").toString());
        assertNull(apiFile);

        File setupFile = files.get(Paths.get(output.getAbsolutePath(), "setup.py").toString());
        assertNotNull(setupFile);
        assertFileContains(setupFile.toPath(), "setup(");
    }

    @Test(description = "outputs __init__.py with imports for exports")
    public void testInitFileImportsExports() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore.yaml");
        final DefaultGenerator defaultGenerator = new DefaultGenerator();
        final ClientOptInput clientOptInput = new ClientOptInput();
        clientOptInput.openAPI(openAPI);
        PythonClientCodegen pythonClientCodegen = new PythonClientCodegen();
        pythonClientCodegen.setOutputDir(output.getAbsolutePath());
        clientOptInput.config(pythonClientCodegen);
        defaultGenerator.opts(clientOptInput);

        Map<String, File> files = defaultGenerator.generate().stream().collect(Collectors.toMap(File::getPath, Function.identity()));

        File initFile = files.get(Paths.get(output.getAbsolutePath(), "openapi_client", "__init__.py").toString());
        assertNotNull(initFile);
        Path initFilePath = initFile.toPath();

        // import apis into sdk package
        assertFileContains(initFilePath, "from openapi_client.api.pet_api import PetApi as PetApi");
        assertFileContains(initFilePath, "from openapi_client.api.store_api import StoreApi as StoreApi");
        assertFileContains(initFilePath, "from openapi_client.api.user_api import UserApi as UserApi");

        // import ApiClient
        assertFileContains(initFilePath, "from openapi_client.api_response import ApiResponse as ApiResponse");
        assertFileContains(initFilePath, "from openapi_client.api_client import ApiClient as ApiClient");
        assertFileContains(initFilePath, "from openapi_client.configuration import Configuration as Configuration");
        assertFileContains(initFilePath, "from openapi_client.exceptions import OpenApiException as OpenApiException");
        assertFileContains(initFilePath, "from openapi_client.exceptions import ApiTypeError as ApiTypeError");
        assertFileContains(initFilePath, "from openapi_client.exceptions import ApiValueError as ApiValueError");
        assertFileContains(initFilePath, "from openapi_client.exceptions import ApiKeyError as ApiKeyError");
        assertFileContains(initFilePath, "from openapi_client.exceptions import ApiAttributeError as ApiAttributeError");
        assertFileContains(initFilePath, "from openapi_client.exceptions import ApiException as ApiException");

        // import models into sdk package
        assertFileContains(initFilePath, "from openapi_client.models.api_response import ApiResponse as ApiResponse");
        assertFileContains(initFilePath, "from openapi_client.models.category import Category as Category");
        assertFileContains(initFilePath, "from openapi_client.models.order import Order as Order");
        assertFileContains(initFilePath, "from openapi_client.models.pet import Pet as Pet");
        assertFileContains(initFilePath, "from openapi_client.models.tag import Tag as Tag");
        assertFileContains(initFilePath, "from openapi_client.models.user import User as User");
    }

    @Test(description = "outputs __init__.py with fully qualified imports when apiPackage is customized")
    public void testInitFileImportsExportsWithCustomApiPackage() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();
        final OpenAPI openAPI = TestUtils.parseFlattenSpec("src/test/resources/3_0/petstore.yaml");
        final DefaultGenerator defaultGenerator = new DefaultGenerator();
        final ClientOptInput clientOptInput = new ClientOptInput();
        clientOptInput.openAPI(openAPI);
        PythonClientCodegen pythonClientCodegen = new PythonClientCodegen();
        pythonClientCodegen.setOutputDir(output.getAbsolutePath());
        pythonClientCodegen.additionalProperties().put(CodegenConstants.PACKAGE_NAME, "my_pkg");
        pythonClientCodegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "my_api");
        clientOptInput.config(pythonClientCodegen);
        defaultGenerator.opts(clientOptInput);

        Map<String, File> files = defaultGenerator.generate().stream().collect(Collectors.toMap(File::getPath, Function.identity()));

        // the api package is nested inside the main package, so its imports must be fully qualified
        File packageInitFile = files.get(Paths.get(output.getAbsolutePath(), "my_pkg", "__init__.py").toString());
        assertNotNull(packageInitFile);
        assertFileContains(packageInitFile.toPath(), "from my_pkg.my_api.pet_api import PetApi as PetApi");
        assertFileContains(packageInitFile.toPath(), "from my_pkg.models.pet import Pet as Pet");

        File apiInitFile = files.get(Paths.get(output.getAbsolutePath(), "my_pkg", "my_api", "__init__.py").toString());
        assertNotNull(apiInitFile);
        assertFileContains(apiInitFile.toPath(), "from my_pkg.my_api.pet_api import PetApi");
    }

    @Test(description = "Verify a form style, exploded map query parameter goes on the wire one entry per parameter")
    public void testExplodedObjectQueryParameter() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
            .setGeneratorName("python")
            .setInputSpec("src/test/resources/3_0/exploded-object-query-param.yaml")
            .setOutputDir(output.getAbsolutePath());

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path api = Paths.get(output.getAbsolutePath(), "openapi_client", "api", "default_api.py");

        TestUtils.assertFileContains(api,
            "_query_params.extend(self.api_client.explode_query_object('filter', filter))",
            "_query_params.extend(self.api_client.explode_query_object('typedFilter', typed_filter))");
        TestUtils.assertFileNotContains(api, "_query_params.append(('filter', filter))");

        // deepObject and form without explode both keep a single parameter
        TestUtils.assertFileContains(api,
            "_query_params.append(('deepFilter', deep_filter))",
            "_query_params.append(('flatFilter', flat_filter))");
        TestUtils.assertFileNotContains(api,
            "explode_query_object('deepFilter', deep_filter)",
            "explode_query_object('flatFilter', flat_filter)");

        // a collection format applies only to a list, so an exploded "context": "en" next to a context: multi array stays context=en
        Path apiClient = Paths.get(output.getAbsolutePath(), "openapi_client", "api_client.py");
        TestUtils.assertFileContains(apiClient,
            "def explode_query_object(self, name, obj):",
            "if k in collection_formats and isinstance(v, (list, tuple)):");
    }

    @Test
    public void testExplodedModelQueryParameter() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
            .setGeneratorName("python")
            .setInputSpec("src/test/resources/3_0/python/exploded-model-query-param.yaml")
            .setOutputDir(output.getAbsolutePath());

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path api = Paths.get(output.getAbsolutePath(), "openapi_client", "api", "default_api.py");

        // a model is serialized first (wire names), then exploded; a oneOf holding a primitive stays one parameter, one holding a list repeats the name
        TestUtils.assertFileContains(api,
            "_query_params.extend(self.api_client.explode_query_object('refFilter', ref_filter))",
            "_query_params.extend(self.api_client.explode_query_object('inlineFilter', inline_filter))",
            "_query_params.extend(self.api_client.explode_query_object('oneOfFilter', one_of_filter))");
        TestUtils.assertFileNotContains(api, "_query_params.append(('oneOfFilter', one_of_filter))");

        // deepObject and form without explode both keep a single parameter
        TestUtils.assertFileContains(api,
            "_query_params.append(('deepFilter', deep_filter))",
            "_query_params.append(('flatFilter', flat_filter))");
        TestUtils.assertFileNotContains(api,
            "explode_query_object('deepFilter', deep_filter)",
            "explode_query_object('flatFilter', flat_filter)");
    }

    @Test(description = "Verify default license format uses object notation when poetry1 is false")
    public void testLicenseFormatInPyprojectToml() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
            .setGeneratorName("python")
            .setInputSpec("src/test/resources/bugs/issue_21619.yaml")
            .setOutputDir(output.getAbsolutePath())
            .addAdditionalProperty("licenseInfo", "MIT");

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileExists(Paths.get(output.getAbsolutePath(), "pyproject.toml"));
        // When poetry1=false (default), license should use object notation: { text = "MIT" }
        TestUtils.assertFileContains(Paths.get(output.getAbsolutePath(), "pyproject.toml"),
            "license = { text = \"MIT\" }");
    }

    @Test(description = "Verify poetry1 mode uses string notation for license")
    public void testPoetry1LicenseFormat() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
            .setGeneratorName("python")
            .setInputSpec("src/test/resources/bugs/issue_21619.yaml")
            .setOutputDir(output.getAbsolutePath())
            .addAdditionalProperty("licenseInfo", "Apache-2.0")
            .addAdditionalProperty("poetry1", true); // Enable legacy poetry1 mode

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path pyprojectPath = Paths.get(output.getAbsolutePath(), "pyproject.toml");
        TestUtils.assertFileExists(pyprojectPath);

        // In poetry1 mode, license should use simple string format: "Apache-2.0"
        TestUtils.assertFileContains(pyprojectPath, "license = \"Apache-2.0\"");

        // Verify it does NOT use the new object format
        TestUtils.assertFileNotContains(pyprojectPath, "license = { text = \"Apache-2.0\" }");
    }

    @Test(description = "UUID property with pattern should import field_validator")
    public void testUuidWithPatternImportsFieldValidator() throws IOException {
        final DefaultCodegen codegen = new PythonClientCodegen();
        final String outputPath = generateFiles(codegen, "src/test/resources/bugs/issue_uuid_with_pattern.yaml");
        final Path p = Paths.get(outputPath + "openapi_client/models/uuid_with_pattern.py");

        assertFileExists(p);
        assertFileContains(p, "from pydantic import BaseModel, ConfigDict, field_validator");
    }

    @Test(description = "Verify default buildSystem uses setuptools")
    public void testDefaultBuildSystemSetuptools() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
            .setGeneratorName("python")
            .setInputSpec("src/test/resources/bugs/issue_21619.yaml")
            .setOutputDir(output.getAbsolutePath());

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path pyprojectPath = Paths.get(output.getAbsolutePath(), "pyproject.toml");
        TestUtils.assertFileExists(pyprojectPath);
        TestUtils.assertFileContains(pyprojectPath, "requires = [\"setuptools\"]");
        TestUtils.assertFileContains(pyprojectPath, "build-backend = \"setuptools.build_meta\"");
    }

    @Test(description = "Verify buildSystem=hatchling uses hatchling")
    public void testBuildSystemHatchling() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
            .setGeneratorName("python")
            .setInputSpec("src/test/resources/bugs/issue_21619.yaml")
            .setOutputDir(output.getAbsolutePath())
            .addAdditionalProperty("buildSystem", "hatchling");

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path pyprojectPath = Paths.get(output.getAbsolutePath(), "pyproject.toml");
        TestUtils.assertFileExists(pyprojectPath);
        TestUtils.assertFileContains(pyprojectPath, "requires = [\"hatchling\"]");
        TestUtils.assertFileContains(pyprojectPath, "build-backend = \"hatchling.build\"");
    }

    @Test(description = "Verify non-poetry1 mode uses object notation for license")
    public void testNonPoetry1LicenseFormat() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
            .setGeneratorName("python")
            .setInputSpec("src/test/resources/bugs/issue_21619.yaml")
            .setOutputDir(output.getAbsolutePath())
            .addAdditionalProperty("licenseInfo", "BSD-3-Clause")
            .addAdditionalProperty("poetry1", false); // Explicitly disable poetry1 mode

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path pyprojectPath = Paths.get(output.getAbsolutePath(), "pyproject.toml");
        TestUtils.assertFileExists(pyprojectPath);

        // In non-poetry1 mode, license should use object format: { text = "BSD-3-Clause" }
        TestUtils.assertFileContains(pyprojectPath, "license = { text = \"BSD-3-Clause\" }");

        // Verify it does NOT use the legacy string format
        TestUtils.assertFileNotContains(pyprojectPath, "license = \"BSD-3-Clause\"");
    }

    @Test
    public void testConstraintMapping() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("python")
                .setInputSpec("src/test/resources/3_0/unit_test_spec/format.yaml")
                .setOutputDir(output.getAbsolutePath());

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path filePath = Paths.get(output.getAbsolutePath(), "openapi_client/models/format_test.py");
        TestUtils.assertFileExists(filePath);

        TestUtils.assertFileContains(filePath, "integer: Optional[Annotated[int, Field(multiple_of=2, le=100, strict=True, ge=10)]]");
        TestUtils.assertFileContains(filePath, "number: Union[Annotated[float, Field(multiple_of=32.5, le=543.2, strict=True, ge=32.1)], Annotated[int, Field(le=543, strict=True, ge=33)]]");
        TestUtils.assertFileContains(filePath, "double: Optional[Union[Annotated[float, Field(le=123.4, strict=True, ge=67.8)], Annotated[int, Field(le=123, strict=True, ge=68)]]]");
        TestUtils.assertFileContains(filePath, "decimal: Optional[Annotated[Decimal, Field(multiple_of=0.1, lt=123.4, strict=True, gt=67.8)]]");
    }

    @Test
    public void testModelAttributeAlias() throws IOException {
        final DefaultCodegen codegen = new PythonClientCodegen();
        addModelAttributeNameMappings(codegen);
        final String outputPath = generateFiles(codegen,
                "src/test/resources/3_0/python/model-attribute-alias.yaml");
        final Path model = Paths.get(outputPath + "openapi_client/models/alias_model.py");
        final Path modelDoc = Paths.get(outputPath + "docs/AliasModel.md");
        final Path modelTest = Paths.get(outputPath + "test/test_alias_model.py");
        final Path validatorCollisionModel = Paths.get(
                outputPath + "openapi_client/models/validator_collision_model.py");
        final Path discriminatorBase = Paths.get(
                outputPath + "openapi_client/models/discriminator_alias_base.py");
        final Path discriminatorChild = Paths.get(
                outputPath + "openapi_client/models/discriminator_alias_child.py");
        final Path unmappedModel = Paths.get(
                outputPath + "openapi_client/models/base_alias_model.py");

        assertFileExists(model);
        assertFileContains(model,
                "alias=\"_continue\"",
                "validation_alias=AliasChoices(\"continue\", \"_continue\")",
                "serialization_alias=\"continue\"",
                "def _continue(self) -> _AliasModel_var_continue_public_type:",
                "def _continue(self, value: _AliasModel_var_continue_public_type) -> None:",
                "return self.var_continue",
                "@property  # type: ignore[override]",
                "def schema(self) -> _AliasModel_var_schema_public_type:",
                "@schema.setter",
                "def schema(self, value: _AliasModel_var_schema_public_type) -> None:  # pyright: ignore[reportIncompatibleMethodOverride]",
                "return self.var_schema",
                "renamed: Optional[StrictStr]",
                "validation_alias=AliasChoices(\"ordinary\", \"renamed\")",
                "serialization_alias=\"ordinary\"",
                "alias_choices: Optional[StrictStr]",
                "alias=\"AliasChoices\"",
                "validation_alias=AliasChoices(\"importCollision\", \"AliasChoices\")",
                "serialization_alias=\"importCollision\"",
                "def AliasChoices(self) -> _AliasModel_alias_choices_public_type:",
                "var_datetime: Optional[datetime]",
                "validation_alias=AliasChoices(\"dateTimeCollision\", \"datetime\")",
                "serialization_alias=\"dateTimeCollision\"",
                "def datetime(self) -> _AliasModel_var_datetime_public_type:",
                "camel_case: Optional[StrictStr]",
                "alias=\"camelCase\"",
                "validation_alias=AliasChoices(\"camelCase\", \"camel_case\")",
                "serialization_alias=\"camelCase\"",
                "value: Optional[StrictStr]",
                "def _value(self) -> _AliasModel_value_public_type:",
                "return self.value",
                "var_model_dump: Optional[StrictStr]",
                "validation_alias=AliasChoices(\"model_dump\", \"var_model_dump\")",
                "var_to_dict: Optional[StrictStr]",
                "validation_alias=AliasChoices(\"to_dict\", \"var_to_dict\")",
                "validate_by_name=True",
                "from collections.abc import Mapping as _Mapping",
                "ModelWrapValidatorHandler as _ModelWrapValidatorHandler",
                "model_validator as _model_validator",
                "cast as _cast",
                "def __preprocess_input_names(",
                "remove_hidden_storage_names: bool = True,",
                "@_model_validator(mode=\"wrap\")",
                "def __validate_input_names(",
                "handler: _ModelWrapValidatorHandler[Self]",
                "if not isinstance(obj, cls):",
                "obj = cls.__preprocess_input_names(obj)",
                "return handler(obj)",
                "if not isinstance(obj, _Mapping):",
                "\"continue\" in obj",
                "and \"_continue\" in obj",
                "cls.__name__,",
                "obj = cls.__preprocess_input_names(",
                "if \"continue\" not in obj and \"_continue\" in obj:",
                "obj[\"continue\"] = obj[\"_continue\"]",
                "obj.pop(\"_continue\", None)",
                "if \"camelCase\" not in obj and \"camel_case\" in obj:",
                "obj.pop(\"camel_case\", None)",
                "obj.pop(\"var_continue\", None)");
        TestUtils.assertFileNotContains(model,
                "    _continue: Optional[StrictStr]",
                "\"camelCase\" in obj\n            and \"camel_case\" in obj");
        assertFileContains(modelDoc, "**_continue**");
        assertFileContains(modelTest, "_continue =");
        TestUtils.assertFileNotContains(modelTest, "var_continue =");

        for (String wrapper : Arrays.asList("one_of_alias_model.py", "any_of_alias_model.py")) {
            final Path wrapperModel = Paths.get(outputPath + "openapi_client/models/" + wrapper);
            TestUtils.assertFileNotContains(
                    wrapperModel, "AliasChoices", "validation_alias", "serialization_alias",
                    "__preprocess_input_names", "_model_validator");
        }
        assertFileContains(validatorCollisionModel,
                "    status:",
                "def status_validate_enum(cls, value):",
                "    pattern:",
                "def pattern_validate_regular_expression(cls, value):",
                "    get_discriminator_value:");
        assertFileContains(discriminatorBase,
                "validation_alias=AliasChoices(\"kind\", \"_kind\")",
                "def _kind(self) -> _DiscriminatorAliasBase_kind_public_type:",
                "remove_hidden_storage_names=False");
        assertFileContains(discriminatorChild,
                "validation_alias=AliasChoices(\"childValue\", \"child_value\")",
                "if \"childValue\" not in obj and \"child_value\" in obj:",
                "obj.pop(\"child_value\", None)",
                "def __validate_input_names(",
                "validate_by_name=True");
        TestUtils.assertFileNotContains(discriminatorChild,
                "\"childValue\" in obj\n            and \"child_value\" in obj",
                "def _kind(");
        assertFileContains(unmappedModel, "validate_by_name=True");
        TestUtils.assertFileNotContains(unmappedModel,
                "AliasChoices", "_ModelWrapValidatorHandler", "__preprocess_input_names");
    }

    @Test
    public void testLegacyModelToDictRendering() throws IOException {
        final DefaultCodegen defaultCodegen = new PythonClientCodegen();
        addModelAttributeNameMappings(defaultCodegen);
        final String defaultOutputPath = generateFiles(defaultCodegen,
                "src/test/resources/3_0/python/legacy-model-dictionaries.yaml");
        final Path defaultModel = Paths.get(
                defaultOutputPath + "openapi_client/models/legacy_model.py");
        final Path defaultNestedModel = Paths.get(
                defaultOutputPath + "openapi_client/models/nested_model.py");
        final Path defaultWrapper = Paths.get(
                defaultOutputPath + "openapi_client/models/one_of_model.py");
        final Path defaultApi = Paths.get(
                defaultOutputPath + "openapi_client/api/default_api.py");
        final Path defaultApiClient = Paths.get(
                defaultOutputPath + "openapi_client/api_client.py");
        final Path defaultLegacyHelpers = Paths.get(
                defaultOutputPath + "openapi_client/_legacy_model_helpers.py");

        assertFileContains(defaultModel,
                "return json.dumps(to_jsonable_python(self.to_dict()))",
                "def to_dict(self) -> Dict[str, Any]:");
        assertFileContains(defaultWrapper,
                "def to_dict(self) -> Optional[Union[");
        assertFileContains(defaultApiClient,
                "if hasattr(obj, 'to_dict') and callable(getattr(obj, 'to_dict')):",
                "obj_dict = obj.to_dict()");
        TestUtils.assertFileNotContains(defaultModel,
                "_OPENAPI_GENERATOR_TO_DICT", "__openapi_generator_modern_projection",
                "serialize: bool", "openapi_types", "attribute_map",
                "extra=\"forbid\"", "def __repr__", "def __eq__");
        assertFileContains(defaultNestedModel, "alias=\"camelCase\"");
        TestUtils.assertFileNotContains(defaultNestedModel,
                "validation_alias=AliasChoices(\"camelCase\", \"camel_case\")");
        TestUtils.assertFileNotContains(defaultWrapper,
                "_OPENAPI_GENERATOR_TO_DICT", "__openapi_generator_modern_projection",
                "serialize: bool");
        TestUtils.assertFileNotContains(defaultApi,
                "async_req", "        _preload_content: bool = True",
                "return self.api_client.pool.apply_async(");
        TestUtils.assertFileNotContains(defaultApiClient, "_OPENAPI_GENERATOR_TO_DICT");
        Assert.assertFalse(Files.exists(defaultLegacyHelpers));

        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.additionalProperties().put(
                PythonClientCodegen.COMPATIBLE_WITH_PYTHON_LEGACY, true);
        addModelAttributeNameMappings(codegen);
        final String outputPath = generateFiles(codegen,
                "src/test/resources/3_0/python/legacy-model-dictionaries.yaml");
        final Path model = Paths.get(outputPath + "openapi_client/models/legacy_model.py");
        final Path nestedModel = Paths.get(
                outputPath + "openapi_client/models/nested_model.py");
        final Path api = Paths.get(
                outputPath + "openapi_client/api/default_api.py");
        final Path apiClient = Paths.get(outputPath + "openapi_client/api_client.py");
        final Path legacyHelpers = Paths.get(
                outputPath + "openapi_client/_legacy_model_helpers.py");

        assertFileContains(model,
                "from openapi_client._legacy_model_helpers import (",
                "    _OPENAPI_GENERATOR_TO_DICT,",
                "def to_dict(self, serialize: bool = False) -> Dict[str, Any]:",
                "_to_legacy_value(getattr(self, \"renamed\", None), serialize)",
                "def __openapi_generator_modern_projection(self) -> Dict[str, Any]:",
                "del __openapi_generator_modern_projection",
                "to_openapi_dict = _get_openapi_to_dict(self)",
                "return json.dumps(to_jsonable_python(to_openapi_dict(self)))",
                "return json.dumps(to_jsonable_python(self.to_dict()))",
                "openapi_types: ClassVar[Dict[str, str]] = {",
                "attribute_map: ClassVar[Dict[str, str]] = {",
                "\"_continue\": \"str\"",
                "\"_continue\": \"continue\"",
                "extra=\"forbid\"",
                "return pprint.pformat(self.to_dict())",
                "def __repr__(self) -> str:",
                "def __eq__(self, other: object) -> bool:",
                "def __ne__(self, other: object) -> bool:");
        TestUtils.assertFileNotContains(model,
                "def _get_openapi_to_dict(value: Any) -> Any:",
                "def _to_legacy_item(value: Any, serialize: bool) -> Any:",
                "def _to_legacy_value(value: Any, serialize: bool) -> Any:",
                "def _to_openapi_value(value: Any) -> Any:",
                "_legacy_model_to_dict_impl: ClassVar", "def _to_openapi_dict(");
        assertFileContains(nestedModel,
                "camel_case: Optional[StrictStr]",
                "validation_alias=AliasChoices(\"camelCase\", \"camel_case\")",
                "serialization_alias=\"camelCase\"",
                "def __preprocess_input_names(");
        TestUtils.assertFileNotContains(nestedModel,
                "_ModelWrapValidatorHandler", "def __validate_input_names(");

        for (String wrapper : Arrays.asList("one_of_model.py", "any_of_model.py")) {
            final Path wrapperModel = Paths.get(outputPath + "openapi_client/models/" + wrapper);
            assertFileContains(wrapperModel,
                    "from openapi_client._legacy_model_helpers import (",
                    "def to_dict(self, serialize: bool = False) -> Any:",
                    "def __openapi_generator_modern_projection(self) -> Any:",
                    "del __openapi_generator_modern_projection");
            TestUtils.assertFileNotContains(wrapperModel,
                    "def _get_openapi_to_dict(value: Any) -> Any:",
                    "def _to_legacy_item(value: Any, serialize: bool) -> Any:",
                    "def _to_legacy_value(value: Any, serialize: bool) -> Any:",
                    "def _to_openapi_value(value: Any) -> Any:",
                    "_legacy_model_to_dict_impl: ClassVar", "def _to_openapi_dict(",
                    "openapi_types", "attribute_map", "extra=\"forbid\"",
                    "def __repr__", "def __eq__");
        }
        assertFileContains(apiClient,
                "from openapi_client._legacy_model_helpers import _get_openapi_to_dict",
                "to_dict = getattr(obj, 'to_dict', None)",
                "to_openapi_dict = _get_openapi_to_dict(obj)",
                "if to_openapi_dict is not None:",
                "obj_dict = to_openapi_dict(obj)",
                "elif callable(to_dict):",
                "obj_dict = to_dict()",
                "pool_threads=1",
                "self._pool_lock = Lock()",
                "def _get_pool(self):",
                "def pool(self):",
                "ThreadPool(self.pool_threads)",
                "def _call_with_legacy_options(",
                "request: RequestSerialized",
                "response_types_map: Dict[str, Optional[str]]",
                "return self._get_pool().apply_async(call)",
                "response_data.getheaders()");
        TestUtils.assertFileNotContains(apiClient,
                "def _get_openapi_to_dict(value: Any) -> Any:");
        assertFileContains(legacyHelpers,
                "def _get_openapi_to_dict(value: Any) -> Any:",
                "def _to_legacy_item(value: Any, serialize: bool) -> Any:",
                "def _to_legacy_value(value: Any, serialize: bool) -> Any:",
                "def _to_openapi_value(value: Any) -> Any:");
        assertFileContains(api,
                "async_req: Optional[bool] = None",
                "_preload_content: bool = True",
                ":param async_req: Whether to execute the request asynchronously.",
                ":param _preload_content: if False, the urllib3.HTTPResponse object will",
                "return self.api_client._call_with_legacy_options(",
                "_response_types_map,",
                "_request_timeout,",
                "True,",
                "False,");
        TestUtils.assertFileNotContains(apiClient, "Callable");
        TestUtils.assertFileNotContains(api,
                "def list_legacy_models_without_preload_content(");
    }

    @Test
    public void testLegacyOperationControlParameterCollision() throws IOException {
        final DefaultCodegen defaultCodegen = new PythonClientCodegen();
        final String defaultOutputPath = generateFiles(defaultCodegen,
                "src/test/resources/3_0/python/legacy-operation-parameter-collision.yaml");
        final Path defaultApi = Paths.get(
                defaultOutputPath + "openapi_client/api/default_api.py");
        assertFileContains(defaultApi,
                "async_req: Optional[StrictStr] = None",
                "preload_content: Optional[StrictStr] = None");

        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.additionalProperties().put(
                PythonClientCodegen.COMPATIBLE_WITH_PYTHON_LEGACY, true);
        final String outputPath = generateFiles(codegen,
                "src/test/resources/3_0/python/legacy-operation-parameter-collision.yaml");
        final Path api = Paths.get(
                outputPath + "openapi_client/api/default_api.py");
        final Path model = Paths.get(
                outputPath + "openapi_client/models/collision_model.py");
        assertFileContains(api,
                "var_async_req: Optional[StrictStr] = None",
                "async_req: Optional[bool] = None",
                "preload_content: Optional[StrictStr] = None",
                "_preload_content: bool = True");
        TestUtils.assertFileNotContains(api,
                "\n        async_req: Optional[StrictStr] = None");
        assertFileContains(model, "async_req: Optional[StrictStr] = None");
        TestUtils.assertFileNotContains(model, "var_async_req:");
    }

    @Test
    public void testLegacyOperationMemberNames() throws IOException {
        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.additionalProperties().put(
                PythonClientCodegen.COMPATIBLE_WITH_PYTHON_LEGACY, true);
        codegen.additionalProperties().put(
                PythonClientCodegen.USE_INDEPENDENT_IMPLICIT_CLIENTS, true);
        final String outputPath = generateFiles(codegen,
                "src/test/resources/3_0/python/legacy-operation-member-names.yaml");
        final Path api = Paths.get(outputPath + "openapi_client/api/default_api.py");

        assertFileContains(api,
                "def call_close(",
                "def call_close_without_preload_content(");
        TestUtils.assertFileNotContains(api, "def call_close_2(");
    }

    @Test
    public void testLegacyModelMetadataRejectsSchemaFieldCollisions() {
        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.additionalProperties().put(
                PythonClientCodegen.COMPATIBLE_WITH_PYTHON_LEGACY, true);

        RuntimeException exception = Assert.expectThrows(
                RuntimeException.class,
                () -> generateFiles(
                        codegen,
                        "src/test/resources/3_0/python/legacy-model-metadata-collision.yaml"));

        Throwable cause = rootCause(exception);
        Assert.assertTrue(cause.getMessage().contains("openapi_types"), cause.toString());
    }

    @Test
    public void testLegacyModelToDictSupportsModelOnlyGeneration() throws IOException {
        final String oldModels = GlobalSettings.getProperty(CodegenConstants.MODELS);
        try {
            GlobalSettings.setProperty(CodegenConstants.MODELS, "LegacyModel");
            final PythonClientCodegen codegen = new PythonClientCodegen();
            codegen.setCompatibleWithPythonLegacy(true);
            addModelAttributeNameMappings(codegen);

            final String outputPath = generateFiles(codegen,
                    "src/test/resources/3_0/python/legacy-model-dictionaries.yaml");
            final Path model = Paths.get(
                    outputPath + "openapi_client/models/legacy_model.py");

            assertFileContains(model,
                    "def _get_openapi_to_dict(value: Any) -> Any:",
                    "def _to_legacy_item(value: Any, serialize: bool) -> Any:",
                    "def _to_legacy_value(value: Any, serialize: bool) -> Any:",
                    "def _to_openapi_value(value: Any) -> Any:");
            TestUtils.assertFileNotContains(model, "_legacy_model_helpers import");
            Assert.assertFalse(Files.exists(Paths.get(
                    outputPath + "openapi_client/_legacy_model_helpers.py")));
        } finally {
            if (oldModels == null) {
                GlobalSettings.clearProperty(CodegenConstants.MODELS);
            } else {
                GlobalSettings.setProperty(CodegenConstants.MODELS, oldModels);
            }
        }
    }

    @Test
    public void testLegacyModelHelpersFollowSourceFolder() throws IOException {
        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.setCompatibleWithPythonLegacy(true);
        codegen.additionalProperties().put(CodegenConstants.SOURCE_FOLDER, "src");
        addModelAttributeNameMappings(codegen);

        final String outputPath = generateFiles(codegen,
                "src/test/resources/3_0/python/legacy-model-dictionaries.yaml");
        final Path model = Paths.get(
                outputPath + "src/openapi_client/models/legacy_model.py");
        final Path legacyHelpers = Paths.get(
                outputPath + "src/openapi_client/_legacy_model_helpers.py");

        assertFileContains(model,
                "from openapi_client._legacy_model_helpers import (");
        assertFileExists(legacyHelpers);
        Assert.assertFalse(Files.exists(Paths.get(
                outputPath + "openapi_client/_legacy_model_helpers.py")));
    }

    @Test
    public void testLegacyModelHelpersStayInlineForWhitespaceOnlySupportingFiles() throws IOException {
        final String oldModels = GlobalSettings.getProperty(CodegenConstants.MODELS);
        final String oldSupportingFiles = GlobalSettings.getProperty(CodegenConstants.SUPPORTING_FILES);
        try {
            GlobalSettings.setProperty(CodegenConstants.MODELS, "");
            GlobalSettings.setProperty(CodegenConstants.SUPPORTING_FILES, " ");
            final PythonClientCodegen codegen = new PythonClientCodegen();
            codegen.setCompatibleWithPythonLegacy(true);
            addModelAttributeNameMappings(codegen);

            final String outputPath = generateFiles(codegen,
                    "src/test/resources/3_0/python/legacy-model-dictionaries.yaml");
            final Path model = Paths.get(
                    outputPath + "openapi_client/models/legacy_model.py");

            assertFileContains(model,
                    "def _get_openapi_to_dict(value: Any) -> Any:",
                    "def _to_legacy_item(value: Any, serialize: bool) -> Any:",
                    "def _to_legacy_value(value: Any, serialize: bool) -> Any:",
                    "def _to_openapi_value(value: Any) -> Any:");
            TestUtils.assertFileNotContains(model, "_legacy_model_helpers import");
            Assert.assertFalse(Files.exists(Paths.get(
                    outputPath + "openapi_client/_legacy_model_helpers.py")));
        } finally {
            if (oldModels == null) {
                GlobalSettings.clearProperty(CodegenConstants.MODELS);
            } else {
                GlobalSettings.setProperty(CodegenConstants.MODELS, oldModels);
            }
            if (oldSupportingFiles == null) {
                GlobalSettings.clearProperty(CodegenConstants.SUPPORTING_FILES);
            } else {
                GlobalSettings.setProperty(CodegenConstants.SUPPORTING_FILES, oldSupportingFiles);
            }
        }
    }

    @Test
    public void testModelPublicNameRejectsInvalidPythonNames() {
        for (String publicName : Arrays.asList(
                "class", "__private", "_iter", "model_dump", "property", "to_dict")) {
            final DefaultCodegen codegen = new PythonClientCodegen();
            codegen.nameMapping().put("value", publicName);

            Throwable cause = expectModelNameMappingFailure(codegen);

            Assert.assertTrue(cause.getMessage().contains(publicName), cause.toString());
        }
    }

    @Test
    public void testModelPublicNameRejectsConditionalGeneratedMemberNames() {
        for (Map.Entry<String, String> mapping : Map.of(
                "additionalValue", "additional_properties",
                "discriminatorHelper", "get_discriminator_value").entrySet()) {
            final DefaultCodegen codegen = new PythonClientCodegen();
            codegen.nameMapping().put(mapping.getKey(), mapping.getValue());

            Throwable cause = expectModelNameMappingFailure(codegen);

            Assert.assertTrue(cause.getMessage().contains(mapping.getValue()), cause.toString());
        }
    }

    @Test
    public void testModelPublicNameRejectsFieldCollisions() {
        final DefaultCodegen codegen = new PythonClientCodegen();
        codegen.nameMapping().put("a", "_b");

        Throwable cause = expectModelNameMappingFailure(codegen);

        Assert.assertTrue(cause.getMessage().contains("_b"), cause.toString());
    }

    @Test
    public void testModelFieldRejectsGeneratedValidatorMemberCollision() {
        final DefaultCodegen codegen = new PythonClientCodegen();
        codegen.nameMapping().put(
                "getDiscriminatorValue", "status_validate_enum");

        Throwable cause = expectModelNameMappingFailure(codegen);

        Assert.assertTrue(cause.getMessage().contains(
                "status_validate_enum"), cause.toString());
    }

    @Test
    public void testUnmappedModelFieldRejectsMappedValidatorMemberCollision() {
        final DefaultCodegen codegen = new PythonClientCodegen();
        codegen.nameMapping().put("status", "mapped_status");

        Throwable cause = expectModelNameMappingFailure(codegen);

        Assert.assertTrue(cause.getMessage().contains(
                "mapped_status_validate_enum"), cause.toString());
    }

    @Test
    public void testUnmappedMemberCollisionsRemainOutsideNameMappingValidation()
            throws IOException {
        final DefaultCodegen codegen = new PythonClientCodegen();
        codegen.nameMapping().put("ordinary", "renamed");

        final String outputPath = generateFiles(codegen,
                "src/test/resources/3_0/python/model-attribute-alias.yaml");
        final Path model = Paths.get(outputPath + "openapi_client/models/alias_model.py");

        // unmapped collisions are not rejected; they fall back to reserved-word
        // mangling and keep their wire name through the alias
        assertFileContains(model,
                "    var_model_dump: Optional[StrictStr] = Field(default=None, alias=\"model_dump\")",
                "    var_to_dict: Optional[StrictStr] = Field(default=None, alias=\"to_dict\")");
    }

    @Test
    public void testModelPublicNameRejectsStorageInputOverlap() {
        final DefaultCodegen codegen = new PythonClientCodegen();
        codegen.nameMapping().put("crossFirst", "_cross_storage");
        codegen.nameMapping().put("cross_storage", "other_public");

        Throwable cause = expectModelNameMappingFailure(codegen);

        Assert.assertTrue(cause.getMessage().contains("cross_storage"), cause.toString());
    }

    @Test
    public void testModelPublicNameAllowsOwnWireStorageOverlap() throws IOException {
        final DefaultCodegen codegen = new PythonClientCodegen();
        codegen.nameMapping().put("ordinary", "_ordinary");

        final String outputPath = generateFiles(codegen,
                "src/test/resources/3_0/python/model-attribute-alias.yaml");
        final Path model = Paths.get(outputPath + "openapi_client/models/alias_model.py");

        assertFileContains(model,
                "validation_alias=AliasChoices(\"ordinary\", \"_ordinary\")");
        TestUtils.assertFileNotContains(model, "obj.pop(\"ordinary\", None)");
    }

    @Test
    public void testModelPublicNameRejectsInheritedFieldCollisions() {
        for (Map.Entry<String, String> mapping : Map.of(
                "childValue", "parent_value",
                "parentValue", "child_value").entrySet()) {
            final DefaultCodegen codegen = new PythonClientCodegen();
            codegen.nameMapping().put(mapping.getKey(), mapping.getValue());

            Throwable cause = expectModelNameMappingFailure(codegen);

            Assert.assertTrue(cause.getMessage().contains(mapping.getValue()), cause.toString());
        }
    }

    @Test
    public void testModelPublicNameRejectsInheritedStorageInputOverlap() {
        final DefaultCodegen codegen = new PythonClientCodegen();
        codegen.nameMapping().put("parentValue", "_child_value");

        Throwable cause = expectModelNameMappingFailure(codegen);

        Assert.assertTrue(cause.getMessage().contains("child_value"), cause.toString());
    }

    @Test
    public void testModelPublicNameRejectsMangledPrivateNames() {
        final DefaultCodegen codegen = new PythonClientCodegen();
        codegen.nameMapping().put(
                "getDiscriminatorValue",
                "_ValidatorCollisionModel__properties");

        Throwable cause = expectModelNameMappingFailure(codegen);

        Assert.assertTrue(cause.getMessage().contains(
                "_ValidatorCollisionModel__properties"), cause.toString());
    }

    @Test
    public void testModelPublicNameRejectsTransitiveMangledPrivateNames() {
        final DefaultCodegen codegen = new PythonClientCodegen();
        codegen.nameMapping().put(
                "value", "_MangledBase__properties");

        Throwable cause = expectModelNameMappingFailure(codegen);

        Assert.assertTrue(cause.getMessage().contains(
                "_MangledBase__properties"), cause.toString());
    }

    @Test
    public void testModelNameMappingDoesNotRenameParameters() {
        final PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.nameMapping().put("some-value", "model_value");

        Assert.assertEquals(codegen.toVarName("some-value"), "model_value");
        Assert.assertEquals(codegen.toParamName("some-value"), "some_value");

        codegen.parameterNameMapping().put("some-value", "parameter_value");
        Assert.assertEquals(codegen.toParamName("some-value"), "parameter_value");
    }

    @Test(description = "https://github.com/OpenAPITools/openapi-generator/issues/18398")
    public void testUnderscoreOnlyNames() {
        final PythonClientCodegen codegen = new PythonClientCodegen();

        Assert.assertEquals(codegen.toVarName("_"), "underscore");
        Assert.assertEquals(codegen.toVarName("__"), "underscore_underscore");
        Assert.assertEquals(codegen.toParamName("_"), "underscore");
        Assert.assertEquals(codegen.toParamName("__"), "underscore_underscore");
        // leading underscores are still removed when other characters follow
        Assert.assertEquals(codegen.toVarName("_ok"), "ok");

        codegen.nameMapping().put("_", "mapped_name");
        Assert.assertEquals(codegen.toVarName("_"), "mapped_name");
    }

    @Test
    public void testGeneratedHelperAndPydanticNamesAreReserved() {
        final PythonClientCodegen codegen = new PythonClientCodegen();

        // names of the helper methods generated on every model
        Assert.assertEquals(codegen.toVarName("to_dict"), "var_to_dict");
        Assert.assertEquals(codegen.toVarName("from_dict"), "var_from_dict");
        Assert.assertEquals(codegen.toVarName("to_json"), "var_to_json");
        // pydantic BaseModel namespace
        Assert.assertEquals(codegen.toVarName("model_config"), "var_model_config");
        Assert.assertEquals(codegen.toVarName("model_fields"), "var_model_fields");
        Assert.assertEquals(codegen.toVarName("model_dump"), "var_model_dump");
        // similar-looking names must not be mangled
        Assert.assertEquals(codegen.toVarName("model_configuration"), "model_configuration");
    }

    @Test(dataProvider = "numberMappings")
    public void testMapNumberTo(String mapToNumber, String expectedType) throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("python")
                .setInputSpec("src/test/resources/3_0/echo_api.yaml")
                .setOutputDir(output.getAbsolutePath())
                .addAdditionalProperty("mapNumberTo", mapToNumber);

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        Path numberPropertiesOnlyPath = Paths.get(output.getAbsolutePath(), "openapi_client/models/number_properties_only.py");
        TestUtils.assertFileExists(numberPropertiesOnlyPath);

        TestUtils.assertFileContains(numberPropertiesOnlyPath, String.format(Locale.ROOT, "number: Optional[%s]", expectedType));
        TestUtils.assertFileContains(numberPropertiesOnlyPath, String.format(Locale.ROOT, "var_float: Optional[%s]", expectedType));
    }

    @DataProvider(name = "numberMappings")
    public Object[][] numberMappings() {
        return new Object[][] {
                { "float", "float" },
                { "Decimal", "Decimal" },
                { "StrictFloat", "StrictFloat" },
                { "Union[StrictFloat, StrictInt]", "Union[StrictFloat, StrictInt]" }
        };
    }

    @DataProvider(name = "httpxLibraries")
    public Object[][] httpxLibraries() {
        return new Object[][] {{"httpx"}, {"httpx2"}};
    }

    @Test(dataProvider = "httpxLibraries")
    public void testIndependentImplicitClientLifecycleOperationNames(String library)
            throws IOException {
        final PythonClientCodegen disabled = new PythonClientCodegen();
        disabled.processOpts();
        Assert.assertEquals(disabled.toOperationId("close"), "close");

        final PythonClientCodegen httpxSync = new PythonClientCodegen();
        httpxSync.setLibrary(library);
        httpxSync.additionalProperties().put(
                PythonClientCodegen.USE_INDEPENDENT_IMPLICIT_CLIENTS, true);
        httpxSync.additionalProperties().put(PythonClientCodegen.SUPPORT_HTTPX_SYNC, true);
        final String outputPath = generateFiles(httpxSync,
                "src/test/resources/3_0/python/independent-client-operation-names.yaml");
        final Path api = Paths.get(outputPath + "openapi_client/api/default_api.py");

        assertFileContains(api,
                "async def call_close_2(",
                "async def call_close_sync_2(");
        List<String> methodNames = Files.readAllLines(api).stream()
                .filter(line -> line.startsWith("    def ")
                        || line.startsWith("    async def "))
                .map(line -> line.substring(
                        line.indexOf("def ") + 4, line.indexOf('(')))
                .collect(Collectors.toList());
        Assert.assertEquals(
                methodNames.stream().distinct().count(),
                methodNames.size(),
                "generated API method names must be unique");
    }

    @Test
    public void testIndependentImplicitClients() throws IOException {
        final DefaultCodegen codegen = new PythonClientCodegen();
        codegen.additionalProperties().put(
                PythonClientCodegen.USE_INDEPENDENT_IMPLICIT_CLIENTS, true);
        final String outputPath = generateFiles(codegen,
                "src/test/resources/3_0/generic.yaml");
        final Path configuration = Paths.get(outputPath + "openapi_client/configuration.py");
        final Path apiClient = Paths.get(outputPath + "openapi_client/api_client.py");
        final Path api = Paths.get(outputPath + "openapi_client/api/default_api.py");
        final Path rest = Paths.get(outputPath + "openapi_client/rest.py");

        assertFileContains(configuration,
                "cls._default = copy.deepcopy(default)",
                "if cls._default is not None:",
                "return copy.deepcopy(cls._default)",
                "return cls()",
                "if k == 'proxy_headers':",
                "copy_method = getattr(v, 'copy', None)",
                "if callable(copy_method):",
                "result.logger_file_handler = self.logger_file_handler");
        assertFileContains(apiClient,
                "configuration = Configuration.get_default_copy()",
                "def _get_default_or_new(cls):",
                "if cls._default is not None:",
                "return cls._default, False",
                "return cls(), True",
                "self.rest_client.close()");
        assertFileContains(api,
                "api_client, owns_api_client = ApiClient._get_default_or_new()",
                "owns_api_client = False",
                "self._owned_api_client: Optional[ApiClient] = (",
                "api_client if owns_api_client else None",
                "def close(self) -> None:",
                "owned_api_client = self._owned_api_client",
                "self._owned_api_client = None",
                "if owned_api_client is not None:",
                "owned_api_client.close()",
                "def __enter__(self):",
                "def __exit__(self, exc_type, exc_value, traceback):");
        assertFileContains(rest,
                "def close(self) -> None:",
                "self.pool_manager.clear()");

        final PythonClientCodegen asyncioCodegen = new PythonClientCodegen();
        asyncioCodegen.setLibrary("asyncio");
        asyncioCodegen.additionalProperties().put(
                PythonClientCodegen.USE_INDEPENDENT_IMPLICIT_CLIENTS, true);
        final String asyncioOutputPath = generateFiles(asyncioCodegen,
                "src/test/resources/3_0/generic.yaml");
        assertFileContains(
                Paths.get(asyncioOutputPath + "openapi_client/rest.py"),
                "if extra is not None and \"connector\" in extra",
                "if extra.get(\"connector\") is not None:",
                "kwargs[\"connector_owner\"] = False",
                "kwargs[\"connector_owner\"] = True");
    }

    @Test
    public void testIndependentImplicitClientsPreserveDefaultsWhenDisabled() throws IOException {
        final String outputPath = generateFiles(new PythonClientCodegen(),
                "src/test/resources/3_0/generic.yaml");
        final Path configuration = Paths.get(outputPath + "openapi_client/configuration.py");
        final Path apiClient = Paths.get(outputPath + "openapi_client/api_client.py");
        final Path api = Paths.get(outputPath + "openapi_client/api/default_api.py");
        final Path rest = Paths.get(outputPath + "openapi_client/rest.py");

        assertFileContains(configuration,
                "if k not in ('logger', 'logger_file_handler'):",
                "result.logger_file = self.logger_file");
        TestUtils.assertFileNotContains(configuration,
                "if k == 'proxy_headers':",
                "result.logger_file_handler = self.logger_file_handler");
        TestUtils.assertFileNotContains(apiClient,
                "configuration = Configuration.get_default_copy()",
                "def _get_default_or_new(cls):",
                "self.rest_client.close()");
        TestUtils.assertFileNotContains(api,
                "_owned_api_client",
                "def close(self) -> None:");
        TestUtils.assertFileNotContains(rest, "def close(self) -> None:");
    }

    @Test( description = "test src-layout with setuptools" )
    public void testSrcLayoutSetuptools() throws IOException {
        PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.additionalProperties().put(CodegenConstants.SOURCE_FOLDER, "src");
        final String output = generateFiles(codegen, "src/test/resources/3_0/generic.yaml");

        final Path setup = Paths.get(output, "setup.py");
        assertFileContains(setup, "package_dir={\"\": \"src\"}", "packages=find_packages(where=\"src\", exclude=");
    }

    @Test( description = "test src-layout with poetry1" )
    public void testSrcLayoutPoetry() throws IOException {
        PythonClientCodegen codegen = new PythonClientCodegen();
        codegen.additionalProperties().put(CodegenConstants.SOURCE_FOLDER, "src");
        codegen.additionalProperties().put("poetry1", true);
        final String output = generateFiles(codegen, "src/test/resources/3_0/generic.yaml");

        final Path pyproject = Paths.get(output, "pyproject.toml");
        assertFileContains(pyproject, "{ include = \"openapi_client\", from = \"src\" },", "include = [\"src/openapi_client/py.typed\"]", "\"src/openapi_client\",");
    }
}
