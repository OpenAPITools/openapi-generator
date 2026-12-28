package org.openapitools.codegen.python;

import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.List;

public class PythonFastapiCodegenTest {
    @Test
    public void testAdditionalPropertiesPutForConfigValues() throws Exception {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final String IMPL_PKG = "impl_package";
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("python-fastapi")
                .setPackageName("nodesc")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .setInputSpec("src/test/resources/3_1/nodesc.yaml")
                .addAdditionalProperty(CodegenConstants.FASTAPI_IMPLEMENTATION_PACKAGE, IMPL_PKG);

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileExists(Paths.get(output.getAbsolutePath(), "/src", "/nodesc", IMPL_PKG, "__init__.py"));
        TestUtils.assertFileContains(Paths.get(output + "/src/nodesc/apis/nodesc_api.py"),
                "import nodesc." + IMPL_PKG + "\n");
    }

    @Test
    public void testExternalImplementationPackage() throws Exception {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        // A fully qualified package living outside the generated one, owned by the user
        final String EXTERNAL_IMPL_PKG = "my_company.handlers";
        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("python-fastapi")
                .setPackageName("nodesc")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .setInputSpec("src/test/resources/3_1/nodesc.yaml")
                .addAdditionalProperty(CodegenConstants.FASTAPI_IMPLEMENTATION_PACKAGE, EXTERNAL_IMPL_PKG)
                .addAdditionalProperty(CodegenConstants.USE_EXTERNAL_IMPLEMENTATION_PACKAGE, true);

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        // Imported as-is, not prefixed with the package name
        final String apiFile = output + "/src/nodesc/apis/nodesc_api.py";
        TestUtils.assertFileContains(Paths.get(apiFile), "import " + EXTERNAL_IMPL_PKG + "\n");
        TestUtils.assertFileContains(Paths.get(apiFile), "ns_pkg = " + EXTERNAL_IMPL_PKG + "\n");
        TestUtils.assertFileNotContains(Paths.get(apiFile), "nodesc." + EXTERNAL_IMPL_PKG);

        // Nothing is generated in a package the generator does not own
        TestUtils.assertFileNotExists(Paths.get(output.getAbsolutePath(), "/src", "/nodesc", "impl", "__init__.py"));
        TestUtils.assertFileNotExists(Paths.get(output.getAbsolutePath(), "/src", "/my_company", "/handlers", "__init__.py"));
        TestUtils.assertFileNotExists(Paths.get(output.getAbsolutePath(), "/src", "/nodesc", "/my_company", "/handlers", "__init__.py"));
    }

    @Test
    public void testEndpointSpecsWithoutDescription() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("python-fastapi")
                .setPackageName("nodesc")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .setInputSpec("src/test/resources/3_1/nodesc.yaml");

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileContains(Paths.get(output + "/src/nodesc/apis/nodesc_api.py"),
                "return await BaseNodescApi.subclasses[0]().nodesc()\n");
        TestUtils.assertFileContains(Paths.get(output + "/src/nodesc/apis/desc_api.py"),
                "return await BaseDescApi.subclasses[0]().desc()\n");
    }

    @Test
    public void testNoAdditionalSlashesInQueryRegex() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("python-fastapi")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .setInputSpec("src/test/resources/3_1/issue_19823.yaml");

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileContains(Paths.get(output + "/src/openapi_server/apis/default_api.py"),
                "r\"^[a-zA-Z0-9]+[a-zA-Z0-9\\.\\-_]*[a-zA-Z0-9]+$\"",
                "regex=r\"^key=[a-z]+&value=[0-9]+$\"");
    }

    @Test
    public void testStringEnumQueryParameterDefaultsAreQuoted() throws IOException {
        // Regression for https://github.com/OpenAPITools/openapi-generator/issues/23774
        // Repro spec: src/test/resources/3_0/parameter-test-spec.yaml (query_default_enum, etc.)
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("python-fastapi")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .setInputSpec("src/test/resources/3_0/parameter-test-spec.yaml");

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        final String apiFile = output + "/src/openapi_server/apis/default_api.py";
        TestUtils.assertFileContains(Paths.get(apiFile),
                "= Query('available', description=\"query default\", alias=\"query_default\"),");
        TestUtils.assertFileContains(Paths.get(apiFile),
                "= Query('B', description=\"query default enum\", alias=\"query_default_enum\"),");
        TestUtils.assertFileContains(Paths.get(apiFile),
                "= Header('B', description=\"header default enum\"),");
        TestUtils.assertFileContains(Paths.get(apiFile),
                "= Cookie('B', description=\"cookie default enum\"),");
        TestUtils.assertFileNotContains(Paths.get(apiFile), "= Query(B, description=\"query default enum\"");
        TestUtils.assertFileNotContains(Paths.get(apiFile), "= Header(B, description=\"header default enum\"");
        TestUtils.assertFileNotContains(Paths.get(apiFile), "= Cookie(B, description=\"cookie default enum\"");
    }

    @Test
    public void testRegexPatternCheckedForArrayItems() throws IOException {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("python-fastapi")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .setInputSpec("src/test/resources/3_1/issue_23102.yaml");

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        TestUtils.assertFileContains(Paths.get(output + "/src/openapi_server/models/test_object.py"),
                "raise ValueError(r\"must validate the regular expression /^[A-Z0-9_\\- ]+$/\")");
    }

    @Test
    public void testBinaryResponseUsesBytesNotFile() throws IOException {
        // Regression for https://github.com/OpenAPITools/openapi-generator/issues/20775
        // Repro: src/test/resources/3_0/issue_20775.yaml
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("python-fastapi")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .setInputSpec("src/test/resources/3_0/issue_20775.yaml");

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        final String apiFile = output + "/src/openapi_server/apis/resource_api.py";
        final String baseApiFile = output + "/src/openapi_server/apis/resource_api_base.py";

        TestUtils.assertFileContains(Paths.get(apiFile), "-> bytes");
        TestUtils.assertFileContains(Paths.get(apiFile), "\"model\": bytes");
        TestUtils.assertFileNotContains(Paths.get(apiFile), "-> file");
        TestUtils.assertFileNotContains(Paths.get(apiFile), "\"model\": file");

        TestUtils.assertFileContains(Paths.get(baseApiFile), "-> bytes");
        TestUtils.assertFileNotContains(Paths.get(baseApiFile), "-> file");
    }

    @Test
    public void testNestedContainers() throws Exception {
        File output = Files.createTempDirectory("test").toFile();
        output.deleteOnExit();

        final CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("python-fastapi")
                .setPackageName("nested")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .setInputSpec("src/test/resources/3_0/python-fastapi/nested-containers.yaml");

        DefaultGenerator generator = new DefaultGenerator();
        List<File> files = generator.opts(configurator.toClientOptInput()).generate();
        files.forEach(File::deleteOnExit);

        final Path model = Paths.get(output + "/src/nested/models/shape.py");
        // Models are converted at every level
        TestUtils.assertFileContains(model,
                "[[Point.from_dict(_v) if _v is not None else None for _v in _v] if _v is not None else None for _v in _v]",
                "[[_v.to_dict() if _v is not None else None for _v in _v] if _v is not None else None for _v in _v]",
                "{_k: Point.from_dict(_v) if _v is not None else None for _k, _v in _v.items()}");
        // Enums are passed on, also if the property is missing
        TestUtils.assertFileContains(model,
                "\"aa_enum\": obj.get(\"aa_enum\"),",
                "\"m_enum\": obj.get(\"m_enum\"),");
        TestUtils.assertFileNotContains(model, "Color.from_dict", "list.from_dict", "dict.from_dict", "List[Point].from_dict");
    }
}
