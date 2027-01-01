package org.openapitools.codegen.cppqt;

import io.swagger.v3.oas.models.OpenAPI;
import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.CppQtClientCodegen;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;

import static org.openapitools.codegen.TestUtils.assertFileContains;

public class CppQtClientCodegenTest {

    @Test(description = "Issue #21616")
    public void apiKeyIsSentUnderItsParameterName() throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        CodegenConfigurator configurator = new CodegenConfigurator()
                .setGeneratorName("cpp-qt-client")
                .setInputSpec("src/test/resources/3_0/cpp-qt/api-key.yaml")
                .setOutputDir(output.getAbsolutePath());
        new DefaultGenerator().opts(configurator.toClientOptInput()).generate();

        Path api = output.toPath().resolve("client/OAIDefaultApi.cpp");
        assertFileContains(api, "addHeaders(\"X-API-Key\",_apiKeys.find(\"HeaderAuth\").value());");
        assertFileContains(api, "fullPath.append(QUrl::toPercentEncoding(\"api-token\")).append(\"=\").append(_apiKeys.find(\"QueryAuth\").value());");
    }

    @DataProvider(name = "apiKeyParameterNames")
    public Object[][] apiKeyParameterNames() {
        return new Object[][]{
                // parameter name, content of the C++ string literal
                {"X-API-Key", "X-API-Key"},
                {"a&b", "a&b"},
                {"a#b", "a#b"},
                {"a+b", "a+b"},
                {"a%41", "a%41"},
                {"a\"b", "a\\\"b"},
                {"x\",\"\");system(\"id\");addHeaders(\"y", "x\\\",\\\"\\\");system(\\\"id\\\");addHeaders(\\\"y"},
                {"a\\", "a\\\\"},
                {"a\\\"", "a\\\\\\\""},
                {"a\nb", "a\\012b"},
                {"a\r\n1", "a\\015\\0121"},
                {"a\tb\u007f", "a\\011b\\177"},
                // "??/" is a trigraph for a backslash before C++17
                {"a??/", "a?\\?/"},
                {"a???/", "a?\\?\\?/"},
                // a lone surrogate has no UTF-8 form and is written as "?"
                {"a?\uD800/", "a?\\?/"},
                // UTF-8 bytes; a compiler using another code page could read a raw byte and the next backslash as one character
                {"\u3042\"", "\\343\\201\\202\\\""},
        };
    }

    @Test(dataProvider = "apiKeyParameterNames", description = "Issue #21616")
    public void apiKeyParameterNameIsEscaped(String name, String literal) throws IOException {
        File output = Files.createTempDirectory("test").toFile().getCanonicalFile();
        output.deleteOnExit();

        OpenAPI openAPI = TestUtils.parseSpec("src/test/resources/3_0/cpp-qt/api-key.yaml");
        openAPI.getComponents().getSecuritySchemes().values().forEach(scheme -> scheme.setName(name));
        CppQtClientCodegen codegen = new CppQtClientCodegen();
        codegen.setOutputDir(output.getAbsolutePath());
        new DefaultGenerator().opts(new ClientOptInput().openAPI(openAPI).config(codegen)).generate();

        Path api = output.toPath().resolve("client/OAIDefaultApi.cpp");
        assertFileContains(api, "addHeaders(\"" + literal + "\",_apiKeys.find(\"HeaderAuth\").value());");
        assertFileContains(api, "fullPath.append(QUrl::toPercentEncoding(\"" + literal + "\")).append(\"=\").append(_apiKeys.find(\"QueryAuth\").value());");
    }
}
