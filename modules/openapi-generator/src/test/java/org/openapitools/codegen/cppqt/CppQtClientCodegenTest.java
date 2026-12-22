package org.openapitools.codegen.cppqt;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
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
        assertFileContains(api, "fullPath.append(\"api-token=\").append(_apiKeys.find(\"QueryAuth\").value());");
    }
}
