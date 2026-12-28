package org.openapitools.codegen.c;

import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.Test;

import java.io.File;
import java.nio.file.Path;

public class CLibcurlClientCodegenTest {

    @Test(description = "array request bodies are sent as JSON arrays and freed once (issue #21793)")
    public void arrayRequestBody() throws Exception {
        File output = TestUtils.newTempFolder().toFile();
        ClientOptInput input = new CodegenConfigurator()
                .setGeneratorName("c")
                .setInputSpec("src/test/resources/3_0/c/array_request_body.yaml")
                .setOutputDir(output.getAbsolutePath().replace("\\", "/"))
                .toClientOptInput();
        new DefaultGenerator().opts(input).generate();

        Path api = output.toPath().resolve("api/UserAPI.c");
        TestUtils.assertFileContains(api,
                "localVarItemJSON_user = cJSON_CreateArray();",
                "cJSON *localVar_user = user_convertToJSON(userBodyListEntry->data);",
                "cJSON *localVar_request_body = cJSON_CreateString(request_bodyBodyListEntry->data);");
        // items belong to the array, so only the array may be deleted
        TestUtils.assertFileNotContains(api,
                "cJSON_AddArrayToObject",
                "cJSON_Delete(localVarSingleItemJSON_",
                "cJSON_Delete(localVar_",
                " _convertToJSON(");
    }
}
