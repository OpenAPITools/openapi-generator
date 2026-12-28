/*
 * Copyright 2026 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package org.openapitools.codegen.android;

import com.google.gson.JsonParser;
import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.config.GlobalSettings;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import javax.tools.ToolProvider;
import java.io.ByteArrayOutputStream;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;

public class AndroidJsonUtilTest {

    @DataProvider
    public Object[][] androidClientLibraries() {
        return new Object[][] {{"httpclient"}, {"volley"}};
    }

    @Test(dataProvider = "androidClientLibraries")
    public void testJsonUtilWithErrorModel(String library) throws Exception {
        try (URLClassLoader loader = compileModelAndJsonUtil(library)) {
            Class<?> error = loader.loadClass("org.openapitools.client.model.Error");
            Class<?> jsonUtil = loader.loadClass("org.openapitools.client.JsonUtil");
            String json = "{\"code\":400,\"text\":\"Bad request\"}";
            Object value = jsonUtil.getMethod("deserializeToObject", String.class, Class.class).invoke(null, json, error);
            assertThat(value).isInstanceOf(error);

            String serialized = (String) jsonUtil.getMethod("serialize", Object.class).invoke(null, value);
            assertThat(JsonParser.parseString(serialized)).isEqualTo(JsonParser.parseString(json));
            List<?> errors = (List<?>) jsonUtil.getMethod("deserializeToList", String.class, Class.class)
                    .invoke(null, "[" + serialized + "]", error);
            assertThat(errors).hasSize(1);
            assertThat(errors.get(0)).isInstanceOf(error);
            assertThat(error.getMethod("getCode").invoke(errors.get(0))).isEqualTo(400);
        }
    }

    private static URLClassLoader compileModelAndJsonUtil(String library) throws Exception {
        Path output = TestUtils.newTempFolder();
        CodegenConfigurator config = new CodegenConfigurator()
                .setGeneratorName("android")
                .setLibrary(library)
                .setInputSpec("src/test/resources/2_0/java/android-npr-error.yaml")
                .setOutputDir(output.toString())
                .addGlobalProperty(CodegenConstants.MODELS, "")
                .addGlobalProperty(CodegenConstants.SUPPORTING_FILES, "JsonUtil.java")
                .addGlobalProperty(CodegenConstants.MODEL_TESTS, "false")
                .addGlobalProperty(CodegenConstants.MODEL_DOCS, "false");
        List<String> args = new ArrayList<>(List.of("-proc:none", "-classpath", System.getProperty("java.class.path"),
                "-d", output.toString()));
        try {
            new DefaultGenerator().opts(config.toClientOptInput()).generate().stream()
                    .filter(file -> file.getName().endsWith(".java"))
                    .forEach(file -> args.add(file.getAbsolutePath()));
        } finally {
            GlobalSettings.reset();
        }

        ByteArrayOutputStream diagnostics = new ByteArrayOutputStream();
        int result = ToolProvider.getSystemJavaCompiler().run(null, diagnostics, diagnostics, args.toArray(String[]::new));
        assertThat(result).as("%s%n%s", library, diagnostics.toString(StandardCharsets.UTF_8)).isZero();
        return new URLClassLoader(new URL[]{output.toUri().toURL()}, AndroidJsonUtilTest.class.getClassLoader());
    }
}
