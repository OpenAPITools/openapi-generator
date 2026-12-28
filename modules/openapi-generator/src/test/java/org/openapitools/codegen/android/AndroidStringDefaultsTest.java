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

import com.google.gson.Gson;
import com.google.gson.JsonElement;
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
import java.lang.reflect.Method;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;

public class AndroidStringDefaultsTest {

    @DataProvider
    public Object[][] androidClientLibraries() {
        return new Object[][] {{"httpclient"}, {"volley"}};
    }

    @Test(dataProvider = "androidClientLibraries")
    public void testNprStringDefault(String library) throws Exception {
        try (URLClassLoader loader = compileModels(library, "2_0/java/android-npr-string-default.yaml")) {
            Class<?> document = loader.loadClass("org.openapitools.client.model.CollectionDocument");
            Method version = document.getMethod("getVersion");
            Object value = document.getConstructor().newInstance();
            assertThat(version.invoke(value)).isEqualTo("1.0");

            Gson gson = new Gson();
            String json = gson.toJson(value);
            assertThat(JsonParser.parseString(json)).isEqualTo(JsonParser.parseString("{\"version\":\"1.0\"}"));
            assertThat(version.invoke(gson.fromJson(json, document))).isEqualTo("1.0");
            assertThat(version.invoke(gson.fromJson("{\"version\":\"2.0\"}", document))).isEqualTo("2.0");
        }
    }

    @Test(dataProvider = "androidClientLibraries")
    public void testStringDefaults(String library) throws Exception {
        try (URLClassLoader loader = compileModels(library, "3_0/java/android-string-defaults.yaml")) {
            Class<?> type = loader.loadClass("org.openapitools.client.model.StringDefaults");
            Object value = type.getConstructor().newInstance();
            assertThat(type.getMethod("getMissing").invoke(value)).isNull();

            Gson gson = new Gson();
            JsonElement expected = gson.toJsonTree(Map.of(
                    "label", "ordinary", "empty", "", "nullText", "null", "trueText", "true",
                    "escaped", "\"quoted\" \\path\n\t\u2603", "count", 42, "enabled", true));
            String json = gson.toJson(value);
            assertThat(JsonParser.parseString(json)).isEqualTo(expected);
            assertThat(gson.toJsonTree(gson.fromJson(json, type))).isEqualTo(expected);
        }
    }

    private static URLClassLoader compileModels(String library, String spec) throws Exception {
        Path output = TestUtils.newTempFolder();
        CodegenConfigurator config = new CodegenConfigurator()
                .setGeneratorName("android")
                .setLibrary(library)
                .setInputSpec("src/test/resources/" + spec)
                .setOutputDir(output.toString())
                .addGlobalProperty(CodegenConstants.MODELS, "")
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
        return new URLClassLoader(new URL[]{output.toUri().toURL()}, AndroidStringDefaultsTest.class.getClassLoader());
    }
}
