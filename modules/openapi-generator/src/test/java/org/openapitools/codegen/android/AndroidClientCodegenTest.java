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

package org.openapitools.codegen.android;

import com.google.gson.Gson;
import com.google.gson.JsonParser;
import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.TestUtils;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.AndroidClientCodegen;
import org.testng.Assert;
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

public class AndroidClientCodegenTest {

    @DataProvider
    public Object[][] variableNames() {
        return new Object[][] {
                {"name", "name"},
                {"$name", "$name"},
                {"$Name", "$name"},
                {"foo$bar", "foo$bar"},
                {"nam$$e", "nam$$e"},
                {"$$field", "$$field"},
                {"$123", "$123"},
                {"$", "value"},
                {"user-name", "userName"},
                {"user_name", "userName"},
                {"user.id", "userId"},
                {"user@id", "userid"},
                {"na$me?", "na$me"},
                {"a\u2603b", "ab"},
                {"NAME", "NAME"},
                {"class", "_class"},
                {"return", "_return"},
                {"42items", "_42items"}
        };
    }

    @Test(dataProvider = "variableNames")
    public void testVariableAndParameterNames(String input, String expected) {
        AndroidClientCodegen codegen = new AndroidClientCodegen();
        Assert.assertEquals(codegen.toVarName(input), expected);
        Assert.assertEquals(codegen.toParamName(input), expected);
    }

    @DataProvider
    public Object[][] androidClientLibraries() {
        return new Object[][] {{"volley"}, {"httpclient"}};
    }

    @Test(dataProvider = "androidClientLibraries")
    public void testAndroidDollarProperties(String library) throws Exception {
        Path output = TestUtils.newTempFolder();
        CodegenConfigurator config = new CodegenConfigurator()
                .setGeneratorName("android")
                .setLibrary(library)
                .setInputSpec("src/test/resources/3_0/java/android-dollar-properties.yaml")
                .setOutputDir(output.toString())
                .addGlobalProperty(CodegenConstants.MODELS, "")
                .addGlobalProperty(CodegenConstants.MODEL_TESTS, "false")
                .addGlobalProperty(CodegenConstants.MODEL_DOCS, "false");
        List<String> args = new ArrayList<>(List.of("-proc:none", "-classpath", System.getProperty("java.class.path"),
                "-d", output.toString()));
        new DefaultGenerator().opts(config.toClientOptInput()).generate().stream()
                .filter(file -> file.getName().endsWith(".java"))
                .forEach(file -> args.add(file.getAbsolutePath()));
        ByteArrayOutputStream diagnostics = new ByteArrayOutputStream();
        int result = ToolProvider.getSystemJavaCompiler().run(null, diagnostics, diagnostics, args.toArray(String[]::new));
        Assert.assertEquals(result, 0, diagnostics.toString(StandardCharsets.UTF_8));

        Gson gson = new Gson();
        try (URLClassLoader loader = new URLClassLoader(new URL[]{output.toUri().toURL()}, getClass().getClassLoader())) {
            Class<?> plain = loader.loadClass("org.openapitools.client.model.PlainItem");
            String json = "{\"$type\":\"plain\",\"type\":\"task\",\"foo$bar\":\"one\",\"nam$$e\":\"two\"}";
            Object item = gson.fromJson(json, plain);
            assertThat(plain.getMethod("get$Type").invoke(item)).isEqualTo("plain");
            assertThat(plain.getMethod("getType").invoke(item)).isEqualTo("task");
            assertThat(JsonParser.parseString(gson.toJson(item))).isEqualTo(JsonParser.parseString(json));

            Class<?> parent = loader.loadClass("org.openapitools.client.model.BaseWorkItem");
            Class<?> child = loader.loadClass("org.openapitools.client.model.IssueWorkItem");
            Class<?> type = loader.loadClass("org.openapitools.client.model.WorkItemType");
            assertThat(child.getSuperclass()).isEqualTo(parent);
            Object issue = child.getConstructor().newInstance();
            parent.getMethod("set$Type", String.class).invoke(issue, "IssueWorkItem");
            Object workType = type.getConstructor().newInstance();
            type.getMethod("setName", String.class).invoke(workType, "Development");
            child.getMethod("setType", type).invoke(issue, workType);

            assertThat(parent.getMethod("get$Type").invoke(issue)).isEqualTo("IssueWorkItem");
            assertThat(child.getMethod("getType").invoke(issue)).isSameAs(workType);
        }
    }

    @Test
    public void testModelAndOperationNames() {
        AndroidClientCodegen codegen = new AndroidClientCodegen();
        Assert.assertEquals(codegen.toModelName("name"), "Name");
        Assert.assertEquals(codegen.toModelName("$name"), "Name");
        Assert.assertEquals(codegen.toModelName("nam#e"), "Name");
        Assert.assertEquals(codegen.toModelName("$another-fake?"), "AnotherFake");
        Assert.assertEquals(codegen.toOperationId("get$pet"), "getpet");
        Assert.assertEquals(codegen.toOperationId("class"), "callClass");
    }

    @Test
    public void testInitialConfigValues() throws Exception {
        final AndroidClientCodegen codegen = new AndroidClientCodegen();
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.HIDE_GENERATION_TIMESTAMP), Boolean.TRUE);
        Assert.assertTrue(codegen.isHideGenerationTimestamp());
        Assert.assertEquals(codegen.modelPackage(), "org.openapitools.client.model");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.MODEL_PACKAGE), "org.openapitools.client.model");
        Assert.assertEquals(codegen.apiPackage(), "org.openapitools.client.api");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.API_PACKAGE), "org.openapitools.client.api");
        Assert.assertEquals(codegen.getInvokerPackage(), "org.openapitools.client");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.INVOKER_PACKAGE), "org.openapitools.client");
    }

    @Test
    public void testSettersForConfigValues() throws Exception {
        final AndroidClientCodegen codegen = new AndroidClientCodegen();
        codegen.setModelPackage("xx.yyyyyyyy.model");
        codegen.setApiPackage("xx.yyyyyyyy.api");
        codegen.setInvokerPackage("xx.yyyyyyyy.invoker");
        codegen.processOpts();

        Assert.assertEquals(codegen.modelPackage(), "xx.yyyyyyyy.model");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.MODEL_PACKAGE), "xx.yyyyyyyy.model");
        Assert.assertEquals(codegen.apiPackage(), "xx.yyyyyyyy.api");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.API_PACKAGE), "xx.yyyyyyyy.api");
        Assert.assertEquals(codegen.getInvokerPackage(), "xx.yyyyyyyy.invoker");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.INVOKER_PACKAGE), "xx.yyyyyyyy.invoker");
    }

    @Test
    public void testAdditionalPropertiesPutForConfigValues() throws Exception {
        final AndroidClientCodegen codegen = new AndroidClientCodegen();
        codegen.additionalProperties().put(CodegenConstants.MODEL_PACKAGE, "xyz.yyyyy.mmmmm.model");
        codegen.additionalProperties().put(CodegenConstants.API_PACKAGE, "xyz.yyyyy.aaaaa.api");
        codegen.additionalProperties().put(CodegenConstants.INVOKER_PACKAGE, "xyz.yyyyy.iiii.invoker");
        codegen.processOpts();

        Assert.assertEquals(codegen.modelPackage(), "xyz.yyyyy.mmmmm.model");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.MODEL_PACKAGE), "xyz.yyyyy.mmmmm.model");
        Assert.assertEquals(codegen.apiPackage(), "xyz.yyyyy.aaaaa.api");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.API_PACKAGE), "xyz.yyyyy.aaaaa.api");
        Assert.assertEquals(codegen.getInvokerPackage(), "xyz.yyyyy.iiii.invoker");
        Assert.assertEquals(codegen.additionalProperties().get(CodegenConstants.INVOKER_PACKAGE), "xyz.yyyyy.iiii.invoker");
    }

    @Test
    public void testHideGenerationTimestampDisabled() throws Exception {
        final AndroidClientCodegen codegen = new AndroidClientCodegen();
        codegen.additionalProperties().put("hideGenerationTimestamp", false);
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get("hideGenerationTimestamp"), Boolean.FALSE);
        Assert.assertFalse(codegen.isHideGenerationTimestamp());
    }

    @Test
    public void testHideGenerationTimestampEnabled() throws Exception {
        final AndroidClientCodegen codegen = new AndroidClientCodegen();
        codegen.additionalProperties().put("hideGenerationTimestamp", true);
        codegen.processOpts();

        Assert.assertEquals(codegen.additionalProperties().get("hideGenerationTimestamp"), Boolean.TRUE);
        Assert.assertTrue(codegen.isHideGenerationTimestamp());
    }
}
