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
package org.openapitools.codegen.java;

import com.fasterxml.jackson.databind.ObjectMapper;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.media.StringSchema;
import org.openapitools.codegen.ClientOptInput;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import javax.tools.ToolProvider;
import java.io.ByteArrayOutputStream;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

import static org.openapitools.codegen.TestUtils.newTempFolder;
import static org.testng.Assert.*;

public class JavaInheritedInlineEnumTest {

    @DataProvider
    public Object[][] regionProperties() {
        return new Object[][]{
                {true, false},  // only the inherited enum
                {true, true},   // the enum and a local property
                {false, false}  // plain string control
        };
    }

    @Test(dataProvider = "regionProperties")
    public void testRestClientEquality(boolean inlineEnum, boolean withLabel) throws Exception {
        Path output = newTempFolder();
        ClientOptInput input = new CodegenConfigurator()
                .setGeneratorName("java")
                .setLibrary("restclient")
                .addAdditionalProperty("serializationLibrary", "jackson")
                .setInputSpec("src/test/resources/3_0/java/inherited-inline-enum.yaml")
                .setOutputDir(output.toString())
                .toClientOptInput();
        Schema<?> westSchema = input.getOpenAPI().getComponents().getSchemas().get("West");
        Schema<?> properties = westSchema.getAllOf().get(1);
        if (!inlineEnum) {
            properties.addProperty("region", new StringSchema());
        }
        if (withLabel) {
            properties.addProperty("label", new StringSchema());
        }
        new DefaultGenerator().opts(input).generate();

        try (URLClassLoader loader = compileModels(output)) {
            Class<?> base = loader.loadClass("org.openapitools.client.model.Base");
            Class<?> west = loader.loadClass("org.openapitools.client.model.West");
            assertSame(west.getSuperclass(), base);
            if (inlineEnum) {
                Class<?> region = base.getDeclaredField("region").getType();
                assertTrue(region.isEnum());
                assertSame(region.getDeclaringClass(), base);
                assertSame(west.getMethod("getRegion").getDeclaringClass(), base);
                assertSame(west.getMethod("setRegion", region).getDeclaringClass(), base);
                expectThrows(NoSuchFieldException.class, () -> west.getDeclaredField("region"));
            } else {
                assertSame(west.getDeclaredField("region").getType(), String.class);
            }

            ObjectMapper mapper = new ObjectMapper();
            Object first = mapper.readValue("{\"kind\":\"West\",\"region\":\"A\"}", base);
            assertSame(first.getClass(), west);
            Object copy = mapper.readValue(mapper.writeValueAsBytes(first), base);
            assertEquals(west.getMethod("getRegion").invoke(copy).toString(), "A");
            assertEquals(first, copy);
            assertEquals(first.hashCode(), copy.hashCode());
            assertNotEquals(first, mapper.readValue("{\"kind\":\"West\",\"region\":\"B\"}", base));
            assertFalse(first.equals(null));
            assertFalse(first.equals(new Object()));
            if (withLabel) {
                west.getMethod("setLabel", String.class).invoke(copy, "local");
                assertNotEquals(first, copy);
                assertNotEquals(first.hashCode(), copy.hashCode());
            }
        }
    }

    private URLClassLoader compileModels(Path output) throws Exception {
        Path models = output.resolve("src/main/java/org/openapitools/client/model");
        List<String> args = new ArrayList<>(List.of("-proc:none", "-classpath", System.getProperty("java.class.path"),
                "-d", output.toString()));
        for (String file : List.of("Base.java", "East.java", "West.java")) {
            // The generator test classpath lacks the Jakarta annotations used by RestClient.
            String source = Files.readString(models.resolve(file))
                    .replaceAll("(?m)^@jakarta\\.annotation\\.Generated\\(.*\\)\\R", "")
                    .replace("@jakarta.annotation.Nullable", "")
                    .replace("@jakarta.annotation.Nonnull", "");
            args.add(Files.writeString(output.resolve(file), source).toString());
        }
        ByteArrayOutputStream diagnostics = new ByteArrayOutputStream();
        int result = ToolProvider.getSystemJavaCompiler().run(null, diagnostics, diagnostics, args.toArray(new String[0]));
        assertEquals(result, 0, diagnostics.toString(StandardCharsets.UTF_8));
        return new URLClassLoader(new URL[]{output.toUri().toURL()}, getClass().getClassLoader());
    }
}
