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

import jakarta.json.bind.Jsonb;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.config.GlobalSettings;
import org.testng.annotations.AfterClass;
import org.testng.annotations.BeforeClass;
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
import java.util.Map;

import static org.openapitools.codegen.TestUtils.newTempFolder;
import static org.testng.Assert.assertEquals;

public class JavaOkHttpJsonbDollarPropertiesTest {
    private URLClassLoader loader;
    private Jsonb jsonb;
    private Jsonb plainJsonb;
    private Class<?> plain;

    @BeforeClass
    public void generateClient() throws Exception {
        Path output = newTempFolder();
        Path classes = Files.createDirectory(output.resolve("classes"));
        CodegenConfigurator config = new CodegenConfigurator()
                .setGeneratorName("java")
                .setLibrary("okhttp")
                .addAdditionalProperty("serializationLibrary", "jsonb")
                .setInputSpec("src/test/resources/3_0/java/okhttp-jsonb-dollar-properties.yaml")
                .setOutputDir(output.toString())
                .addGlobalProperty("models", "")
                .addGlobalProperty("modelDocs", "false")
                .addGlobalProperty("modelTests", "false")
                .addGlobalProperty("supportingFiles", "JSON.java,AbstractOpenApiSchema.java");

        // Compile the generated JSON-B configuration together with its registered model adapters.
        List<String> args = new ArrayList<>(List.of("--release", "8", "-proc:none",
                "-classpath", System.getProperty("java.class.path"), "-d", classes.toString()));
        try {
            new DefaultGenerator().opts(config.toClientOptInput()).generate().stream()
                    .filter(file -> file.getName().endsWith(".java"))
                    .forEach(file -> args.add(file.getPath()));
        } finally {
            GlobalSettings.reset();
        }
        ByteArrayOutputStream diagnostics = new ByteArrayOutputStream();
        assertEquals(ToolProvider.getSystemJavaCompiler().run(null, diagnostics, diagnostics, args.toArray(new String[0])),
                0, diagnostics.toString(StandardCharsets.UTF_8));

        loader = new URLClassLoader(new URL[]{classes.toUri().toURL()}, getClass().getClassLoader());
        Class<?> json = loader.loadClass("org.openapitools.client.JSON");
        jsonb = (Jsonb) json.getMethod("getJsonb").invoke(null);
        plainJsonb = (Jsonb) json.getMethod("getPlainJsonb").invoke(null);
        plain = loader.loadClass("org.openapitools.client.model.Plain");
    }

    @AfterClass
    public void closeClient() throws Exception {
        jsonb.close();
        plainJsonb.close();
        loader.close();
    }

    @Test
    public void testDollarTypeAndTypeRemainDistinct() throws Exception {
        Object value = plain.getConstructor().newInstance();
        plain.getMethod("$type", String.class).invoke(value, "tag");
        plain.getMethod("type", String.class).invoke(value, "ordinary");

        String wire = jsonb.toJson(value);
        assertEquals(jsonb.fromJson(wire, Map.class), Map.of("$type", "tag", "type", "ordinary"));
        Object restored = jsonb.fromJson(wire, plain);
        assertEquals(plain.getMethod("get$Type").invoke(restored), "tag");
        assertEquals(plain.getMethod("getType").invoke(restored), "ordinary");
    }

    @Test
    public void testReadOnlyDollarIdRoundTrip() throws Exception {
        Object value = plain.getConstructor(String.class).newInstance("id-1");
        String wire = jsonb.toJson(value);
        assertEquals(jsonb.fromJson(wire, Map.class), Map.of("$id", "id-1"));
        Object restored = jsonb.fromJson(wire, plain);
        assertEquals(plain.getMethod("get$Id").invoke(restored), "id-1");
    }

    @Test
    public void testDollarPropertiesOnHierarchyRoot() throws Exception {
        // The root binds through plain JSON-B. Use a value different from the constructor default.
        Class<?> animal = loader.loadClass("org.openapitools.client.model.Animal");
        Object value = jsonb.fromJson("{\"$type\":\"creature\",\"$label\":\"friend\"}", animal);
        assertEquals(value.getClass(), animal);
        assertEquals(animal.getMethod("get$Type").invoke(value), "creature");
        assertEquals(animal.getMethod("get$Label").invoke(value), "friend");
        String wire = jsonb.toJson(value, animal);
        assertEquals(jsonb.fromJson(wire, Map.class), Map.of("$type", "creature", "$label", "friend"));
    }

    @DataProvider
    public Object[][] declaredTypes() {
        return new Object[][]{{"Animal"}, {"Dog"}};
    }

    @Test(dataProvider = "declaredTypes")
    public void testDollarDiscriminatorRoundTrip(String declaredType) throws Exception {
        Class<?> type = loader.loadClass("org.openapitools.client.model." + declaredType);
        Class<?> dog = loader.loadClass("org.openapitools.client.model.Dog");
        Object value = jsonb.fromJson("{\"$type\":\"Dog\",\"breed\":\"collie\"}", type);
        assertEquals(value.getClass(), dog);

        String wire = jsonb.toJson(value, type);
        Object restored = jsonb.fromJson(wire, type);
        assertEquals(jsonb.fromJson(wire, Map.class), Map.of("$type", "Dog", "breed", "collie"));
        assertEquals(restored.getClass(), dog);
        assertEquals(type.getMethod("get$Type").invoke(restored), "Dog");
        assertEquals(dog.getMethod("getBreed").invoke(restored), "collie");
    }
}
