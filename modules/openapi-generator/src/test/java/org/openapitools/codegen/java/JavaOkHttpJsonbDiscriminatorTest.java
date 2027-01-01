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

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import jakarta.json.bind.Jsonb;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.config.GlobalSettings;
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

import static org.assertj.core.api.Assertions.assertThat;
import static org.openapitools.codegen.TestUtils.newTempFolder;
import static org.openapitools.codegen.languages.AbstractJavaCodegen.CAMEL_CASE_DOLLAR_SIGN;

public class JavaOkHttpJsonbDiscriminatorTest {
    @Test
    public void testInheritedDiscriminatorRoundTrip() throws Exception {
        Path output = newTempFolder();
        Path classes = Files.createDirectory(output.resolve("classes"));
        CodegenConfigurator config = new CodegenConfigurator()
                .setGeneratorName("java")
                .setLibrary("okhttp")
                .addAdditionalProperty("serializationLibrary", "jsonb")
                // Isolate dispatch from Yasson treating the field and get$Type() as different properties.
                .addAdditionalProperty(CAMEL_CASE_DOLLAR_SIGN, true)
                .setInputSpec("src/test/resources/3_0/java/okhttp-jsonb-inherited-discriminator.yaml")
                .setOutputDir(output.toString())
                .addGlobalProperty("models", "")
                .addGlobalProperty("modelDocs", "false")
                .addGlobalProperty("modelTests", "false")
                .addGlobalProperty("supportingFiles", "JSON.java,AbstractOpenApiSchema.java");

        // Compile the actual JSON-B configuration and the adapters registered for both hierarchy levels.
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
        int result = ToolProvider.getSystemJavaCompiler().run(null, diagnostics, diagnostics, args.toArray(new String[0]));
        assertThat(result).as(diagnostics.toString(StandardCharsets.UTF_8)).isZero();

        // WatchFolder has its own deserializer because it has a child. Only IssueFolder's
        // deserializer can also return IssueFolder itself or its other child, Project.
        try (URLClassLoader loader = new URLClassLoader(new URL[]{classes.toUri().toURL()}, getClass().getClassLoader())) {
            Class<?> folder = loader.loadClass("org.openapitools.client.model.IssueFolder");
            Class<?> watch = loader.loadClass("org.openapitools.client.model.WatchFolder");
            Class<?> star = loader.loadClass("org.openapitools.client.model.StarWatchFolder");
            Class<?> project = loader.loadClass("org.openapitools.client.model.Project");
            Class<?> json = loader.loadClass("org.openapitools.client.JSON");
            String watchJson = "{\"$type\":\"WatchFolder\",\"id\":\"W\",\"owner\":\"alice\"}";
            String starJson = "{\"$type\":\"StarWatchFolder\",\"id\":\"S\",\"owner\":\"bob\",\"color\":\"blue\"}";
            try (Jsonb plain = (Jsonb) json.getMethod("getPlainJsonb").invoke(null);
                 Jsonb jsonb = (Jsonb) json.getMethod("getJsonb").invoke(null)) {
                assertRoundTrip(jsonb, folder, folder, "{\"$type\":\"IssueFolder\",\"id\":\"F\"}");
                assertRoundTrip(jsonb, folder, watch, watchJson);
                assertRoundTrip(jsonb, watch, watch, watchJson);
                assertRoundTrip(jsonb, folder, star, starJson);
                assertRoundTrip(jsonb, watch, star, starJson);
                assertRoundTrip(jsonb, folder, project, "{\"$type\":\"Project\",\"id\":\"P\",\"key\":\"API\"}");
            }
        }
    }

    private static void assertRoundTrip(Jsonb jsonb, Class<?> declared, Class<?> concrete, String json)
            throws Exception {
        Object original = jsonb.fromJson(json, declared);
        assertThat(original).isExactlyInstanceOf(concrete);
        String serialized = jsonb.toJson(original, declared);
        assertThat(serialized).containsOnlyOnce("\"$type\"");
        ObjectMapper mapper = new ObjectMapper();
        JsonNode expected = mapper.readTree(json);
        assertThat(mapper.readTree(serialized)).isEqualTo(expected);

        Object restored = jsonb.fromJson(serialized, declared);
        assertThat(restored).isExactlyInstanceOf(concrete).isEqualTo(original);
        assertThat(declared.getMethod("get$Type").invoke(restored)).isEqualTo(expected.get("$type").asText());
        assertThat(declared.getMethod("getId").invoke(restored)).isEqualTo(expected.get("id").asText());
    }
}
