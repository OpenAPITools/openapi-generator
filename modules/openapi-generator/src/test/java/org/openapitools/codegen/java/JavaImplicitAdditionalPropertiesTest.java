/*
 * Copyright 2026 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at http://www.apache.org/licenses/LICENSE-2.0
 */
package org.openapitools.codegen.java;

import com.fasterxml.jackson.databind.ObjectMapper;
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
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

import static org.assertj.core.api.Assertions.assertThat;
import static org.openapitools.codegen.TestUtils.newTempFolder;
import static org.openapitools.codegen.languages.JavaClientCodegen.*;
import static org.testng.Assert.assertEquals;

/** Regression coverage for #20139, including libraries whose explicit maps extend HashMap. */
public class JavaImplicitAdditionalPropertiesTest {
    private static final String PACKAGE = "org.openapitools.client.model.";
    private static final Set<String> MAP_PARENT = Set.of(APACHE, RESTEASY, RETROFIT_2, REST_ASSURED, GOOGLE_API_CLIENT, VERTX);

    @DataProvider
    public Object[] jacksonClients() {
        return new Object[]{APACHE, RESTEASY, RETROFIT_2, REST_ASSURED, GOOGLE_API_CLIENT, VERTX,
                JERSEY2, JERSEY3, NATIVE, RESTTEMPLATE, RESTCLIENT, WEBCLIENT, FEIGN, FEIGN_HC5, MICROPROFILE, OKHTTP};
    }

    @Test(dataProvider = "jacksonClients")
    public void jacksonCapturesUnknownKeysWithoutRenamingDeclaredProperties(String library) throws Exception {
        Path output = newTempFolder();
        generate(output, library, false);
        try (URLClassLoader loader = compileModels(output)) {
            checkRoundTrip(loader, "JsonWebKey", "kid", "");
            checkRoundTrip(loader, "FieldConflict", "additionalProperties", "2");
            checkRoundTrip(loader, "SnakeCaseConflict", "additional_properties", "2");
            checkRoundTrip(loader, "MappedConflict", "mapped", "2");
            checkRoundTrip(loader, "MultipleConflicts", "additionalProperties", "3");
            checkRoundTrip(loader, "MethodConflict", "getAdditionalProperty", "2");
            if (MAP_PARENT.contains(library)) {
                Class<?> type = loader.loadClass(PACKAGE + "StringModel");
                Object model = type.getConstructor().newInstance();
                type.getMethod("putAdditionalProperty", String.class, String.class).invoke(model, "extra", "text");
                assertThat(copy(model)).isInstanceOf(HashMap.class).isEqualTo(model);
            }
        }
    }

    @Test(dataProvider = "recordsLibraries", dataProviderClass = JavaClientCodegenTest.class)
    public void implicitMapIsARecordComponent(String library) throws Exception {
        Path output = newTempFolder();
        generate(output, library, true);
        Path models = output.resolve("src/main/java/org/openapitools/client/model");
        assertThat(models.resolve("FieldConflict.java")).content()
                .contains("public record FieldConflict(", "Map<String, Object> additionalProperties2", "@JsonAnySetter", "@JsonAnyGetter");
        if (Runtime.version().feature() >= 17) {
            try (URLClassLoader loader = compileModels(output)) {
                checkRoundTrip(loader, "FieldConflict", "additionalProperties", "2");
                Class<?> type = loader.loadClass(PACKAGE + "JsonWebKey");
                Object key = type.getConstructor(String.class, Map.class).newInstance("A", null);
                assertThat(type.getMethod("additionalProperties").invoke(key)).isEqualTo(Map.of());
            }
        }
    }

    private void generate(Path output, String library, boolean records) {
        new DefaultGenerator().opts(new CodegenConfigurator()
                .setGeneratorName("java").setLibrary(library)
                .setInputSpec("src/test/resources/3_1/java/issue_20139.yaml")
                .setOutputDir(output.toString())
                .addAdditionalProperty("serializationLibrary", "jackson")
                .addAdditionalProperty("disallowAdditionalPropertiesIfNotPresent", false)
                .addAdditionalProperty("generateBuilders", !records)
                .addAdditionalProperty("useRecords", records)
                .addAdditionalProperty("supportUrlQuery", false)
                .addNameMapping("mapped", "additionalProperties")
                .addGlobalProperty("models", "").addGlobalProperty("modelDocs", "false").addGlobalProperty("modelTests", "false")
                .toClientOptInput()).generate();
    }

    private URLClassLoader compileModels(Path output) throws Exception {
        Path models = output.resolve("src/main/java/org/openapitools/client/model");
        List<String> args = new ArrayList<>(List.of("-proc:none", "-classpath", System.getProperty("java.class.path"),
                "-d", output.toString()));
        try (var sources = Files.newDirectoryStream(models, "*.java")) {
            for (Path source : sources) {
                // Compile just the models, without the client runtime or the Java EE / Jakarta annotations.
                String code = Files.readString(source)
                        .replace("import org.openapitools.client.JSON;", "")
                        .replaceAll("(?m)^@(?:javax|jakarta)\\.annotation\\.Generated\\(.*\\)$", "")
                        .replace("@jakarta.annotation.Nullable", "").replace("@javax.annotation.Nullable", "");
                args.add(Files.writeString(source, code).toString());
            }
        }
        ByteArrayOutputStream errors = new ByteArrayOutputStream();
        int result = ToolProvider.getSystemJavaCompiler().run(null, errors, errors, args.toArray(new String[0]));
        assertEquals(result, 0, errors.toString(StandardCharsets.UTF_8));
        return new URLClassLoader(new URL[]{output.toUri().toURL()}, getClass().getClassLoader());
    }

    private void checkRoundTrip(ClassLoader loader, String name, String declared, String suffix) throws Exception {
        ObjectMapper mapper = new ObjectMapper();
        Class<?> type = loader.loadClass(PACKAGE + name);
        String fields = "\"" + declared + "\":\"label\"";
        if ("MultipleConflicts".equals(name)) {
            fields += ",\"additionalProperties2\":\"second\"";
        }
        String json = "{" + fields + ",\"extra\":{\"nested\":[1,true]},\"customValue\":null}";
        Object model = mapper.readValue(json, type);
        assertThat(type.getMethod("getAdditionalProperty" + suffix, String.class).invoke(model, "extra"))
                .isEqualTo(Map.of("nested", List.of(1, true)));
        assertThat(mapper.readTree(mapper.writeValueAsString(model))).isEqualTo(mapper.readTree(json));
        assertThat(model).isNotEqualTo(mapper.readValue("{" + fields + "}", type));
        // Some client templates do not offer a builder.
        if (Arrays.stream(type.getMethods()).anyMatch(method -> method.getName().equals("toBuilder"))) {
            assertThat(copy(model)).isEqualTo(model).hasSameHashCodeAs(model);
        }
    }

    private Object copy(Object model) throws Exception {
        Object builder = model.getClass().getMethod("toBuilder").invoke(model);
        return builder.getClass().getMethod("build").invoke(builder);
    }
}
