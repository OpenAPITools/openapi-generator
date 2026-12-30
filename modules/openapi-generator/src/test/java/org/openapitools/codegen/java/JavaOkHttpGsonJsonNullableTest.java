/*
 * Copyright 2026 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at http://www.apache.org/licenses/LICENSE-2.0
 */
package org.openapitools.codegen.java;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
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
import java.util.stream.Stream;

import static org.openapitools.codegen.TestUtils.newTempFolder;
import static org.testng.Assert.*;

public class JavaOkHttpGsonJsonNullableTest {
    private static final String PATCH = "bugs/issue_21504.yaml";

    private Path generate(String spec, Map<String, Object> options) throws Exception {
        Path output = newTempFolder();
        CodegenConfigurator config = new CodegenConfigurator().setGeneratorName("java")
                .setInputSpec("src/test/resources/" + spec).setOutputDir(output.toString());
        if (!options.isEmpty()) {
            config.setLibrary("okhttp-gson").setAdditionalProperties(options);
        }
        new DefaultGenerator().opts(config.toClientOptInput()).generate();
        return output;
    }

    // Compile the client together with a caller so changes to the public model API are covered too.
    private void runClient(Path output, String caller) throws Exception {
        List<String> args = new ArrayList<>(List.of("--release", "8", "-proc:none", "-d", output.toString(),
                "-classpath", System.getProperty("java.class.path"),
                "src/test/resources/3_0/java/okhttp-gson/" + caller + ".java"));
        try (Stream<Path> sources = Files.walk(output.resolve("src/main/java"))) {
            sources.filter(p -> p.toString().endsWith(".java")).map(Path::toString).forEach(args::add);
        }
        ByteArrayOutputStream diagnostics = new ByteArrayOutputStream();
        assertEquals(ToolProvider.getSystemJavaCompiler().run(null, diagnostics, diagnostics, args.toArray(String[]::new)),
                0, diagnostics.toString(StandardCharsets.UTF_8));
        try (URLClassLoader loader = new URLClassLoader(new URL[]{output.toUri().toURL()}, getClass().getClassLoader())) {
            loader.loadClass(caller).getMethod("run").invoke(null);
        }
    }

    @Test
    public void nullableFieldAdapter() throws Exception {
        runClient(generate(PATCH, Map.of()), "NullableAdapter");
    }

    @Test
    public void patchBody() throws Exception {
        runClient(generate(PATCH, Map.of()), "PatchRequest");
        runClient(generate("bugs/issue_21504_30.yaml", Map.of("openApiNullable", true)), "PatchRequest");
    }

    @Test
    public void nestedAndDefaultValues() throws Exception {
        for (boolean reflection : List.of(false, true)) {
            runClient(generate("bugs/issue_17919.yaml", Map.of("defaultToEmptyContainer", "?map?",
                    "useReflectionEqualsHashCode", reflection)), "NullableModels");
        }
    }

    @Test
    public void disabled() throws Exception {
        Path output = generate(PATCH, Map.of("openApiNullable", false));
        for (String file : List.of("pom.xml", "build.gradle", "build.sbt", "src/main/java/org/openapitools/client/JSON.java",
                "src/main/java/org/openapitools/client/model/UpdateUserByIdRequest.java")) {
            String content = Files.readString(output.resolve(file));
            assertFalse(content.contains("jackson-databind-nullable"), file);
            assertFalse(content.contains("JsonNullable"), file);
            assertFalse(content.contains("NullableAdapterFactory"), file);
        }
        runClient(output, "DisabledNullable");
    }
}
