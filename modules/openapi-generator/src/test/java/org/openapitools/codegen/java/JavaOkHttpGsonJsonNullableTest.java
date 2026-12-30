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
import java.util.stream.Stream;

import static org.openapitools.codegen.TestUtils.newTempFolder;
import static org.testng.Assert.*;

public class JavaOkHttpGsonJsonNullableTest {
    private static final String PATCH = "bugs/issue_21504.yaml";

    private Path generate(String spec, Boolean nullable) throws Exception {
        Path output = newTempFolder();
        CodegenConfigurator config = new CodegenConfigurator().setGeneratorName("java")
                .setInputSpec("src/test/resources/" + spec).setOutputDir(output.toString());
        if (nullable != null) {
            config.setLibrary("okhttp-gson").addAdditionalProperty("openApiNullable", nullable);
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
        runClient(generate(PATCH, null), "NullableAdapter");
    }
}
