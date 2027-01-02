/*
 * Copyright 2026 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at http://www.apache.org/licenses/LICENSE-2.0
 */
package org.openapitools.codegen.java.helidon;

import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import javax.tools.ToolProvider;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.Callable;
import java.util.stream.Stream;

import static org.assertj.core.api.Assertions.assertThat;
import static org.openapitools.codegen.TestUtils.newTempFolder;

public class JavaHelidonNullableTest {
    private static final String FIXTURE = "src/test/resources/3_0/helidon/nullable/";
    private static final String CLIENT = "src/main/java/org/openapitools/client/";

    @DataProvider
    public Object[][] configurations() {
        List<Object[]> rows = new ArrayList<>();
        for (String library : List.of("mp", "se")) {
            for (String version : List.of("3.2.7", "4.0.11")) {
                for (String serializer : List.of("jackson", "jsonb")) {
                    rows.add(new Object[]{library, version, serializer, true});
                    rows.add(new Object[]{library, version, serializer, false});
                }
            }
        }
        return rows.toArray(new Object[0][]);
    }

    @Test(dataProvider = "configurations")
    public void nullableModels(String library, String version, String serializer, boolean nullable) throws Exception {
        Path output = newTempFolder();
        CodegenConfigurator config = client(library, output, FIXTURE + "client.yaml")
                .addAdditionalProperty("helidonVersion", version)
                .addAdditionalProperty("serializationLibrary", serializer)
                .addAdditionalProperty("openApiNullable", nullable);
        new DefaultGenerator().opts(config.toClientOptInput()).generate();

        Path models = output.resolve(CLIENT + "model");
        String pom = Files.readString(output.resolve("pom.xml"));
        if (nullable && serializer.equals("jackson")) {
            assertThat(pom).contains("jackson-databind-nullable");
            compileAndCheck(models, output);
        } else {
            assertThat(pom).doesNotContain("jackson-databind-nullable");
            assertThat(models.resolve("Patch.java")).content().contains("private String nickname;");
            if (serializer.equals("jsonb")) {
                assertThat(pom).doesNotContain("jackson");
                if (library.equals("se")) {
                    assertThat(pom).contains(version.startsWith("3.") ? "helidon-media-jsonb" : "helidon-http-media-jsonb");
                }
            }
            try (Stream<Path> sources = Files.walk(output.resolve(CLIENT))) {
                for (Path source : sources.filter(p -> p.toString().endsWith(".java")).toArray(Path[]::new)) {
                    assertThat(source).content().doesNotContain("JsonNullable", "org.openapitools.jackson");
                    if (serializer.equals("jsonb")) {
                        assertThat(source).content().doesNotContain("com.fasterxml.jackson");
                    }
                }
            }
        }
    }

    @Test
    public void nullableByDefaultForSwaggerAndTypeUnions() throws IOException {
        for (String spec : List.of("2_0", "3_1")) {
            for (String library : List.of("mp", "se")) {
                Path output = newTempFolder();
                new DefaultGenerator().opts(client(library, output, "src/test/resources/" + spec + "/helidon/nullable.yaml")
                        .toClientOptInput()).generate();
                assertThat(output.resolve(CLIENT + "model/Patch.java")).content()
                        .contains("private Integer id;", "JsonNullable<String> getNickname_JsonNullable()")
                        .doesNotContain("getId_JsonNullable");
            }
        }
    }

    private static CodegenConfigurator client(String library, Path output, String spec) {
        return new CodegenConfigurator().setGeneratorName("java-helidon-client").setLibrary(library)
                .setInputSpec(spec).setOutputDir(output.toString())
                .addGlobalProperty("apiTests", "false").addGlobalProperty("modelTests", "false")
                .addGlobalProperty("apiDocs", "false").addGlobalProperty("modelDocs", "false");
    }

    private static void compileAndCheck(Path models, Path output) throws Exception {
        // Compile a typed caller alongside the actual sources, including all referenced and inherited models.
        List<String> args = new ArrayList<>(List.of("-proc:none", "-classpath", System.getProperty("java.class.path"),
                "-d", output.toString(), FIXTURE + "ModelChecks.java"));
        try (Stream<Path> files = Files.list(models)) {
            files.filter(p -> p.toString().endsWith(".java")).map(Path::toString).forEach(args::add);
        }
        ByteArrayOutputStream diagnostics = new ByteArrayOutputStream();
        int result = ToolProvider.getSystemJavaCompiler().run(null, diagnostics, diagnostics, args.toArray(new String[0]));
        assertThat(result).as("%s", diagnostics.toString(StandardCharsets.UTF_8)).isZero();
        try (URLClassLoader loader = new URLClassLoader(new URL[]{output.toUri().toURL()}, JavaHelidonNullableTest.class.getClassLoader())) {
            Callable<?> checks = (Callable<?>) loader.loadClass("ModelChecks").getConstructor().newInstance();
            checks.call();
        }
    }
}
