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

import com.google.common.io.Closer;
import org.apache.commons.io.file.PathUtils;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.DataProvider;

import javax.tools.JavaCompiler;
import javax.tools.ToolProvider;
import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.IOException;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.stream.Collectors;

import static org.openapitools.codegen.CodegenConstants.*;
import static org.openapitools.codegen.languages.JavaClientCodegen.OKHTTP;
import static org.openapitools.codegen.languages.JavaClientCodegen.OKHTTP_GSON;
import static org.openapitools.codegen.languages.JavaClientCodegen.SERIALIZATION_LIBRARY_GSON;
import static org.testng.Assert.assertEquals;
import static org.testng.Assert.assertNotNull;

/** Compile complete client models with their generated serialization support, without building the HTTP client. */
public final class JavaClientModelTestSupport {
    private JavaClientModelTestSupport() {
    }

    @DataProvider
    public static Object[][] okhttpGsonClients() {
        return new Object[][]{{OKHTTP_GSON}, {OKHTTP}};
    }

    static CodegenConfigurator models(String spec, String library, String serializer, String... supportingFiles) {
        CodegenConfigurator config = new CodegenConfigurator()
                .setGeneratorName("java")
                .setLibrary(library)
                .setInputSpec(spec)
                .addAdditionalProperty(SERIALIZATION_LIBRARY, serializer)
                .addAdditionalProperty(HIDE_GENERATION_TIMESTAMP, true)
                .addGlobalProperty(MODELS, "")
                .addGlobalProperty(MODEL_TESTS, "false")
                .addGlobalProperty(MODEL_DOCS, "false");
        if (supportingFiles.length > 0) {
            config.addGlobalProperty(SUPPORTING_FILES, String.join(",", supportingFiles));
        }
        return config;
    }

    /** Owns the fixtures, generated sources and compiled classes for one test invocation. */
    static final class Workspace implements AutoCloseable {
        private final Closer resources = Closer.create();
        final Path root;

        Workspace() throws IOException {
            root = Files.createTempDirectory("java-client-models-");
            // Closer releases resources in reverse order, even if a class loader fails to close.
            resources.register(() -> PathUtils.deleteDirectory(root));
        }

        List<Path> okhttpGsonModels(String spec, String library) throws IOException {
            return generate(models(spec, library, SERIALIZATION_LIBRARY_GSON,
                    "JSON.java", "AbstractOpenApiSchema.java", "ApiException.java"));
        }

        List<Path> generate(CodegenConfigurator config) throws IOException {
            config.setOutputDir(Files.createTempDirectory(root, "generated-").toString());
            return new DefaultGenerator().opts(config.toClientOptInput()).generate().stream()
                    .filter(file -> file.getName().endsWith(".java"))
                    .map(File::toPath)
                    .collect(Collectors.toList());
        }

        ClassLoader compile(Collection<Path> sources, String... probes) throws IOException {
            JavaCompiler compiler = ToolProvider.getSystemJavaCompiler();
            assertNotNull(compiler, "Compiling generated models requires a JDK");
            Path output = Files.createTempDirectory(root, "classes-");
            // The clients target Java 8. Its API includes javax.annotation.Generated.
            List<String> args = new ArrayList<>(List.of("--release", "8", "-proc:none", "-encoding", "UTF-8",
                    "-classpath", System.getProperty("java.class.path"), "-d", output.toString()));
            sources.forEach(source -> args.add(source.toString()));
            for (int i = 0; i < probes.length; i++) {
                args.add(Files.writeString(output.resolve("Probe" + i + ".java"), probes[i]).toString());
            }
            ByteArrayOutputStream diagnostics = new ByteArrayOutputStream();
            int result = compiler.run(null, diagnostics, diagnostics, args.toArray(new String[0]));
            assertEquals(result, 0, diagnostics.toString(StandardCharsets.UTF_8));
            return resources.register(new URLClassLoader(new URL[]{output.toUri().toURL()},
                    JavaClientModelTestSupport.class.getClassLoader()));
        }

        @Override
        public void close() throws IOException {
            resources.close();
        }
    }

    static Object read(String json, Class<?> model) throws ReflectiveOperationException {
        return model.getMethod("fromJson", String.class).invoke(null, json);
    }

    static String write(Object model) throws ReflectiveOperationException {
        return (String) model.getClass().getMethod("toJson").invoke(model);
    }
}
