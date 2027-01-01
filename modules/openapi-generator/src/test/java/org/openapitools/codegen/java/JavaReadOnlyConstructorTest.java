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

import org.openapitools.codegen.CodegenConstants;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.java.JavaClientCodegenTest.Library;
import org.openapitools.codegen.java.JavaClientCodegenTest.Serializer;
import org.openapitools.codegen.languages.features.BeanValidationFeatures;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import javax.tools.ToolProvider;
import java.io.ByteArrayOutputStream;
import java.io.File;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Iterator;
import java.util.List;
import java.util.Set;

import static org.assertj.core.api.Assertions.assertThat;
import static org.openapitools.codegen.TestUtils.newTempFolder;
import static org.openapitools.codegen.languages.JavaClientCodegen.*;

public class JavaReadOnlyConstructorTest {
    private static final String MODEL_PACKAGE = "org.openapitools.client.model";

    @DataProvider
    public Iterator<Object[]> clients() {
        List<Object[]> clients = new ArrayList<>();
        for (Library library : Library.values()) {
            for (Serializer serializer : library.supportedSerializers) {
                clients.add(new Object[]{"java", library.value, serializer});
            }
        }
        clients.add(new Object[]{"java", FEIGN_HC5, Serializer.JACKSON});
        clients.add(new Object[]{"java", FEIGN_HC5, Serializer.GSON});
        clients.add(new Object[]{"java", RETROFIT_2, Serializer.JACKSON});
        // Only JSON-B generates the read-only constructor in Helidon.
        clients.add(new Object[]{"java-helidon-client", "mp", Serializer.JSONB});
        clients.add(new Object[]{"java-helidon-client", "se", Serializer.JSONB});
        return clients.iterator();
    }

    @DataProvider
    public Iterator<Object[]> constructorOptions() {
        List<Object[]> cases = new ArrayList<>();
        clients().forEachRemaining(client -> {
            String library = (String) client[1];
            // MicroProfile and okhttp force openApiNullable off. Helidon JSON-B uses plain fields.
            boolean supportsNullable = client[2] != Serializer.JSONB && !MICROPROFILE.equals(library) && !OKHTTP.equals(library);
            boolean supportsJackson3 = client[2] == Serializer.JACKSON && Set.of(NATIVE, APACHE, JERSEY3,
                    OKHTTP, REST_ASSURED, MICROPROFILE, RESTCLIENT, RESTTEMPLATE, WEBCLIENT).contains(library);
            for (boolean nullable : supportsNullable ? List.of(false, true) : List.of(false)) {
                cases.add(new Object[]{client[0], library, client[2], nullable, false});
                if (supportsJackson3) {
                    cases.add(new Object[]{client[0], library, client[2], nullable, true});
                }
            }
        });
        return cases.iterator();
    }

    @Test(dataProvider = "clients")
    public void testInheritedReadOnlyProperty(String generator, String library, Serializer serializer) throws Exception {
        try (URLClassLoader loader = compileModels("issue_19537", generator, library, serializer, false, false)) {
            Class<?> parent = loader.loadClass(MODEL_PACKAGE + ".ActivityItem");
            Class<?> child = loader.loadClass(MODEL_PACKAGE + ".CustomFieldActivityItem");
            assertThat(child.getSuperclass()).isEqualTo(parent);
            Object value = child.getConstructor(String.class).newInstance("member");
            assertThat(parent.getMethod("getTargetMember").invoke(value)).isEqualTo("member");
            assertThat(child.getMethods()).noneMatch(method -> method.getName().equals("targetMember"));
        }
    }

    @Test(dataProvider = "constructorOptions")
    public void testMultilevelReadOnlyConstructor(String generator, String library, Serializer serializer,
                                                 boolean nullable, boolean jackson3) throws Exception {
        try (URLClassLoader loader = compileModels("issue_19537_multilevel", generator, library, serializer, nullable, jackson3)) {
            Class<?> event = loader.loadClass(MODEL_PACKAGE + ".Event");
            Class<?> change = loader.loadClass(MODEL_PACKAGE + ".Change");
            Class<?> field = loader.loadClass(MODEL_PACKAGE + ".FieldChange");
            assertThat(field.getSuperclass()).isEqualTo(change);
            assertThat(change.getSuperclass()).isEqualTo(event);

            Object middle = change.getConstructor(Integer.class, String.class, String.class, Long.class)
                    .newInstance(3, "custom", "member", 42L);
            assertThat(event.getMethod("getKind").invoke(middle)).isEqualTo("custom");
            assertThat(event.getMethod("getTarget").invoke(middle)).isEqualTo("member");
            assertThat(event.getMethod("getTimestamp").invoke(middle)).isEqualTo(42L);

            // FieldChange redeclares target as writable, so it has no corresponding constructor parameter.
            var constructor = field.getConstructor(String.class, String.class, Long.class, Integer.class);
            Object value = constructor.newInstance("edited", "custom", 123L, 7);
            assertThat(event.getMethod("getKind").invoke(value)).isEqualTo("custom");
            assertThat(event.getMethod("getTimestamp").invoke(value)).isEqualTo(123L);
            assertThat(change.getMethod("getSequence").invoke(value)).isEqualTo(7);
            assertThat(field.getMethod("getDetail").invoke(value)).isEqualTo("edited");
            // Delegating to super must preserve the library's no-arg discriminator initialization.
            Object defaults = field.getConstructor().newInstance();
            Object category = change.getMethod("getCategory").invoke(value);
            assertThat(category).isEqualTo(change.getMethod("getCategory").invoke(defaults));
            if (OKHTTP_GSON.equals(library) || OKHTTP.equals(library)) {
                assertThat(category).isEqualTo("FieldChange");
            }
            if (NATIVE.equals(library)) {
                assertThat(field.getMethod("actor", String.class).invoke(value, "alice")).isSameAs(value);
            }
            Object empty = constructor.newInstance(null, null, null, 0);
            assertThat(event.getMethod("getKind").invoke(empty)).isNull();
            assertThat(event.getMethod("getTimestamp").invoke(empty)).isNull();
            assertThat(field.getMethod("getDetail").invoke(empty)).isNull();
        }
    }

    private static URLClassLoader compileModels(String fixture, String generator, String library, Serializer serializer,
                                                boolean nullable, boolean jackson3) throws Exception {
        Path output = newTempFolder();
        CodegenConfigurator config = new CodegenConfigurator()
                .setGeneratorName(generator).setLibrary(library).setModelPackage(MODEL_PACKAGE)
                .setInputSpec("src/test/resources/3_0/java/" + fixture + ".yaml")
                .setOutputDir(output.toString())
                .addGlobalProperty(CodegenConstants.MODELS, "")
                .addGlobalProperty(CodegenConstants.MODEL_DOCS, "false")
                .addGlobalProperty(CodegenConstants.MODEL_TESTS, "false")
                .addAdditionalProperty(CodegenConstants.SERIALIZATION_LIBRARY, serializer.toString())
                .addAdditionalProperty(OPENAPI_NULLABLE, nullable)
                .addAdditionalProperty(SUPPORT_URL_QUERY, false)
                .addAdditionalProperty(BeanValidationFeatures.USE_BEANVALIDATION, false);
        if (NATIVE.equals(library)) {
            config.addAdditionalProperty(USE_JAKARTA_EE, true);
        }
        if (MICROPROFILE.equals(library)) {
            config.addAdditionalProperty(MICROPROFILE_REST_CLIENT_VERSION, "3.0");
        }
        if (jackson3) {
            config.addAdditionalProperty(USE_JACKSON_3, true);
            if (Set.of(RESTCLIENT, RESTTEMPLATE, WEBCLIENT).contains(library)) {
                config.addAdditionalProperty(USE_SPRING_BOOT4, true);
            }
        }

        // Compile the actual hierarchy without the HTTP runtime. The test classpath supplies JSR-305.
        List<String> args = new ArrayList<>(List.of("-proc:none", "-classpath", System.getProperty("java.class.path"),
                "-d", output.toString()));
        for (File file : new DefaultGenerator().opts(config.toClientOptInput()).generate()) {
            if (file.getName().endsWith(".java")) {
                String source = Files.readString(file.toPath())
                        .replaceAll("(?m)^@(?:javax|jakarta)\\.annotation\\.Generated\\(.*\\)$", "")
                        .replace("@jakarta.annotation.Nullable", "@javax.annotation.Nullable")
                        .replace("@jakarta.annotation.Nonnull", "@javax.annotation.Nonnull");
                args.add(Files.writeString(output.resolve(file.getName()), source).toString());
            }
        }
        args.add(Files.writeString(output.resolve("JSON.java"),
                "package org.openapitools.client;\n"
                + "public class JSON {\n"
                + "  public static com.google.gson.Gson getGson() { return new com.google.gson.Gson(); }\n"
                + "  public static jakarta.json.bind.Jsonb getJsonb() { return jakarta.json.bind.JsonbBuilder.create(); }\n"
                + "  public static jakarta.json.bind.Jsonb getPlainJsonb() { return getJsonb(); }\n"
                + "  public static void registerDiscriminator(Class<?> type, String property, java.util.Map<String, Class<?>> mappings) {}\n"
                + "}\n").toString());
        ByteArrayOutputStream diagnostics = new ByteArrayOutputStream();
        int result = ToolProvider.getSystemJavaCompiler().run(null, diagnostics, diagnostics, args.toArray(new String[0]));
        assertThat(result).as("%s/%s/%s%n%s", generator, library, serializer, diagnostics.toString(StandardCharsets.UTF_8)).isZero();
        return new URLClassLoader(new URL[]{output.toUri().toURL()}, JavaReadOnlyConstructorTest.class.getClassLoader());
    }
}
