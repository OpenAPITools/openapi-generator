/*
 * Copyright 2026 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at http://www.apache.org/licenses/LICENSE-2.0
 */
package org.openapitools.codegen.java;

import com.fasterxml.jackson.annotation.JsonInclude;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.media.ArraySchema;
import io.swagger.v3.oas.models.media.ComposedSchema;
import io.swagger.v3.oas.models.media.ObjectSchema;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.media.StringSchema;
import org.openapitools.codegen.CodegenConfigLoader;
import org.openapitools.codegen.CodegenModel;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.JavaPlayFrameworkCodegen;
import org.openapitools.codegen.languages.JavaClientCodegen;
import org.openapitools.jackson.nullable.JsonNullableModule;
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
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;

import static org.assertj.core.api.Assertions.assertThat;
import static org.openapitools.codegen.TestUtils.newTempFolder;
import static org.openapitools.codegen.languages.AbstractJavaCodegen.APPLY_SCHEMA_DEFAULTS_TO_MODEL_FIELDS;

public class JavaModelDefaultsTest {
    static CodegenConfigurator config(String generator, Boolean enabled) {
        CodegenConfigurator config = new CodegenConfigurator().setGeneratorName(generator)
                .setInputSpec("src/test/resources/3_0/java/model-schema-defaults.yaml")
                .addAdditionalProperty("hideGenerationTimestamp", true);
        if (enabled != null) {
            config.addAdditionalProperty(APPLY_SCHEMA_DEFAULTS_TO_MODEL_FIELDS, enabled);
        }
        return config;
    }

    static Map<String, Path> generate(CodegenConfigurator config) {
        return new DefaultGenerator().opts(config.setOutputDir(newTempFolder().toString()).toClientOptInput())
                .generate().stream().map(java.io.File::toPath)
                .filter(p -> p.toString().endsWith(".java"))
                .collect(Collectors.toMap(p -> p.getFileName().toString(), p -> p, (a, b) -> a));
    }

    static String order(CodegenConfigurator config) throws IOException {
        return Files.readString(generate(config).get("Order.java"));
    }

    @DataProvider
    public Object[][] servers() {
        return new Object[][]{{"java-dubbo"}, {"java-inflector"}, {"java-pkmst"}, {"java-play-framework"},
                {"java-undertow-server"}, {"java-vertx"}, {"java-vertx-web"}, {"java-microprofile"},
                {"jaxrs-cxf"}, {"jaxrs-cxf-extended"}, {"jaxrs-cxf-cdi"}, {"jaxrs-jersey"}, {"jaxrs-resteasy"},
                {"jaxrs-resteasy-eap"}, {"jaxrs-spec"}, {"java-msf4j"}};
    }

    @Test(dataProvider = "servers")
    public void serverDefaults(String generator) throws IOException {
        String baseline = order(config(generator, true));
        assertThat(baseline).contains("complete = false;", "priority = 7;");
        assertThat(order(config(generator, null))).isEqualTo(baseline);
        String disabled = order(config(generator, false));
        assertThat(disabled).doesNotContain("complete = false;", "priority = 7;",
                "limit = 42;", "detail = \"initial\"", "codes = new LinkedHashSet<>(Arrays.asList(12))");
        assertThat(inclusionAnnotations(disabled)).isEqualTo(inclusionAnnotations(baseline));
    }

    private List<String> inclusionAnnotations(String model) {
        return model.lines().filter(line -> line.contains("@JsonInclude")).collect(Collectors.toList());
    }

    @DataProvider
    public Object[][] libraries() {
        return new JavaClientCodegen().supportedLibraries().keySet().stream()
                .map(library -> new Object[]{library}).toArray(Object[][]::new);
    }

    @Test(dataProvider = "libraries")
    public void javaLibraryDefaults(String library) throws IOException {
        String enabled = order(config("java", true).setLibrary(library));
        String disabled = order(config("java", false).setLibrary(library));
        assertThat(order(config("java", null).setLibrary(library))).isEqualTo(disabled);
        assertThat(enabled).contains("complete = false;", "priority = 7;");
        assertThat(disabled).doesNotContain("complete = false;", "priority = 7;", "limit = 42;",
                "detail = \"initial\"", "List<String> tags = new ArrayList", "Arrays.asList(12)");
        if (enabled.contains("JsonInclude.Include.USE_DEFAULTS")) {
            assertThat(disabled).contains("JsonInclude.Include.NON_NULL", "JsonInclude.Include.ALWAYS",
                    "JsonInclude.Include.USE_DEFAULTS");
        }
    }

    @Test
    public void okHttpHonorsExplicitNullInclusion() throws Exception {
        Path source = generate(config("java", null).setLibrary("okhttp")
                .addAdditionalProperty("serializationLibrary", "jackson")
                .addAdditionalProperty("includeIfNull", true)).get("Order.java");
        try (URLClassLoader loader = compile(source.getParent(), source)) {
            Class<?> type = loader.loadClass("org.openapitools.client.model.Order");
            ObjectMapper mapper = new ObjectMapper().setDefaultPropertyInclusion(JsonInclude.Include.NON_NULL);
            JsonNode request = mapper.valueToTree(type.getConstructor().newInstance());
            assertThat(request.path("complete").isNull()).isTrue();
        }
    }

    @Test
    public void jacksonRequestBodies() throws Exception {
        for (String library : List.of("restclient", "resttemplate", "native")) {
            Path source = generate(config("java", false).setLibrary(library)
                    .addAdditionalProperty("supportUrlQuery", false)).get("Order.java");
            try (URLClassLoader loader = compile(source.getParent(), source)) {
                Class<?> type = loader.loadClass("org.openapitools.client.model.Order");
                ObjectMapper mapper = new ObjectMapper().registerModule(new JsonNullableModule());
                Object order = type.getConstructor().newInstance();
                JsonNode unset = mapper.valueToTree(order);
                assertThat(unset.has("priority")).isTrue();
                assertThat(unset.has("note")).isTrue();
                assertThat(unset.has("ordinary")).isTrue();
                for (String field : List.of("complete", "label", "limit", "detail", "tags", "codes", "attributes")) {
                    assertThat(unset.has(field)).as("%s: %s", library, field).isFalse();
                }
                JsonNode values = mapper.readTree("{\"complete\":false,\"label\":\"\",\"limit\":0,\"detail\":null,"
                        + "\"tags\":[],\"codes\":[],\"attributes\":{}}");
                JsonNode request = mapper.valueToTree(mapper.treeToValue(values, type));
                values.fields().forEachRemaining(e -> assertThat(request.get(e.getKey())).isEqualTo(e.getValue()));
                type.getMethod("addTagsItem", String.class).invoke(order, "added");
                type.getMethod("putAttributesItem", String.class, String.class).invoke(order, "name", "value");
                JsonNode items = mapper.valueToTree(order);
                assertThat(items.at("/tags/0").asText()).isEqualTo("added");
                assertThat(items.at("/attributes/name").asText()).isEqualTo("value");
            }
        }
    }

    static URLClassLoader compile(Path root, Path source) throws Exception {
        Path classes = newTempFolder();
        ByteArrayOutputStream diagnostics = new ByteArrayOutputStream();
        int result = ToolProvider.getSystemJavaCompiler().run(null, diagnostics, diagnostics,
                "-proc:none", "--release", "8", "-classpath", System.getProperty("java.class.path"),
                "-sourcepath", root.toString(), "-d", classes.toString(), source.toString());
        assertThat(result).as("%s", diagnostics.toString(StandardCharsets.UTF_8)).isZero();
        return new URLClassLoader(new URL[]{classes.toUri().toURL()}, JavaModelDefaultsTest.class.getClassLoader());
    }

    @Test
    public void springAndCamelRoles() throws IOException {
        for (String library : List.of("spring-boot", "spring-cloud", "spring-http-interface")) {
            String enabled = order(config("spring", true).setLibrary(library));
            String disabled = order(config("spring", false).setLibrary(library));
            assertThat(order(config("spring", null).setLibrary(library)))
                    .isEqualTo("spring-boot".equals(library) ? enabled : disabled);
            assertThat(enabled).contains("complete = false;");
            assertThat(disabled).doesNotContain("complete = false;", "priority = 7;");
            if ("spring-boot".equals(library)) {
                assertThat(inclusionAnnotations(disabled)).isEqualTo(inclusionAnnotations(enabled));
                assertThat(order(config("spring", false).addAdditionalProperty("interfaceOnly", true)))
                        .doesNotContain("@JsonInclude(");
            } else {
                assertThat(disabled).contains("@JsonInclude(JsonInclude.Include.NON_NULL)");
                assertThat(order(config("spring", false).setLibrary(library).addAdditionalProperty("useOptional", true)))
                        .contains("Include.NON_ABSENT", "Optional<Boolean> complete = Optional.empty()");
                assertThat(order(config("spring", false).setLibrary(library).addAdditionalProperty("useRecords", true)))
                        .contains("record Order(", "Include.NON_NULL").doesNotContain("complete = false;");
            }
        }
        assertThat(order(config("java-camel", null))).contains("complete = false;");
        assertThat(order(config("java-camel", false))).doesNotContain("complete = false;", "@JsonInclude(");
    }

    @Test
    public void springClientHonorsExplicitInclusion() throws IOException {
        String library = "spring-cloud";
        assertThat(order(config("spring", false).setLibrary(library)
                .addAdditionalProperty("generateJsonIncludeAnnotations", false))).doesNotContain("@JsonInclude(");
        assertThat(order(config("spring", false).setLibrary(library).addAdditionalProperty("useOptional", true)
                .addAdditionalProperty("generateJsonIncludeAnnotations", true))).contains("Include.NON_ABSENT");
        assertThat(order(config("spring", false).setLibrary(library).addAdditionalProperty("useOptional", true)
                .addAdditionalProperty("generateJsonIncludeAnnotations", true)
                .addAdditionalProperty("optionalNonNullPropertyJsonInclude", "NON_EMPTY")))
                .contains("Include.NON_EMPTY").doesNotContain("Include.NON_ABSENT");
        Path spec = newTempFolder().resolve("overrides.yaml");
        Files.writeString(spec, Files.readString(Path.of("src/test/resources/3_0/java/model-schema-defaults.yaml"))
                .replace("default: false", "default: false, x-jackson-json-include-policy: ALWAYS")
                .replace("default: ''", "default: '', x-jackson-json-include-policy: NONE"));
        String model = order(config("spring", false).setLibrary(library).setInputSpec(spec.toString()));
        assertThat(model).contains("@JsonInclude(JsonInclude.Include.ALWAYS)")
                .doesNotContain("complete = false;", "Include.NONE");
        assertThat(order(config("spring", false).setLibrary(library).setInputSpec(spec.toString())
                .addAdditionalProperty("generateJsonIncludeAnnotations", false)))
                .contains("Include.ALWAYS").doesNotContain("Include.NON_NULL");
    }

    @Test
    public void springApiFirstForwardsExplicitSetting() {
        Path output = newTempFolder();
        new DefaultGenerator().opts(config("spring", false).addAdditionalProperty("apiFirst", true)
                .setOutputDir(output.toString()).toClientOptInput()).generate();
        assertThat(output.resolve("pom.xml")).content()
                .contains("<applySchemaDefaultsToModelFields>false</applySchemaDefaultsToModelFields>");
    }

    @Test
    public void cxfOnlyOmitsUnsetClientDefaults() throws IOException {
        String client = order(config("jaxrs-cxf-client", false));
        assertThat(client).contains("import com.fasterxml.jackson.annotation.JsonInclude;",
                "@JsonInclude(JsonInclude.Include.NON_NULL)", "if (this.tags == null)", "if (this.attributes == null)")
                .doesNotContain("complete = false;", "priority = 7;");
        assertThat(order(config("jaxrs-cxf-client", true))).contains("complete = false;").doesNotContain("@JsonInclude(");
        assertThat(order(config("jaxrs-cxf-client", null))).isEqualTo(client);
        assertThat(order(config("jaxrs-cxf", false))).doesNotContain("@JsonInclude(");
    }

    @Test
    public void jaxrsBuildersKeepParameterDefaults() {
        for (String serializer : List.of("jackson", "jsonb")) {
            Map<String, Path> files = generate(config("jaxrs-spec", false)
                    .addAdditionalProperty("serializationLibrary", serializer)
                    .addAdditionalProperty("generateBuilders", true)
                    .addAdditionalProperty("generateConstructorWithAllArgs", true));
            assertThat(files.get("Order.java")).content().contains("class OrderBuilder", "Boolean complete;")
                    .doesNotContain("complete = false;", "priority = 7;");
            assertThat(files.get("OrdersApi.java")).content().contains("@DefaultValue(\"42\")");
        }
    }

    @Test
    public void helidonDefaults() throws IOException {
        for (String library : List.of("mp", "se")) {
            for (String serializer : List.of("jackson", "jsonb")) {
                for (String role : List.of("server", "client")) {
                    String generator = "java-helidon-" + role;
                    String enabled = order(config(generator, true).setLibrary(library)
                            .addAdditionalProperty("serializationLibrary", serializer));
                    String disabled = order(config(generator, false).setLibrary(library)
                            .addAdditionalProperty("serializationLibrary", serializer));
                    assertThat(order(config(generator, null).setLibrary(library)
                            .addAdditionalProperty("serializationLibrary", serializer))).isEqualTo("client".equals(role) ? disabled : enabled);
                    assertThat(enabled).contains("complete = false;");
                    assertThat(disabled).doesNotContain("complete = false;", "priority = 7;");
                    if ("client".equals(role)) {
                        assertThat(disabled).contains("if (this.tags == null)", "if (this.attributes == null)");
                    }
                    if ("client".equals(role) && "jackson".equals(serializer)) {
                        assertThat(disabled).contains("@JsonInclude(JsonInclude.Include.NON_NULL)");
                    } else {
                        assertThat(inclusionAnnotations(disabled)).isEqualTo(inclusionAnnotations(enabled));
                    }
                }
            }
        }
    }

    @Test
    public void micronautDefaults() throws IOException {
        for (String serializer : List.of("jackson", "micronaut_serde_jackson")) {
            for (String role : List.of("server", "client")) {
                String generator = "java-micronaut-" + role;
                String enabled = order(config(generator, true).addAdditionalProperty("serializationLibrary", serializer));
                String disabled = order(config(generator, false).addAdditionalProperty("serializationLibrary", serializer));
                assertThat(order(config(generator, null).addAdditionalProperty("serializationLibrary", serializer)))
                        .isEqualTo("client".equals(role) ? disabled : enabled);
                assertThat(enabled).contains("complete = false;");
                assertThat(disabled).doesNotContain("complete = false;", "priority = 7;");
                if ("client".equals(role)) {
                    assertThat(disabled).contains("Include.NON_NULL");
                    assertThat(order(config(generator, false).addAdditionalProperty("serializationLibrary", serializer)
                            .addAdditionalProperty("useOptional", true))).contains("Include.NON_ABSENT");
                } else {
                    assertThat(inclusionAnnotations(disabled)).isEqualTo(inclusionAnnotations(enabled));
                }
            }
        }
    }

    @Test
    public void androidPreservesUnrelatedNullsInNestedModels() throws Exception {
        for (String library : List.of("volley", "httpclient")) {
            Map<String, Path> files = generate(config("android", false).setLibrary(library));
            Path source = files.get("JsonUtil.java");
            assertThat(files.get("Order.java")).content().contains("Boolean complete;", "Integer priority;")
                    .doesNotContain(" = ;", " = [];", " = initial;");
            Path sourceRoot = source.getParent().resolve("../../..").normalize();
            try (URLClassLoader loader = compile(sourceRoot, source)) {
                Class<?> json = loader.loadClass("org.openapitools.client.JsonUtil");
                Class<?> orderType = loader.loadClass("org.openapitools.client.model.Order");
                Class<?> selectionType = loader.loadClass("org.openapitools.client.model.Selection");
                Object order = orderType.getConstructor().newInstance();
                Object selection = selectionType.getConstructor().newInstance();
                selectionType.getMethod("setOrder", orderType).invoke(selection, order);
                ObjectMapper mapper = new ObjectMapper();
                var serialize = json.getMethod("serialize", Object.class);
                JsonNode request = mapper.readTree((String) serialize.invoke(null, selection));
                assertThat(request.has("state")).isFalse();
                assertThat(request.at("/order/complete").isMissingNode()).isTrue();
                assertThat(request.at("/order/note").isNull()).isTrue();
                assertThat(request.at("/order/priority").isNull()).isTrue();
                orderType.getMethod("setComplete", Boolean.class).invoke(order, false);
                JsonNode explicit = mapper.readTree((String) serialize.invoke(null, selection));
                assertThat(explicit.at("/order/complete").isBoolean()).isTrue();
                assertThat(explicit.at("/order/complete").booleanValue()).isFalse();
            }
            String enabled = order(config("android", true).setLibrary(library));
            assertThat(enabled).contains("complete = false;").doesNotContain("OmitNull");
            assertThat(order(config("android", null).setLibrary(library))).isEqualTo(Files.readString(files.get("Order.java")));
        }
    }

    @Test
    public void clientDefaultsCoverEnumsObjectsAndRecords() {
        for (boolean records : List.of(false, true)) {
            Map<String, Path> files = generate(config("java", null).setLibrary("restclient")
                    .addAdditionalProperty("useRecords", records).addAdditionalProperty("generateBuilders", !records));
            assertThat(files.get("Selection.java")).content().doesNotContain("state = StateEnum.OPEN", "order = new Order(");
            assertThat(files.get("Order.java")).content().doesNotContain("priority = 7;", "complete = false;",
                    "of(\"initial\")", "Arrays.asList(12)");
        }
    }

    @Test
    public void syntheticContainersAreNotDeclaredDefaults() {
        for (boolean declaredFirst : List.of(true, false)) {
            JavaPlayFrameworkCodegen generator = new JavaPlayFrameworkCodegen();
            generator.additionalProperties().put(APPLY_SCHEMA_DEFAULTS_TO_MODEL_FIELDS, "false");
            generator.additionalProperties().put("defaultToEmptyContainer", "array?");
            generator.processOpts();
            Schema<?> synthetic = new ArraySchema().items(new StringSchema());
            Schema<?> declared = new ArraySchema().items(new StringSchema())._default(List.of());
            generator.setOpenAPI(new OpenAPI().schema("Tags", declared));
            Schema<?> model = new ObjectSchema()
                    .addProperty("first", declaredFirst ? declared : synthetic)
                    .addProperty("second", declaredFirst ? synthetic : declared)
                    .addProperty("again", synthetic)
                    .addProperty("ref", new Schema<>().$ref("#/components/schemas/Tags"));
            CodegenModel generated = generator.fromModel("Test", model);
            assertThat(generated.vars).hasSize(4);
            for (var field : generated.vars) {
                if (field.baseName.equals("again") || field.baseName.equals(declaredFirst ? "second" : "first")) {
                    assertThat(field.defaultValue).as(field.baseName).contains("new ArrayList");
                } else {
                    assertThat(field.defaultValue).as(field.baseName).isNull();
                }
            }
            assertThat(generator.fromProperty(declaredFirst ? "first" : "second", declared).defaultValue).isNotNull();
        }
    }

    @Test
    public void allOfPreservesSyntheticContainerDefaults() {
        JavaClientCodegen generator = new JavaClientCodegen();
        generator.additionalProperties().put("defaultToEmptyContainer", "array?|array|map?");
        generator.processOpts();
        Schema<?> parent = new ObjectSchema()
                .addProperty("ordinary", new ArraySchema().items(new StringSchema()))
                .addProperty("declared", new ArraySchema().items(new StringSchema())._default(List.of()));
        Schema<?> child = new ComposedSchema()
                .addAllOfItem(new Schema<>().$ref("#/components/schemas/Parent"))
                .addAllOfItem(new ObjectSchema().addRequiredItem("ordinary").addRequiredItem("declared"));
        generator.setOpenAPI(new OpenAPI().schema("Parent", parent).schema("Child", child));
        generator.fromModel("Parent", parent);
        CodegenModel generated = generator.fromModel("Child", child);
        assertThat(generated.allVars).filteredOn(p -> p.baseName.equals("ordinary")).singleElement()
                .satisfies(p -> assertThat(p.defaultValue).contains("new ArrayList"));
        assertThat(generated.allVars).filteredOn(p -> p.baseName.equals("declared")).singleElement()
                .satisfies(p -> assertThat(p.defaultValue).isNull());
    }

    @Test
    public void unrelatedGeneratorsDoNotAdvertiseModelDefaults() {
        for (String generator : List.of("groovy", "java-wiremock")) {
            assertThat(CodegenConfigLoader.forName(generator).cliOptions())
                    .noneMatch(option -> APPLY_SCHEMA_DEFAULTS_TO_MODEL_FIELDS.equals(option.getOpt()));
        }
    }
}
