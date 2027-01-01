/*
 * Copyright 2026 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at http://www.apache.org/licenses/LICENSE-2.0
 */
package org.openapitools.codegen.java;

import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.media.ArraySchema;
import io.swagger.v3.oas.models.media.ObjectSchema;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.media.StringSchema;
import org.openapitools.codegen.CodegenConfigLoader;
import org.openapitools.codegen.CodegenModel;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.openapitools.codegen.languages.JavaPlayFrameworkCodegen;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.io.IOException;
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
                {"java-undertow-server"}, {"java-vertx"}, {"java-vertx-web"}};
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
    public void unrelatedGeneratorsDoNotAdvertiseModelDefaults() {
        for (String generator : List.of("groovy", "java-wiremock")) {
            assertThat(CodegenConfigLoader.forName(generator).cliOptions())
                    .noneMatch(option -> APPLY_SCHEMA_DEFAULTS_TO_MODEL_FIELDS.equals(option.getOpt()));
        }
    }
}
