/*
 * Copyright 2026 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at http://www.apache.org/licenses/LICENSE-2.0
 */
package org.openapitools.codegen.java;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import org.openapitools.codegen.DefaultGenerator;
import org.openapitools.codegen.config.CodegenConfigurator;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import java.net.URLClassLoader;
import java.nio.file.Path;

import static org.assertj.core.api.Assertions.assertThat;
import static org.openapitools.codegen.TestUtils.newTempFolder;
import static org.openapitools.codegen.java.JavaModelDefaultsTest.compile;
import static org.openapitools.codegen.languages.AbstractJavaCodegen.APPLY_SCHEMA_DEFAULTS_TO_MODEL_FIELDS;

public class JavaClientUnionDefaultsTest {
    private static final String MODEL = "org/openapitools/client/model/LogsGroupBy.java";

    private static CodegenConfigurator config(String library) {
        return new CodegenConfigurator().setGeneratorName("java").setLibrary(library)
                .setInputSpec("src/test/resources/3_0/java/oneof-anyof-scalar-defaults.yaml")
                .addAdditionalProperty("supportUrlQuery", false)
                .addAdditionalProperty(APPLY_SCHEMA_DEFAULTS_TO_MODEL_FIELDS, true);
    }

    private static Path generate(CodegenConfigurator config) {
        Path output = newTempFolder();
        new DefaultGenerator().opts(config.setOutputDir(output.toString()).toClientOptInput()).generate();
        return output.resolve("src/main/java");
    }

    @DataProvider
    public Object[][] wrappers() {
        return new Object[][]{{"native"}, {"jersey2"}, {"jersey3"}, {"okhttp"}, {"okhttp-gson"}};
    }

    @Test(dataProvider = "wrappers")
    public void constructsScalarWrappers(String library) {
        assertThat(generate(config(library)).resolve(MODEL)).content().contains(
                "total = new LogsGroupByTotal(false);",
                "idValue = new LogsGroupByIdValue(\"string\");",
                "flag = new LogsGroupByFlag(\"false\");",
                "amount = new LogsGroupByAmount(1.25d);",
                "new LogsGroupByCount(7l)",
                "price = new LogsGroupByPrice(new java.math.BigDecimal(\"12.5\"));",
                "first = new LogsGroupByFirst(42d);",
                "Boolean enabled = false;");
    }

    @Test
    public void respectsMappedJavaTypes() {
        Path root = generate(config("native")
                .addSchemaMapping("LogsGroupByTotal", "Boolean")
                .addSchemaMapping("LogsGroupBy_idValue", "String")
                .addSchemaMapping("LogsGroupBy_amount", "java.lang.Double")
                .addSchemaMapping("LogsGroupBy_flag", "com.example.Foo"));
        assertThat(root.resolve(MODEL)).content().contains("Boolean total = false;", "String idValue = \"string\";",
                "java.lang.Double amount = 1.25d;", "com.example.Foo flag;");
    }

    @Test
    public void omitsIncompatibleInitializers() {
        assertThat(generate(config("restclient")).resolve(MODEL)).content().contains(
                "LogsGroupByTotal total;", "LogsGroupByIdValue idValue;", "LogsGroupByAmount amount;",
                "count = JsonNullable.<LogsGroupByCount>undefined();", "Boolean enabled = false;");
        assertThat(generate(config("okhttp").addAdditionalProperty("useOneOfInterfaces", true)).resolve(MODEL))
                .content().contains("LogsGroupByTotal total;");
        assertThat(generate(config("restclient").addAdditionalProperty("useRecords", true)).resolve(MODEL))
                .content().contains("record LogsGroupBy(", "enabled = false;")
                .doesNotContain("total = false;", "idValue = string;", "of(7)");
    }

    @Test
    public void omitsDisabledUnionDefaultsBeforeRecordGeneration() {
        assertThat(generate(config("restclient").addAdditionalProperty(APPLY_SCHEMA_DEFAULTS_TO_MODEL_FIELDS, false)
                .addAdditionalProperty("useRecords", true)).resolve(MODEL)).content()
                .contains("record LogsGroupBy(", "Include.ALWAYS)", "Include.NON_NULL)")
                .doesNotContain("new LogsGroupByTotal(false)", "enabled = false;", "of(7");
    }

    @DataProvider
    public Object[][] disabledLibraries() {
        return new Object[][]{{"native"}, {"restclient"}};
    }

    @Test(dataProvider = "disabledLibraries")
    public void requiredAndOptionalUnionsWithoutDefaults(String library) throws Exception {
        Path root = generate(config(library).addAdditionalProperty(APPLY_SCHEMA_DEFAULTS_TO_MODEL_FIELDS, false)
                .addAdditionalProperty("openApiNullable", false));
        try (URLClassLoader loader = compile(root, root.resolve(MODEL))) {
            Class<?> type = loader.loadClass("org.openapitools.client.model.LogsGroupBy");
            ObjectMapper mapper = new ObjectMapper();
            Object value = type.getConstructor().newInstance();
            JsonNode unset = mapper.valueToTree(value);
            assertThat(unset.has("total")).isTrue();
            assertThat(unset.has("optionalTotal")).isFalse();
            if ("native".equals(library)) {
                Class<?> json = loader.loadClass("org.openapitools.client.JSON");
                mapper = (ObjectMapper) json.getMethod("getMapper").invoke(json.getMethod("getDefault").invoke(null));
                Object explicit = mapper.readValue("{\"total\":true,\"optionalTotal\":false}", type);
                JsonNode request = mapper.valueToTree(explicit);
                assertThat(request.get("optionalTotal").booleanValue()).isFalse();
            }
        }
    }

    @Test
    public void compilesAndSerializesNativeDefaults() throws Exception {
        Path root = generate(config("native").addAdditionalProperty("openApiNullable", false));
        Path source = root.resolve(MODEL);
        assertThat(source).content().contains("LogsGroupByAmbiguous ambiguous;", "LogsGroupByInvalid invalid;",
                "LogsGroupByTooLarge tooLarge;");
        try (URLClassLoader loader = compile(root, source)) {
            Class<?> type = loader.loadClass("org.openapitools.client.model.LogsGroupBy");
            Class<?> json = loader.loadClass("org.openapitools.client.JSON");
            ObjectMapper mapper = (ObjectMapper) json.getMethod("getMapper").invoke(json.getMethod("getDefault").invoke(null));
            JsonNode defaults = mapper.valueToTree(type.getConstructor().newInstance());
            assertThat(defaults.get("total").isBoolean()).isTrue();
            assertThat(defaults.get("total").booleanValue()).isFalse();
            assertThat(defaults.get("flag").textValue()).isEqualTo("false");
            assertThat(defaults.get("idValue").textValue()).isEqualTo("string");
            assertThat(defaults.get("amount").doubleValue()).isEqualTo(1.25);
            assertThat(defaults.get("count").longValue()).isEqualTo(7L);
            assertThat(defaults.get("price").decimalValue()).isEqualByComparingTo("12.5");
            assertThat(defaults.get("escaped").textValue()).isEqualTo("a\t\"b\"\n\\c");
            assertThat(mapper.<JsonNode>valueToTree(mapper.readValue("{}", type))).isEqualTo(defaults);
            Object input = mapper.readValue("{\"total\":true,\"flag\":false,\"count\":null}", type);
            assertThat(type.getMethod("getCount").invoke(input)).isNull();
            JsonNode overrides = mapper.valueToTree(input);
            assertThat(overrides.get("total").booleanValue()).isTrue();
            assertThat(overrides.get("flag").isBoolean()).isTrue();
            assertThat(overrides.has("count")).isFalse();
        }
    }
}
