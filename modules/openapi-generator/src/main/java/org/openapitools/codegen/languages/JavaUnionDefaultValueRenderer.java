/*
 * Copyright 2026 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at http://www.apache.org/licenses/LICENSE-2.0
 */
package org.openapitools.codegen.languages;

import com.fasterxml.jackson.databind.JsonNode;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.media.Schema;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.text.StringEscapeUtils;
import org.openapitools.codegen.CodegenModel;
import org.openapitools.codegen.CodegenProperty;
import org.openapitools.codegen.utils.ModelUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.List;
import java.util.Map;

/** Render a scalar default only when the generated Java type can hold that alternative. */
final class JavaUnionDefaultValueRenderer {
    private static final Logger LOGGER = LoggerFactory.getLogger(JavaUnionDefaultValueRenderer.class);
    private final JavaClientCodegen config;
    private final OpenAPI openAPI;
    private final JavaDefaultValueRenderer renderer;

    JavaUnionDefaultValueRenderer(JavaClientCodegen config, OpenAPI openAPI) {
        this.config = config;
        this.openAPI = openAPI;
        this.renderer = config.defaultValueRenderer();
    }

    static JsonNode scalarDefault(Schema<?> schema) {
        if (schema == null || schema.getDefault() == null || !(ModelUtils.hasOneOf(schema) || ModelUtils.hasAnyOf(schema))) {
            return null;
        }
        JsonNode value = JavaDefaultValueRenderer.toJsonNode(schema.getDefault());
        return value != null && (value.isBoolean() || value.isTextual() || value.isNumber()) ? value : null;
    }

    void apply(Map<String, CodegenModel> models) {
        for (CodegenModel owner : models.values()) {
            for (CodegenProperty property : owner.vars) {
                // Inline unions are also extracted into components. The reference itself has no alternatives.
                if (property.getRef() == null || property.getIsEnumOrRef() || property.defaultValue != null) {
                    continue;
                }
                String name = ModelUtils.getSimpleRef(property.getRef());
                Schema<?> schema = ModelUtils.getSchema(openAPI, name);
                JsonNode value = scalarDefault(schema);
                if (value == null) {
                    continue;
                }
                CodegenModel target = models.get(property.datatypeWithEnum);
                property.defaultValue = render(property, schema, value, target);
                if (property.defaultValue == null) {
                    LOGGER.warn("Omitting scalar default for {}.{} because {} cannot represent it unambiguously",
                            owner.classname, property.baseName, property.datatypeWithEnum);
                }
            }
        }
    }

    private String render(CodegenProperty property, Schema<?> schema, JsonNode value, CodegenModel target) {
        // Match the original JSON kind. In particular false and "false" have identical toString() values.
        boolean oneOf = ModelUtils.hasOneOf(schema);
        if (oneOf && ModelUtils.hasAnyOf(schema)) {
            return null;
        }
        List<Schema> branches = oneOf ? schema.getOneOf() : schema.getAnyOf();
        int selected = -1;
        Schema<?> member = null;
        for (int i = 0; i < branches.size(); i++) {
            Schema<?> candidate = ModelUtils.getReferencedSchemaChain(openAPI, branches.get(i));
            if (!matches(candidate, value)) {
                continue;
            }
            if (selected >= 0) {
                return null;
            }
            selected = i;
            member = candidate;
            if (!oneOf) {
                break;
            }
        }
        if (member == null || ModelUtils.isEnumSchema(member)) {
            return null;
        }

        String type = property.datatypeWithEnum;
        if (target != null) {
            if (!config.rendersUnionWrapper(target) || !type.equals(target.classname)
                    || target.getComposedSchemas() == null || config.importMapping().containsKey(type)) {
                return null;
            }
            List<CodegenProperty> alternatives = oneOf ? target.getComposedSchemas().getOneOf() : target.getComposedSchemas().getAnyOf();
            if (alternatives == null || alternatives.size() != branches.size()) {
                return null;
            }
            type = alternatives.get(selected).dataType;
        }
        if (!canRender(member, type, value)) {
            return null;
        }
        // escapeText normalizes whitespace in documentation, which would change string defaults.
        String literal = value.isTextual() ? "\"" + StringEscapeUtils.escapeJava(value.textValue()) + "\""
                : renderer.renderDefaultScalar(property, member, value, null);
        return target == null ? literal : "new " + property.datatypeWithEnum + "(" + literal + ")";
    }

    private static boolean matches(Schema<?> schema, JsonNode value) {
        return value.isTextual() && ModelUtils.isStringSchema(schema)
                || value.isBoolean() && ModelUtils.isBooleanSchema(schema)
                || value.isNumber() && ModelUtils.isNumberSchema(schema)
                || value.isIntegralNumber() && ModelUtils.isIntegerSchema(schema);
    }

    private static boolean canRender(Schema<?> schema, String type, JsonNode value) {
        type = StringUtils.removeStart(type, "java.lang.");
        if (ModelUtils.isStringSchema(schema)) {
            return "String".equals(type);
        }
        if (ModelUtils.isBooleanSchema(schema)) {
            return "Boolean".equals(type) || "boolean".equals(type);
        }
        if (ModelUtils.isIntegerSchema(schema)) {
            return ModelUtils.isLongSchema(schema) ? ("Long".equals(type) || "long".equals(type)) && value.canConvertToLong()
                    : ("Integer".equals(type) || "int".equals(type)) && value.canConvertToInt();
        }
        if (ModelUtils.isFloatSchema(schema)) {
            return ("Float".equals(type) || "float".equals(type)) && Float.isFinite(value.floatValue())
                    && (value.floatValue() != 0 || value.decimalValue().signum() == 0);
        }
        if (ModelUtils.isDoubleSchema(schema)) {
            return ("Double".equals(type) || "double".equals(type)) && Double.isFinite(value.doubleValue())
                    && (value.doubleValue() != 0 || value.decimalValue().signum() == 0);
        }
        return "BigDecimal".equals(type) || "java.math.BigDecimal".equals(type);
    }
}
