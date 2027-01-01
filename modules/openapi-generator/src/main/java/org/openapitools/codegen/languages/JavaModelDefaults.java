/*
 * Copyright 2026 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at http://www.apache.org/licenses/LICENSE-2.0
 */
package org.openapitools.codegen.languages;

import org.openapitools.codegen.CliOption;
import org.openapitools.codegen.CodegenProperty;

/** Model field policy shared by the Java generators and the standalone Android generator. */
final class JavaModelDefaults {
    static final String OPTION = "applySchemaDefaultsToModelFields";
    static final String SUPPRESSED_DEFAULT = "x-java-suppressed-default";
    static final String OMIT_IF_UNSET = "x-java-omit-if-unset";

    private JavaModelDefaults() {
    }

    static CliOption option(boolean enabled) {
        return CliOption.newBoolean(OPTION, "Initialize model fields from schema defaults where supported. "
                + "When disabled, clients omit unset optional properties with defaults unless explicitly configured otherwise.",
                enabled);
    }

    static CodegenProperty suppress(CodegenProperty property, boolean client) {
        // fromProperty caches the same object for parameters, nested schemas and other models.
        CodegenProperty field = property.clone();
        field.defaultValue = null;
        field.vendorExtensions.put(SUPPRESSED_DEFAULT, true);
        if (client && !field.required) {
            field.vendorExtensions.put(OMIT_IF_UNSET, true);
        }
        return field;
    }
}
