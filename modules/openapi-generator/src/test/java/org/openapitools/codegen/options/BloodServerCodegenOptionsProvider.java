package org.openapitools.codegen.options;

import com.google.common.collect.ImmutableMap;
import org.openapitools.codegen.CodegenConstants;

import java.util.Map;

public class BloodServerCodegenOptionsProvider implements OptionsProvider {
    public static final String PACKAGE_NAME_VALUE = "petstore";

    @Override
    public String getLanguage() {
        return "blood-server";
    }

    @Override
    public Map<String, String> createOptions() {
        return new ImmutableMap.Builder<String, String>()
                .put(CodegenConstants.PACKAGE_NAME, PACKAGE_NAME_VALUE)
                .put(CodegenConstants.SORT_PARAMS_BY_REQUIRED_FLAG, "true")
                .put(CodegenConstants.SORT_MODEL_PROPERTIES_BY_REQUIRED_FLAG, "true")
                .put(CodegenConstants.ENSURE_UNIQUE_PARAMS, "true")
                .put(CodegenConstants.ALLOW_UNICODE_IDENTIFIERS, "false")
                .put(CodegenConstants.PREPEND_FORM_OR_BODY_PARAMETERS, "false")
                .put(CodegenConstants.LEGACY_DISCRIMINATOR_BEHAVIOR, "true")
                .put(CodegenConstants.DISALLOW_ADDITIONAL_PROPERTIES_IF_NOT_PRESENT, "true")
                .put(CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE, "false")
                .build();
    }

    @Override
    public boolean isServer() {
        return true;
    }
}
