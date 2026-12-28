/*
 * Copyright 2021 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     https://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.openapitools.codegen.languages;

import com.google.common.collect.Sets;
import com.samskivert.mustache.Mustache;
import com.samskivert.mustache.Template;
import io.swagger.v3.oas.models.media.Discriminator;
import io.swagger.v3.oas.models.media.Schema;
import lombok.Getter;
import lombok.Setter;
import org.apache.commons.lang3.ObjectUtils;
import org.openapitools.codegen.*;
import org.openapitools.codegen.CodegenDiscriminator.MappedModel;
import org.openapitools.codegen.api.TemplatePathLocator;
import org.openapitools.codegen.config.GlobalSettings;
import org.openapitools.codegen.meta.GeneratorMetadata;
import org.openapitools.codegen.meta.Stability;
import org.openapitools.codegen.meta.features.ClientModificationFeature;
import org.openapitools.codegen.meta.features.SchemaSupportFeature;
import org.openapitools.codegen.model.ModelMap;
import org.openapitools.codegen.model.ModelsMap;
import org.openapitools.codegen.model.OperationMap;
import org.openapitools.codegen.model.OperationsMap;
import org.openapitools.codegen.model.WebhooksMap;
import org.openapitools.codegen.templating.CommonTemplateContentLocator;
import org.openapitools.codegen.templating.GeneratorTemplateContentLocator;
import org.openapitools.codegen.templating.MustacheEngineAdapter;
import org.openapitools.codegen.templating.TemplateManagerOptions;
import org.openapitools.codegen.utils.DiscriminatorUtils;
import org.openapitools.codegen.utils.ModelUtils;
import org.openapitools.codegen.utils.ProcessUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.util.*;
import java.util.stream.Collectors;

import static org.openapitools.codegen.utils.StringUtils.underscore;

/**
 * <p>Mustache templates are located in {@code src/main/resources/dart/libraries/dio/}.
 */
public class DartDioClientCodegen extends AbstractDartCodegen {

    private final Logger LOGGER = LoggerFactory.getLogger(DartDioClientCodegen.class);

    public static final String DATE_LIBRARY = "dateLibrary";
    public static final String DATE_LIBRARY_CORE = "core";
    public static final String DATE_LIBRARY_TIME_MACHINE = "timemachine";
    public static final String DATE_LIBRARY_DEFAULT = DATE_LIBRARY_CORE;

    public static final String EQUALITY_CHECK_METHOD = "equalityCheckMethod";
    public static final String EQUALITY_CHECK_METHOD_DEFAULT = "default";
    public static final String EQUALITY_CHECK_METHOD_EQUATABLE = "equatable";
    public static final String SERIALIZATION_LIBRARY_BUILT_VALUE = "built_value";
    public static final String SERIALIZATION_LIBRARY_JSON_SERIALIZABLE = "json_serializable";
    public static final String SERIALIZATION_LIBRARY_FREEZED = "freezed";
    public static final String SERIALIZATION_LIBRARY_DEFAULT = SERIALIZATION_LIBRARY_BUILT_VALUE;

    private static final String DIO_IMPORT = "package:dio/dio.dart";
    public static final String FINAL_PROPERTIES = "finalProperties";
    public static final String SKIP_COPY_WITH = "skipCopyWith";
    public static final String FINAL_PROPERTIES_DEFAULT_VALUE = "true";
    public static final String SKIP_COPY_WITH_DEFAULT_VALUE = "false";

    private static final String CLIENT_NAME = "clientName";
    private static final String X_DISCRIMINATOR_MAPPED_MODELS_NONSELF = "x-discriminator-mapped-models-nonself";
    private static final String X_HAS_DISCRIMINATOR_SELF_MAPPING = "x-has-discriminator-self-mapping";
    private static final String X_DISCRIMINATOR_SELF_MAPPING_NAME = "x-discriminator-self-mapping-name";

    @Getter @Setter
    private String dateLibrary;
    @Getter @Setter
    private String equalityCheckMethod;

    @Getter @Setter
    private String clientName;

    private TemplateManager templateManager;

    public DartDioClientCodegen() {
        super();

        modifyFeatureSet(features -> features
                .includeClientModificationFeatures(
                        ClientModificationFeature.Authorizations,
                        ClientModificationFeature.UserAgent
                ).includeSchemaSupportFeatures(
                        SchemaSupportFeature.Polymorphism,
                        SchemaSupportFeature.Union,
                        SchemaSupportFeature.Composite,
                        SchemaSupportFeature.allOf,
                        SchemaSupportFeature.oneOf,
                        SchemaSupportFeature.anyOf
                )
        );
        generatorMetadata = GeneratorMetadata.newBuilder(generatorMetadata)
                .stability(Stability.STABLE)
                .build();

        outputFolder = "generated-code/dart-dio";
        embeddedTemplateDir = "dart/libraries/dio";
        this.setTemplateDir(embeddedTemplateDir);

        supportedLibraries.put(SERIALIZATION_LIBRARY_BUILT_VALUE, "[DEFAULT] built_value");
        supportedLibraries.put(SERIALIZATION_LIBRARY_JSON_SERIALIZABLE, "[BETA] json_serializable");
        supportedLibraries.put(SERIALIZATION_LIBRARY_FREEZED, "[BETA] freezed (requires Dart 3.8+)");
        final CliOption serializationLibrary = CliOption.newString(CodegenConstants.SERIALIZATION_LIBRARY, "Specify serialization library");
        serializationLibrary.setEnum(supportedLibraries);
        serializationLibrary.setDefault(SERIALIZATION_LIBRARY_DEFAULT);
        cliOptions.add(serializationLibrary);

        // Equality check option
        final CliOption equalityCheckOption = CliOption.newString(EQUALITY_CHECK_METHOD, "Specify equality check method. Takes effect only in case if serializationLibrary is json_serializable.");
        equalityCheckOption.setDefault(EQUALITY_CHECK_METHOD_DEFAULT);

        final Map<String, String> equalityCheckOptions = new HashMap<>();
        equalityCheckOptions.put(EQUALITY_CHECK_METHOD_DEFAULT, "[DEFAULT] Built in hash code generation method");
        equalityCheckOptions.put(EQUALITY_CHECK_METHOD_EQUATABLE, "Uses equatable library for equality checking");
        equalityCheckOption.setEnum(equalityCheckOptions);
        cliOptions.add(equalityCheckOption);

        // Date Library Option
        final CliOption dateOption = CliOption.newString(DATE_LIBRARY, "Specify Date library");
        dateOption.setDefault(DATE_LIBRARY_DEFAULT);

        final Map<String, String> dateOptions = new HashMap<>();
        dateOptions.put(DATE_LIBRARY_CORE, "[DEFAULT] Dart core library (DateTime)");
        dateOptions.put(DATE_LIBRARY_TIME_MACHINE, "Time Machine is date and time library for Flutter, Web, and Server with support for timezones, calendars, cultures, formatting and parsing.");
        dateOption.setEnum(dateOptions);
        cliOptions.add(dateOption);

        // Final Properties Option
        final CliOption finalProperties = CliOption.newBoolean(FINAL_PROPERTIES, "Whether properties are marked as final when using Json Serializable for serialization");
        finalProperties.setDefault("true");
        cliOptions.add(finalProperties);

        // skip CopyWith option
        final CliOption skipCopyWith = CliOption.newBoolean(SKIP_COPY_WITH, "Skip CopyWith when using Json Serializable for serialization");
        skipCopyWith.setDefault("false");
        cliOptions.add(skipCopyWith);
    }

    @Override
    public String getName() {
        return "dart-dio";
    }

    @Override
    public String getHelp() {
        return "Generates a Dart Dio client library.";
    }

    @Override
    public void processOpts() {
        super.processOpts();

        if (!additionalProperties.containsKey(CodegenConstants.SERIALIZATION_LIBRARY)) {
            additionalProperties.put(CodegenConstants.SERIALIZATION_LIBRARY, SERIALIZATION_LIBRARY_DEFAULT);
            LOGGER.debug("Serialization library not set, using default {}", SERIALIZATION_LIBRARY_DEFAULT);
        }
        setLibrary(additionalProperties.get(CodegenConstants.SERIALIZATION_LIBRARY).toString());
        if (SERIALIZATION_LIBRARY_BUILT_VALUE.equals(library)) {
            this.setLegacyDiscriminatorBehavior(false);
        }

        if (!additionalProperties.containsKey(DATE_LIBRARY)) {
            additionalProperties.put(DATE_LIBRARY, DATE_LIBRARY_DEFAULT);
            LOGGER.debug("Date library not set, using default {}", DATE_LIBRARY_DEFAULT);
        }
        setDateLibrary(additionalProperties.get(DATE_LIBRARY).toString());

        if (!additionalProperties.containsKey(EQUALITY_CHECK_METHOD)) {
            additionalProperties.put(EQUALITY_CHECK_METHOD, EQUALITY_CHECK_METHOD_DEFAULT);
            LOGGER.debug("Equality check method not set, using default {}", EQUALITY_CHECK_METHOD_DEFAULT);
        }
        setEqualityCheckMethod(additionalProperties.get(EQUALITY_CHECK_METHOD).toString());

        if (!additionalProperties.containsKey(FINAL_PROPERTIES)) {
            additionalProperties.put(FINAL_PROPERTIES, Boolean.parseBoolean(FINAL_PROPERTIES_DEFAULT_VALUE));
            LOGGER.debug("finalProperties not set, using default {}", FINAL_PROPERTIES_DEFAULT_VALUE);
        } else {
            additionalProperties.put(FINAL_PROPERTIES, Boolean.parseBoolean(additionalProperties.get(FINAL_PROPERTIES).toString()));
        }

        if (!additionalProperties.containsKey(SKIP_COPY_WITH)) {
            additionalProperties.put(SKIP_COPY_WITH, Boolean.parseBoolean(SKIP_COPY_WITH_DEFAULT_VALUE));
            LOGGER.debug("skipCopyWith not set, using default {}", SKIP_COPY_WITH_DEFAULT_VALUE);
        } else {
            additionalProperties.put(SKIP_COPY_WITH, Boolean.parseBoolean(additionalProperties.get(SKIP_COPY_WITH).toString()));
        }

        if (!additionalProperties.containsKey(CLIENT_NAME)) {
            final String name = org.openapitools.codegen.utils.StringUtils.camelize(pubName);
            additionalProperties.put(CLIENT_NAME, name);
            LOGGER.debug("Client name not set, using default {}", DATE_LIBRARY_DEFAULT);
        }
        setClientName(additionalProperties.get(CLIENT_NAME).toString());

        supportingFiles.add(new SupportingFile("pubspec.mustache", "", "pubspec.yaml"));
        supportingFiles.add(new SupportingFile("analysis_options.mustache", "", "analysis_options.yaml"));
        supportingFiles.add(new SupportingFile("gitignore.mustache", "", ".gitignore"));
        supportingFiles.add(new SupportingFile("README.mustache", "", "README.md"));

        supportingFiles.add(new SupportingFile("lib.mustache", libPath, pubName + ".dart"));

        final String srcFolder = libPath + sourceFolder;
        supportingFiles.add(new SupportingFile("api_client.mustache", srcFolder, "api.dart"));

        final String authFolder = srcFolder + File.separator + "auth";
        supportingFiles.add(new SupportingFile("auth/api_key_auth.mustache", authFolder, "api_key_auth.dart"));
        supportingFiles.add(new SupportingFile("auth/basic_auth.mustache", authFolder, "basic_auth.dart"));
        supportingFiles.add(new SupportingFile("auth/bearer_auth.mustache", authFolder, "bearer_auth.dart"));
        supportingFiles.add(new SupportingFile("auth/oauth.mustache", authFolder, "oauth.dart"));
        supportingFiles.add(new SupportingFile("auth/auth.mustache", authFolder, "auth.dart"));

        if (useOptional && SERIALIZATION_LIBRARY_FREEZED.equals(library)) {
            LOGGER.warn("useOptional and patchOnly are not yet supported with serializationLibrary=freezed and will be ignored.");
            setUseOptional(false);
            setPatchOnly(false);
            additionalProperties.put(USE_OPTIONAL, false);
            additionalProperties.put(PATCH_ONLY, false);
        }

        if (useOptional) {
            supportingFiles.add(new SupportingFile("optional.mustache", srcFolder, "optional.dart"));
        }

        configureSerializationLibrary(srcFolder);
        configureEqualityCheckMethod(srcFolder);
        configureDateLibrary(srcFolder);
    }

    private void configureSerializationLibrary(String srcFolder) {
        switch (library) {
            case SERIALIZATION_LIBRARY_JSON_SERIALIZABLE:
                additionalProperties.put("useJsonSerializable", "true");
                configureSerializationLibraryJsonSerializable(srcFolder);
                break;
            case SERIALIZATION_LIBRARY_FREEZED:
                additionalProperties.put("useFreezed", "true");
                configureSerializationLibraryFreezed(srcFolder);
                break;
            default:
            case SERIALIZATION_LIBRARY_BUILT_VALUE:
                additionalProperties.put("useBuiltValue", "true");
                configureSerializationLibraryBuiltValue(srcFolder);
                break;
        }

        TemplateManagerOptions templateManagerOptions = new TemplateManagerOptions(isEnableMinimalUpdate(), isSkipOverwrite());
        TemplatePathLocator commonTemplateLocator = new CommonTemplateContentLocator();
        TemplatePathLocator generatorTemplateLocator = new GeneratorTemplateContentLocator(this);
        templateManager = new TemplateManager(
                templateManagerOptions,
                getTemplatingEngine(),
                new TemplatePathLocator[]{generatorTemplateLocator, commonTemplateLocator}
        );

        // A lambda which allows for easy includes of serialization library specific
        // templates without having to change the main template files.
        additionalProperties.put("includeLibraryTemplate", (Mustache.Lambda) (fragment, writer) -> {
            MustacheEngineAdapter engine = ((MustacheEngineAdapter) getTemplatingEngine());
            String templateFile = "serialization/" + library + "/" + fragment.execute() + ".mustache";
            Template tmpl = engine.getCompiler()
                    .withLoader(name -> engine.findTemplate(templateManager, name))
                    .defaultValue("")
                    .compile(templateManager.getFullTemplateContents(templateFile));

            fragment.executeTemplate(tmpl, writer);
        });
    }

    private void configureSerializationLibraryBuiltValue(String srcFolder) {
        supportingFiles.add(new SupportingFile("serialization/built_value/serializers.mustache", srcFolder, "serializers.dart"));
        supportingFiles.add(new SupportingFile("serialization/built_value/api_util.mustache", srcFolder, "api_util.dart"));

        typeMapping.put("Array", "BuiltList");
        typeMapping.put("array", "BuiltList");
        typeMapping.put("List", "BuiltList");
        typeMapping.put("set", "BuiltSet");
        typeMapping.put("map", "BuiltMap");
        typeMapping.put("file", "Uint8List");
        typeMapping.put("binary", "Uint8List");
        typeMapping.put("object", "JsonObject");
        typeMapping.put("AnyType", "JsonObject");

        imports.put("BuiltList", "package:built_collection/built_collection.dart");
        imports.put("BuiltSet", "package:built_collection/built_collection.dart");
        imports.put("BuiltMap", "package:built_collection/built_collection.dart");
        imports.put("JsonObject", "package:built_value/json_object.dart");
        imports.put("Uint8List", "dart:typed_data");
        imports.put("MultipartFile", DIO_IMPORT);
    }

    private void configureSerializationLibraryJsonSerializable(String srcFolder) {
        supportingFiles.add(new SupportingFile("serialization/json_serializable/build.yaml.mustache", "" /* main project dir */, "build.yaml"));
        supportingFiles.add(new SupportingFile("serialization/json_serializable/api_util.mustache", srcFolder, "api_util.dart"));
        supportingFiles.add(new SupportingFile("serialization/json_serializable/deserialize.mustache", srcFolder,
                "deserialize.dart"));

        // most of these are defined in AbstractDartCodegen, we are overriding
        // just the binary / file handling
        languageSpecificPrimitives.add("Object");
        imports.put("Uint8List", "dart:typed_data");
        imports.put("MultipartFile", DIO_IMPORT);
    }

    private void configureSerializationLibraryFreezed(String srcFolder) {
        supportingFiles.add(new SupportingFile("serialization/freezed/build.yaml.mustache", "" /* main project dir */, "build.yaml"));
        supportingFiles.add(new SupportingFile("serialization/freezed/deserialize.mustache", srcFolder,
                "deserialize.dart"));

        // most of these are defined in AbstractDartCodegen, we are overriding
        // just the binary / file handling
        languageSpecificPrimitives.add("Object");
        imports.put("Uint8List", "dart:typed_data");
        imports.put("MultipartFile", DIO_IMPORT);
    }

    private void configureEqualityCheckMethod(String srcFolder) {
        switch (equalityCheckMethod) {
            case EQUALITY_CHECK_METHOD_EQUATABLE:
                additionalProperties.put("useEquatable", "true");
                break;
            default:
            case EQUALITY_CHECK_METHOD_DEFAULT:
                break;
        }
    }

    private void configureDateLibrary(String srcFolder) {
        switch (dateLibrary) {
            case DATE_LIBRARY_TIME_MACHINE:
                additionalProperties.put("useDateLibTimeMachine", "true");
                typeMapping.put("date", "OffsetDate");
                typeMapping.put("Date", "OffsetDate");
                typeMapping.put("DateTime", "OffsetDateTime");
                typeMapping.put("datetime", "OffsetDateTime");
                imports.put("OffsetDate", "package:time_machine/time_machine.dart");
                imports.put("OffsetDateTime", "package:time_machine/time_machine.dart");
                if (SERIALIZATION_LIBRARY_BUILT_VALUE.equals(library)) {
                    supportingFiles.add(new SupportingFile("serialization/built_value/offset_date_serializer.mustache", srcFolder, "offset_date_serializer.dart"));
                }
                break;
            default:
            case DATE_LIBRARY_CORE:
                additionalProperties.put("useDateLibCore", "true");
                if (SERIALIZATION_LIBRARY_BUILT_VALUE.equals(library)) {
                    typeMapping.put("date", "Date");
                    typeMapping.put("Date", "Date");
                    importMapping.put("Date", "package:" + pubName + "/" + sourceFolder + "/" + modelPackage() + "/date.dart");
                    supportingFiles.add(new SupportingFile("serialization/built_value/date.mustache", srcFolder + File.separator + modelPackage(), "date.dart"));
                    supportingFiles.add(new SupportingFile("serialization/built_value/date_serializer.mustache", srcFolder, "date_serializer.dart"));
                }
                break;
        }
    }

    @Override
    public String toDefaultValue(Schema schema) {
        if (schema.getDefault() != null) {
            if (SERIALIZATION_LIBRARY_BUILT_VALUE.equals(library)) {
                if (ModelUtils.isArraySchema(schema)) {
                    if (ModelUtils.isSet(schema)) {
                        return "SetBuilder()";
                    }
                    return "ListBuilder()";
                }
                if (ModelUtils.isMapSchema(schema)) {
                    return "MapBuilder()";
                }
            }
            if (ModelUtils.isDateSchema(schema) || ModelUtils.isDateTimeSchema(schema)) {
                // this is currently not supported and would create compile errors
                return null;
            }
            if (ModelUtils.isStringSchema(schema)) {
                return "'" + schema.getDefault().toString().replaceAll("'", "\\'") + "'";
            }
            return schema.getDefault().toString();
        }
        return null;
    }

    @Override
    public ModelsMap postProcessModels(ModelsMap objs) {
        objs = super.postProcessModels(objs);
        List<ModelMap> models = objs.getModels();
        ProcessUtils.addIndexToProperties(models, 1);
        if (SERIALIZATION_LIBRARY_FREEZED.equals(library)) {
            for (ModelMap modelMap : models) {
                for (CodegenProperty property : modelMap.getModel().vars) {
                    setFreezedEnumDefault(property);
                }
            }
        }
        // For built_value, optional properties need their container builder factories and inline enums
        // registered explicitly; optional non-container inline enums also need the unwrapped type to be the enum name.
        if (SERIALIZATION_LIBRARY_BUILT_VALUE.equals(library)) {
            for (ModelMap modelMap : models) {
                for (CodegenProperty property : modelMap.getModel().vars) {
                    if (property.vendorExtensions.containsKey("x-is-optional")) {
                        registerOptionalBuilderFactories(property);
                        registerOptionalInlineEnum(property.isContainer ? property.items : property);
                        if (!property.isContainer && isInlineEnum(property)) {
                            property.vendorExtensions.put("x-unwrapped-datatype", property.enumName);
                            property.vendorExtensions.put("x-unwrapped-datatype-nullable", property.enumName + "?");
                        }
                    }
                }
            }
        }
        return objs;
    }

    /**
     * Recursively registers the built_value builder factories required by a container property,
     * including those of nested containers.
     */
    private void registerOptionalBuilderFactories(CodegenProperty prop) {
        if (!prop.isContainer || prop.items == null) {
            return;
        }
        registerOptionalBuilderFactories(prop.items);

        if (prop.items.isContainer) {
            String key = prop.isMap ? "String, " : "";
            addBuiltValueSerializer(BuiltValueSerializer.composite(
                    renderSpecifiedTypeArgs(prop),
                    prop.baseType.replace("Built", "") + "Builder<" + key + renderSpecifiedDartType(prop.items) + ">"));
        } else {
            addBuiltValueSerializer(new BuiltValueSerializer(
                    prop.isArray,
                    prop.getUniqueItems(),
                    prop.isMap,
                    prop.items.isNullable,
                    prop.items.datatypeWithEnum));
        }
    }

    /**
     * Records an inline enum so that it is listed in the {@code @SerializersFor} annotation.
     */
    private void registerOptionalInlineEnum(CodegenProperty prop) {
        if (!isInlineEnum(prop)) {
            return;
        }
        additionalProperties.compute("builtValueOptionalEnums", (k, v) -> {
            Set<String> enums = v == null ? new TreeSet<>() : (Set<String>) v;
            enums.add(prop.enumName);
            return enums;
        });
    }

    /**
     * Returns whether the property is an enum declared inline, rather than a container or a model.
     */
    private boolean isInlineEnum(CodegenProperty prop) {
        return !prop.isContainer && !prop.isModel && prop.isEnum && prop.enumName != null;
    }

    /**
     * Renders the arguments of the Dart {@code FullType} describing a container property,
     * e.g. {@code BuiltList, [FullType(String)]}.
     */
    private String renderSpecifiedTypeArgs(CodegenProperty prop) {
        CodegenProperty items = prop.items;
        String itemsType = items.isContainer ? renderSpecifiedTypeArgs(items) : items.datatypeWithEnum;
        return prop.baseType + ", [" + (prop.isMap ? "FullType(String), " : "")
                + "FullType" + (items.isNullable ? ".nullable" : "") + "(" + itemsType + ")]";
    }

    /**
     * Renders the Dart type of a property, including nested generics and nullability,
     * e.g. {@code BuiltList<String?>}.
     */
    private String renderSpecifiedDartType(CodegenProperty prop) {
        String type = prop.isContainer
                ? prop.baseType + "<" + (prop.isMap ? "String, " : "") + renderSpecifiedDartType(prop.items) + ">"
                : prop.datatypeWithEnum;
        return prop.isNullable ? type + "?" : type;
    }

    /**
     * The default value of an inline enum property is the raw enum value (e.g. 'value_one'),
     * which cannot be used in a freezed @Default annotation. Resolve it to the matching enum
     * constant (e.g. MyEnum.valueOne) instead.
     */
    @SuppressWarnings("unchecked")
    private void setFreezedEnumDefault(CodegenProperty property) {
        if (!property.isEnum || property.isContainer || property.defaultValue == null
                || property.allowableValues == null) {
            return;
        }
        List<Map<String, Object>> enumVars = (List<Map<String, Object>>) property.allowableValues.get("enumVars");
        if (enumVars == null) {
            return;
        }
        for (Map<String, Object> enumVar : enumVars) {
            if (property.defaultValue.equals(enumVar.get("value"))) {
                property.vendorExtensions.put("x-freezed-enum-default", property.enumName + "." + enumVar.get("name"));
                return;
            }
        }
    }

    /// Gets all ancestors of a given model, and puts it in accumulator
    private void getAncestors(CodegenModel cm, Map<String, CodegenModel> allModels, Set<String> accumulator) {

        // get direct parents
        Set<String> directParentNames = cm.allOf;
        if (directParentNames != null && !directParentNames.isEmpty()) {
            for (String directParentName : directParentNames) {
                if (accumulator.add(directParentName)) {
                    CodegenModel parent = allModels.get(directParentName);
                    getAncestors(parent, allModels, accumulator);
                }
            }
        }
    }

    private void syncRootTypesWithInnerVars(Map<String, ModelsMap> objs) {
        Map<String, CodegenModel> allModels = new HashMap<>();
        for (ModelsMap modelsEntries : objs.values()) {
            for (ModelMap modelsMap : modelsEntries.getModels()) {
                CodegenModel model = modelsMap.getModel();
                allModels.put(model.getClassname(), model);
            }
        }

        for (CodegenModel model : allModels.values()) {
            syncRootTypesWithInnerVars(allModels, model);
        }
    }

    private void syncRootTypesWithInnerVars(Map<String, CodegenModel> objs, CodegenModel model) {
        List<CodegenProperty> allVars = new ArrayList<>();
        allVars.addAll(((Collection<CodegenProperty>) model.vendorExtensions.get(kSelfAndAncestorOnlyProps)));
        allVars.addAll(((Collection<CodegenProperty>) model.vendorExtensions.get(kSelfOnlyProps)));
        allVars.addAll(((Collection<CodegenProperty>) model.vendorExtensions.get(kAncestorOnlyProps)));

        for (CodegenProperty prop : allVars) {
            //check if type exists in parent map
            String type = prop.openApiType;
            if (objs.containsKey(type)) {
                //get the type
                CodegenModel relatedModel = objs.get(type);
                //fill the property's VendorExtensions with the type's VendorExtensions
                prop.getVendorExtensions().put(kIsParent, relatedModel.getVendorExtensions().get(kIsParent));
                prop.isEnum = relatedModel.isEnum;

            }
        }
    }

    private final String kIsChild = "x-is-child";
    private final String kIsParent = "x-is-parent";
    private final String kIsPure = "x-is-pure";
    private final String kSelfOnlyProps = "x-self-only-props";
    private final String kHasSelfOnlyProps = "x-has-self-only-props";
    private final String kAncestorOnlyProps = "x-ancestor-only-props";
    private final String kHasAncestorOnlyProps = "x-has-ancestor-only-props";
    private final String kSelfAndAncestorOnlyProps = "x-self-and-ancestor-only-props";
    private final String kHasSelfAndAncestorOnlyProps = "x-has-self-and-ancestor-only-props";
    private final String kParentDiscriminator = "x-parent-discriminator";

    // adapts codegen models and property to dart rules of inheritance
    private void adaptToDartInheritance(Map<String, ModelsMap> objs) {
        // get all models
        Map<String, CodegenModel> allModels = new HashMap<>();
        for (ModelsMap modelsEntries : objs.values()) {
            for (ModelMap modelsMap : modelsEntries.getModels()) {
                CodegenModel model = modelsMap.getModel();
                allModels.put(model.getClassname(), model);
            }
        }

        // all ancestors
        Set<String> allAncestorsForAllModelsFlat = new HashSet<>();
        // maps a model to its ancestors
        Map<String, Set<String>> allAncestorsForAllModels = new HashMap<>();
        for (java.util.Map.Entry<String, CodegenModel> cm : allModels.entrySet()) {
            Set<String> allAncestors = new HashSet<>();
            // get all ancestors
            // TODO: optimize this logic ?
            getAncestors(cm.getValue(), allModels, allAncestors);
            // just in case, a model can't be its own ancestor
            allAncestors.remove(cm.getKey());

            allAncestorsForAllModels.put(cm.getKey(), allAncestors);
            allAncestorsForAllModelsFlat.addAll(allAncestors);
        }


        Set<String> allPureClasses = new HashSet<>();
        // set isChild,isParent,isPure
        for (java.util.Map.Entry<String, CodegenModel> cmEntry : allModels.entrySet()) {
            String key = cmEntry.getKey();
            CodegenModel cm = cmEntry.getValue();
            // get all ancestors
            Set<String> allAncestors = allAncestorsForAllModels.get(key);

            // a class is a parent when it's an ancestor to another class
            boolean isParent = allAncestorsForAllModelsFlat.contains(key);
            // a class is a child when it has any ancestor
            boolean isChild = !allAncestors.isEmpty();
            // a class is pure when it's not a child, and has no oneOf nor anyOf
            boolean isPure = !isChild && (cm.oneOf == null || cm.oneOf.isEmpty())
                    && (cm.anyOf == null || cm.anyOf.isEmpty());

            cm.vendorExtensions.put(kIsChild, isChild);
            cm.vendorExtensions.put(kIsParent, isParent);
            cm.vendorExtensions.put(kIsPure, isPure);
            if (!isParent && (cm.oneOf == null || cm.oneOf.isEmpty())) {
                //discriminator has no meaning here
                if (cm.discriminator != null) {
                    cm.vendorExtensions.put(kParentDiscriminator, cm.discriminator);
                    cm.discriminator = null;
                }

            }
            // when pure:
            // vars = allVars = selfOnlyProperties = kSelfAndAncestorOnlyProps
            // ancestorOnlyProps = empty
            if (isPure) {
                cm.vendorExtensions.put(kSelfOnlyProps, new ArrayList<>(cm.getVars()));
                cm.vendorExtensions.put(kHasSelfOnlyProps, !cm.getVars().isEmpty());
                cm.vendorExtensions.put(kAncestorOnlyProps, new ArrayList<CodegenProperty>());
                cm.vendorExtensions.put(kHasAncestorOnlyProps, false);
                cm.vendorExtensions.put(kSelfAndAncestorOnlyProps, new ArrayList<>(cm.getVars()));
                cm.vendorExtensions.put(kHasSelfAndAncestorOnlyProps, !cm.getVars().isEmpty());

                allPureClasses.add(key);
            }
        }

        // handle impure models
        for (java.util.Map.Entry<String, CodegenModel> cmEntry : allModels.entrySet()) {
            String key = cmEntry.getKey();
            CodegenModel cm = cmEntry.getValue();
            if (allPureClasses.contains(key)) {
                continue;
            }
            // get all ancestors
            Set<String> allAncestors = allAncestorsForAllModels.get(key);

            // get direct parents
            // Set<String> directParentNames = cm.allOf == null ? new HashSet<>() :
            // cm.allOf;
            Set<String> compositeProperties = new HashSet<>();

            Set<String> compositeModelNames = new HashSet<String>();
            compositeModelNames.addAll(ObjectUtils.firstNonNull(cm.oneOf, new HashSet<>()));
            compositeModelNames.addAll(ObjectUtils.firstNonNull(cm.anyOf, new HashSet<>()));
            compositeModelNames.addAll(allAncestors);

            for (String compositeModelName : compositeModelNames) {
                CodegenModel model = allModels.get(compositeModelName);
                if (model == null)
                    continue;
                List<CodegenProperty> allVars = ObjectUtils.firstNonNull(model.getAllVars(), new ArrayList<>());
                for (CodegenProperty prop : allVars) {
                    compositeProperties.add(prop.getName());
                }
            }
            // dart classes declare selfOnlyProperties as direct members (they exist in
            // "vars")
            // for pure models, this will equal vars
            Map<String, CodegenProperty> selfOnlyProperties = new HashMap<>();

            // ancestorOnlyProperties are properties defined by all ancestors
            // NOTE: oneOf,anyOf are NOT considered ancestors
            // since a child in dart must implement ALL OF the parent (using implements)
            Map<String, CodegenProperty> ancestorOnlyProperties = new HashMap<>();

            // combines both selfOnlyProperties and ancestorOnlyProperties
            // this will be used by the custom serializer as "x-handled-vars" and
            // "x-has-handled-vars"
            Map<String, CodegenProperty> selfAndAncestorOnlyProperties = new HashMap<>();

            // STEP 1: calculating selfOnlyProperties
            // get all vars of all ancestors and add them to ancestorPropNames
            // Set<String> _ancestorPropNames = new HashSet<>();
            for (String ancestorKey : allAncestors) {
                CodegenModel ancestorCM = allModels.get(ancestorKey);
                for (CodegenProperty prop : ancestorCM.getVars()) {
                    ancestorOnlyProperties.put(prop.getName(), prop);
                }
            }
            for (CodegenProperty p : cm.getVars()) {
                p.isInherited = ancestorOnlyProperties.containsKey(p.getName());
                if (!p.isInherited && !compositeProperties.contains(p.getName())) {
                    selfOnlyProperties.put(p.getName(), p);
                }
            }
            selfAndAncestorOnlyProperties.putAll(selfOnlyProperties);
            selfAndAncestorOnlyProperties.putAll(ancestorOnlyProperties);

            cm.vendorExtensions.put(kSelfOnlyProps, new ArrayList<>(selfOnlyProperties.values()));
            cm.vendorExtensions.put(kHasSelfOnlyProps, !selfOnlyProperties.isEmpty());
            cm.vendorExtensions.put(kAncestorOnlyProps, new ArrayList<>(ancestorOnlyProperties.values()));
            cm.vendorExtensions.put(kHasAncestorOnlyProps, !ancestorOnlyProperties.isEmpty());
            cm.vendorExtensions.put(kSelfAndAncestorOnlyProps, new ArrayList<>(selfAndAncestorOnlyProperties.values()));
            cm.vendorExtensions.put(kHasSelfAndAncestorOnlyProps, !selfAndAncestorOnlyProperties.isEmpty());
            // fixes missing imports
            Set<String> interfaceImports = new HashSet<String>();
            interfaceImports.addAll(cm.allOf);
            interfaceImports.addAll(cm.oneOf);
            interfaceImports.addAll(cm.anyOf);
            cm.imports.addAll(rewriteImports(interfaceImports, true));
        }
    }

    /**
     * Computes the maximum allOf inheritance distance from {@code schemaName} to
     * {@code ancestorSchemaName}.
     *
     * <p>Returns {@code 0} when both schema names are equal, and {@code -1} when no
     * inheritance path exists. The {@code visited} set prevents infinite recursion on
     * cyclic graphs.
     */
    private int getSchemaInheritanceDepth(String schemaName, String ancestorSchemaName, Set<String> visited) {
        if (schemaName == null || ancestorSchemaName == null) {
            return -1;
        }
        if (schemaName.equals(ancestorSchemaName)) {
            return 0;
        }

        Schema currentSchema = ModelUtils.getSchema(openAPI, schemaName);
        if (currentSchema == null || currentSchema.getAllOf() == null || currentSchema.getAllOf().isEmpty()) {
            return -1;
        }

        int maxDepth = -1;
        for (Object parentObj : currentSchema.getAllOf()) {
            if (!(parentObj instanceof Schema)) {
                continue;
            }
            Schema parentSchema = (Schema) parentObj;
            String parentRef = parentSchema.get$ref();
            if (parentRef == null) {
                continue;
            }

            String parentSchemaName = ModelUtils.getSimpleRef(parentRef);
            if (ancestorSchemaName.equals(parentSchemaName)) {
                maxDepth = Math.max(maxDepth, 1);
                continue;
            }

            if (parentSchemaName != null && visited.add(parentSchemaName)) {
                int parentDepth = getSchemaInheritanceDepth(parentSchemaName, ancestorSchemaName, visited);
                if (parentDepth >= 0) {
                    maxDepth = Math.max(maxDepth, parentDepth + 1);
                }
                visited.remove(parentSchemaName);
            }
        }

        return maxDepth;
    }

    /**
     * Builds discriminator metadata and removes implicit/over-broad mappings so Dart
     * generation keeps a strict one-schema-per-discriminator-entry behavior.
     *
     * <p>For schema-local discriminators, only explicitly declared mappings are kept.
     * For inherited discriminators, mappings are restricted to true allOf descendants
     * of the current schema.
     */
    @Override
    protected CodegenDiscriminator createDiscriminator(String schemaName, Schema schema) {
        CodegenDiscriminator sub = super.createDiscriminator(schemaName, schema);
        if (sub == null) {
            return null;
        }

        if (sub.getMapping() != null) {
            // Defensive copy: avoid mutating shared mapping objects from the parsed spec.
            sub.setMapping(new LinkedHashMap<>(sub.getMapping()));
        }
        sub.setVendorExtensions(new LinkedHashMap<>(ObjectUtils.firstNonNull(sub.getVendorExtensions(), Collections.emptyMap())));

        Discriminator originalDiscriminator = getSchemaLocalDiscriminator(schema);
        if (originalDiscriminator != null) {
            Map<String, String> originalMapping = originalDiscriminator.getMapping();
            if (originalMapping != null && !originalMapping.isEmpty()) {
                // keep only explicitly declared mappings on the schema-local discriminator
                filterMappedModels(sub, mappedModel -> originalMapping.containsKey(mappedModel.getMappingName()));
            }
            orderMappedModelsBySchemaSpecificity(sub, schemaName);
            prepareDiscriminatorTemplateData(sub, schemaName, toModelName(schemaName));
            return sub;
        }

        // For inherited discriminators, keep real allOf descendants of this schema
        // (e.g. Reptile keeps Crocodile/Turtle, but not Bird from Animal's mapping).
        // Also preserve alternatives declared directly in this schema's oneOf/anyOf.
        Set<String> descendantSchemaNames = DiscriminatorUtils.getAllOfDescendants(openAPI, schemaName).stream()
                .map(MappedModel::getSchemaName)
                .filter(Objects::nonNull)
                .collect(Collectors.toSet());
        Set<String> declaredAlternatives = getComposedAlternativeSchemaNames(schema);

        if (ModelUtils.isComposedSchema(schema) && schema.getAllOf() != null) {
            filterMappedModels(sub, mappedModel -> descendantSchemaNames.contains(mappedModel.getSchemaName())
                    || declaredAlternatives.contains(mappedModel.getSchemaName())
                    || schemaName.equals(mappedModel.getSchemaName()));
        }

        orderMappedModelsBySchemaSpecificity(sub, schemaName);
        prepareDiscriminatorTemplateData(sub, schemaName, toModelName(schemaName));
        return sub;
    }

    /**
     * Prepares discriminator vendor extensions consumed by Dart templates.
     *
     * <p>The method separates non-self mapped models and records whether the
     * discriminator includes a self-mapping plus its mapping key.
     */
    private void prepareDiscriminatorTemplateData(CodegenDiscriminator discriminator, String schemaName, String modelName) {
        if (discriminator == null || discriminator.getMappedModels() == null) {
            return;
        }

        String selfMappingName = null;
        List<MappedModel> nonSelfMappedModels = new ArrayList<>();
        for (MappedModel mappedModel : discriminator.getMappedModels()) {
            boolean isSelfMapping = Objects.equals(schemaName, mappedModel.getSchemaName())
                    || Objects.equals(modelName, mappedModel.getModelName());
            if (isSelfMapping) {
                selfMappingName = mappedModel.getMappingName();
            } else {
                nonSelfMappedModels.add(mappedModel);
            }
        }

        Map<String, Object> discriminatorVendorExtensions = discriminator.getVendorExtensions();
        if (discriminatorVendorExtensions == null) {
            discriminatorVendorExtensions = new LinkedHashMap<>();
            discriminator.setVendorExtensions(discriminatorVendorExtensions);
        }

        discriminatorVendorExtensions.put(X_DISCRIMINATOR_MAPPED_MODELS_NONSELF, nonSelfMappedModels);
        discriminatorVendorExtensions.put(X_HAS_DISCRIMINATOR_SELF_MAPPING, selfMappingName != null);
        if (selfMappingName != null) {
            discriminatorVendorExtensions.put(X_DISCRIMINATOR_SELF_MAPPING_NAME, selfMappingName);
        } else {
            discriminatorVendorExtensions.remove(X_DISCRIMINATOR_SELF_MAPPING_NAME);
        }
    }

    /**
     * Orders discriminator mapped models by schema specificity relative to the owner
     * schema (deepest descendants first).
     *
     * <p>When two mappings have the same depth, the original insertion order is
     * preserved for deterministic output.
     */
    private void orderMappedModelsBySchemaSpecificity(CodegenDiscriminator discriminator, String ownerSchemaName) {
        if (discriminator.getMappedModels() == null || discriminator.getMappedModels().size() < 2) {
            return;
        }

        List<MappedModel> ordered = new ArrayList<>(discriminator.getMappedModels());
        Map<String, Integer> inheritanceDepthBySchema = new HashMap<>();
        Map<MappedModel, Integer> originalOrder = new HashMap<>();
        for (int i = 0; i < ordered.size(); i++) {
            MappedModel mappedModel = ordered.get(i);
            originalOrder.put(mappedModel, i);
            inheritanceDepthBySchema.computeIfAbsent(
                    mappedModel.getSchemaName(),
                    schemaName -> getSchemaInheritanceDepth(schemaName, ownerSchemaName, new HashSet<>())
            );
        }

        ordered.sort((left, right) -> {
            int leftDepth = inheritanceDepthBySchema.getOrDefault(left.getSchemaName(), -1);
            int rightDepth = inheritanceDepthBySchema.getOrDefault(right.getSchemaName(), -1);
            if (leftDepth != rightDepth) {
                return Integer.compare(rightDepth, leftDepth);
            }

            return Integer.compare(originalOrder.get(left), originalOrder.get(right));
        });

        discriminator.setMappedModels(new LinkedHashSet<>(ordered));
    }

    /**
     * Removes discriminator mapped models that do not satisfy the provided predicate.
     *
     * <p>Both the mapped model set and the optional mapping-name lookup map are kept
     * in sync.
     */
    private void filterMappedModels(CodegenDiscriminator discriminator, java.util.function.Predicate<MappedModel> keepPredicate) {
        for (MappedModel mappedModel : new HashSet<>(discriminator.getMappedModels())) {
            if (!keepPredicate.test(mappedModel)) {
                if (discriminator.getMapping() != null) {
                    discriminator.getMapping().remove(mappedModel.getMappingName());
                }
                discriminator.getMappedModels().remove(mappedModel);
            }
        }
    }

    /**
     * Returns the discriminator defined on the schema itself, including an inline
     * allOf segment, but excluding discriminators inherited from parent schemas.
     */
    private Discriminator getSchemaLocalDiscriminator(Schema schema) {
        if (schema == null) {
            return null;
        }

        if (schema.getDiscriminator() != null) {
            return schema.getDiscriminator();
        }

        if (ModelUtils.isComposedSchema(schema) && schema.getAllOf() != null) {
            // Prefer inline allOf discriminator (child-local) over inherited parent discriminators.
            for (Object allOfSchemaObj : schema.getAllOf()) {
                if (!(allOfSchemaObj instanceof Schema)) {
                    continue;
                }
                Schema allOfSchema = (Schema) allOfSchemaObj;
                if (allOfSchema.getDiscriminator() != null) {
                    return allOfSchema.getDiscriminator();
                }
            }
        }

        return null;
    }

    /**
     * Gets schema names referenced directly by oneOf/anyOf in the provided schema.
     */
    private Set<String> getComposedAlternativeSchemaNames(Schema schema) {
        Set<String> alternatives = new HashSet<>();
        if (schema == null || !ModelUtils.isComposedSchema(schema)) {
            return alternatives;
        }

        List<Schema> oneOfSchemas = schema.getOneOf();
        if (oneOfSchemas != null) {
            for (Schema oneOfSchema : oneOfSchemas) {
                String ref = oneOfSchema != null ? oneOfSchema.get$ref() : null;
                if (ref != null) {
                    alternatives.add(ModelUtils.getSimpleRef(ref));
                }
            }
        }

        List<Schema> anyOfSchemas = schema.getAnyOf();
        if (anyOfSchemas != null) {
            for (Schema anyOfSchema : anyOfSchemas) {
                String ref = anyOfSchema != null ? anyOfSchema.get$ref() : null;
                if (ref != null) {
                    alternatives.add(ModelUtils.getSimpleRef(ref));
                }
            }
        }

        return alternatives;
    }

    @Override
    public Map<String, ModelsMap> postProcessAllModels(Map<String, ModelsMap> objs) {
        objs = super.postProcessAllModels(objs);

        // For json_serializable, properly set up parent variables for inheritance
        if (SERIALIZATION_LIBRARY_JSON_SERIALIZABLE.equals(library)) {
            // Build a map of all models for quick lookup
            Map<String, CodegenModel> allModelsMap = new HashMap<>();
            for (ModelsMap modelsEntries : objs.values()) {
                for (ModelMap modelsMap : modelsEntries.getModels()) {
                    allModelsMap.put(modelsMap.getModel().getClassname(), modelsMap.getModel());
                }
            }

            // Process models with inheritance
            for (ModelsMap modelsEntries : objs.values()) {
                for (ModelMap mo : modelsEntries.getModels()) {
                    CodegenModel cm = mo.getModel();

                    if (cm.getParent() != null && !cm.getParent().isEmpty()) {
                        LOGGER.debug("Processing inheritance for model: {} (extends: {})", cm.getClassname(), cm.getParent());

                        CodegenModel parentModel = allModelsMap.get(cm.getParent());

                        if (parentModel != null && parentModel.getVars() != null && !parentModel.getVars().isEmpty()) {
                            // Set parent variables
                            cm.setParentVars(parentModel.getVars());

                            // Remove parent properties from child's vars to avoid duplication
                            Set<String> parentVarNames = cm.getParentVars().stream()
                                    .map(CodegenProperty::getName)
                                    .collect(Collectors.toSet());

                            cm.setVars(cm.getVars().stream()
                                    .filter(p -> !parentVarNames.contains(p.getName()))
                                    .collect(Collectors.toList())
                            );

                            LOGGER.debug("Inheritance setup complete for {}: {} parent properties moved to parentVars",
                                    cm.getClassname(), parentModel.getVars().size());
                        } else {
                            LOGGER.warn("Parent model '{}' not found or has no properties for child model '{}'",
                                    cm.getParent(), cm.getClassname());
                        }
                    }
                }
            }
        }

        if (SERIALIZATION_LIBRARY_BUILT_VALUE.equals(library)) {
            adaptToDartInheritance(objs);
            syncRootTypesWithInnerVars(objs);
            for (ModelsMap entry : objs.values()) {
                for (ModelMap mo : entry.getModels()) {
                    CodegenModel cm = mo.getModel();
                    if (cm != null && cm.discriminator != null) {
                        String ownerSchemaName = ObjectUtils.firstNonNull(cm.getSchemaName(), cm.getName(), cm.getClassname());
                        orderMappedModelsBySchemaSpecificity(cm.discriminator, ownerSchemaName);
                        prepareDiscriminatorTemplateData(cm.discriminator, cm.getSchemaName(), cm.classname);
                    }
                }
            }
        }

        // loop through models to update the imports
        for (ModelsMap entry : objs.values()) {
            for (ModelMap mo : entry.getModels()) {
                CodegenModel cm = mo.getModel();
                cm.imports = rewriteImports(cm.imports, true);
                cm.vendorExtensions.put("x-has-vars", !cm.vars.isEmpty());

                // Check if this model's classname has an import mapping.
                // If so, mark it so that supporting file templates (serializers, barrel)
                // can use the mapped import path instead of the default model/ path.
                if (importMapping().containsKey(cm.classname)) {
                    cm.vendorExtensions.put("x-is-import-mapped", true);
                    cm.vendorExtensions.put("x-import-path", importMapping().get(cm.classname));
                } else {
                    cm.vendorExtensions.put("x-is-import-mapped", false);
                    cm.vendorExtensions.put("x-import-path",
                            "package:" + pubName + "/" + sourceFolder + "/" + modelPackage() + "/" + cm.classFilename + ".dart");
                }
            }
        }

        return objs;
    }

    @Override
    public void postProcessModelProperty(CodegenModel model, CodegenProperty property) {
        super.postProcessModelProperty(model, property);
        if (SERIALIZATION_LIBRARY_BUILT_VALUE.equals(library)) {
            if (property.isEnum && property.getComposedSchemas() == null) {
                // enums are generated with built_value and make use of BuiltSet
                model.imports.add("BuiltSet");
            }

            if (property.isContainer) {
                // Figure out if there are any container type additionalProperties
                // that need a custom serializer builder factory added.
                final CodegenProperty items = property.items;
                if (items.getAdditionalProperties() != null) {
                    addBuiltValueSerializer(new BuiltValueSerializer(
                            items.isArray,
                            items.getUniqueItems(),
                            items.isMap,
                            items.items.isNullable,
                            items.getAdditionalProperties().dataType
                    ));
                }

                // Recursively register builder factories for every nested
                // container reachable from this property. Without this step,
                // shapes like Map<String, List<X>> (e.g. an OpenAPI object
                // with `additionalProperties: { type: array, items: ...}`)
                // never get a `BuiltList<X>` factory registered, and
                // built_value throws "No builder factory for BuiltList<X>"
                // at deserialization time.
                registerNestedBuilderFactories(property);
            }
        }
    }

    /**
     * Walk the CodegenProperty tree and register a built_value
     * BuilderFactory for every container node, including the top one.
     * Handles arbitrary nesting like {@code Map<String, List<X>>},
     * {@code List<Map<String, X>>}, {@code List<List<X>>}, etc.
     */
    private void registerNestedBuilderFactories(CodegenProperty prop) {
        if (prop == null || !prop.isContainer || prop.items == null) {
            return;
        }
        // Recurse first so deeper containers are registered too.
        registerNestedBuilderFactories(prop.items);

        if (prop.items.isContainer) {
            // Truly nested container (e.g. Map<String, List<X>>):
            // must use composite form because the simple constructor
            // cannot express the nested FullType.
            BuilderFactoryExpr expr = renderBuilderFactory(prop);
            if (expr != null) {
                addBuiltValueSerializer(BuiltValueSerializer.composite(
                        expr.fullTypeArgs,
                        expr.builderInstantiation));
            }
        } else {
            // Leaf container (e.g. List<X>, Map<String, X>): use the
            // same simple constructor the rest of the codegen uses so
            // the Set deduplicates correctly.
            addBuiltValueSerializer(new BuiltValueSerializer(
                    prop.isArray,
                    prop.getUniqueItems(),
                    prop.isMap,
                    prop.items.isNullable,
                    prop.items.dataType));
        }
    }

    /**
     * Render the FullType argument list and the matching Builder
     * instantiation for a container CodegenProperty.
     *
     * @return null if {@code prop} is not a container we can render.
     */
    private BuilderFactoryExpr renderBuilderFactory(CodegenProperty prop) {
        if (prop == null || !prop.isContainer || prop.items == null) {
            return null;
        }
        String innerFullType = renderInnerFullType(prop.items);
        String innerDart = renderDartType(prop.items);

        if (prop.isArray) {
            String collection = prop.getUniqueItems() ? "BuiltSet" : "BuiltList";
            String builder = prop.getUniqueItems() ? "SetBuilder" : "ListBuilder";
            return new BuilderFactoryExpr(
                    collection + ", [FullType(" + innerFullType + ")]",
                    builder + "<" + innerDart + ">");
        }
        if (prop.isMap) {
            return new BuilderFactoryExpr(
                    "BuiltMap, [FullType(String), FullType(" + innerFullType + ")]",
                    "MapBuilder<String, " + innerDart + ">");
        }
        return null;
    }

    /**
     * What goes inside {@code FullType(...)} for this property:
     * a leaf type name like {@code "Foo"}, or a nested expression like
     * {@code "BuiltList, [FullType(Foo)]"}.
     */
    private String renderInnerFullType(CodegenProperty prop) {
        if (prop == null) return "dynamic";
        if (!prop.isContainer || prop.items == null) {
            return prop.dataType;
        }
        String inner = renderInnerFullType(prop.items);
        if (prop.isArray) {
            String collection = prop.getUniqueItems() ? "BuiltSet" : "BuiltList";
            return collection + ", [FullType(" + inner + ")]";
        }
        if (prop.isMap) {
            return "BuiltMap, [FullType(String), FullType(" + inner + ")]";
        }
        return prop.dataType;
    }

    /**
     * Render the Dart type literal (e.g. {@code BuiltMap<String, BuiltList<Foo>>})
     * used inside the {@code () => XBuilder<...>()} lambda.
     */
    private String renderDartType(CodegenProperty prop) {
        if (prop == null) return "dynamic";
        if (!prop.isContainer || prop.items == null) {
            return prop.dataType;
        }
        String inner = renderDartType(prop.items);
        if (prop.isArray) {
            String collection = prop.getUniqueItems() ? "BuiltSet" : "BuiltList";
            return collection + "<" + inner + ">";
        }
        if (prop.isMap) {
            return "BuiltMap<String, " + inner + ">";
        }
        return prop.dataType;
    }

    private static final class BuilderFactoryExpr {
        final String fullTypeArgs;
        final String builderInstantiation;

        BuilderFactoryExpr(String fullTypeArgs, String builderInstantiation) {
            this.fullTypeArgs = fullTypeArgs;
            this.builderInstantiation = builderInstantiation;
        }
    }

    @Override
    public OperationsMap postProcessOperationsWithModels(OperationsMap objs, List<ModelMap> allModels) {
        super.postProcessOperationsWithModels(objs, allModels);
        OperationMap operations = objs.getOperations();
        processImports(operations.getOperation(), imports -> objs.put("imports", imports));
        return objs;
    }

    @Override
    public WebhooksMap postProcessWebhooksWithModels(WebhooksMap objs, List<ModelMap> allModels) {
        super.postProcessWebhooksWithModels(objs, allModels);
        OperationMap operations = objs.getWebhooks();
        processImports(operations.getOperation(), imports -> objs.put("imports", imports));
        return objs;
    }

    /**
     * Processes imports for operations or webhooks, applying the same logic to both.
     *
     * @param operationList the list of CodegenOperation to process
     * @param setImports the handler to apply the processed imports
     */
    private void processImports(List<CodegenOperation> operationList, java.util.function.Consumer<List<String>> setImports) {
        Set<String> resultImports = new HashSet<>();

        for (CodegenOperation op : operationList) {
            for (CodegenParameter param : op.allParams) {
                if (((op.isMultipart && param.isFormParam) || param.isBodyParam) && (param.isBinary || param.isFile)) {
                    param.dataType = param.dataType.replace("Uint8List", "MultipartFile");
                    param.baseType = param.baseType.replace("Uint8List", "MultipartFile");
                    op.imports.add("MultipartFile");

                    if (SERIALIZATION_LIBRARY_BUILT_VALUE.equals(library)) {
                        boolean skipFormModel = Boolean.parseBoolean(GlobalSettings.getProperty(CodegenConstants.SKIP_FORM_MODEL, "true"));
                        if (param.isFormParam && param.isContainer && !skipFormModel) {
                            // Because of skipFormModel=false, there is a model class generated which has
                            // "BuiltList<Uint8List>" as property and it requires the correct
                            // serializer imports to be added in order to compile.
                            addBuiltValueSerializerImport("Uint8List");
                        }
                    }
                }
            }

            // The MultipartFile handling above changes the type of some parameters from
            // `UInt8List`, the default for files, to `MultipartFile`.
            //
            // The following block removes the required import for Uint8List if it is no
            // longer in use.
            if (op.allParams.stream().noneMatch(param -> param.dataType.equals("Uint8List"))
                    && op.responses.stream().filter(response -> response.dataType != null)
                    .noneMatch(response -> response.dataType.equals("Uint8List"))) {
                // Remove unused imports after processing
                op.imports.remove("Uint8List");
            }

            if (SERIALIZATION_LIBRARY_JSON_SERIALIZABLE.equals(library) || SERIALIZATION_LIBRARY_FREEZED.equals(library)) {
                // built_value serialization uses Uint8List for all MultipartFile types
                // in json_serialization/freezed, MultipartFile is used as the file parameter type, but
                // MultipartFile isn't readable, instead we convert this to a Uint8List
                if (op.isResponseFile) {
                    op.imports.add("Uint8List");
                    op.returnType = "Uint8List";
                    op.returnBaseType = "Uint8List";
                }
            }

            resultImports.addAll(rewriteImports(op.imports, false));

            if (SERIALIZATION_LIBRARY_BUILT_VALUE.equals(library)) {

                for (CodegenParameter param : op.allParams) {
                    // Generate serializer factories for all container type parameters.
                    // But skip binary and file parameters, JSON serializers don't make sense there.
                    if (param.isContainer && !(param.isBinary || param.isFile)) {
                        addBuiltValueSerializer(new BuiltValueSerializer(
                                param.isArray,
                                param.uniqueItems,
                                param.isMap,
                                param.items.isNullable,
                                param.baseType
                        ));
                    }
                }
            }

            if ((SERIALIZATION_LIBRARY_BUILT_VALUE.equals(library) || SERIALIZATION_LIBRARY_JSON_SERIALIZABLE.equals(library))
                    && (op.getHasFormParams() || op.getHasQueryParams() || op.getHasPathParams())) {
                resultImports.add("package:" + pubName + "/" + sourceFolder + "/api_util.dart");
            }

            if (op.returnContainer != null && !(op.isResponseBinary || op.isResponseFile)) {
                addBuiltValueSerializer(new BuiltValueSerializer(
                        Objects.equals("array", op.returnContainer) || Objects.equals("set", op.returnContainer),
                        op.uniqueItems,
                        Objects.equals("map", op.returnContainer),
                        false,
                        op.returnBaseType
                ));
            }
        }
        // for some reason "import" structure is changed ..
        setImports.accept(resultImports.stream().sorted().collect(Collectors.toList()));
    }

    private void addBuiltValueSerializerImport(String type) {
        additionalProperties.compute("builtValueSerializerImports", (k, v) -> {
            Set<String> imports = v == null ? Sets.newHashSet() : ((Set<String>) v);
            imports.addAll(rewriteImports(Sets.newHashSet(type), true));
            return imports;
        });
    }

    /**
     * Adds the serializer to the global list of custom built_value serializers.
     *
     * @param serializer
     */
    private void addBuiltValueSerializer(BuiltValueSerializer serializer) {
        additionalProperties.compute("builtValueSerializers", (k, v) -> {
            Set<BuiltValueSerializer> serializers = v == null ? Sets.newHashSet() : ((Set<BuiltValueSerializer>) v);
            serializers.add(serializer);
            return serializers;
        });
    }

    private Set<String> rewriteImports(Set<String> originalImports, boolean isModel) {
        Set<String> resultImports = Sets.newHashSet();
        for (String modelImport : originalImports) {
            if (modelImport.startsWith("BuiltList", 0)) {
                modelImport = "BuiltList";
            } else if (modelImport.startsWith("BuiltSet", 0)) {
                modelImport = "BuiltSet";
            } else if (modelImport.startsWith("BuiltMap", 0)) {
                modelImport = "BuiltMap";
            }

            if (imports.containsKey(modelImport)) {
                String i = imports.get(modelImport);
                if (Objects.equals(i, DIO_IMPORT) && !isModel) {
                    // Don't add imports to operations that are already imported
                    continue;
                }
                resultImports.add(i);
            } else if (importMapping().containsKey(modelImport)) {
                resultImports.add(importMapping().get(modelImport));
            } else if (modelImport.startsWith("dart:")) { // import dart:* directly
                resultImports.add(modelImport);
            } else if (modelImport.startsWith("package:")) { // e.g. package:openapi/src/model/child.dart
                resultImports.add(modelImport);
            } else {
                resultImports.add("package:" + pubName + "/" + sourceFolder + "/" + modelPackage() + "/" + underscore(modelImport) + ".dart");
            }
        }
        return resultImports;
    }

    static class BuiltValueSerializer {

        final boolean isArray;

        @Getter final boolean uniqueItems;

        final boolean isMap;

        final boolean isNullable;

        @Getter final String dataType;

        // When non-null, the serializer is rendered verbatim from these
        // pre-computed strings instead of being dispatched through the
        // isArray/isMap branches in serializers.mustache. Used for
        // arbitrarily nested container types where dataType alone can't
        // express the FullType expression (e.g. Map<String, List<X>>).
        @Getter final String fullTypeArgs;

        @Getter final String builderInstantiation;

        private BuiltValueSerializer(boolean isArray, boolean uniqueItems, boolean isMap, boolean isNullable, String dataType) {
            this.isArray = isArray;
            this.uniqueItems = uniqueItems;
            this.isMap = isMap;
            this.isNullable = isNullable;
            this.dataType = dataType;
            this.fullTypeArgs = null;
            this.builderInstantiation = null;
        }

        private BuiltValueSerializer(String fullTypeArgs, String builderInstantiation) {
            this.isArray = false;
            this.uniqueItems = false;
            this.isMap = false;
            this.isNullable = false;
            this.dataType = "";
            this.fullTypeArgs = fullTypeArgs;
            this.builderInstantiation = builderInstantiation;
        }

        /**
         * Build a serializer for a nested-container BuilderFactory whose
         * type signature can't be expressed by the simple
         * (isArray, isMap, dataType) form. {@code fullTypeArgs} is the
         * argument list for {@code FullType(...)} (without the wrapping
         * call) and {@code builderInstantiation} is the inside of
         * {@code () => ...()}.
         */
        public static BuiltValueSerializer composite(String fullTypeArgs, String builderInstantiation) {
            return new BuiltValueSerializer(fullTypeArgs, builderInstantiation);
        }

        public boolean isArray() {
            return isArray;
        }

        public boolean isMap() {
            return isMap;
        }

        public boolean isNullable() {
            return isNullable;
        }

        @Override
        public boolean equals(Object o) {
            if (this == o) return true;
            if (o == null || getClass() != o.getClass()) return false;
            BuiltValueSerializer that = (BuiltValueSerializer) o;
            if (fullTypeArgs != null || that.fullTypeArgs != null) {
                return Objects.equals(fullTypeArgs, that.fullTypeArgs)
                        && Objects.equals(builderInstantiation, that.builderInstantiation);
            }
            return isArray == that.isArray && uniqueItems == that.uniqueItems && isMap == that.isMap && isNullable == that.isNullable && dataType.equals(that.dataType);
        }

        @Override
        public int hashCode() {
            if (fullTypeArgs != null) {
                return Objects.hash(fullTypeArgs, builderInstantiation);
            }
            return Objects.hash(isArray, uniqueItems, isMap, isNullable, dataType);
        }
    }
}
