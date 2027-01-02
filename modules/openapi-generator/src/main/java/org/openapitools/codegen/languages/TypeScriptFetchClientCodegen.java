/*
 * Copyright 2018 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 * Copyright 2018 SmartBear Software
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

import com.fasterxml.jackson.databind.node.TextNode;
import com.google.common.collect.ImmutableMap;
import com.samskivert.mustache.Mustache;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.PathItem;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.parameters.HeaderParameter;
import io.swagger.v3.oas.models.parameters.Parameter;
import io.swagger.v3.oas.models.parameters.RequestBody;
import io.swagger.v3.oas.models.responses.ApiResponse;
import io.swagger.v3.oas.models.servers.Server;
import io.swagger.v3.parser.util.SchemaTypeUtil;
import lombok.Getter;
import lombok.Setter;
import org.openapitools.codegen.*;
import org.openapitools.codegen.meta.features.DocumentationFeature;
import org.openapitools.codegen.meta.features.SecurityFeature;
import org.openapitools.codegen.model.ModelMap;
import org.openapitools.codegen.model.ModelsMap;
import org.openapitools.codegen.model.OperationsMap;
import org.openapitools.codegen.model.WebhooksMap;
import org.openapitools.codegen.templating.mustache.IndentedLambda;
import org.openapitools.codegen.utils.ModelUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.util.*;
import java.util.function.BiConsumer;
import java.util.function.Function;
import java.util.stream.Collectors;

import static java.util.Objects.nonNull;
import static org.openapitools.codegen.model.EnumVarMap.ENUM_VARS;
import static org.openapitools.codegen.utils.CamelizeOption.LOWERCASE_FIRST_LETTER;
import static org.openapitools.codegen.utils.EnumUtils.getEnumVars;
import static org.openapitools.codegen.utils.OnceLogger.once;
import static org.openapitools.codegen.utils.StringUtils.*;

/**
 * <p>Mustache templates are located in {@code src/main/resources/typescript-fetch/}.
 */
public class TypeScriptFetchClientCodegen extends AbstractTypeScriptClientCodegen {
    private final Logger LOGGER = LoggerFactory.getLogger(TypeScriptFetchClientCodegen.class);

    public static final String NPM_REPOSITORY = "npmRepository";
    public static final String WITH_INTERFACES = "withInterfaces";
    public static final String USE_SINGLE_REQUEST_PARAMETER = "useSingleRequestParameter";
    public static final String PREFIX_PARAMETER_INTERFACES = "prefixParameterInterfaces";
    public static final String WITHOUT_RUNTIME_CHECKS = "withoutRuntimeChecks";
    public static final String DATE_LIBRARY = "dateLibrary";
    public static final String DATE_LIBRARY_DESC = "Option. Date library to use.";
    public static final String DATE_LIBRARY_DATE = "date";
    public static final String DATE_LIBRARY_STRING = "string";
    public static final String DATE_LIBRARY_TEMPORAL = "temporal";
    public static final String GENERATE_ANY_OF_AS_UNION = "generateAnyOfAsUnion";
    public static final String GENERATE_ANY_OF_AS_UNION_DESC = "Generate anyOf schemas as TypeScript union types instead of one interface merging all members' properties. A value matching several object members keeps the properties of all of them. An anyOf schema that also declares its own properties, required, or additionalProperties, or that is combined with allOf or oneOf, stays an interface.";
    public static final String STRING_ENUMS = "stringEnums";
    public static final String STRING_ENUMS_DESC = "Generate string enums instead of objects for enum values.";
    public static final String IMPORT_FILE_EXTENSION_SWITCH = "importFileExtension";
    public static final String IMPORT_FILE_EXTENSION_SWITCH_DESC = "File extension to use with relative imports. Set it to '.js' or '.mjs' when using [ESM](https://nodejs.org/api/esm.html).";
    public static final String FILE_NAMING = "fileNaming";
    public static final String KEBAB_CASE = "kebab-case";
    public static final String CAMEL_CASE = "camelCase";
    public static final String PASCAL_CASE = "PascalCase";
    public static final String USE_SQUARE_BRACKETS_IN_ARRAY_NAMES = "useSquareBracketsInArrayNames";
    public static final String VALIDATION_ATTRIBUTES = "validationAttributes";
    public static final String WITH_REQUEST_OPTS_IN_INTERFACE = "withRequestOptsInInterface";

    @Getter @Setter
    protected String npmRepository = null;
    @Getter @Setter
    protected String importFileExtension = "";
    private boolean useSingleRequestParameter = true;
    private boolean prefixParameterInterfaces = false;
    private boolean withRequestOptsInInterface = true;
    protected boolean addedApiIndex = false;
    protected boolean addedModelIndex = false;
    protected boolean withoutRuntimeChecks = false;
    protected String dateLibrary = DATE_LIBRARY_DATE;
    protected boolean generateAnyOfAsUnion = false;
    protected boolean stringEnums = false;
    protected String fileNaming = PASCAL_CASE;
    protected String apiDocPath = "docs";
    protected String modelDocPath = "docs";

    // "Saga and Record" mode.
    public static final String SAGAS_AND_RECORDS = "sagasAndRecords";
    public static final String DETECT_PASSTHROUGH_MODELS_WITH_SUFFIX_AND_FIELD = "detectPassthroughModelsWithSuffixAndField";
    public static final String INFER_UNIQUE_ID_FROM_NAME_SUFFIX = "inferUniqueIdFromNameSuffix";
    public static final String INFER_ENTITY_FROM_UNIQUE_ID_WITH_NAME = "inferEntityFromUniqueIdWithName";
    public static final String PACKAGE_AS_SOURCE_ONLY_LIBRARY = "packageAsSourceOnlyLibrary";

    private static final String X_IS_UNIQUE_ID = "x-isUniqueId";
    private static final String X_ENTITY_ID = "x-entityId";
    private static final String X_OPERATION_RETURN_PASSTHROUGH = "x-operationReturnPassthrough";
    private static final String X_KEEP_AS_JS_OBJECT = "x-keepAsJSObject";
    private static final String X_TYPESCRIPT_FETCH_API_EXAMPLE = "x-typescriptFetchApiExample";
    private static final String X_HAS_DATE_VARS = "x-hasDateVars";
    private static final String X_NESTED_FROM_JSON = "x-nestedFromJson";
    private static final String X_NESTED_TO_JSON = "x-nestedToJson";
    private static final String BLOB_API_EXAMPLE = "new Blob(['example file content'], { type: 'application/octet-stream' })";
    private static final String DATE_TYPE = "date";
    private static final String DATE_TIME_TYPE = "DateTime";
    private static final String TS_DATE_TYPE = "Date";
    private static final String TS_TEMPORAL_INSTANT_TYPE = "Temporal.Instant";
    private static final String TS_TEMPORAL_PLAIN_DATE_TYPE = "Temporal.PlainDate";

    protected boolean sagasAndRecords = false;
    @Getter @Setter
    protected String detectPassthroughModelsWithSuffixAndField = null; // Ex: "Response;data"
    @Setter protected boolean inferUniqueIdFromNameSuffix = false;
    @Getter @Setter
    protected String inferEntityFromUniqueIdWithName = null;
    @Setter protected boolean packageAsSourceOnlyLibrary = false;
    @Getter @Setter
    protected Boolean generateValidationAttributes = false;

    public TypeScriptFetchClientCodegen() {
        super();

        modifyFeatureSet(features -> features
                .includeDocumentationFeatures(DocumentationFeature.Readme)
                .includeSecurityFeatures(SecurityFeature.BearerToken));

        // clear import mapping (from default generator) as TS does not use it
        // at the moment
        importMapping.clear();

        outputFolder = "generated-code" + File.separator + "typescript-fetch";
        embeddedTemplateDir = templateDir = "typescript-fetch";

        this.apiTemplateFiles.put("apis.mustache", ".ts");
        this.apiDocTemplateFiles.put("api_doc.mustache", ".md");
        this.modelDocTemplateFiles.put("model_doc.mustache", ".md");

        this.addExtraReservedWords();

        // A null-only schema uses the TypeScript literal, with no model import.
        typeMapping.put("null", "null");
        languageSpecificPrimitives.addAll(Arrays.asList(
                "null",
                TS_TEMPORAL_INSTANT_TYPE,
                TS_TEMPORAL_PLAIN_DATE_TYPE
        ));

        supportModelPropertyNaming(CodegenConstants.MODEL_PROPERTY_NAMING_TYPE.camelCase);
        this.cliOptions.add(new CliOption(NPM_REPOSITORY, "Use this property to set an url your private npmRepo in the package.json"));
        this.cliOptions.add(new CliOption(WITH_INTERFACES, "Setting this property to true will generate interfaces next to the default class implementations.", SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.FALSE.toString()));
        this.cliOptions.add(new CliOption(CodegenConstants.USE_SINGLE_REQUEST_PARAMETER, CodegenConstants.USE_SINGLE_REQUEST_PARAMETER_DESC, SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.TRUE.toString()));
        this.cliOptions.add(new CliOption(PREFIX_PARAMETER_INTERFACES, "Setting this property to true will generate parameter interface declarations prefixed with API class name to avoid name conflicts.", SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.FALSE.toString()));
        this.cliOptions.add(new CliOption(WITHOUT_RUNTIME_CHECKS, "Setting this property to true will remove any runtime checks on the request and response payloads. Payloads will be casted to their expected types.", SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.FALSE.toString()));

        CliOption dateLibraryOption = new CliOption(DATE_LIBRARY, DATE_LIBRARY_DESC).defaultValue(this.getDateLibrary());
        Map<String, String> dateOptions = new HashMap<>();
        dateOptions.put(DATE_LIBRARY_DATE, "Native Date. `format: date` and `format: date-time` are both mapped to Date and (de)serialized by the runtime.");
        dateOptions.put(DATE_LIBRARY_STRING, "Plain string. Values are passed through untouched, leaving date handling to the consumer.");
        dateOptions.put(DATE_LIBRARY_TEMPORAL, "Native Temporal. `format: date` is mapped to Temporal.PlainDate and `format: date-time` is mapped to Temporal.Instant and (de)serialized by the runtime. (Experimental support) ");
        dateLibraryOption.setEnum(dateOptions);
        this.cliOptions.add(dateLibraryOption);
        this.cliOptions.add(new CliOption(SAGAS_AND_RECORDS, "Setting this property to true will generate additional files for use with redux-saga and immutablejs.", SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.FALSE.toString()));
        this.cliOptions.add(new CliOption(GENERATE_ANY_OF_AS_UNION, GENERATE_ANY_OF_AS_UNION_DESC, SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.FALSE.toString()));
        this.cliOptions.add(new CliOption(STRING_ENUMS, STRING_ENUMS_DESC, SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.FALSE.toString()));
        this.cliOptions.add(new CliOption(IMPORT_FILE_EXTENSION_SWITCH, IMPORT_FILE_EXTENSION_SWITCH_DESC).defaultValue(""));
        this.cliOptions.add(new CliOption(FILE_NAMING, "Naming convention for the output files: 'PascalCase', 'camelCase', 'kebab-case'.").defaultValue(this.fileNaming));
        this.cliOptions.add(new CliOption(USE_SQUARE_BRACKETS_IN_ARRAY_NAMES, "Setting this property to true will add brackets to array attribute names, e.g. my_values[].", SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.FALSE.toString()));
        this.cliOptions.add(new CliOption(VALIDATION_ATTRIBUTES, "Setting this property to true will generate the validation attributes of model properties.", SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.FALSE.toString()));
        this.cliOptions.add(new CliOption(WITH_REQUEST_OPTS_IN_INTERFACE, "Setting this property to true will include *RequestOpts methods in the API interface declarations. Set to false to keep them only on the class.", SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.TRUE.toString()));
        // ES6 output is always generated and no template reads supportsES6, so hide the inherited option
        removeOption(CodegenConstants.SUPPORTS_ES6);
    }

    @Override
    public String toApiFilename(String name) {
        return convertUsingFileNamingConvention(super.toApiFilename(name));
    }

    @Override
    public String toModelFilename(String name) {
        return convertUsingFileNamingConvention(super.toModelFilename(name));
    }

    @Override
    public String toModelDocFilename(String name) {
        return toModelName(name);
    }

    /**
     * Converts the original name according to the current <code>fileNaming</code> strategy.
     *
     * @param originalName the original name to transform
     * @return the transformed name
     */
    private String convertUsingFileNamingConvention(String originalName) {
        String name = originalName;
        if (KEBAB_CASE.equals(fileNaming)) {
            name = dashize(underscore(name));
        } else if (CAMEL_CASE.equals(fileNaming)) {
            name = camelize(name, LOWERCASE_FIRST_LETTER);
        }
        return name;
    }

    @Override
    public String getName() {
        return "typescript-fetch";
    }

    @Override
    public String getHelp() {
        return "Generates a TypeScript client library using Fetch API (beta).";
    }

    public Boolean getWithoutRuntimeChecks() {
        return withoutRuntimeChecks;
    }

    public void setWithoutRuntimeChecks(Boolean withoutRuntimeChecks) {
        this.withoutRuntimeChecks = withoutRuntimeChecks;
    }

    public String getDateLibrary() {
        return this.dateLibrary;
    }

    public void setDateLibrary(String dateLibrary) {
        this.dateLibrary = dateLibrary;
    }

    public Boolean getGenerateAnyOfAsUnion() {
        return this.generateAnyOfAsUnion;
    }

    public void setGenerateAnyOfAsUnion(Boolean generateAnyOfAsUnion) {
        this.generateAnyOfAsUnion = generateAnyOfAsUnion;
    }

    public Boolean getStringEnums() {
        return this.stringEnums;
    }

    public void setStringEnums(Boolean stringEnums) {
        this.stringEnums = stringEnums;
    }

    /**
     * Set the file naming type.
     *
     * @param fileNaming the file naming to use
     */
    public void setFileNaming(String fileNaming) {
        if (PASCAL_CASE.equals(fileNaming) || CAMEL_CASE.equals(fileNaming) || KEBAB_CASE.equals(fileNaming)) {
            this.fileNaming = fileNaming;
        } else {
            throw new IllegalArgumentException("Invalid file naming '" +
                    fileNaming + "'. Must be 'PascalCase', 'camelCase' or 'kebab-case'");
        }
    }

    public Boolean getSagasAndRecords() {
        return sagasAndRecords;
    }

    public void setSagasAndRecords(Boolean sagasAndRecords) {
        this.sagasAndRecords = sagasAndRecords;
    }

    public String getPassthroughSuffix() {
        return detectPassthroughModelsWithSuffixAndField != null ? detectPassthroughModelsWithSuffixAndField.split("\\.")[0] : null;
    }

    public String getPassthroughField() {
        return detectPassthroughModelsWithSuffixAndField != null ? detectPassthroughModelsWithSuffixAndField.split("\\.")[1] : null;
    }

    public boolean getInferUniqueIdFromNameSuffix() {
        return inferUniqueIdFromNameSuffix;
    }

    public boolean getPackageAsSourceOnlyLibrary() {
        return packageAsSourceOnlyLibrary;
    }

    public boolean isUniqueIdAccordingToNameSuffix(String name) {
        if (name == null) {
            return false;
        }
        return "id".equals(name) ||
                "ids".equals(name) ||
                (name.length() >= 3 && name.endsWith("Id")) ||
                (name.length() >= 4 && name.endsWith("Ids"));
    }

    @Override
    public void processOpts() {
        super.processOpts();
        // runtime.ts only carries the ExclusiveUnion helper when the option that needs it is on, so an
        // ordinary client is byte-for-byte what it was
        additionalProperties.put(CodegenConstants.SPLIT_OPERATIONS_BY_CONTENT_TYPE, splitOperationsByContentType);
        additionalProperties.put("isOriginalModelPropertyNaming", getModelPropertyNaming() == CodegenConstants.MODEL_PROPERTY_NAMING_TYPE.original);
        additionalProperties.put("modelPropertyNaming", getModelPropertyNaming().name());

        String sourceDir = "";
        if (additionalProperties.containsKey(NPM_NAME)) {
            sourceDir = "src" + File.separator;
        }

        this.apiPackage = sourceDir + "apis";
        this.modelPackage = sourceDir + "models";

        // make api and model doc path available in mustache template
        additionalProperties.put("apiDocPath", apiDocPath);
        additionalProperties.put("modelDocPath", modelDocPath);

        supportingFiles.add(new SupportingFile("index.mustache", sourceDir, "index.ts"));
        supportingFiles.add(new SupportingFile("runtime.mustache", sourceDir, "runtime.ts"));

        if (additionalProperties.containsKey(IMPORT_FILE_EXTENSION_SWITCH)) {
            this.setImportFileExtension(additionalProperties.get(IMPORT_FILE_EXTENSION_SWITCH).toString());
        }
        writePropertyBack(IMPORT_FILE_EXTENSION_SWITCH, getImportFileExtension());

        if (additionalProperties.containsKey(CodegenConstants.USE_SINGLE_REQUEST_PARAMETER)) {
            this.setUseSingleRequestParameter(convertPropertyToBoolean(CodegenConstants.USE_SINGLE_REQUEST_PARAMETER));
        }
        writePropertyBack(CodegenConstants.USE_SINGLE_REQUEST_PARAMETER, getUseSingleRequestParameter());

        if (additionalProperties.containsKey(PREFIX_PARAMETER_INTERFACES)) {
            this.setPrefixParameterInterfaces(convertPropertyToBoolean(PREFIX_PARAMETER_INTERFACES));
        }
        writePropertyBack(PREFIX_PARAMETER_INTERFACES, getPrefixParameterInterfaces());

        if (additionalProperties.containsKey(WITH_REQUEST_OPTS_IN_INTERFACE)) {
            this.setWithRequestOptsInInterface(convertPropertyToBoolean(WITH_REQUEST_OPTS_IN_INTERFACE));
        }
        writePropertyBack(WITH_REQUEST_OPTS_IN_INTERFACE, getWithRequestOptsInInterface());

        if (additionalProperties.containsKey(NPM_NAME)) {
            addNpmPackageGeneration();
        }

        if (additionalProperties.containsKey(WITHOUT_RUNTIME_CHECKS)) {
            this.setWithoutRuntimeChecks(convertPropertyToBoolean(WITHOUT_RUNTIME_CHECKS));
        }
        writePropertyBack(WITHOUT_RUNTIME_CHECKS, getWithoutRuntimeChecks());

        if (additionalProperties.containsKey(GENERATE_ANY_OF_AS_UNION)) {
            this.setGenerateAnyOfAsUnion(convertPropertyToBoolean(GENERATE_ANY_OF_AS_UNION));
        }

        if (additionalProperties.containsKey(STRING_ENUMS)) {
            this.setStringEnums(convertPropertyToBoolean(STRING_ENUMS));
            additionalProperties.put("stringEnums", this.stringEnums);
        }

        if (additionalProperties.containsKey(FILE_NAMING)) {
            this.setFileNaming(additionalProperties.get(FILE_NAMING).toString());
        }

        if (additionalProperties.containsKey(DATE_LIBRARY)) {
            this.setDateLibrary(additionalProperties.get(DATE_LIBRARY).toString());
        }

        if (!withoutRuntimeChecks) {
            this.modelTemplateFiles.put("models.mustache", ".ts");
        }
        additionalProperties.put("modelSerializersEnabled", !withoutRuntimeChecks);

        // `date` needs the model (de)serialization to convert with, which
        // withoutRuntimeChecks removes: the raw string would just be cast to Date.
        if (withoutRuntimeChecks && (DATE_LIBRARY_DATE.equals(this.dateLibrary) || DATE_LIBRARY_TEMPORAL.equals(this.dateLibrary))) {
            if (additionalProperties.containsKey(DATE_LIBRARY)) {
                LOGGER.warn("{}={} is not compatible with {}=true; falling back to {}={}.",
                        DATE_LIBRARY, this.dateLibrary, WITHOUT_RUNTIME_CHECKS, DATE_LIBRARY, DATE_LIBRARY_STRING);
            }
            this.dateLibrary = DATE_LIBRARY_STRING;
        }

        if (DATE_LIBRARY_DATE.equals(this.dateLibrary)) {
            typeMapping.put(DATE_TYPE, TS_DATE_TYPE);
            typeMapping.put(DATE_TIME_TYPE, TS_DATE_TYPE);
        } else if (DATE_LIBRARY_TEMPORAL.equals(this.dateLibrary)) {
            typeMapping.put(DATE_TYPE, TS_TEMPORAL_PLAIN_DATE_TYPE);
            typeMapping.put(DATE_TIME_TYPE, TS_TEMPORAL_INSTANT_TYPE);
        } else {
            typeMapping.put(DATE_TYPE, "string");
            typeMapping.put(DATE_TIME_TYPE, "string");
        }
        additionalProperties.put(DATE_LIBRARY, this.dateLibrary);
        // Mustache cannot compare strings, so expose the selected library as a flag.
        additionalProperties.put("isDateLibraryDate", DATE_LIBRARY_DATE.equals(this.dateLibrary));
        additionalProperties.put("isDateLibraryString", DATE_LIBRARY_STRING.equals(this.dateLibrary));
        additionalProperties.put("isDateLibraryTemporal", DATE_LIBRARY_TEMPORAL.equals(this.dateLibrary));

        if (additionalProperties.containsKey(SAGAS_AND_RECORDS)) {
            this.setSagasAndRecords(convertPropertyToBoolean(SAGAS_AND_RECORDS));
            if (this.getSagasAndRecords()) {
                apiTemplateFiles.put("sagas.mustache", "Sagas.ts");
                modelTemplateFiles.put("records.mustache", "Record.ts");
                supportingFiles.add(new SupportingFile("runtimeSagasAndRecords.mustache", sourceDir, "runtimeSagasAndRecords.ts"));
                supportingFiles.add(new SupportingFile("ApiEntitiesRecord.mustache", sourceDir, "ApiEntitiesRecord.ts"));
                supportingFiles.add(new SupportingFile("ApiEntitiesReducer.mustache", sourceDir, "ApiEntitiesReducer.ts"));
                supportingFiles.add(new SupportingFile("ApiEntitiesSelectors.mustache", sourceDir, "ApiEntitiesSelectors.ts"));

                if (additionalProperties.containsKey(DETECT_PASSTHROUGH_MODELS_WITH_SUFFIX_AND_FIELD)) {
                    this.setDetectPassthroughModelsWithSuffixAndField((String) additionalProperties.get(DETECT_PASSTHROUGH_MODELS_WITH_SUFFIX_AND_FIELD));
                }
                if (additionalProperties.containsKey(INFER_UNIQUE_ID_FROM_NAME_SUFFIX)) {
                    this.setInferUniqueIdFromNameSuffix(convertPropertyToBoolean(INFER_UNIQUE_ID_FROM_NAME_SUFFIX));
                }
                if (additionalProperties.containsKey(INFER_ENTITY_FROM_UNIQUE_ID_WITH_NAME)) {
                    this.setInferEntityFromUniqueIdWithName((String) additionalProperties.get(INFER_ENTITY_FROM_UNIQUE_ID_WITH_NAME));
                }
                if (additionalProperties.containsKey(PACKAGE_AS_SOURCE_ONLY_LIBRARY)) {
                    this.setPackageAsSourceOnlyLibrary(convertPropertyToBoolean(PACKAGE_AS_SOURCE_ONLY_LIBRARY));
                }

                this.addExtraReservedWordsForSagasAndRecords();

                if (this.getPackageAsSourceOnlyLibrary()) {
                    supportingFiles.add(new SupportingFile("sourceLibraryIndex.mustache", "", "index.ts"));
                }
            }
        }

        convertPropertyToBooleanAndWriteBack(VALIDATION_ATTRIBUTES, this::setGenerateValidationAttributes);
    }

    @Override
    public String apiDocFileFolder() {
        return (outputFolder + File.separator + apiDocPath);
    }

    @Override
    public String modelDocFileFolder() {
        return (outputFolder + File.separator + modelDocPath);
    }

    @Override
    public String toEnumDefaultValue(String value, String datatype) {
        if (this.getSagasAndRecords()) {
            return datatype + "." + value;
        }
        return super.toEnumDefaultValue(value, datatype);
    }

    @Override
    protected String getEnumDefaultValue(String defaultValue, String dataType) {
        if (this.getSagasAndRecords()) {
            return defaultValue;
        }
        return super.getEnumDefaultValue(defaultValue, dataType);
    }


    @Override
    protected ImmutableMap.Builder<String, Mustache.Lambda> addMustacheLambdas() {
        ImmutableMap.Builder<String, Mustache.Lambda> lambdas = super.addMustacheLambdas();
        lambdas.put("indented_star_1", new IndentedLambda(1, " ", "* ", false, false));
        lambdas.put("indented_star_4", new IndentedLambda(5, " ", "* ", false, false));
        // the shared indented_N lambdas indent blank lines too, leaving trailing whitespace; these skip
        // them, so a flush-left partial can be shared between call sites at different depths
        lambdas.put("indented_8_skip_blank", new IndentedLambda(8, " ", false, true));
        return lambdas;
    }

    @Override
    public String getTypeDeclaration(Schema p) {
        if (ModelUtils.isFileSchema(p)) {
            return "Blob";
        } else if (ModelUtils.isBinarySchema(p)) {
            return "Blob";
        }
        return super.getTypeDeclaration(p);
    }

    @Override
    protected void addAdditionPropertiesToCodeGenModel(CodegenModel codegenModel, Schema schema) {
        codegenModel.additionalPropertiesType = getTypeDeclaration(ModelUtils.getAdditionalProperties(schema));
        addImport(codegenModel, codegenModel.additionalPropertiesType);
    }

    @Override
    public ModelsMap postProcessModels(ModelsMap objs) {
        // postProcessModelsEnum applies inner enum fixes via the parent class override
        List<ModelMap> models = postProcessModelsEnum(objs).getModels();

        // process enum and custom properties in models
        for (ModelMap mo : models) {
            ExtendedCodegenModel cm = (ExtendedCodegenModel) mo.getModel();
            cm.imports = new TreeSet<>(cm.imports);
            this.processCodeGenModel(cm);
            // Mirrors the branches in modelGeneric.mustache that call the date helpers, so a
            // model without dates does not import them.
            cm.vendorExtensions.put(X_HAS_DATE_VARS, cm.vars.stream()
                    .filter(ExtendedCodegenProperty.class::isInstance)
                    .map(ExtendedCodegenProperty.class::cast)
                    .anyMatch(v -> v.isPrimitiveType && !v.isArray && (v.isDateType() || v.isDateTimeType())));
            for (CodegenProperty v : cm.vars) {
                if (isNestedContainerOfModels(v)) {
                    v.vendorExtensions.put(X_NESTED_FROM_JSON, nestedContainerConversion(v, "json['" + v.baseName + "']", "FromJSON", 0));
                    v.vendorExtensions.put(X_NESTED_TO_JSON, nestedContainerConversion(v, "value['" + v.name + "']", "ToJSON", 0));
                }
            }
        }

        // Add supporting file only if we plan to generate files in /models
        if (!objs.isEmpty() && !addedModelIndex) {
            addedModelIndex = true;
            supportingFiles.add(new SupportingFile("models.index.mustache", modelPackage().replace('.', File.separatorChar), "index.ts"));
        }

        return objs;
    }

    @Override
    public void postProcessParameter(CodegenParameter parameter) {
        super.postProcessParameter(parameter);
        if (isBinaryFormArray(parameter)) {
            parameter.isFile = true;
            parameter.isCollectionFormatMulti = true;
        }
    }

    private void addMultipartFileArrayApiExampleValues(OperationsMap operations) {
        for (CodegenOperation operation : operations.getOperations().getOperation()) {
            if (operation.allParams == null || operation.allParams.stream().noneMatch(TypeScriptFetchClientCodegen::isBinaryFormArray)) {
                continue;
            }

            for (CodegenParameter parameter : operation.allParams) {
                setApiExampleValue(parameter);
            }
        }
    }

    private void setApiExampleValue(CodegenParameter parameter) {
        String example = toApiExampleValue(parameter);
        if (example != null) {
            parameter.vendorExtensions.put(X_TYPESCRIPT_FETCH_API_EXAMPLE, example);
        }
    }

    private String toApiExampleValue(CodegenParameter parameter) {
        if (isBinaryFormArray(parameter)) {
            return "[" + BLOB_API_EXAMPLE + "]";
        } else if (parameter.isFile || parameter.isBinary) {
            return BLOB_API_EXAMPLE;
        } else if (parameter.isString) {
            String example = parameter.example;
            if (example == null) {
                example = parameter.paramName + "_example";
            }
            return "'" + escapeText(example) + "'";
        }
        return null;
    }

    @Override
    public Map<String, ModelsMap> postProcessAllModels(Map<String, ModelsMap> objs) {
        List<ExtendedCodegenModel> allModels = new ArrayList<>();
        List<String> entityModelClassnames = new ArrayList<>();

        Map<String, ModelsMap> result = super.postProcessAllModels(objs);
        for (ModelsMap entry : result.values()) {
            for (ModelMap model : entry.getModels()) {
                ExtendedCodegenModel codegenModel = (ExtendedCodegenModel) model.getModel();
                boolean importsPresent = !codegenModel.imports.isEmpty();

                // When legacyDiscriminatorBehaviour = false, DefaultCodegen will add the mapped models of the
                // discriminator to codegenModel.imports, causing us to duplicate the import if we don't remove them
                CodegenDiscriminator discriminator = codegenModel.discriminator;
                boolean mappedDiscriminatorModelsPresent = nonNull(discriminator)
                        && nonNull(discriminator.getMappedModels());
                if (importsPresent && mappedDiscriminatorModelsPresent) {
                    Set<String> mappedDiscriminatorModelNames = discriminator.getMappedModels()
                            .stream()
                            .map(CodegenDiscriminator.MappedModel::getModelName)
                            .collect(Collectors.toSet());
                    Set<String> filteredImports = codegenModel.imports
                            .stream()
                            .filter(modelImport ->
                                    !mappedDiscriminatorModelNames.contains(modelImport))
                            .collect(Collectors.toSet());

                    codegenModel.imports.clear();
                    codegenModel.imports.addAll(filteredImports);
                }

                model.put("hasImports", importsPresent);
                model.put("tsImports", toTsImports(codegenModel, parseImports(codegenModel)));


                allModels.add(codegenModel);
                if (codegenModel.isEntity) {
                    entityModelClassnames.add(codegenModel.classname);
                }
            }
        }

        // Build a set of classnames that are oneOf models (union types)
        Set<String> oneOfModelNames = allModels.stream()
                .filter(m -> !m.oneOf.isEmpty())
                .map(m -> m.classname)
                .collect(Collectors.toSet());

        // Mark models whose parent is a oneOf model — these cannot use
        // "interface X extends Parent" because TypeScript does not allow
        // an interface to extend a union type.  They use
        // "type X = Parent & { ... }" instead.
        for (ExtendedCodegenModel m : allModels) {
            if (m.parent != null && oneOfModelNames.contains(m.parent)) {
                m.parentIsOneOf = true;
            }
        }

        // Split the oneOf/anyOf model members: the instanceOf check of an enum takes the primitive value itself,
        // while the one of an object model needs an object.
        Set<String> enumModelNames = allModels.stream()
                .filter(m -> m.isEnum)
                .map(m -> m.classname)
                .collect(Collectors.toSet());
        for (ExtendedCodegenModel m : allModels) {
            for (String member : m.oneOfModels) {
                if (enumModelNames.contains(member)) {
                    m.oneOfEnumModels.add(member);
                } else {
                    m.oneOfObjectModels.add(member);
                }
            }
        }

        for (ExtendedCodegenModel rootModel : allModels) {
            for (String curImport : rootModel.imports) {
                boolean isModelImport = false;
                for (ExtendedCodegenModel model : allModels) {
                    if (model.classname.equals(curImport) && !model.isEnum) {
                        isModelImport = true;
                        break;
                    }
                }
                if (isModelImport) {
                    rootModel.modelImports.add(curImport);
                }
            }

            for (CodegenProperty cpVar : rootModel.vars) {
                ExtendedCodegenProperty var = (ExtendedCodegenProperty) cpVar;
                if (var.isModel && entityModelClassnames.indexOf(var.dataType) != -1) {
                    var.isEntity = true;
                } else if (var.isArray && var.items.isModel && entityModelClassnames.indexOf(var.items.dataType) != -1) {
                    ((ExtendedCodegenProperty) var.items).isEntity = true;
                }
            }
        }
        return result;
    }

    /**
     * Parse imports
     */
    private Set<String> parseImports(CodegenModel cm) {
        Set<String> newImports = new HashSet<>();
        if (!cm.imports.isEmpty()) {
            for (String name : cm.imports) {
                if (name.indexOf(" | ") >= 0) {
                    String[] parts = name.split(" \\| ");
                    Collections.addAll(newImports, parts);
                } else {
                    newImports.add(name);
                }
            }
        }
        return newImports;
    }

    private List<Map<String, String>> toTsImports(CodegenModel cm, Set<String> imports) {
        List<Map<String, String>> tsImports = new ArrayList<>();
        for (String im : imports) {
            if (!im.equals(cm.classname)) {
                HashMap<String, String> tsImport = new HashMap<>();
                // TVG: This is used as class name in the import statements of the model file
                tsImport.put("classname", im);
                tsImport.put("filename", convertUsingFileNamingConvention(im));
                tsImports.add(tsImport);
            }
        }
        return tsImports;
    }

    private void autoSetDefaultValueForProperty(ExtendedCodegenProperty var) {
        if (var.isArray || var.isModel) {
            var.defaultValue = var.dataTypeAlternate + "()";
        } else if (var.isUniqueId) {
            var.defaultValue = "\"-1\"";
        } else if (var.isEnum) {
            var.defaultValue = "'" + var._enum.get(0) + "'";
            updateCodegenPropertyEnum(var);
        } else if (var.dataType.equalsIgnoreCase("string")) {
            var.defaultValue = "\"\"";
        } else if (var.dataType.equalsIgnoreCase("number")) {
            var.defaultValue = "0";
        } else if (var.dataType.equalsIgnoreCase("boolean")) {
            var.defaultValue = "false";
        } else {
            if (var.allowableValues != null && var.allowableValues.get(ENUM_VARS) instanceof ArrayList && ((ArrayList<?>) var.allowableValues.get(ENUM_VARS)).get(0) instanceof HashMap) {
                var.defaultValue = var.dataTypeAlternate + "." + getEnumVars(var.allowableValues).get(0).getEnumName();
            }
        }
    }

    private void addNpmPackageGeneration() {

        if (additionalProperties.containsKey(NPM_REPOSITORY)) {
            this.setNpmRepository(additionalProperties.get(NPM_REPOSITORY).toString());
        }

        //Files for building our lib
        supportingFiles.add(new SupportingFile("README.mustache", "", "README.md"));
        supportingFiles.add(new SupportingFile("package.mustache", "", "package.json"));
        supportingFiles.add(new SupportingFile("tsconfig.mustache", "", "tsconfig.json"));

        // by default ECMAScript 6 is supported add another tsconfig for an ESM (ECMAScript Module)
        supportingFiles.add(new SupportingFile("tsconfig.esm.mustache", "", "tsconfig.esm.json"));

        supportingFiles.add(new SupportingFile("npmignore.mustache", "", ".npmignore"));
        supportingFiles.add(new SupportingFile("gitignore", "", ".gitignore"));
    }

    @Override
    public List<CodegenParameter> fromRequestBodyToFormParameters(RequestBody body, Set<String> imports) {
        List<CodegenParameter> superParams = super.fromRequestBodyToFormParameters(body, imports);
        List<CodegenParameter> extendedParams = new ArrayList<CodegenParameter>();
        for (CodegenParameter cp : superParams) {
            extendedParams.add(new ExtendedCodegenParameter(cp));
        }
        return extendedParams;
    }

    @Override
    public ExtendedCodegenParameter fromParameter(Parameter parameter, Set<String> imports) {
        CodegenParameter cp = super.fromParameter(parameter, imports);
        ExtendedCodegenParameter result = new ExtendedCodegenParameter(cp);
        Parameter resolvedParameter = ModelUtils.getReferencedParameter(openAPI, parameter);
        result.jsonHeaderUsesModelSerializer = cp.headerIsJsonMimeType && cp.isModel
                && hasGeneratedModelContentSchema(openAPI, resolvedParameter);
        result.jsonQueryUsesModelSerializer = cp.queryIsJsonMimeType && cp.isModel
                && hasGeneratedModelContentSchema(openAPI, resolvedParameter);
        return result;
    }

    @Override
    public void processOpenAPI(OpenAPI openAPI) {
        super.processOpenAPI(openAPI);
        additionalProperties.remove("hasJsonContentModelHeader");
        additionalProperties.put("mapValuesEnabled", !withoutRuntimeChecks);
        boolean hadJsonHeaderSerializers = Boolean.TRUE.equals(additionalProperties.remove("jsonHeaderModelSerializers"));
        if (withoutRuntimeChecks && hadJsonHeaderSerializers) {
            modelTemplateFiles.remove("models.mustache");
            additionalProperties.put("modelSerializersEnabled", false);
        }
        if (openAPI.getPaths() != null) {
            for (PathItem path : openAPI.getPaths().values()) {
                if (hasJsonContentModelHeader(openAPI, path)) {
                    additionalProperties.put("hasJsonContentModelHeader", true);
                    if (withoutRuntimeChecks) {
                        enableJsonHeaderModelSerializers();
                    }
                    return;
                }
            }
        }
        if (openAPI.getWebhooks() != null) {
            for (PathItem webhook : openAPI.getWebhooks().values()) {
                if (hasJsonContentModelHeader(openAPI, webhook)) {
                    additionalProperties.put("hasJsonContentModelHeader", true);
                    if (withoutRuntimeChecks) {
                        enableJsonHeaderModelSerializers();
                    }
                    return;
                }
            }
        }
    }

    private boolean hasJsonContentModelHeader(OpenAPI openAPI, PathItem path) {
        if (hasJsonContentModelHeader(openAPI, path.getParameters())) {
            return true;
        }
        for (Operation operation : path.readOperations()) {
            if (hasJsonContentModelHeader(openAPI, operation.getParameters())) {
                return true;
            }
        }
        return false;
    }

    private boolean hasJsonContentModelHeader(OpenAPI openAPI, List<Parameter> parameters) {
        return parameters != null && parameters.stream()
                .map(parameter -> ModelUtils.getReferencedParameter(openAPI, parameter))
                .anyMatch(parameter -> isJsonContentHeader(parameter)
                        && hasGeneratedModelContentSchema(openAPI, parameter));
    }

    private boolean isJsonContentHeader(Parameter parameter) {
        if (parameter == null
                || !(parameter instanceof HeaderParameter || "header".equalsIgnoreCase(parameter.getIn()))
                || parameter.getSchema() != null
                || parameter.getContent() == null
                || parameter.getContent().isEmpty()) {
            return false;
        }
        String contentType = parameter.getContent().keySet().iterator().next();
        return isJsonMimeType(contentType) || isJsonVendorMimeType(contentType);
    }

    private boolean hasGeneratedModelContentSchema(OpenAPI openAPI, Parameter parameter) {
        if (parameter.getContent() == null || parameter.getContent().isEmpty()) {
            return false;
        }
        Schema schema = parameter.getContent().values().iterator().next().getSchema();
        return schema != null && schema.get$ref() != null
                && ModelUtils.isModel(ModelUtils.getReferencedSchema(openAPI, schema));
    }

    private void enableJsonHeaderModelSerializers() {
        modelTemplateFiles.put("models.mustache", ".ts");
        additionalProperties.put("jsonHeaderModelSerializers", true);
        additionalProperties.put("modelSerializersEnabled", true);
        additionalProperties.put("mapValuesEnabled", true);
    }

    @Override
    public CodegenParameter fromFormProperty(String name, Schema propertySchema, Set<String> imports) {
        CodegenParameter cp = super.fromFormProperty(name, propertySchema, imports);
        return new ExtendedCodegenParameter(cp);
    }

    @Override
    public CodegenParameter fromRequestBody(RequestBody body, Set<String> imports, String bodyParameterName) {
        CodegenParameter cp = super.fromRequestBody(body, imports, bodyParameterName);
        return new ExtendedCodegenParameter(cp);
    }

    @Override
    public ExtendedCodegenProperty fromProperty(String name, Schema p, boolean required) {
        CodegenProperty cp = super.fromProperty(name, p, required);
        CodegenProperty not = cp.getComposedSchemas() == null ? null : cp.getComposedSchemas().getNot();
        if (not != null && not.isString && (not.isEnum || not.isEnumRef)
                && not.allowableValues != null && not.allowableValues.get("values") instanceof List) {
            StringJoiner comparisons = new StringJoiner(" || ");
            for (Object excluded : (List<?>) not.allowableValues.get("values")) {
                String literal;
                if (excluded == null) {
                    literal = "null";
                } else if (excluded instanceof String) {
                    literal = TextNode.valueOf((String) excluded).toString();
                } else {
                    continue;
                }
                comparisons.add("(value as Record<string, unknown>)[" + TextNode.valueOf(cp.name) + "] === " + literal);
                if (cp.getHasSanitizedName() && !cp.name.equals(cp.baseName)) {
                    comparisons.add("(value as Record<string, unknown>)[" + TextNode.valueOf(cp.baseName) + "] === " + literal);
                }
            }
            if (comparisons.length() > 0) {
                cp.vendorExtensions.put("x-typescript-fetch-not-enum-comparison", comparisons.toString());
            }
        }
        return new ExtendedCodegenProperty(cp);
    }

    @Override
    public ExtendedCodegenModel fromModel(String name, Schema model) {
        CodegenModel cm = super.fromModel(name, model);
        ExtendedCodegenModel result = new ExtendedCodegenModel(cm);
        // The union template renders no properties, so an anyOf declaring properties, required or
        // additionalProperties next to its members stays an interface, and so does one combined with allOf or oneOf.
        result.anyOfStaysInterface = model.getAnyOf() != null && !model.getAnyOf().isEmpty()
                && (isNotEmpty(model.getAllOf())
                || isNotEmpty(model.getOneOf())
                || (model.getProperties() != null && !model.getProperties().isEmpty())
                || isNotEmpty(model.getRequired())
                || ModelUtils.isMapSchema(model));
        return result;
    }

    private static boolean isNotEmpty(List<?> list) {
        return list != null && !list.isEmpty();
    }

    @Override
    public ExtendedCodegenOperation fromOperation(String path, String httpMethod, Operation operation, List<Server> servers) {
        CodegenOperation superOp = super.fromOperation(path, httpMethod, operation, servers);
        ExtendedCodegenOperation op = new ExtendedCodegenOperation(superOp);

        if (this.getSagasAndRecords()) {
            ApiResponse methodResponse = findMethodResponse(operation.getResponses());
            if (methodResponse != null) {
                Map<String, Schema> schemas = ModelUtils.getSchemas(this.openAPI);
                Schema schema = null;
                if (schemas != null) {
                    schema = schemas.get(op.returnBaseType);
                }

                ExtendedCodegenModel cm = null;
                if (schema != null) {
                    cm = fromModel(op.returnBaseType, schema);

                    Object returnPassthrough = cm.vendorExtensions.get(X_OPERATION_RETURN_PASSTHROUGH);
                    if (returnPassthrough instanceof String) {
                        if (((String) returnPassthrough).isEmpty()) {
                            op.hasReturnPassthroughVoid = true;
                            op.returnPassthrough = null;
                        } else {
                            boolean foundMatch = false;
                            for (CodegenProperty var : cm.vars) {
                                if (var.name.equals(returnPassthrough)) {
                                    foundMatch = true;
                                    break;
                                }
                            }
                            if (foundMatch) {
                                op.returnPassthrough = (String) returnPassthrough;
                            } else { // no match, treat as if empty.
                                op.hasReturnPassthroughVoid = true;
                                op.returnPassthrough = null;
                            }
                        }
                    } else if (this.getDetectPassthroughModelsWithSuffixAndField() != null && op.returnBaseType.length() > this.getPassthroughSuffix().length() && op.returnBaseType.endsWith(this.getPassthroughSuffix())) {
                        boolean foundMatch = false;
                        for (CodegenProperty var : cm.vars) {
                            if (var.name.equals(this.getPassthroughField())) {
                                foundMatch = true;
                                break;
                            }
                        }
                        if (foundMatch) {
                            op.returnPassthrough = this.getPassthroughField();
                        } else { // no match, treat as if empty.
                            op.hasReturnPassthroughVoid = true;
                            op.returnPassthrough = null;
                        }
                    }
                }

                if (!op.hasReturnPassthroughVoid) {
                    Schema responseSchema = unaliasSchema(ModelUtils.getSchemaFromResponse(openAPI, methodResponse));
                    ExtendedCodegenProperty cp = null;
                    if (op.returnPassthrough instanceof String && cm != null) {
                        cp = (ExtendedCodegenProperty) this.processCodeGenModel(cm).vars.get(1);
                    } else if (responseSchema != null) {
                        cp = fromProperty("response", responseSchema, false);
                        this.processCodegenProperty(cp, "", null);
                    }

                    op.returnBaseTypeAlternate = null;
                    if (cp != null) {
                        op.returnTypeAlternate = cp.dataTypeAlternate;
                        op.returnTypeIsModel = cp.isModel;
                        op.returnTypeIsArray = cp.isArray;
                        if (cp.isArray) {
                            if (cp.items.isModel) {
                                op.returnTypeSupportsEntities = true;
                                op.returnBaseTypeAlternate = cp.items.dataType + "Record";
                            } else if (cp.items.allowableValues != null) {
                                op.returnBaseTypeAlternate = cp.items.dataType;
                            }
                        } else if (cp.isModel) {
                            op.returnTypeSupportsEntities = true;
                            op.returnBaseTypeAlternate = cp.dataTypeAlternate;
                        } else if (cp.allowableValues != null) {
                            op.returnBaseTypeAlternate = cp.dataTypeAlternate;
                        }

                    }
                }
            }
        }

        return op;
    }

    @Override
    public String escapeReservedWord(String name) {
        if (this.getSagasAndRecords()) {
            if (this.reservedWordsMappings().containsKey(name)) {
                return this.reservedWordsMappings().get(name);
            }
            return "_" + name;
        } else {
            return super.escapeReservedWord(name);
        }
    }

    @Override
    public CodegenResponse fromResponse(String responseCode, ApiResponse response) {
        CodegenResponse result = super.fromResponse(responseCode, response);
        for (CodegenProperty header : result.headers) {
            Schema<?> schema = prepareJsonResponseHeader(response, header);
            if (schema == null) {
                continue;
            }
            if (header.isNull) {
                header.dataType = "null";
            } else if (schema.get$ref() == null && (ModelUtils.hasAnyOf(schema) || ModelUtils.hasOneOf(schema))
                    && header.isNullable) {
                header.dataType = "unknown";
            }
            header.vendorExtensions.put("x-typescript-json-response-header", TextNode.valueOf(header.baseName).toString());
        }
        return result;
    }

    private void addJsonResponseHeaders(OperationsMap objs) {
        List<CodegenOperation> operations = objs.getOperations().getOperation();
        Set<String> models = objs.getImports().stream().map(i -> i.get("className")).collect(Collectors.toSet());
        Set<String> names = new HashSet<>();
        for (CodegenOperation op : operations) {
            names.add(op.nickname);
            names.add(op.nickname + "Raw");
        }
        for (CodegenOperation op : operations) {
            Set<String> ambiguous = getAmbiguousResponseHeaderNames(op, h ->
                    h.vendorExtensions.containsKey("x-typescript-json-response-header") ? camelize(h.name) : null);
            // Prefer the same response and wire name regardless of declaration order.
            List<CodegenResponse> responses = new ArrayList<>(op.responses);
            responses.sort(Comparator.comparing(r -> r.isDefault ? "default" : r.code));
            for (CodegenResponse response : responses) {
                List<CodegenProperty> headers = new ArrayList<>(response.headers);
                headers.sort(Comparator.comparing(h -> h.baseName));
                for (CodegenProperty header : headers) {
                    if (!header.vendorExtensions.containsKey("x-typescript-json-response-header")) {
                        continue;
                    }
                    String status = response.isDefault ? "Default" : response.code;
                    String field = camelize(header.name);
                    String base = "parse" + camelize(op.operationId) + field
                            + (ambiguous.contains(field) ? status : "") + "Header";
                    String name = base;
                    for (int i = 2; !names.add(name); i++) {
                        name = base + i;
                    }
                    header.vendorExtensions.put("x-typescript-parser-name", name);
                    header.vendorExtensions.put("x-typescript-parser-status", responseStatusCondition(response, op.responses));
                    // Header maps use runtime.mapValues even when model serializers are disabled.
                    for (CodegenProperty item = header; item != null; item = item.items) {
                        if (item.isMap) {
                            additionalProperties.put("mapValuesEnabled", true);
                            break;
                        }
                    }
                    CodegenProperty value = getMostInnerItems(header);
                    if (!hasDatesToConvert(header)) {
                        if (!withoutRuntimeChecks && models.contains(value.dataType)) {
                            header.vendorExtensions.put("x-typescript-header-model", value.dataType);
                        } else {
                            header.vendorExtensions.put("x-typescript-header-raw", true);
                        }
                    }
                }
            }
        }
    }

    private String responseStatusCondition(CodegenResponse response, List<CodegenResponse> responses) {
        List<String> conditions = new ArrayList<>();
        if (!response.isDefault) {
            conditions.add(response.isRange() ? "Math.floor(response.status / 100) === " + response.code.charAt(0)
                    : "response.status === " + response.code);
        }
        for (CodegenResponse other : getMoreSpecificResponses(response, responses)) {
            conditions.add(other.isRange() ? "Math.floor(response.status / 100) !== " + other.code.charAt(0)
                    : "response.status !== " + other.code);
        }
        return conditions.isEmpty() ? null : String.join(" && ", conditions);
    }

    @Override
    public OperationsMap postProcessOperationsWithModels(OperationsMap operations, List<ModelMap> allModels) {
        // Add supporting file only if we plan to generate files in /apis
        if (!operations.isEmpty() && !addedApiIndex) {
            addedApiIndex = true;
            supportingFiles.add(new SupportingFile("apis.index.mustache", apiPackage().replace('.', File.separatorChar), "index.ts"));
            if (this.getSagasAndRecords()) {
                supportingFiles.add(new SupportingFile("sagaApiManager.mustache", apiPackage().replace('.', File.separatorChar), "SagaApiManager.ts"));
                supportingFiles.add(new SupportingFile("allSagas.mustache", apiPackage().replace('.', File.separatorChar), "allSagas.ts"));
            }
        }

        // Add supporting file only if we plan to generate files in /models
        if (!allModels.isEmpty() && !addedModelIndex) {
            addedModelIndex = true;
            supportingFiles.add(new SupportingFile("models.index.mustache", modelPackage().replace('.', File.separatorChar), "index.ts"));
        }

        this.addOperationModelImportInformation(operations);
        this.escapeOperationIds(operations);
        this.updateOperationParameterForEnum(operations);
        if (this.getSagasAndRecords()) {
            this.updateOperationParameterForSagaAndRecords(operations);
        }
        this.addOperationObjectResponseInformation(operations);
        this.addOperationPrefixParameterInterfacesInformation(operations);
        this.addMultipartFileArrayApiExampleValues(operations);
        // last: the merge drops the non-default variants from the list while the merged operation keeps
        // referencing their parameters and return types. Every pass above has to have seen them by then -
        // updateOperationParameterForEnum, for one, is what prefixes an enum parameter's type name with the
        // operation's, and a variant it never visited would be left referencing a type nobody declares.
        this.mergeContentTypeVariants(operations);
        enableJsonHeaderHelper(operations.getOperations().getOperation());
        addJsonResponseHeaders(operations);

        return operations;
    }

    private void enableJsonHeaderHelper(List<CodegenOperation> operations) {
        if (operations.stream().anyMatch(op -> op.headerParams != null && op.headerParams.stream()
                .anyMatch(p -> p.headerIsJsonMimeType && p.isAnyType))) {
            additionalProperties.put("hasJsonContentModelHeader", true);
        }
    }

    @Override
    public WebhooksMap postProcessWebhooksWithModels(WebhooksMap webhooks, List<ModelMap> allModels) {
        enableJsonHeaderHelper(webhooks.getWebhooks().getOperation());
        if (webhooks.getWebhooks().getOperation().stream()
                .anyMatch(operation -> operation.headerParams != null && operation.headerParams.stream()
                        .anyMatch(parameter -> ((ExtendedCodegenParameter) parameter).jsonHeaderUsesModelSerializer))) {
            for (Map<String, String> im : webhooks.getImports()) {
                String className = im.get("import").replace(modelPackage() + ".", "");
                im.put("className", className);
                im.put("classFileName", convertUsingFileNamingConvention(className));
            }
        }
        return webhooks;
    }

    @Override
    public Map<String, Object> postProcessSupportingFileData(Map<String, Object> objs) {
        Map<String, Object> parentObjs = super.postProcessSupportingFileData(objs);

        parentObjs.put("useSagaAndRecords", this.getSagasAndRecords());

        return parentObjs;
    }

    private ExtendedCodegenModel processCodeGenModel(ExtendedCodegenModel cm) {
        if (this.getSagasAndRecords()) {
            Object xEntityId = cm.vendorExtensions.get(X_ENTITY_ID);
            if (xEntityId == null && this.getInferEntityFromUniqueIdWithName() != null) {
                xEntityId = this.getInferEntityFromUniqueIdWithName();
            }
            Object vendorKeepAsJSObject = cm.vendorExtensions.get(X_KEEP_AS_JS_OBJECT);
            String[] propertiesToKeepAsJSObject = null;
            if (vendorKeepAsJSObject instanceof String) {
                propertiesToKeepAsJSObject = ((String) vendorKeepAsJSObject).split(",");
            }

            for (CodegenProperty cpVar : cm.vars) {
                ExtendedCodegenProperty var = (ExtendedCodegenProperty) cpVar;
                if (propertiesToKeepAsJSObject != null && Arrays.asList(propertiesToKeepAsJSObject).contains(var.name)) {
                    var.keepAsJSObject = true;
                }
                boolean parentIsEntity = this.processCodegenProperty(var, cm.classname, xEntityId);
                if (parentIsEntity) {
                    cm.isEntity = true;
                }
            }

            Object returnPassthrough = cm.vendorExtensions.get(X_OPERATION_RETURN_PASSTHROUGH);
            if (returnPassthrough instanceof String) {
                if (((String) returnPassthrough).isEmpty()) {
                    cm.hasReturnPassthroughVoid = true;
                    cm.returnPassthrough = null;
                } else {
                    boolean foundMatch = false;
                    for (CodegenProperty var : cm.vars) {
                        if (var.name.equals(returnPassthrough)) {
                            foundMatch = true;
                            break;
                        }
                    }
                    if (foundMatch) {
                        cm.returnPassthrough = (String) returnPassthrough;
                    } else { // no match, treat as if empty.
                        cm.hasReturnPassthroughVoid = true;
                        cm.returnPassthrough = null;
                    }
                }
            } else if (this.getDetectPassthroughModelsWithSuffixAndField() != null && cm.name.length() > this.getPassthroughSuffix().length() && cm.name.endsWith(this.getPassthroughSuffix())) {
                boolean foundMatch = false;
                for (CodegenProperty var : cm.vars) {
                    if (var.name.equals(this.getPassthroughField())) {
                        foundMatch = true;
                        break;
                    }
                }
                if (foundMatch) {
                    cm.returnPassthrough = this.getPassthroughField();
                } else { // no match, treat as if empty.
                    cm.hasReturnPassthroughVoid = true;
                    cm.returnPassthrough = null;
                }
            }
        } else {
            for (CodegenProperty cpVar : cm.vars) {
                ExtendedCodegenProperty var = (ExtendedCodegenProperty) cpVar;
                this.processCodegenProperty(var, cm.classname, null);
            }
        }

        if (cm.parent != null) {
            for (CodegenProperty cpVar : cm.allVars) {
                ExtendedCodegenProperty var = (ExtendedCodegenProperty) cpVar;

                // Handle both direct enum properties and inner enums (maps/arrays of enums)
                if (Boolean.TRUE.equals(var.isEnum) || Boolean.TRUE.equals(var.isInnerEnum)) {
                    var.datatypeWithEnum = var.datatypeWithEnum
                            .replace(var.enumName, cm.classname + var.enumName);
                }
            }
        }

        List<CodegenProperty> oneOfsList = Optional.ofNullable(cm.getComposedSchemas())
                .map(CodegenComposedSchemas::getOneOf)
                .orElse(Collections.emptyList());

        // With generateAnyOfAsUnion an anyOf is modeled like a oneOf, so the oneOf templates render it as a union.
        boolean fromAnyOf = this.generateAnyOfAsUnion && cm.oneOf.isEmpty() && !cm.anyOf.isEmpty() && !cm.anyOfStaysInterface;
        if (fromAnyOf) {
            oneOfsList = Optional.ofNullable(cm.getComposedSchemas())
                    .map(CodegenComposedSchemas::getAnyOf)
                    .orElse(Collections.emptyList());
            cm.oneOf.addAll(cm.anyOf);
            cm.isAnyOfUnion = true;
        }

        // Type names omit branch nullability. For oneOf, null is valid only when exactly one branch accepts it;
        // for anyOf, when at least one branch does.
        long nullableBranches = oneOfsList.stream().filter(cp -> cp.isNullable).count();
        if (fromAnyOf ? nullableBranches >= 1 : nullableBranches == 1) {
            cm.oneOf.add("null");
        }

        // create a set of any non-primitive, non-array types used in the oneOf schemas which will
        // need to be imported.
        cm.oneOfModels = oneOfsList.stream()
                .filter(cp -> !cp.getIsPrimitiveType() && !cp.getIsArray())
                .map(CodegenProperty::getBaseType)
                .filter(Objects::nonNull)
                .collect(Collectors.toCollection(TreeSet::new));

        // create a set of any complex, inner types used by arrays in the oneOf schema (e.g. if
        // the oneOf uses Array<Foo>, Foo needs to be imported).
        cm.oneOfArrays = oneOfsList.stream()
                .filter(CodegenProperty::getIsArray)
                .map(CodegenProperty::getComplexType)
                .filter(Objects::nonNull)
                .collect(Collectors.toCollection(TreeSet::new));

        // oneOf types to import; the union dedupes types used both directly and as array items
        Set<String> oneOfImportNames = new TreeSet<>(cm.oneOfModels);
        oneOfImportNames.addAll(cm.oneOfArrays);
        cm.oneOfImports = oneOfImportNames.stream()
                .filter(name -> !name.equals(cm.classname))
                .map(name -> Map.of("classname", name, "filename", convertUsingFileNamingConvention(name)))
                .collect(Collectors.toList());

        // create a set of primitive types used in the oneOf schemas for use in the to & from
        // typed JSON methods.
        cm.oneOfPrimitives = oneOfsList.stream()
                .filter(CodegenProperty::getIsPrimitiveType)
                .collect(Collectors.toCollection(LinkedHashSet::new));

        cm.oneOfHasFreeFormMember = oneOfsList.stream().anyMatch(this::isFreeFormOneOfMember);

        if (!cm.oneOf.isEmpty()) {
            // For oneOfs only import $refs within the oneOf
            cm.imports = cm.imports.stream()
                    .filter(im -> cm.oneOfModels.contains(im) || cm.oneOfArrays.contains(im))
                    .collect(Collectors.toCollection(TreeSet::new));
        }

        return cm;
    }

    /**
     * Objects without a model, maps and arrays of them have no instanceOf check that could recognize them at runtime.
     */
    private boolean isFreeFormOneOfMember(CodegenProperty cp) {
        if (cp.isArray) {
            return cp.items != null && isFreeFormOneOfMember(cp.items);
        }
        return cp.isFreeFormObject || cp.isMap || cp.isAnyType;
    }

    private boolean processCodegenProperty(ExtendedCodegenProperty var, String parentClassName, Object xEntityId) {
        // name enum with model name, e.g. StatusEnum => PetStatusEnum
        // This applies to both direct enum properties (isEnum) and properties containing
        // inner enums (isInnerEnum) like maps or arrays of enums.
        if (Boolean.TRUE.equals(var.isEnum) || Boolean.TRUE.equals(var.isInnerEnum)) {
            // behaviour for enum names is specific for Typescript Fetch, not using namespaces
            var.datatypeWithEnum = var.datatypeWithEnum.replace(var.enumName, parentClassName + var.enumName);

            // need to post-process defaultValue, was computed with previous var.datatypeWithEnum
            if (var.defaultValue != null && !var.defaultValue.equals("undefined")) {
                int dotPos = var.defaultValue.indexOf(".");
                if (dotPos != -1) {
                    var.defaultValue = var.datatypeWithEnum + var.defaultValue.substring(dotPos);
                }
            }
        }

        boolean parentIsEntity = false;
        if (this.getSagasAndRecords()) {
            if (var.vendorExtensions.get(X_IS_UNIQUE_ID) instanceof Boolean) {
                var.isUniqueId = Boolean.TRUE.equals(var.vendorExtensions.get(X_IS_UNIQUE_ID));
            } else if (this.getInferUniqueIdFromNameSuffix() && (var.isArray && "number".equals(var.items.dataType)) || ("number".equals(var.dataType))) {
                var.isUniqueId = this.isUniqueIdAccordingToNameSuffix(var.name);
            }
            if (var.isUniqueId && xEntityId != null && xEntityId.equals(var.name)) {
                parentIsEntity = true;
            }

            var.dataTypeAlternate = var.dataType;
            if (var.isArray) {
                var.isUniqueId = var.isUniqueId || var.itemsAreUniqueId();
                var.dataTypeAlternate = var.dataType.replace("Array<", "List<");
                String newItemsDataType = var.getItemsDataType();
                if (var.items.isModel) {
                    newItemsDataType = var.items.dataType + "Record";
                    var.dataTypeAlternate = var.dataTypeAlternate.replace(var.items.dataType, newItemsDataType);
                } else if (var.items.isEnum) {
                    newItemsDataType = var.items.datatypeWithEnum;
                    var.dataTypeAlternate = var.dataTypeAlternate.replace(var.items.dataType, newItemsDataType);
                } else if (var.isUniqueId) {
                    newItemsDataType = "string";
                    var.dataTypeAlternate = var.dataTypeAlternate.replace("number", newItemsDataType);
                }
            } else if (var.isEnum) {
                var.dataTypeAlternate = var.datatypeWithEnum;
            } else if (var.isModel) {
                var.dataTypeAlternate = var.dataType + "Record";
            } else if (var.isUniqueId) {
                var.dataTypeAlternate = "string";
                if (var.isNullable) {
                    var.dataTypeAlternate = var.dataTypeAlternate + " | null";
                }
            }
            if (var.defaultValue == null || var.defaultValue.equals("undefined")) {
                this.autoSetDefaultValueForProperty(var);
            }
        }
        return parentIsEntity;
    }

    private void escapeOperationIds(OperationsMap operations) {
        for (CodegenOperation _op : operations.getOperations().getOperation()) {
            ExtendedCodegenOperation op = (ExtendedCodegenOperation) _op;
            op.operationIdCamelCase = toTypeNamePrefix(op.operationIdCamelCase);
            if (op.imports.contains(op.operationIdCamelCase + "Request")) {
                // we import a model with the same name as the generated operation, escape it
                escapeOperationId(op);
            }
        }
    }

    /**
     * The request interface and the enum types of an operation are named after operationIdCamelCase, so it
     * must not start with a digit. An operation id such as "123_test" gives "123Test"; prefix it the same
     * way toOperationId prefixes the method name ("_123Test").
     */
    static String toTypeNamePrefix(String operationIdCamelCase) {
        return operationIdCamelCase.matches("^\\d.*") ? "_" + operationIdCamelCase : operationIdCamelCase;
    }

    private static void escapeOperationId(CodegenOperation op) {
        op.operationIdCamelCase += "Operation";
        op.operationIdLowerCase += "operation";
        op.operationIdSnakeCase += "_operation";
    }

    /**
     * Merges the operations produced by the global {@code splitOperationsByContentType} option back into a
     * single method per original operation.
     * <p>
     * The split emits one operation per (request content-type, response content-type) pair so that every
     * variant is typed natively by the generator. Statically-typed languages need those separate methods,
     * but TypeScript can express the whole matrix at once: the variants are collapsed into one method whose
     * request type is a union discriminated by {@code contentType}, and whose return type is selected by
     * overloads on {@code accept}. Each variant keeps its own natively resolved body and return types, which
     * is exactly what the split computed.
     * <p>
     * The one shape the merged form cannot express is {@code useSingleRequestParameter} off: with the
     * parameters spread over the signature there is no request object to carry the discriminant. Those
     * operations are left split, with a warning.
     */
    /** Media-type the merged operation sends as Accept when the caller does not pick one. */
    private static final String X_CONTENT_TYPE_DEFAULT_RESPONSE = "x-content-type-default-response";

    private void mergeContentTypeVariants(OperationsMap operations) {
        if (!splitOperationsByContentType) {
            return;
        }
        List<CodegenOperation> allOperations = operations.getOperations().getOperation();
        if (!this.getUseSingleRequestParameter()) {
            // the merged form carries the discriminant on the request object; with the parameters spread
            // over the signature there is nothing to discriminate on
            if (allOperations.stream().anyMatch(op -> op.vendorExtensions.containsKey(CodegenConstants.X_CONTENT_TYPE_VARIANT_GROUP))) {
                once(LOGGER).warn("`{}` is off: content-type variants are generated as separate methods rather "
                        + "than merged into one.", USE_SINGLE_REQUEST_PARAMETER);
            }
            return;
        }

        // LinkedHashMap only to keep the groups themselves in a stable order; within a group the axis order
        // comes from the rank each variant carries, not from its position here - see variantsByRank.
        Map<String, List<CodegenOperation>> groups = new LinkedHashMap<>();
        for (CodegenOperation op : allOperations) {
            Object group = op.vendorExtensions.get(CodegenConstants.X_CONTENT_TYPE_VARIANT_GROUP);
            if (group != null) {
                groups.computeIfAbsent(group + " " + op.httpMethod + " " + op.path, k -> new ArrayList<>()).add(op);
            }
        }

        // identity-based: CodegenOperation.hashCode() walks the whole operation, and two variants of the
        // same operation are very nearly equal
        Set<CodegenOperation> superseded = Collections.newSetFromMap(new IdentityHashMap<>());
        for (List<CodegenOperation> variants : groups.values()) {
            if (variants.size() < 2) {
                continue;
            }
            List<ContentTypeVariant> requestVariants = requestVariantsOf(variants);
            List<ContentTypeVariant> responseVariants = responseVariantsOf(variants);

            // the surviving operation is the one a caller gets without asking: rank 0 on both axes
            CodegenOperation base = variants.stream()
                    .filter(TypeScriptFetchClientCodegen::isDefaultVariant)
                    .findFirst()
                    .orElse(variants.get(0));

            renameToGroupOperationId(base, variants);
            ExtendedCodegenOperation merged = (ExtendedCodegenOperation) base;
            merged.contentTypeMerged = true;
            merged.contentTypeRequestVariants = requestVariants;
            merged.contentTypeResponseVariants = responseVariants;
            merged.contentTypeMergedEnumParams = enumParamsOf(variants);
            merged.hasContentTypeRequestVariants = requestVariants.size() > 1;
            merged.hasContentTypeResponseVariants = responseVariants.size() > 1;
            base.vendorExtensions.put(X_CONTENT_TYPE_DEFAULT_RESPONSE,
                    responseVariants.get(0).mediaType);
            if (responseVariants.size() > 1) {
                // the same variants, but ordered for an if / else if / else chain: the default content-type
                // is the fallback, so it comes last there rather than first. Only meaningful beyond one
                // variant - a single one would be both the chain's first and last branch.
                List<ContentTypeVariant> dispatch = new ArrayList<>(responseVariants);
                Collections.rotate(dispatch, -1);
                merged.contentTypeResponseDispatch = dispatch;
            }

            // the split narrowed each variant to a single media type per axis; the merged operation speaks
            // them all again, so its documentation lists the media types of its variants - not the ones only
            // its error responses declare, which a caller never asks for. apis.mustache reads consumes only
            // where the request axis was not split - a case where this union is the single value anyway - and
            // never reads produces, so this is documentation only.
            base.consumes = mediaTypesOf(requestVariants, v -> v.consumes);
            base.produces = mediaTypesOf(responseVariants, v -> v.produces);

            variants.stream().filter(op -> op != base).forEach(superseded::add);
        }

        // identity-based membership, so a variant is dropped without being compared field by field
        allOperations.removeAll(superseded);
    }

    /**
     * The media types the variants of one axis declare, in the axis order, without repeating one two
     * variants happen to share.
     */
    private static List<Map<String, String>> mediaTypesOf(List<ContentTypeVariant> axis,
                                                          Function<ContentTypeVariant, List<Map<String, String>>> field) {
        Map<String, Map<String, String>> byMediaType = new LinkedHashMap<>();
        for (ContentTypeVariant variant : axis) {
            List<Map<String, String>> declared = field.apply(variant);
            if (declared == null) {
                continue;
            }
            for (Map<String, String> entry : declared) {
                byMediaType.putIfAbsent(entry.get("mediaType"), entry);
            }
        }
        return byMediaType.isEmpty() ? null : new ArrayList<>(byMediaType.values());
    }

    /**
     * One entry per distinct request content-type, in declaration order, carrying the body that content-type
     * expects as the generator resolved it. A single-element list means the request axis was not split.
     */
    private List<ContentTypeVariant> requestVariantsOf(List<CodegenOperation> variants) {
        return variantsByRank(variants, CodegenConstants.X_CONTENT_TYPE_VARIANT_REQUEST,
                CodegenConstants.X_CONTENT_TYPE_VARIANT_REQUEST_INDEX, (entry, variant) -> {
                    entry.allParams = variant.allParams;
                    entry.bodyParam = variant.bodyParam;
                    // a form or multipart variant carries its body in individual parameters rather than in a
                    // body parameter: the template assembles it per content-type, from these
                    entry.hasFormParams = variant.getHasFormParams();
                    entry.formParams = variant.formParams;
                    entry.consumes = variant.consumes;
                });
    }

    /**
     * One entry per distinct response content-type, in declaration order, carrying the return type the
     * generator resolved for it and the flags {@code apisResponseVariantValue.mustache} needs to pick a
     * deserialiser. A single-element list means the response axis was not split.
     */
    private List<ContentTypeVariant> responseVariantsOf(List<CodegenOperation> variants) {
        return variantsByRank(variants, CodegenConstants.X_CONTENT_TYPE_VARIANT_RESPONSE,
                CodegenConstants.X_CONTENT_TYPE_VARIANT_RESPONSE_INDEX, (entry, variant) -> {
                    entry.returnType = variant.returnType;
                    entry.returnBaseType = variant.returnBaseType;
                    entry.isResponseFile = variant.isResponseFile;
                    entry.returnTypeIsPrimitive = variant.returnTypeIsPrimitive;
                    entry.returnSimpleType = variant.returnSimpleType;
                    entry.isArray = variant.isArray;
                    entry.isMap = variant.isMap;
                    entry.returnTypeIsSet = isSetReturnType(variant.returnType);
                    entry.returnProperty = variant.returnProperty;
                    entry.returnHasDates = hasDatesToConvert(variant.returnProperty);
                    entry.produces = variant.produces;
                });
    }

    /**
     * Groups the variants by their rank on one axis, one entry per media-type, ordered by the rank the split
     * recorded — the order the spec declares the content-types in. The rank is read from the variants rather
     * than from their position in the list, which is not the split's: operations are reordered on their way
     * to the generator.
     */
    private List<ContentTypeVariant> variantsByRank(List<CodegenOperation> variants, String axisExtension,
                                                    String indexExtension,
                                                    BiConsumer<ContentTypeVariant, CodegenOperation> describe) {
        Map<Integer, ContentTypeVariant> byRank = new TreeMap<>();
        for (CodegenOperation variant : variants) {
            Integer rank = (Integer) variant.vendorExtensions.get(indexExtension);
            byRank.computeIfAbsent(rank, key -> {
                ContentTypeVariant entry = new ContentTypeVariant();
                // an axis left unsplit has no media-type: every variant then represents the same, single one
                entry.mediaType = (String) variant.vendorExtensions.get(axisExtension);
                entry.isDefault = key == 0;
                describe.accept(entry, variant);
                return entry;
            });
        }
        return new ArrayList<>(byRank.values());
    }

    /**
     * One content-type of a merged operation, on one axis. Read by the templates through their own field
     * names, so a mistyped one fails to compile rather than rendering as nothing.
     */
    public static class ContentTypeVariant {
        public String mediaType;
        public boolean isDefault;

        // request axis
        public List<CodegenParameter> allParams, formParams;
        public CodegenParameter bodyParam;
        public boolean hasFormParams;
        public List<Map<String, String>> consumes, produces;

        // response axis
        public boolean isResponseFile, returnTypeIsPrimitive, returnSimpleType, isArray, isMap, returnTypeIsSet;
        public String returnType, returnBaseType;
        public CodegenProperty returnProperty;
        public boolean returnHasDates;

        public boolean isNumberResponse() {
            return "number".equals(returnType);
        }
    }

    /**
     * Whether a resolved return type is a TypeScript {@code Set}, so the response has to be wrapped into one.
     * Read from the return type rather than from {@code uniqueItems}: the latter stays set when
     * {@code --type-mappings set=Array} turns the return type into an Array, and is also set when only an
     * error response (not the one the method returns) declares unique items.
     */
    static boolean isSetReturnType(String returnType) {
        return returnType != null && returnType.startsWith("Set<");
    }

    /**
     * Renames the enum types of every variant's parameters after the merged operation rather than after the
     * variant they came from.
     * <p>
     * {@code updateOperationParameterForEnum} prefixes an enum parameter's type with its operation's name, so
     * that two operations sharing a parameter name do not declare the same type twice. It ran before the
     * merge, when each variant still had its own name — but the enum is declared once, under the merged
     * operation's name, and the request union references every variant's parameters.
     */
    private void reprefixEnumParameters(List<CodegenOperation> variants, String mergedIdCamelCase) {
        for (CodegenOperation variant : variants) {
            for (CodegenParameter param : variant.allParams) {
                if (Boolean.TRUE.equals(param.isEnum) && param.datatypeWithEnum != null) {
                    param.datatypeWithEnum = param.datatypeWithEnum.replace(
                            variant.operationIdCamelCase + param.enumName, mergedIdCamelCase + param.enumName);
                }
            }
        }
    }

    /**
     * Every enum parameter of every variant, deduplicated by enum type name, in variant order. The request
     * union references them all, but only the surviving variant's parameters remain reachable through
     * allParams — the enum declarations are emitted from this list instead. Two variants declaring the same
     * enum name (a query parameter they share, most commonly) collapse into one declaration.
     */
    private static List<CodegenParameter> enumParamsOf(List<CodegenOperation> variants) {
        Map<String, CodegenParameter> byEnumName = new LinkedHashMap<>();
        for (CodegenOperation variant : variants) {
            for (CodegenParameter param : variant.allParams) {
                if (Boolean.TRUE.equals(param.isEnum) && param.enumName != null) {
                    byEnumName.putIfAbsent(param.enumName, param);
                }
            }
        }
        return new ArrayList<>(byEnumName.values());
    }

    /** The variant a caller gets without asking: rank 0 on both axes. */
    private static boolean isDefaultVariant(CodegenOperation op) {
        return Integer.valueOf(0).equals(op.vendorExtensions.get(CodegenConstants.X_CONTENT_TYPE_VARIANT_REQUEST_INDEX))
                && Integer.valueOf(0).equals(op.vendorExtensions.get(CodegenConstants.X_CONTENT_TYPE_VARIANT_RESPONSE_INDEX));
    }

    /**
     * Gives a merged operation back the name of the operation it was split from, and moves the variants' enum
     * types onto that name.
     * <p>
     * The two belong together: reprefixEnumParameters reads each variant's current name, so it has to run
     * before this one is renamed. Splitting them across two calls made that ordering invisible, and easy to
     * get backwards.
     */
    private void renameToGroupOperationId(CodegenOperation operation, List<CodegenOperation> variants) {
        String group = (String) operation.vendorExtensions.get(CodegenConstants.X_CONTENT_TYPE_VARIANT_GROUP);
        String operationId = toOperationId(group);
        String camelCase = toTypeNamePrefix(camelize(operationId));
        // escapeOperationIds ran on the variants' suffixed names, so it could not see the merged name:
        // its escape is replayed here. The merged method references every variant's types, hence the
        // union of their imports.
        String requestName = camelCase + "Request";
        boolean collides = variants.stream().anyMatch(variant -> variant.imports.contains(requestName));

        // before the rename: reprefixEnumParameters matches on each variant's current name, and the merged
        // operation is one of the variants
        reprefixEnumParameters(variants, collides ? camelCase + "Operation" : camelCase);

        operation.operationIdOriginal = group;
        operation.operationId = operationId;
        operation.nickname = operationId;
        operation.operationIdCamelCase = camelCase;
        operation.operationIdLowerCase = operationId.toLowerCase(Locale.ROOT);
        operation.operationIdSnakeCase = underscore(operationId);
        if (collides) {
            escapeOperationId(operation);
        }
    }

    private void addOperationModelImportInformation(OperationsMap operations) {
        // This method will add extra information to the operations.imports array.
        // The api template uses this information to import all the required
        // models for a given operation.
        List<Map<String, String>> imports = operations.getImports();
        List<String> existingRecordClassNames = new ArrayList<>();
        List<String> existingClassNames = new ArrayList<>();
        for (Map<String, String> im : imports) {
            String className = im.get("import").replace(modelPackage() + ".", "");
            existingClassNames.add(className);
            existingRecordClassNames.add(className + "Record");
            im.put("className", className);
            im.put("classFileName", convertUsingFileNamingConvention(className));
        }

        if (this.getSagasAndRecords()) {
            Set<String> additionalPassthroughImports = new TreeSet<>();
            for (CodegenOperation _op : operations.getOperations().getOperation()) {
                ExtendedCodegenOperation op = (ExtendedCodegenOperation) _op;
                if (op.returnPassthrough != null && op.returnBaseTypeAlternate != null) {
                    if (op.returnTypeSupportsEntities && !existingRecordClassNames.contains(op.returnBaseTypeAlternate)) {
                        additionalPassthroughImports.add(op.returnBaseTypeAlternate);
                    } else if (!op.returnTypeSupportsEntities && !existingClassNames.contains(op.returnBaseTypeAlternate)) {
                        additionalPassthroughImports.add(op.returnBaseTypeAlternate);
                    }
                }
            }
            operations.put("passthroughImports", additionalPassthroughImports);
            operations.put("hasPassthroughImports", additionalPassthroughImports.size() > 0);
        }
    }

    private void updateOperationParameterForEnum(OperationsMap operations) {
        // This method will add extra information as to whether or not we have enums and
        // update their names with the operation.id prefixed.
        // It will also set the uniqueId status if provided.
        boolean hasEnum = false;
        for (CodegenOperation _op : operations.getOperations().getOperation()) {
            ExtendedCodegenOperation op = (ExtendedCodegenOperation) _op;
            for (CodegenParameter cpParam : op.allParams) {
                ExtendedCodegenParameter param = (ExtendedCodegenParameter) cpParam;

                if (Boolean.TRUE.equals(param.isEnum)) {
                    hasEnum = true;
                    param.datatypeWithEnum = param.datatypeWithEnum
                            .replace(param.enumName, op.operationIdCamelCase + param.enumName);
                }
            }
        }

        operations.put("hasEnums", hasEnum);
    }

    private void updateOperationParameterForSagaAndRecords(OperationsMap operations) {
        // This method will add extra information as to whether or not we have enums and
        // update their names with the operation.id prefixed.
        // It will also set the uniqueId status if provided.
        for (CodegenOperation _op : operations.getOperations().getOperation()) {
            ExtendedCodegenOperation op = (ExtendedCodegenOperation) _op;
            for (CodegenParameter cpParam : op.allParams) {
                ExtendedCodegenParameter param = (ExtendedCodegenParameter) cpParam;

                if (param.vendorExtensions.get(X_IS_UNIQUE_ID) instanceof Boolean) {
                    param.isUniqueId = Boolean.TRUE.equals(param.vendorExtensions.get(X_IS_UNIQUE_ID));
                } else if (this.getInferUniqueIdFromNameSuffix() && (param.isArray && "number".equals(param.items.dataType)) || ("number".equals(param.dataType))) {
                    param.isUniqueId = this.isUniqueIdAccordingToNameSuffix(param.paramName);
                }


                param.dataTypeAlternate = param.dataType;
                if (param.isArray) {
                    param.isUniqueId = param.isUniqueId || param.itemsAreUniqueId();
                    param.dataTypeAlternate = param.dataType.replace("Array<", "List<");
                    String newItemsDataType = param.getItemsDataType();
                    if (param.items.isModel) {
                        newItemsDataType = param.items.dataType + "Record";
                        param.dataTypeAlternate = param.dataTypeAlternate.replace(param.items.dataType, newItemsDataType);
                    } else if (param.items.isEnum) {
                        newItemsDataType = param.datatypeWithEnum.substring(param.datatypeWithEnum.lastIndexOf("<") + 1, param.datatypeWithEnum.indexOf(">"));
                        param.dataTypeAlternate = param.datatypeWithEnum.replace("Array<", "List<");
                    } else if (param.isUniqueId) {
                        newItemsDataType = "string";
                        param.dataTypeAlternate = param.dataTypeAlternate.replace("number", newItemsDataType);
                    }
                } else if (param.isEnum) {
                    param.dataTypeAlternate = param.datatypeWithEnum;
                } else if (param.isModel) {
                    param.dataTypeAlternate = param.dataType + "Record";
                } else if (param.isUniqueId) {
                    param.dataTypeAlternate = "string";
                    if (param.isNullable) {
                        param.dataTypeAlternate = param.dataTypeAlternate + " | null";
                    }
                }
            }
        }
    }

    private void addOperationObjectResponseInformation(OperationsMap operations) {
        // This method will modify the information on the operations' return type.
        // The api template uses this information to know when to return a text
        // response for a given simple response operation.
        for (CodegenOperation _op : operations.getOperations().getOperation()) {
            ExtendedCodegenOperation op = (ExtendedCodegenOperation) _op;
            if ("object".equals(op.returnType)) {
                op.isMap = true;
                op.returnSimpleType = false;
            }
        }
    }

    private void addOperationPrefixParameterInterfacesInformation(Map<String, Object> operations) {
        operations.put("prefixParameterInterfaces", getPrefixParameterInterfaces());
    }

    private void addExtraReservedWords() {
        this.reservedWords.add("BASE_PATH");
        this.reservedWords.add("BaseAPI");
        this.reservedWords.add("RequiredError");
        this.reservedWords.add("COLLECTION_FORMATS");
        this.reservedWords.add("FetchAPI");
        this.reservedWords.add("ConfigurationParameters");
        this.reservedWords.add("Configuration");
        this.reservedWords.add("configuration");
        this.reservedWords.add("HTTPMethod");
        this.reservedWords.add("HTTPHeaders");
        this.reservedWords.add("HTTPQuery");
        this.reservedWords.add("HTTPBody");
        this.reservedWords.add("ModelPropertyNaming");
        this.reservedWords.add("FetchParams");
        this.reservedWords.add("RequestOpts");
        this.reservedWords.add("exists");
        this.reservedWords.add("RequestContext");
        this.reservedWords.add("ResponseContext");
        this.reservedWords.add("Middleware");
        this.reservedWords.add("ApiResponse");
        this.reservedWords.add("ResponseTransformer");
        this.reservedWords.add("JSONApiResponse");
        this.reservedWords.add("VoidApiResponse");
        this.reservedWords.add("BlobApiResponse");
        this.reservedWords.add("TextApiResponse");
        this.reservedWords.add("NumberApiResponse");
        // "Index" would create a file "Index.ts" which on case insensitive filesystems
        // would override our "index.js" file
        this.reservedWords.add("Index");
    }

    private void addExtraReservedWordsForSagasAndRecords() {
        // immutablejs Records have potentially many reserved words. Adding only strict minimum for now.
        this.reservedWords.add("entries");
    }

    private boolean getUseSingleRequestParameter() {
        return useSingleRequestParameter;
    }

    private void setUseSingleRequestParameter(boolean useSingleRequestParameter) {
        this.useSingleRequestParameter = useSingleRequestParameter;
    }

    private boolean getPrefixParameterInterfaces() {
        return prefixParameterInterfaces;
    }

    private void setPrefixParameterInterfaces(boolean prefixParameterInterfaces) {
        this.prefixParameterInterfaces = prefixParameterInterfaces;
    }

    private boolean getWithRequestOptsInInterface() {
        return withRequestOptsInInterface;
    }

    private void setWithRequestOptsInInterface(boolean withRequestOptsInInterface) {
        this.withRequestOptsInInterface = withRequestOptsInInterface;
    }

    private static boolean itemsAreUniqueId(CodegenProperty items) {
        if (items != null && items.items != null) {
            return itemsAreUniqueId(items.items);
        }
        if (items != null && items.vendorExtensions.get(X_IS_UNIQUE_ID) instanceof Boolean) {
            return Boolean.TRUE.equals(items.vendorExtensions.get(X_IS_UNIQUE_ID));
        }
        return false;
    }

    private static String getItemsDataType(CodegenProperty items) {
        if (items == null) {
            return null;
        }
        if (items.items != null) {
            return getItemsDataType(items.items);
        }
        return items.dataType;
    }

    public class ExtendedCodegenParameter extends CodegenParameter {
        public String dataTypeAlternate;
        public boolean jsonHeaderUsesModelSerializer;
        public boolean jsonQueryUsesModelSerializer;
        public boolean isUniqueId; // this parameter represents a unique id (x-isUniqueId: true)
        public List<CodegenProperty> readOnlyVars; // a list of read-only properties
        public boolean hasReadOnly = false; // indicates the type has at least one read-only property

        public boolean usesJsonHeaderSerializer() {
            return jsonHeaderUsesModelSerializer || (headerIsJsonMimeType && isAnyType);
        }

        public boolean itemsAreUniqueId() {
            return TypeScriptFetchClientCodegen.itemsAreUniqueId(this.items);
        }

        public String getItemsDataType() {
            return TypeScriptFetchClientCodegen.getItemsDataType(this.items);
        }

        public boolean isDateType() {
            return isDate && TypeScriptFetchClientCodegen.isDateType(dataType);
        }

        public boolean isDateTimeType() {
            return isDateTime && TypeScriptFetchClientCodegen.isDateTimeType(dataType);
        }

        public ExtendedCodegenParameter(CodegenParameter cp) {
            super();

            this.isDeprecated = cp.isDeprecated;
            this.isFormParam = cp.isFormParam;
            this.isQueryParam = cp.isQueryParam;
            this.isPathParam = cp.isPathParam;
            this.isHeaderParam = cp.isHeaderParam;
            this.headerIsJsonMimeType = cp.headerIsJsonMimeType;
            this.queryIsJsonMimeType = cp.queryIsJsonMimeType;
            this.isCookieParam = cp.isCookieParam;
            this.isBodyParam = cp.isBodyParam;
            this.isContainer = cp.isContainer;
            this.isCollectionFormatMulti = cp.isCollectionFormatMulti;
            this.isPrimitiveType = cp.isPrimitiveType;
            this.isModel = cp.isModel;
            this.isExplode = cp.isExplode;
            this.isExplode = cp.isExplode;
            this.isDeepObject = cp.isDeepObject;
            this.isFormStyle = cp.isFormStyle;
            this.isMatrix = cp.isMatrix;
            this.isAllowEmptyValue = cp.isAllowEmptyValue;
            this.isSpaceDelimited = cp.isSpaceDelimited;
            this.isPipeDelimited = cp.isPipeDelimited;

            this.baseName = cp.baseName;
            this.paramName = cp.paramName;
            this.dataType = cp.dataType;
            this.datatypeWithEnum = cp.datatypeWithEnum;
            this.dataFormat = cp.dataFormat;
            this.contentType = cp.contentType;
            this.collectionFormat = cp.collectionFormat;
            this.description = cp.description;
            this.unescapedDescription = cp.unescapedDescription;
            this.baseType = cp.baseType;
            this.defaultValue = cp.defaultValue;
            this.enumName = cp.enumName;
            this.style = cp.style;
            this.nameInLowerCase = cp.nameInLowerCase;
            this.example = cp.example;
            this.jsonSchema = cp.jsonSchema;
            this.isString = cp.isString;
            this.isNumeric = cp.isNumeric;
            this.isInteger = cp.isInteger;
            this.isLong = cp.isLong;
            this.isNumber = cp.isNumber;
            this.isFloat = cp.isFloat;
            this.isDouble = cp.isDouble;
            this.isDecimal = cp.isDecimal;
            this.isByteArray = cp.isByteArray;
            this.isBinary = cp.isBinary;
            this.isBoolean = cp.isBoolean;
            this.isDate = cp.isDate;
            this.isDateTime = cp.isDateTime;
            this.isUuid = cp.isUuid;
            this.isUri = cp.isUri;
            this.isEmail = cp.isEmail;
            this.isFreeFormObject = cp.isFreeFormObject;
            this.isAnyType = cp.isAnyType;
            this.isArray = cp.isArray;
            this.isMap = cp.isMap;
            this.isFile = cp.isFile;
            this.isEnum = cp.isEnum;
            this.isEnumRef = cp.isEnumRef;
            this._enum = cp._enum;
            this.allowableValues = cp.allowableValues;
            this.items = cp.items;
            this.additionalProperties = cp.additionalProperties;
            this.vars = cp.vars;
            this.requiredVars = cp.requiredVars;
            this.mostInnerItems = cp.mostInnerItems;
            this.vendorExtensions = cp.vendorExtensions;
            this.hasValidation = cp.hasValidation;
            this.isNullable = cp.isNullable;
            this.required = cp.required;
            this.maximum = cp.maximum;
            this.exclusiveMaximum = cp.exclusiveMaximum;
            this.minimum = cp.minimum;
            this.exclusiveMinimum = cp.exclusiveMinimum;
            this.maxLength = cp.maxLength;
            this.minLength = cp.minLength;
            this.pattern = cp.pattern;
            this.maxItems = cp.maxItems;
            this.minItems = cp.minItems;
            this.uniqueItems = cp.uniqueItems;
            this.multipleOf = cp.multipleOf;
            this.setHasVars(cp.getHasVars());
            this.setHasRequired(cp.getHasRequired());
            this.setMaxProperties(cp.getMaxProperties());
            this.setMinProperties(cp.getMinProperties());
            setReadOnlyVars();
        }

        @Override
        public ExtendedCodegenParameter copy() {
            CodegenParameter superCopy = super.copy();
            ExtendedCodegenParameter output = new ExtendedCodegenParameter(superCopy);
            output.dataTypeAlternate = this.dataTypeAlternate;
            output.jsonHeaderUsesModelSerializer = this.jsonHeaderUsesModelSerializer;
            output.jsonQueryUsesModelSerializer = this.jsonQueryUsesModelSerializer;
            output.isUniqueId = this.isUniqueId;
            return output;
        }

        @Override
        public boolean equals(Object o) {
            if (o == null)
                return false;

            if (this.getClass() != o.getClass())
                return false;

            boolean result = super.equals(o);
            ExtendedCodegenParameter that = (ExtendedCodegenParameter) o;
            return result &&
                    isUniqueId == that.isUniqueId &&
                    Objects.equals(dataTypeAlternate, that.dataTypeAlternate);
        }

        @Override
        public int hashCode() {
            int superHash = super.hashCode();
            return Objects.hash(superHash, dataTypeAlternate, isUniqueId);
        }

        @Override
        public String toString() {
            String superString = super.toString();
            final StringBuilder sb = new StringBuilder(superString);
            sb.append(", isUniqueId=").append(isUniqueId);
            sb.append(", dataTypeAlternate='").append(dataTypeAlternate).append('\'');
            return sb.toString();
        }

        private void setReadOnlyVars() {
            readOnlyVars = vars.stream().filter(v -> v.isReadOnly).collect(Collectors.toList());
            hasReadOnly = !readOnlyVars.isEmpty();
        }
    }

    public class ExtendedCodegenProperty extends CodegenProperty {
        public String dataTypeAlternate;
        public boolean isEntity; //Is a model containing an "id" property marked as isUniqueId and which matches the 'x-entityId' value.
        public boolean isUniqueId; // The property represents a unique id (x-isUniqueId: true)
        public boolean keepAsJSObject;
        public boolean isReservedRecordField;

        public boolean isStringType() {
            // Date schemas retain their format flags even when dateLibrary maps them to strings.
            return isString || ((isDate || isDateTime) && "string".equals(dataType));
        }

        public boolean itemsAreUniqueId() {
            return TypeScriptFetchClientCodegen.itemsAreUniqueId(this.items);
        }

        public String getItemsDataType() {
            return TypeScriptFetchClientCodegen.getItemsDataType(this.items);
        }

        public boolean isDateType() {
            return isDate && TypeScriptFetchClientCodegen.isDateType(dataType);
        }

        public boolean isDateTimeType() {
            return isDateTime && TypeScriptFetchClientCodegen.isDateTimeType(dataType);
        }

        public ExtendedCodegenProperty(CodegenProperty cp) {
            super();

            this.openApiType = cp.openApiType;
            this.baseName = cp.baseName;
            this.complexType = cp.complexType;
            this.getter = cp.getter;
            this.setter = cp.setter;
            this.description = cp.description;
            this.dataType = cp.dataType;
            this.datatypeWithEnum = cp.datatypeWithEnum;
            this.dataFormat = cp.dataFormat;
            this.name = cp.name;
            this.min = cp.min;
            this.max = cp.max;
            this.defaultValue = cp.defaultValue;
            this.defaultValueWithParam = cp.defaultValueWithParam;
            this.baseType = cp.baseType;
            this.containerType = cp.containerType;
            this.title = cp.title;
            this.unescapedDescription = cp.unescapedDescription;
            this.maxLength = cp.maxLength;
            this.minLength = cp.minLength;
            this.pattern = cp.pattern;
            this.example = cp.example;
            this.jsonSchema = cp.jsonSchema;
            this.minimum = cp.minimum;
            this.maximum = cp.maximum;
            this.multipleOf = cp.multipleOf;
            this.exclusiveMinimum = cp.exclusiveMinimum;
            this.exclusiveMaximum = cp.exclusiveMaximum;
            this.required = cp.required;
            this.deprecated = cp.deprecated;
            this.isPrimitiveType = cp.isPrimitiveType;
            this.isModel = cp.isModel;
            this.isContainer = cp.isContainer;
            this.isString = cp.isString;
            this.isNumeric = cp.isNumeric;
            this.isInteger = cp.isInteger;
            this.isLong = cp.isLong;
            this.isNumber = cp.isNumber;
            this.isFloat = cp.isFloat;
            this.isDouble = cp.isDouble;
            this.isDecimal = cp.isDecimal;
            this.isByteArray = cp.isByteArray;
            this.isBinary = cp.isBinary;
            this.isFile = cp.isFile;
            this.isBoolean = cp.isBoolean;
            this.isDate = cp.isDate; // full-date notation as defined by RFC 3339, section 5.6, for example, 2017-07-21
            this.isDateTime = cp.isDateTime; // the date-time notation as defined by RFC 3339, section 5.6, for example, 2017-07-21T17:32:28Z
            this.isUuid = cp.isUuid;
            this.isUri = cp.isUri;
            this.isEmail = cp.isEmail;
            this.isFreeFormObject = cp.isFreeFormObject;
            this.isAnyType = cp.isAnyType;
            this.isArray = cp.isArray;
            this.isMap = cp.isMap;
            this.isEnum = cp.isEnum;
            this.isEnumRef = cp.isEnumRef;
            this.isReadOnly = cp.isReadOnly;
            this.isWriteOnly = cp.isWriteOnly;
            this.isNullable = cp.isNullable;
            this.isSelfReference = cp.isSelfReference;
            this.isCircularReference = cp.isCircularReference;
            this.isDiscriminator = cp.isDiscriminator;
            this._enum = cp._enum;
            this.allowableValues = cp.allowableValues;
            this.items = cp.items;
            this.additionalProperties = cp.additionalProperties;
            this.vars = cp.vars;
            this.requiredVars = cp.requiredVars;
            this.mostInnerItems = cp.mostInnerItems;
            this.vendorExtensions = cp.vendorExtensions;
            this.hasValidation = cp.hasValidation;
            this.isInherited = cp.isInherited;
            this.discriminatorValue = cp.discriminatorValue;
            this.nameInLowerCase = cp.nameInLowerCase;
            this.nameInPascalCase = cp.nameInPascalCase;
            this.nameInSnakeCase = cp.nameInSnakeCase;
            this.enumName = cp.enumName;
            this.maxItems = cp.maxItems;
            this.minItems = cp.minItems;
            this.setMaxProperties(cp.getMaxProperties());
            this.setMinProperties(cp.getMinProperties());
            this.setUniqueItems(cp.getUniqueItems());
            this.isXmlAttribute = cp.isXmlAttribute;
            this.xmlPrefix = cp.xmlPrefix;
            this.xmlName = cp.xmlName;
            this.xmlNamespace = cp.xmlNamespace;
            this.isXmlWrapped = cp.isXmlWrapped;
            this.setHasSanitizedName(cp.getHasSanitizedName());
        }

        @Override
        public boolean equals(Object o) {
            if (o == null)
                return false;

            if (this.getClass() != o.getClass())
                return false;

            boolean result = super.equals(o);
            ExtendedCodegenProperty that = (ExtendedCodegenProperty) o;
            return result &&
                    isEntity == that.isEntity &&
                    isUniqueId == that.isUniqueId &&
                    keepAsJSObject == that.keepAsJSObject &&
                    isReservedRecordField == that.isReservedRecordField &&
                    Objects.equals(dataTypeAlternate, that.dataTypeAlternate);
        }

        @Override
        public int hashCode() {
            int superHash = super.hashCode();
            return Objects.hash(superHash, dataTypeAlternate, isEntity, isUniqueId, keepAsJSObject, isReservedRecordField);
        }

        @Override
        public String toString() {
            String superString = super.toString();
            final StringBuilder sb = new StringBuilder(superString);
            sb.append(", dataTypeAlternate='").append(dataTypeAlternate).append('\'');
            sb.append(", isEntity=").append(isEntity);
            sb.append(", isUniqueId=").append(isUniqueId);
            sb.append(", keepAsJSObject=").append(keepAsJSObject);
            sb.append(", isReservedRecordField=").append(isReservedRecordField);
            return sb.toString();
        }
    }

    public class ExtendedCodegenOperation extends CodegenOperation {
        boolean hasReturnPassthroughVoid, returnTypeSupportsEntities, returnTypeIsModel, returnTypeIsArray;
        String returnTypeAlternate, returnBaseTypeAlternate, returnPassthrough;

        /**
         * Set by {@link TypeScriptFetchClientCodegen#mergeContentTypeVariants} on an operation merged back
         * from its content-type variants. Fields rather than vendor extensions: a mistyped `x-` key renders
         * as nothing at all in a template, and {@link CodegenOperation#hashCode()} walks the extensions map,
         * which these lists have no business being dragged through.
         */
        public boolean contentTypeMerged, hasContentTypeRequestVariants, hasContentTypeResponseVariants;
        public List<ContentTypeVariant> contentTypeRequestVariants, contentTypeResponseVariants;
        /** The response variants ordered for an if / else if / else chain: the default one comes last. */
        public List<ContentTypeVariant> contentTypeResponseDispatch;
        /**
         * Every enum parameter the merged request union references, across all the variants, deduplicated
         * by the name of the type it declares. The enum declaration block walks this rather than allParams,
         * which only holds the surviving variant's parameters.
         */
        public List<CodegenParameter> contentTypeMergedEnumParams;
        /** The method returns a {@code Set}: the response body has to be wrapped into one. */
        public boolean returnTypeIsSet;
        /** A JSON response body holds dates to convert. */
        public boolean returnHasDates;

        public boolean isNumberResponse() {
            return "number".equals(returnType);
        }

        public ExtendedCodegenOperation(CodegenOperation o) {
            super();

            this.responseHeaders.addAll(o.responseHeaders);
            this.hasAuthMethods = o.hasAuthMethods;
            this.hasConsumes = o.hasConsumes;
            this.hasProduces = o.hasProduces;
            this.hasOptionalParams = o.hasOptionalParams;
            this.returnTypeIsPrimitive = o.returnTypeIsPrimitive;
            this.returnSimpleType = o.returnSimpleType;
            this.subresourceOperation = o.subresourceOperation;
            this.isMap = o.isMap;
            this.isArray = o.isArray;
            this.isMultipart = o.isMultipart;
            this.isResponseBinary = o.isResponseBinary;
            // Use the selected response, including default when there is no 2xx response.
            this.isResponseFile = o.returnProperty != null && o.returnProperty.isFile;
            this.isResponseOptional = o.isResponseOptional;
            this.hasReference = o.hasReference;
            this.isDeprecated = o.isDeprecated;
            this.isCallbackRequest = o.isCallbackRequest;
            this.uniqueItems = o.uniqueItems;
            this.path = o.path;
            this.operationId = o.operationId;
            this.returnType = o.returnType;
            this.returnProperty = o.returnProperty;
            this.returnTypeIsSet = isSetReturnType(o.returnType);
            this.returnHasDates = hasDatesToConvert(o.returnProperty);
            this.returnFormat = o.returnFormat;
            this.httpMethod = o.httpMethod;
            this.returnBaseType = o.returnBaseType;
            this.returnContainer = o.returnContainer;
            this.summary = o.summary;
            this.unescapedNotes = o.unescapedNotes;
            this.notes = o.notes;
            this.baseName = o.baseName;
            this.defaultResponse = o.defaultResponse;
            this.discriminator = o.discriminator;
            this.consumes = o.consumes;
            this.produces = o.produces;
            this.prioritizedContentTypes = o.prioritizedContentTypes;
            this.servers = o.servers;
            this.bodyParam = o.bodyParam;
            this.allParams = o.allParams;
            this.bodyParams = o.bodyParams;
            this.pathParams = o.pathParams;
            this.queryParams = o.queryParams;
            this.headerParams = o.headerParams;
            this.formParams = o.formParams;
            this.cookieParams = o.cookieParams;
            this.requiredParams = o.requiredParams;
            this.optionalParams = o.optionalParams;
            this.authMethods = o.authMethods;
            this.tags = o.tags;
            this.responses = o.responses;
            this.callbacks = o.callbacks;
            this.imports = o.imports;
            this.examples = o.examples;
            this.requestBodyExamples = o.requestBodyExamples;
            this.externalDocs = o.externalDocs;
            this.vendorExtensions = o.vendorExtensions;
            this.nickname = o.nickname;
            this.operationIdOriginal = o.operationIdOriginal;
            this.operationIdLowerCase = o.operationIdLowerCase;
            this.operationIdCamelCase = o.operationIdCamelCase;
            this.operationIdSnakeCase = o.operationIdSnakeCase;
        }

        @Override
        public boolean equals(Object o) {
            if (o == null)
                return false;

            if (this.getClass() != o.getClass())
                return false;

            boolean result = super.equals(o);
            ExtendedCodegenOperation that = (ExtendedCodegenOperation) o;
            return result &&
                    hasReturnPassthroughVoid == that.hasReturnPassthroughVoid &&
                    returnTypeSupportsEntities == that.returnTypeSupportsEntities &&
                    returnTypeIsArray == that.returnTypeIsArray &&
                    returnTypeIsModel == that.returnTypeIsModel &&
                    Objects.equals(returnTypeAlternate, that.returnTypeAlternate) &&
                    Objects.equals(returnBaseTypeAlternate, that.returnBaseTypeAlternate) &&
                    Objects.equals(returnPassthrough, that.returnPassthrough);
        }

        @Override
        public int hashCode() {
            int superHash = super.hashCode();
            return Objects.hash(superHash, returnPassthrough, hasReturnPassthroughVoid, returnTypeSupportsEntities, returnTypeIsArray, returnTypeIsModel, returnTypeAlternate, returnBaseTypeAlternate);
        }

        @Override
        public String toString() {
            String superString = super.toString();
            final StringBuilder sb = new StringBuilder(superString);
            sb.append(", hasReturnPassthroughVoid=").append(hasReturnPassthroughVoid);
            sb.append(", returnTypeSupportsEntities=").append(returnTypeSupportsEntities);
            sb.append(", returnTypeIsArray=").append(returnTypeIsArray);
            sb.append(", returnTypeIsModel=").append(returnTypeIsModel);
            sb.append(", returnTypeAlternate='").append(returnTypeAlternate).append('\'');
            sb.append(", returnBaseTypeAlternate='").append(returnBaseTypeAlternate).append('\'');
            sb.append(", returnPassthrough='").append(returnPassthrough).append('\'');
            return sb.toString();
        }
    }

    public class ExtendedCodegenModel extends CodegenModel {
        @Getter @Setter
        public Set<String> modelImports = new TreeSet<String>();

        // oneOfModels, oneOfArrays & oneOfPrimitives contain a list of types used in schemas
        // composed with oneOf and are used to define the import list and the to & from
        // 'TypedJSON' conversion methods in the composed model classes.
        @Getter @Setter
        public Set<String> oneOfModels = new TreeSet<>();
        // oneOfModels split by kind, see postProcessAllModels
        public Set<String> oneOfObjectModels = new TreeSet<>();
        public Set<String> oneOfEnumModels = new TreeSet<>();
        @Getter @Setter
        public Set<String> oneOfArrays = new TreeSet<>();
        @Getter @Setter
        public Set<CodegenProperty> oneOfPrimitives = new LinkedHashSet<>();
        // true when a oneOf member cannot be checked at runtime, so unmatched values must be passed through
        @Getter @Setter
        public boolean oneOfHasFreeFormMember;
        // classname/filename pairs of oneOfModels & oneOfArrays, file names follow the fileNaming option
        @Getter @Setter
        public List<Map<String, String>> oneOfImports = new ArrayList<>();
        @Getter @Setter
        public CodegenDiscriminator.MappedModel selfReferencingDiscriminatorMapping;
        @Getter @Setter
        public boolean parentIsOneOf; // true when this model's parent is a oneOf union type
        @Getter @Setter
        public boolean isAnyOfUnion; // true when an anyOf is generated as a union type (generateAnyOfAsUnion)
        public boolean anyOfStaysInterface; // true when an anyOf schema declares properties, required or additionalProperties, or is combined with allOf or oneOf

        public boolean isEntity; // Is a model containing an "id" property marked as isUniqueId
        public String returnPassthrough;
        public boolean hasReturnPassthroughVoid;

        public boolean hasSelfReferencingDiscriminatorMapping(){
            return selfReferencingDiscriminatorMapping != null;
        }

        public boolean isDateType() {
            return isDate && TypeScriptFetchClientCodegen.isDateType(dataType);
        }

        public boolean isDateTimeType() {
            return isDateTime && TypeScriptFetchClientCodegen.isDateTimeType(dataType);
        }

        public ExtendedCodegenModel(CodegenModel cm) {
            super();

            this.parent = cm.parent;
            this.parentSchema = cm.parentSchema;
            this.interfaces = cm.interfaces;
            this.allParents = cm.allParents;
            this.parentModel = cm.parentModel;
            this.interfaceModels = cm.interfaceModels;
            this.children = cm.children;
            this.anyOf = cm.anyOf;
            this.oneOf = cm.oneOf;
            this.allOf = cm.allOf;
            this.name = cm.name;
            this.schemaName = cm.schemaName;
            this.classname = cm.classname;
            this.title = cm.title;
            this.description = cm.description;
            this.classVarName = cm.classVarName;
            this.modelJson = cm.modelJson;
            this.dataType = cm.dataType;
            this.xmlPrefix = cm.xmlPrefix;
            this.xmlNamespace = cm.xmlNamespace;
            this.xmlName = cm.xmlName;
            this.classFilename = cm.classFilename;
            this.unescapedDescription = cm.unescapedDescription;
            this.discriminator = cm.discriminator;
            this.defaultValue = cm.defaultValue;
            this.arrayModelType = cm.arrayModelType;
            this.isAlias = cm.isAlias;
            this.isString = cm.isString;
            this.isInteger = cm.isInteger;
            this.isLong = cm.isLong;
            this.isNumber = cm.isNumber;
            this.isNumeric = cm.isNumeric;
            this.isFloat = cm.isFloat;
            this.isDouble = cm.isDouble;
            this.isDate = cm.isDate;
            this.isDateTime = cm.isDateTime;
            this.vars = cm.vars;
            this.allVars = cm.allVars;
            this.requiredVars = cm.requiredVars;
            this.optionalVars = cm.optionalVars;
            this.hasReadOnly = cm.hasReadOnly;
            this.readOnlyVars = cm.readOnlyVars;
            this.readWriteVars = cm.readWriteVars;
            this.parentVars = cm.parentVars;
            this.allowableValues = cm.allowableValues;
            this.mandatory = cm.mandatory;
            this.allMandatory = cm.allMandatory;
            this.imports = cm.imports;
            this.hasVars = cm.hasVars;
            this.emptyVars = cm.emptyVars;
            this.hasMoreModels = cm.hasMoreModels;
            this.hasEnums = cm.hasEnums;
            this.isEnum = cm.isEnum;
            this.isNullable = cm.isNullable;
            this.hasRequired = cm.hasRequired;
            this.hasOptional = cm.hasOptional;
            this.isArray = cm.isArray;
            this.hasChildren = cm.hasChildren;
            this.isMap = cm.isMap;
            this.isDeprecated = cm.isDeprecated;
            this.hasOnlyReadOnly = cm.hasOnlyReadOnly;
            this.externalDocumentation = cm.externalDocumentation;

            this.vendorExtensions = cm.vendorExtensions;
            this.additionalPropertiesType = cm.additionalPropertiesType;
            this.isAdditionalPropertiesTrue = cm.isAdditionalPropertiesTrue;
            this.setMaxProperties(cm.getMaxProperties());
            this.setMinProperties(cm.getMinProperties());
            this.setUniqueItems(cm.getUniqueItems());
            this.setMaxItems(cm.getMaxItems());
            this.setMinItems(cm.getMinItems());
            this.setMaxLength(cm.getMaxLength());
            this.setMinLength(cm.getMinLength());
            this.setExclusiveMinimum(cm.getExclusiveMinimum());
            this.setExclusiveMaximum(cm.getExclusiveMaximum());
            this.setMinimum(cm.getMinimum());
            this.setMaximum(cm.getMaximum());
            this.setPattern(cm.getPattern());
            this.setMultipleOf(cm.getMultipleOf());
            this.setItems(cm.getItems());
            this.setAdditionalProperties(cm.getAdditionalProperties());
            this.setIsModel(cm.getIsModel());
            this.setComposedSchemas(cm.getComposedSchemas());
            if (this.discriminator != null) {
                Set<CodegenDiscriminator.MappedModel> mappedModels = this.discriminator.getMappedModels();
                for(CodegenDiscriminator.MappedModel mappedModel : mappedModels) {
                    if(mappedModel.getModelName().equals(cm.classname)) {
                        this.selfReferencingDiscriminatorMapping = mappedModel;
                    }
                }
                if(this.selfReferencingDiscriminatorMapping != null) {
                    this.discriminator.getMappedModels().remove(this.selfReferencingDiscriminatorMapping);
                }
            }
        }

        @Override
        public boolean equals(Object o) {
            if (o == null)
                return false;

            if (this.getClass() != o.getClass())
                return false;

            boolean result = super.equals(o);
            ExtendedCodegenModel that = (ExtendedCodegenModel) o;
            return result &&
                    isEntity == that.isEntity &&
                    hasReturnPassthroughVoid == that.hasReturnPassthroughVoid &&
                    Objects.equals(returnPassthrough, that.returnPassthrough) &&
                    Objects.equals(modelImports, that.modelImports);

        }

        @Override
        public int hashCode() {
            int superHash = super.hashCode();
            return Objects.hash(superHash, isEntity, returnPassthrough, hasReturnPassthroughVoid, getModelImports());
        }

        @Override
        public String toString() {
            String superString = super.toString();
            final StringBuilder sb = new StringBuilder(superString);
            sb.append(", modelImports=").append(modelImports);
            sb.append(", isEntity=").append(isEntity);
            sb.append(", returnPassthrough='").append(returnPassthrough).append('\'');
            sb.append(", hasReturnPassthroughVoid=").append(hasReturnPassthroughVoid);
            return sb.toString();
        }
    }

    @Override
    protected String getLicenseNameDefaultValue() {
        return null;
    }

    // The core flags a container of containers as primitive, so the model template would copy it as is.
    // When the innermost items are models, the conversion is spelled out level by level instead.
    private static boolean isNestedContainerOfModels(CodegenProperty p) {
        if (!(p.isArray || p.isMap) || p.items == null || !(p.items.isArray || p.items.isMap)) {
            return false;
        }
        CodegenProperty leaf = p;
        while (leaf.isArray || leaf.isMap) {
            if (leaf.getUniqueItems() || leaf.items == null) {
                return false;
            }
            leaf = leaf.items;
        }
        return !leaf.isPrimitiveType && !leaf.isFreeFormObject && !leaf.isAnyType && !leaf.isEnum;
    }

    private static String nestedContainerConversion(CodegenProperty p, String expr, String suffix, int depth) {
        CodegenProperty items = p.items;
        String item = "v" + depth;
        String convertItem = items.isArray || items.isMap
                ? "(" + item + ": any) => " + item + " == null ? " + item + " : " + nestedContainerConversion(items, item, suffix, depth + 1)
                : items.dataType + suffix;
        return p.isArray
                ? "(" + expr + " as Array<any>).map(" + convertItem + ")"
                : "mapValues(" + expr + ", " + convertItem + ")";
    }

    // The core flags dates, and containers of dates, as primitive, so the api template would return the JSON
    // strings as they are. Says whether apisDateConversion.mustache has dates to convert, and marks the Sets it
    // has to wrap, which it cannot read from the data type.
    private boolean hasDatesToConvert(CodegenProperty p) {
        if (p == null) {
            return false;
        }
        if (p.isArray || p.isMap) {
            // Response headers also need the container type when dates stay strings.
            p.vendorExtensions.put("x-is-set-type", isSetReturnType(p.dataType));
            return hasDatesToConvert(p.items);
        }
        if (DATE_LIBRARY_STRING.equals(dateLibrary)) {
            return false;
        }
        return p.isDate && isDateType(p.dataType) || p.isDateTime && isDateTimeType(p.dataType);
    }

    private static boolean isDateType(String dataType) {
        return TS_DATE_TYPE.equals(dataType) || TS_TEMPORAL_PLAIN_DATE_TYPE.equals(dataType);
    }

    private static boolean isDateTimeType(String dataType) {
        return TS_DATE_TYPE.equals(dataType) || TS_TEMPORAL_INSTANT_TYPE.equals(dataType);
    }
}
