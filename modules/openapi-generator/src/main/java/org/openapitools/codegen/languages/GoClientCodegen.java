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

import com.fasterxml.jackson.databind.node.ArrayNode;
import com.fasterxml.jackson.databind.node.TextNode;
import com.google.common.collect.Iterables;
import com.samskivert.mustache.Mustache;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.SpecVersion;
import io.swagger.v3.oas.models.headers.Header;
import io.swagger.v3.oas.models.media.Content;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.responses.ApiResponse;
import io.swagger.v3.oas.models.security.SecurityScheme;
import lombok.RequiredArgsConstructor;
import lombok.Setter;
import org.apache.commons.lang3.StringUtils;
import org.openapitools.codegen.*;
import org.openapitools.codegen.meta.GeneratorMetadata;
import org.openapitools.codegen.meta.Stability;
import org.openapitools.codegen.meta.features.*;
import org.openapitools.codegen.model.EnumVarMap;
import org.openapitools.codegen.model.ModelMap;
import org.openapitools.codegen.model.ModelsMap;
import org.openapitools.codegen.model.OperationMap;
import org.openapitools.codegen.model.OperationsMap;
import org.openapitools.codegen.templating.mustache.UniqueLambda;
import org.openapitools.codegen.utils.ModelUtils;
import org.openapitools.codegen.utils.ProcessUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.util.*;

import static org.openapitools.codegen.model.EnumVarMap.ENUM_VARS;
import static org.openapitools.codegen.utils.CamelizeOption.LOWERCASE_FIRST_LETTER;
import static org.openapitools.codegen.utils.EnumUtils.getEnumValues;
import static org.openapitools.codegen.utils.EnumUtils.getEnumVars;
import static org.openapitools.codegen.utils.ModelUtils.hasAnyOf;
import static org.openapitools.codegen.utils.ModelUtils.hasOneOf;
import static org.openapitools.codegen.utils.StringUtils.camelize;

/**
 * <p>Mustache templates are located in {@code src/main/resources/go/}.
 */
public class GoClientCodegen extends AbstractGoCodegen {

    private final Logger LOGGER = LoggerFactory.getLogger(GoClientCodegen.class);
    @Setter protected String packageVersion = "1.0.0";
    protected String apiDocPath = "docs/";
    protected String modelDocPath = "docs/";
    protected String modelFileFolder = null;
    public static final String WITH_XML = "withXml";
    public static final String STRUCT_PREFIX = "structPrefix";
    public static final String WITH_AWSV4_SIGNATURE = "withAWSV4Signature";
    public static final String GENERATE_INTERFACES = "generateInterfaces";
    public static final String MODEL_FILE_FOLDER = "modelFileFolder";
    public static final String WITH_GO_MOD = "withGoMod";
    public static final String USE_DEFAULT_VALUES_FOR_REQUIRED_VARS = "useDefaultValuesForRequiredVars";
    public static final String USE_HTTP_HEADER_SET = "useHttpHeaderSet";
    public static final String IMPORT_VALIDATOR = "importValidator";
    @Setter protected String goImportAlias = "openapiclient";
    protected boolean isGoSubmodule = false;
    @Setter protected boolean useOneOfDiscriminatorLookup = false; // use oneOf discriminator's mapping for model lookup

    // A cache to efficiently lookup schema `toModelName()` based on the schema Key
    private Map<String, String> schemaKeyToModelNameCache = new HashMap<>();

    @RequiredArgsConstructor
    private static class ResponseHeaderParser {
        final CodegenOperation operation;
        final String status;
        final CodegenProperty header;
    }

    private final Map<String, List<ResponseHeaderParser>> responseHeaderParsers = new TreeMap<>();
    private final Map<Header, Content> responseHeaderContents = new IdentityHashMap<>();
    private final Set<String> responseHeaderNames = new HashSet<>();

    public GoClientCodegen() {
        super();

        modifyFeatureSet(features -> features
                .includeDocumentationFeatures(DocumentationFeature.Readme)
                .wireFormatFeatures(EnumSet.of(WireFormatFeature.JSON, WireFormatFeature.XML))
                .securityFeatures(EnumSet.of(
                        SecurityFeature.BasicAuth,
                        SecurityFeature.BearerToken,
                        SecurityFeature.ApiKey,
                        SecurityFeature.OAuth2_Implicit,
                        SecurityFeature.SignatureAuth,
                        SecurityFeature.AWSV4Signature
                ))
                .includeGlobalFeatures(
                        GlobalFeature.ParameterizedServer
                )
                .excludeGlobalFeatures(
                        GlobalFeature.XMLStructureDefinitions,
                        GlobalFeature.Callbacks,
                        GlobalFeature.LinkObjects,
                        GlobalFeature.ParameterStyling
                )
                .includeSchemaSupportFeatures(
                        SchemaSupportFeature.anyOf,
                        SchemaSupportFeature.oneOf,
                        SchemaSupportFeature.allOf

                )
                .excludeSchemaSupportFeatures(
                        SchemaSupportFeature.Polymorphism
                )
                .includeParameterFeatures(
                        ParameterFeature.Cookie
                )
                .includeClientModificationFeatures(
                        ClientModificationFeature.BasePath,
                        ClientModificationFeature.UserAgent
                )
                .includeDataTypeFeatures(
                        DataTypeFeature.AnyType
                )
        );

        generatorMetadata = GeneratorMetadata.newBuilder(generatorMetadata).stability(Stability.STABLE).build();

        outputFolder = "generated-code/go";
        embeddedTemplateDir = templateDir = "go";

        apiTemplateFiles.put("api.mustache", ".go");
        modelTemplateFiles.put("model.mustache", ".go");
        apiTestTemplateFiles.put("api_test.mustache", ".go");
        modelDocTemplateFiles.put("model_doc.mustache", ".md");
        apiDocTemplateFiles.put("api_doc.mustache", ".md");

        // default HIDE_GENERATION_TIMESTAMP to true
        hideGenerationTimestamp = Boolean.TRUE;

        cliOptions.add(CliOption.newBoolean(CodegenConstants.IS_GO_SUBMODULE, CodegenConstants.IS_GO_SUBMODULE_DESC));
        cliOptions.add(CliOption.newBoolean(WITH_XML, "whether to include support for application/xml content type and include XML annotations in the model (works with libraries that provide support for JSON and XML)"));
        cliOptions.add(CliOption.newBoolean(CodegenConstants.ENUM_CLASS_PREFIX, CodegenConstants.ENUM_CLASS_PREFIX_DESC));
        cliOptions.add(CliOption.newBoolean(STRUCT_PREFIX, "whether to prefix struct with the class name. e.g. DeletePetOpts => PetApiDeletePetOpts"));
        cliOptions.add(CliOption.newBoolean(WITH_AWSV4_SIGNATURE, "whether to include AWS v4 signature support"));
        cliOptions.add(CliOption.newBoolean(GENERATE_INTERFACES, "Generate interfaces for api classes"));
        cliOptions.add(CliOption.newBoolean(USE_DEFAULT_VALUES_FOR_REQUIRED_VARS, "Use default values for required variables when available"));
        cliOptions.add(CliOption.newBoolean(USE_HTTP_HEADER_SET, "When setting HTTP request headers, use http.Header.Set with canonicalized header names"));

        // option to change the order of form/body parameter
        cliOptions.add(CliOption.newBoolean(
                        CodegenConstants.PREPEND_FORM_OR_BODY_PARAMETERS,
                        CodegenConstants.PREPEND_FORM_OR_BODY_PARAMETERS_DESC)
                .defaultValue(Boolean.FALSE.toString()));

        cliOptions.add(new CliOption(CodegenConstants.USE_ONEOF_DISCRIMINATOR_LOOKUP, CodegenConstants.USE_ONEOF_DISCRIMINATOR_LOOKUP_DESC).defaultValue("false"));
        // option to change how we process + set the data in the 'additionalProperties' keyword.
        CliOption disallowAdditionalPropertiesIfNotPresentOpt = CliOption.newBoolean(
                CodegenConstants.DISALLOW_ADDITIONAL_PROPERTIES_IF_NOT_PRESENT,
                CodegenConstants.DISALLOW_ADDITIONAL_PROPERTIES_IF_NOT_PRESENT_DESC).defaultValue(Boolean.TRUE.toString());
        Map<String, String> disallowAdditionalPropertiesIfNotPresentOpts = new HashMap<>();
        disallowAdditionalPropertiesIfNotPresentOpts.put("false",
                "The 'additionalProperties' implementation is compliant with the OAS and JSON schema specifications.");
        disallowAdditionalPropertiesIfNotPresentOpts.put("true",
                "Keep the old (incorrect) behaviour that 'additionalProperties' is set to false by default.");
        disallowAdditionalPropertiesIfNotPresentOpt.setEnum(disallowAdditionalPropertiesIfNotPresentOpts);
        cliOptions.add(disallowAdditionalPropertiesIfNotPresentOpt);
        this.setDisallowAdditionalPropertiesIfNotPresent(true);
        cliOptions.add(CliOption.newBoolean(WITH_GO_MOD, "Generate go.mod and go.sum", true));
        cliOptions.add(CliOption.newBoolean(CodegenConstants.GENERATE_MARSHAL_JSON, CodegenConstants.GENERATE_MARSHAL_JSON_DESC, true));
        cliOptions.add(CliOption.newBoolean(CodegenConstants.GENERATE_UNMARSHAL_JSON, CodegenConstants.GENERATE_UNMARSHAL_JSON_DESC, true));

        CliOption enumUnknownDefaultCaseOpt = CliOption.newBoolean(
                CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE,
                CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE_DESC).defaultValue(Boolean.FALSE.toString());
        Map<String, String> enumUnknownDefaultCaseOpts = new HashMap<>();
        enumUnknownDefaultCaseOpts.put("false",
                "No changes to the enums are made, this is the default option.");
        enumUnknownDefaultCaseOpts.put("true",
                "With this option enabled, each enum will have a new case, 'unknown_default_open_api', so that when the enum case sent by the server is not known by the client/spec, can safely be decoded to this case.");
        enumUnknownDefaultCaseOpt.setEnum(enumUnknownDefaultCaseOpts);
        cliOptions.add(enumUnknownDefaultCaseOpt);
        this.setEnumUnknownDefaultCase(false);

        this.setWithGoMod(true);
    }

    @Override
    public void postProcessParameter(CodegenParameter parameter) {
        super.postProcessParameter(parameter);
        if (parameter.isHeaderParam
                && (isJsonMimeType(parameter.contentType) || isJsonVendorMimeType(parameter.contentType))) {
            parameter.vendorExtensions.put("x-go-json-header", true);
            additionalProperties.put("x-go-has-json-header", true);
        }
    }

    /**
     * Configures a friendly name for the generator. This will be used by the
     * generator to select the library with the -g flag.
     *
     * @return the friendly name for the generator
     */
    @Override
    public String getName() {
        return "go";
    }

    /**
     * Configures the type of generator.
     *
     * @return the CodegenType for this generator
     * @see CodegenType
     */
    @Override
    public CodegenType getTag() {
        return CodegenType.CLIENT;
    }

    @Override
    public String toGetter(String name) {
        return "Get" + getterAndSetterCapitalize(name);
    }

    /**
     * Returns human-friendly help for the generator. Provide the consumer with help
     * tips, parameters here
     *
     * @return A string value for the help message
     */
    @Override
    public String getHelp() {
        return "Generates a Go client library.";
    }

    @Override
    public void processOpts() {
        additionalProperties.remove("x-go-has-json-header");
        additionalProperties.remove("x-go-has-json-response-header");
        responseHeaderParsers.clear();
        responseHeaderNames.clear();
        this.setLegacyDiscriminatorBehavior(false);
        super.processOpts();

        if (additionalProperties.containsKey(CodegenConstants.PACKAGE_NAME)) {
            setPackageName((String) additionalProperties.get(CodegenConstants.PACKAGE_NAME));
        } else {
            setPackageName("openapi");
        }

        if (additionalProperties.containsKey(CodegenConstants.PACKAGE_VERSION)) {
            setPackageVersion((String) additionalProperties.get(CodegenConstants.PACKAGE_VERSION));
        } else {
            setPackageVersion("1.0.0");
        }

        additionalProperties.put(CodegenConstants.PACKAGE_NAME, packageName);
        additionalProperties.put(CodegenConstants.PACKAGE_VERSION, packageVersion);

        additionalProperties.put("apiDocPath", apiDocPath);
        additionalProperties.put("modelDocPath", modelDocPath);

        modelPackage = packageName;
        apiPackage = packageName;

        if (additionalProperties.containsKey(WITH_AWSV4_SIGNATURE)) {
            setWithAWSV4Signature(Boolean.parseBoolean(additionalProperties.get(WITH_AWSV4_SIGNATURE).toString()));
            additionalProperties.put(WITH_AWSV4_SIGNATURE, withAWSV4Signature);
        }

        if (additionalProperties.containsKey(WITH_XML)) {
            setWithXml(Boolean.parseBoolean(additionalProperties.get(WITH_XML).toString()));
            additionalProperties.put(WITH_XML, withXml);
        }

        if (additionalProperties.containsKey(CodegenConstants.ENUM_CLASS_PREFIX)) {
            setEnumClassPrefix(Boolean.parseBoolean(additionalProperties.get(CodegenConstants.ENUM_CLASS_PREFIX).toString()));
            additionalProperties.put(CodegenConstants.ENUM_CLASS_PREFIX, enumClassPrefix);
        }

        if (additionalProperties.containsKey(CodegenConstants.IS_GO_SUBMODULE)) {
            setIsGoSubmodule(Boolean.parseBoolean(additionalProperties.get(CodegenConstants.IS_GO_SUBMODULE).toString()));
            additionalProperties.put(CodegenConstants.IS_GO_SUBMODULE, isGoSubmodule);
        }

        if (additionalProperties.containsKey(STRUCT_PREFIX)) {
            setStructPrefix(Boolean.parseBoolean(additionalProperties.get(STRUCT_PREFIX).toString()));
            additionalProperties.put(STRUCT_PREFIX, structPrefix);
        }

        if (additionalProperties.containsKey(GENERATE_INTERFACES)) {
            setGenerateInterfaces(Boolean.parseBoolean(additionalProperties.get(GENERATE_INTERFACES).toString()));
            additionalProperties.put(GENERATE_INTERFACES, generateInterfaces);
        }

        if (additionalProperties.containsKey(USE_DEFAULT_VALUES_FOR_REQUIRED_VARS)) {
            setUseDefaultValuesForRequiredVars(Boolean.parseBoolean(additionalProperties.get(USE_DEFAULT_VALUES_FOR_REQUIRED_VARS).toString()));
            additionalProperties.put(USE_DEFAULT_VALUES_FOR_REQUIRED_VARS, useDefaultValuesForRequiredVars);
        }

        if (additionalProperties.containsKey(USE_HTTP_HEADER_SET)) {
            setUseHttpHeaderSet(Boolean.parseBoolean(additionalProperties.get(USE_HTTP_HEADER_SET).toString()));
            additionalProperties.put(USE_HTTP_HEADER_SET, useHttpHeaderSet);
        }

        // Generate the 'signing.py' module, but only if the 'HTTP signature' security scheme is specified in the OAS.
        Map<String, SecurityScheme> securitySchemeMap = openAPI != null ?
                (openAPI.getComponents() != null ? openAPI.getComponents().getSecuritySchemes() : null) : null;
        List<CodegenSecurity> authMethods = fromSecurity(securitySchemeMap);
        if (ProcessUtils.hasHttpSignatureMethods(authMethods)) {
            supportingFiles.add(new SupportingFile("signing.mustache", "", "signing.go"));
        }

        if (additionalProperties.containsKey("goImportAlias")) {
            setGoImportAlias(additionalProperties.get("goImportAlias").toString());
        } else {
            additionalProperties.put("goImportAlias", goImportAlias);
        }

        if (additionalProperties.containsKey(CodegenConstants.USE_ONEOF_DISCRIMINATOR_LOOKUP)) {
            setUseOneOfDiscriminatorLookup(convertPropertyToBooleanAndWriteBack(CodegenConstants.USE_ONEOF_DISCRIMINATOR_LOOKUP));
        } else {
            additionalProperties.put(CodegenConstants.USE_ONEOF_DISCRIMINATOR_LOOKUP, getUseOneOfDiscriminatorLookup());
        }

        if (additionalProperties.containsKey(CodegenConstants.DISALLOW_ADDITIONAL_PROPERTIES_IF_NOT_PRESENT)) {
            this.setDisallowAdditionalPropertiesIfNotPresent(Boolean.parseBoolean(additionalProperties
                    .get(CodegenConstants.DISALLOW_ADDITIONAL_PROPERTIES_IF_NOT_PRESENT).toString()));
        }

        if (additionalProperties.containsKey(MODEL_FILE_FOLDER)) {
            modelFileFolder = additionalProperties.get(MODEL_FILE_FOLDER).toString();
        }

        if (additionalProperties.containsKey(WITH_GO_MOD)) {
            setWithGoMod(Boolean.parseBoolean(additionalProperties.get(WITH_GO_MOD).toString()));
            additionalProperties.put(WITH_GO_MOD, withGoMod);
        } else {
            additionalProperties.put(WITH_GO_MOD, true);
        }

        if (additionalProperties.containsKey(CodegenConstants.GENERATE_MARSHAL_JSON)) {
            setGenerateMarshalJSON(Boolean.parseBoolean(additionalProperties.get(CodegenConstants.GENERATE_MARSHAL_JSON).toString()));
        }

        if (additionalProperties.containsKey(CodegenConstants.GENERATE_UNMARSHAL_JSON)) {
            setGenerateUnmarshalJSON(Boolean.parseBoolean(additionalProperties.get(CodegenConstants.GENERATE_UNMARSHAL_JSON).toString()));
        }


        additionalProperties.put("lambda.uniqueLines", new UniqueLambda("\n", false));

        // add lambda for mustache templates to handle oneOf/anyOf naming
        // e.g. []string => ArrayOfString
        additionalProperties.put("lambda.type-to-name", (Mustache.Lambda) (fragment, writer) -> writer.write(typeToName(fragment.execute())));

        supportingFiles.add(new SupportingFile("openapi.mustache", "api", "openapi.yaml"));
        supportingFiles.add(new SupportingFile("README.mustache", "", "README.md"));
        supportingFiles.add(new SupportingFile("git_push.sh.mustache", "", "git_push.sh"));
        supportingFiles.add(new SupportingFile("gitignore.mustache", "", ".gitignore"));
        supportingFiles.add(new SupportingFile("configuration.mustache", "", "configuration.go"));
        supportingFiles.add(new SupportingFile("client.mustache", "", "client.go"));
        supportingFiles.add(new SupportingFile("response.mustache", "", "response.go"));
        if ((boolean) additionalProperties.get(WITH_GO_MOD)) {
            supportingFiles.add(new SupportingFile("go.mod.mustache", "", "go.mod"));
            supportingFiles.add(new SupportingFile("go.sum.mustache", "", "go.sum"));
        }
        supportingFiles.add(new SupportingFile(".travis.yml", "", ".travis.yml"));
        supportingFiles.add(new SupportingFile("utils.mustache", "", "utils.go"));

        prepareResponseHeaders();
    }

    public boolean getUseOneOfDiscriminatorLookup() {
        return this.useOneOfDiscriminatorLookup;
    }

    public void setIsGoSubmodule(boolean isGoSubmodule) {
        this.isGoSubmodule = isGoSubmodule;
    }

    /**
     * Location to write api files.  You can use the apiPackage() as defined when the class is
     * instantiated
     */
    @Override
    public String apiFileFolder() {
        return outputFolder + File.separator;
    }

    /**
     * Location of created model files (it can be overridden using --additional-properties in openapi-generator-cli
     */
    @Override
    public String modelFileFolder() {
        String modelFileFolderPath = outputFolder + File.separator;

        if (modelFileFolder != null) {
            modelFileFolderPath = modelFileFolderPath + modelFileFolder + File.separator;
        }
        return modelFileFolderPath.replace("/", File.separator);
    }

    @Override
    public String apiTestFileFolder() {
        return outputFolder + File.separator + "test" + File.separator;
    }

    @Override
    public String apiDocFileFolder() {
        return (outputFolder + "/" + apiDocPath).replace('/', File.separatorChar);
    }

    @Override
    public String modelDocFileFolder() {
        return (outputFolder + "/" + modelDocPath).replace('/', File.separatorChar);
    }

    @Override
    public String toModelDocFilename(String name) {
        return toModelName(name);
    }

    @Override
    public String toModelName(String name) {
        if (schemaKeyToModelNameCache.containsKey(name)) {
            return schemaKeyToModelNameCache.get(name);
        }

        // underscoring would also lowercase the whole name, thus losing acronyms which are in capitals
        String camelizedName = camelize(toModel(name, false));
        schemaKeyToModelNameCache.put(name, camelizedName);
        return camelizedName;
    }

    @Override
    public String escapeReservedWord(String name) {
        if (this.reservedWordsMappings().containsKey(name)) {
            return this.reservedWordsMappings().get(name);
        }
        return name + '_';
    }

    @Override
    public String toEnumDefaultValue(String value, String datatype) {
        String prefix = "";
        if (enumClassPrefix) {
            prefix = datatype.toUpperCase(Locale.ROOT) + "_";
        }
        return prefix + value;
    }

    @Override
    public void updateCodegenPropertyEnum(CodegenProperty var) {
        // make sure the inline enums have plain defaults (e.g. string, int, float)
        String enumDefault = null;
        if (var.isEnum && var.defaultValue != null) {
            enumDefault = var.defaultValue;
        }
        super.updateCodegenPropertyEnum(var);
        if (var.isEnum && enumDefault != null) {
            var.defaultValue = enumDefault;
        }
    }


    /**
     * Determines if at least one of the allOf pieces of a schema are of type string
     *
     * @param schema
     * @return
     */
    private boolean isAllOfStringSchema(Schema schema) {
        if (schema.getAllOf() != null) {
            Iterator<Schema> it = schema.getAllOf().iterator();
            while (it.hasNext()) {
                Schema childSchema = ModelUtils.getReferencedSchema(this.openAPI, it.next());
                if (ModelUtils.isStringSchema(childSchema)) {
                    return true;
                }
            }
        }
        return false;
    }

    @Override
    public String toDefaultValue(Schema p) {
        p = ModelUtils.getReferencedSchema(this.openAPI, p);
        if (ModelUtils.isStringSchema(p) || isAllOfStringSchema(p)) {
            Object defaultObj = p.getDefault();
            if (defaultObj != null) {
                return "\"" + escapeText(String.valueOf(defaultObj)) + "\"";
            }
            return null;
        }

        if (ModelUtils.isArraySchema(p)) {
            StringJoiner joinedDefaultValues = new StringJoiner(", ");
            Object defaultValues = p.getDefault();
            if (defaultValues instanceof ArrayNode) {
                for (var value : (ArrayNode) defaultValues) {
                    if (value.isNull()) {
                        joinedDefaultValues.add("nil");
                    } else if (value.isTextual()) {
                        joinedDefaultValues.add("\"" + escapeText(value.asText()) + "\"");
                    } else {
                        joinedDefaultValues.add(value.toString());
                    }
                }
                return "{" + joinedDefaultValues + "}";
            } else if (defaultValues instanceof List<?>) {
                for (var value : (List<?>) defaultValues) {
                    if (value == null) {
                        joinedDefaultValues.add("nil");
                    } else if (value instanceof String) {
                        joinedDefaultValues.add("\"" + escapeText((String) value) + "\"");
                    } else {
                        joinedDefaultValues.add(value.toString());
                    }
                }
                return "{" + joinedDefaultValues + "}";
            }
            return null;
        }

        return super.toDefaultValue(p);
    }

    @Override
    public CodegenProperty fromProperty(String name, Schema p, boolean required) {
        CodegenProperty prop = super.fromProperty(name, p, required);
        String cc = camelize(prop.name, LOWERCASE_FIRST_LETTER);
        if (isReservedWord(cc)) {
            cc = escapeReservedWord(cc); // e.g. byte => byte_
        }
        prop.nameInCamelCase = cc;
        return prop;
    }

    @Override
    public ModelsMap postProcessModels(ModelsMap objs) {
        // The superclass determines the list of required golang imports. The actual list of imports
        // depends on which types are used, some of which are changed in the code below (but then preserved
        // and used through x-go-base-type in templates). So super.postProcessModels
        // must be invoked at the beginning of this method.
        objs = super.postProcessModels(objs);

        List<Map<String, String>> imports = objs.getImports();

        for (ModelMap m : objs.getModels()) {
            CodegenModel model = m.getModel();
            if (model.isEnum) {
                prefixEnumUnknownDefaultCase(model);
                continue;
            }

            for (CodegenProperty param : Iterables.concat(model.vars, model.allVars, model.requiredVars, model.optionalVars)) {
                param.vendorExtensions.put("x-go-base-type", param.dataType);
                if (!param.isNullable || param.isContainer || param.isFreeFormObject
                        || (param.isAnyType && !param.isModel)) {
                    continue;
                }
                if (param.isDateTime) {
                    // Note this could have been done by adding the following line in processOpts(),
                    // however, we only want to represent the DateTime object as NullableTime if
                    // it's marked as nullable in the spec.
                    //    typeMapping.put("DateTime", "NullableTime");
                    param.dataType = "NullableTime";
                } else {
                    param.dataType = "Nullable" + Character.toUpperCase(param.dataType.charAt(0))
                            + param.dataType.substring(1);
                }
            }

            // additional import for different cases
            boolean addedFmtImport = false;

            // oneOf
            if (hasOneOf(model)) {
                imports.add(createMapping("import", "fmt"));
                addedFmtImport = true;

                if (generateUnmarshalJSON && (!useOneOfDiscriminatorLookup
                        || (model.discriminator != null && !model.discriminator.getMappedModels().isEmpty()))) {
                    imports.add(createMapping("import", "gopkg.in/validator.v2"));
                    additionalProperties.put(IMPORT_VALIDATOR, true);
                }
            }

            // anyOf
            if (hasAnyOf(model)) {
                imports.add(createMapping("import", "fmt"));
                addedFmtImport = true;
            }

            if (generateUnmarshalJSON && model.hasRequired) {
                if (!model.isAdditionalPropertiesTrue &&
                        (model.oneOf == null || model.oneOf.isEmpty()) &&
                        (model.anyOf == null || model.anyOf.isEmpty())) {
                    imports.add(createMapping("import", "bytes"));
                }

                if (!addedFmtImport) {
                    imports.add(createMapping("import", "fmt"));
                }
            }

            // additionalProperties: true and parent
            if (model.isAdditionalPropertiesTrue && model.parent != null && Boolean.FALSE.equals(model.isMap)) {
                imports.add(createMapping("import", "reflect"));
                imports.add(createMapping("import", "strings"));
            }
        }
        return objs;
    }

    @Override
    public Map<String, ModelsMap> postProcessAllModels(Map<String, ModelsMap> objs) {
        objs = super.postProcessAllModels(objs);
        if (!generateUnmarshalJSON) {
            return objs;
        }

        // Validator traverses nested models and collections, so include transitive patterns.
        for (ModelsMap models : objs.values()) {
            for (ModelMap modelMap : models.getModels()) {
                CodegenModel union = modelMap.getModel();
                if (!hasOneOf(union) || (useOneOfDiscriminatorLookup
                        && (union.discriminator == null || union.discriminator.getMappedModels().isEmpty()))) {
                    continue;
                }
                Set<CodegenModel> visited = Collections.newSetFromMap(new IdentityHashMap<>());
                Set<String> variants = new LinkedHashSet<>(union.oneOf);
                if (useOneOfDiscriminatorLookup && union.discriminator != null) {
                    for (CodegenDiscriminator.MappedModel mapped : union.discriminator.getMappedModels()) {
                        variants.add(mapped.getSchemaName());
                    }
                }
                for (String name : variants) {
                    if (hasNullablePattern(ModelUtils.getModelByName(name, objs), objs, visited)) {
                        union.vendorExtensions.put("x-go-has-nullable-pattern", true);
                        if (union.discriminator != null) {
                            union.discriminator.getVendorExtensions().put("x-go-has-nullable-pattern", true);
                        }
                        models.getImports().add(createMapping("import", "regexp"));
                        models.getImports().sort(Comparator.comparing(i -> i.get("import")));
                        break;
                    }
                }
            }
        }

        // Enforce string enums on oneOf variants to distinguish their accepted values.
        Map<CodegenModel, Set<String>> allowedOneOfProperties = new IdentityHashMap<>();
        for (ModelsMap models : objs.values()) {
            for (ModelMap modelMap : models.getModels()) {
                CodegenModel union = modelMap.getModel();
                for (String excludedMemberName : union.oneOf) {
                    CodegenModel excludedMember = ModelUtils.getModelByName(excludedMemberName, objs);
                    if (excludedMember == null) {
                        continue;
                    }
                    for (CodegenProperty excludedProperty : effectiveVars(excludedMember).values()) {
                        if (stringEnumComparison(excludedProperty, false) != null) {
                            allowedOneOfProperties.computeIfAbsent(excludedMember, ignored -> new HashSet<>())
                                    .add(excludedProperty.baseName);
                        }
                        CodegenProperty not = excludedProperty.getComposedSchemas() == null
                                ? null : excludedProperty.getComposedSchemas().getNot();
                        if (stringEnumComparison(not, true) == null) {
                            continue;
                        }
                        for (String allowedMemberName : union.oneOf) {
                            if (allowedMemberName.equals(excludedMemberName)) {
                                continue;
                            }
                            CodegenModel allowedMember = ModelUtils.getModelByName(allowedMemberName, objs);
                            if (allowedMember == null) {
                                continue;
                            }
                            CodegenProperty allowedProperty = effectiveVars(allowedMember).get(excludedProperty.baseName);
                            if (stringEnumComparison(allowedProperty, false) != null) {
                                allowedOneOfProperties.computeIfAbsent(allowedMember, ignored -> new HashSet<>())
                                        .add(excludedProperty.baseName);
                            }
                        }
                    }
                }
            }
        }

        for (ModelsMap models : objs.values()) {
            for (ModelMap modelMap : models.getModels()) {
                CodegenModel model = modelMap.getModel();
                if (model.isEnum || hasOneOf(model) || hasAnyOf(model)) {
                    continue;
                }
                // allOf children may need to validate properties inherited from their parent.
                Map<String, CodegenProperty> effectiveVars = effectiveVars(model);
                Map<String, CodegenProperty> ownVars = new HashMap<>();
                for (CodegenProperty param : model.vars) {
                    ownVars.put(param.baseName, param);
                }
                List<CodegenProperty> validationVars = new ArrayList<>();
                boolean hasInheritedStringEnumValidation = false;
                for (CodegenProperty param : effectiveVars.values()) {
                    String allowed = allowedOneOfProperties.getOrDefault(model, Collections.emptySet()).contains(param.baseName)
                            ? stringEnumComparison(param, false) : null;
                    CodegenProperty not = param.getComposedSchemas() == null ? null : param.getComposedSchemas().getNot();
                    String excluded = stringEnumComparison(not, true);
                    if (allowed != null || excluded != null) {
                        hasInheritedStringEnumValidation |= !ownVars.containsKey(param.baseName);
                        if (ownVars.containsKey(param.baseName) && ownVars.get(param.baseName).vendorExtensions.containsKey("x-go-datatag")
                                && !param.vendorExtensions.containsKey("x-go-datatag")) {
                            param.vendorExtensions.put("x-go-datatag", ownVars.get(param.baseName).vendorExtensions.get("x-go-datatag"));
                        }
                        validationVars.add(param);
                        param.vendorExtensions.put("x-go-enum-property-name", TextNode.valueOf(param.baseName).toString());
                        if (allowed != null) {
                            param.vendorExtensions.put("x-go-allowed-string-enum-comparison", allowed);
                            if (param.isNullable && (param.isEnumRef || ((List<?>) param.allowableValues.get("values")).contains(null))) {
                                param.vendorExtensions.put("x-go-allowed-string-enum-null", true);
                            }
                        }
                        if (excluded != null) {
                            param.vendorExtensions.put("x-go-excluded-string-enum-comparison", excluded);
                        }
                    }
                }
                if (!validationVars.isEmpty()) {
                    model.vendorExtensions.put("x-go-has-string-enum-validation", true);
                    model.vendorExtensions.put("x-go-string-enum-validation-vars", validationVars);
                    List<Map<String, String>> imports = models.getImports();
                    if (imports.stream().noneMatch(i -> "fmt".equals(i.get("import")))) {
                        imports.add(createMapping("import", "fmt"));
                    }
                    if (model.hasRequired && validationVars.stream().anyMatch(param -> param.required)) {
                        // Required-key checks must match the case-insensitive field names accepted by encoding/json.
                        model.vendorExtensions.put("x-go-enum-required-case-fold", true);
                        if (imports.stream().noneMatch(i -> "strings".equals(i.get("import")))) {
                            imports.add(createMapping("import", "strings"));
                        }
                    }
                    imports.sort(Comparator.comparing(i -> i.get("import")));
                }
                if (hasInheritedStringEnumValidation && !model.isAdditionalPropertiesTrue) {
                    for (CodegenProperty param : effectiveVars.values()) {
                        param.vendorExtensions.put("x-go-flattened-json-name", TextNode.valueOf(param.baseName + (param.required ? "" : ",omitempty")).toString());
                    }
                    model.vendorExtensions.put("x-go-inherited-string-enum-validation", true);
                    model.vendorExtensions.put("x-go-flattened-vars", new ArrayList<>(effectiveVars.values()));
                }
            }
        }
        return objs;
    }

    private static boolean hasNullablePattern(CodegenModel model, Map<String, ModelsMap> models,
                                              Set<CodegenModel> visited) {
        if (model == null || !visited.add(model)) {
            return false;
        }
        for (CodegenProperty property : effectiveVars(model).values()) {
            if (hasNullablePattern(property, models, visited)) {
                return true;
            }
        }
        for (String name : Iterables.concat(model.oneOf, model.anyOf)) {
            if (hasNullablePattern(ModelUtils.getModelByName(name, models), models, visited)) {
                return true;
            }
        }
        return false;
    }

    private static boolean hasNullablePattern(CodegenProperty property, Map<String, ModelsMap> models,
                                              Set<CodegenModel> visited) {
        if (property == null) {
            return false;
        }
        if (property.pattern != null && property.isNullable && property.isString) {
            return true;
        }
        return hasNullablePattern(property.items, models, visited)
                || hasNullablePattern(property.additionalProperties, models, visited)
                || (property.complexType != null
                    && hasNullablePattern(ModelUtils.getModelByName(property.complexType, models), models, visited));
    }

    /** Returns properties used for validation, including inherited allOf properties when present. */
    private static Map<String, CodegenProperty> effectiveVars(CodegenModel model) {
        Map<String, CodegenProperty> vars = new LinkedHashMap<>();
        for (CodegenProperty param : model.parent == null ? model.vars : model.allVars) {
            vars.put(param.baseName, param);
        }
        return vars;
    }

    /** Builds a Go comparison for supported string/null enum values, using equality in exclusion mode. */
    private static String stringEnumComparison(CodegenProperty property, boolean excluded) {
        if (property == null || !(property.isString && property.isEnum || property.isEnumRef)
                || property.allowableValues == null
                || !(property.allowableValues.get("values") instanceof List)) {
            return null;
        }
        StringJoiner comparisons = new StringJoiner(excluded ? " || " : " && ");
        for (Object value : (List<?>) property.allowableValues.get("values")) {
            if (value == null && excluded) {
                comparisons.add("value == nil");
                continue;
            }
            if (value == null && property.isNullable) {
                continue;
            }
            if (!(value instanceof String)) {
                return null;
            }
            comparisons.add("value " + (excluded ? "==" : "!=") + " " + TextNode.valueOf((String) value));
        }
        return comparisons.length() == 0 ? (property.isNullable && !excluded ? "true" : null) : comparisons.toString();
    }

    /**
     * Prefixes the generated {@code unknown_default_open_api} enum case with the model name when enum class prefixing
     * is disabled.
     * <p>
     * Go enum constants are emitted at package scope, so multiple models otherwise generate duplicate
     * {@code UNKNOWN_DEFAULT_OPEN_API} constants.
     */
    @SuppressWarnings("unchecked")
    private void prefixEnumUnknownDefaultCase(CodegenModel model) {
        // Only the synthetic unknown-default fallback needs a model-specific prefix. Regular enum class prefixing
        // already prefixes every enum case, and models without allowable values do not need any post-processing.
        if (!enumUnknownDefaultCase || enumClassPrefix || model.allowableValues == null) {
            return;
        }

        // The enum variables are stored by the shared enum post-processing as allowableValues["enumVars"].
        Object enumVarsObject = model.allowableValues.get(ENUM_VARS);
        if (!(enumVarsObject instanceof List)) {
            return;
        }

        // The unknown-default fallback is appended as the last enum variable. If that shape changes, skip safely.
        List<?> enumVars = (List<?>) enumVarsObject;
        if (enumVars.isEmpty() || !(enumVars.get(enumVars.size() - 1) instanceof Map)) {
            return;
        }

        // Prefix only the fallback name so user-defined enum values keep their existing generated names.
        EnumVarMap fallbackEnumVar = (EnumVarMap) enumVars.get(enumVars.size() - 1);
        Object fallbackName = fallbackEnumVar.getEnumName();
        if (fallbackName instanceof String) {
            fallbackEnumVar.setEnumName(model.classname.toUpperCase(Locale.ROOT) + "_" + fallbackName);
        }
    }

    // Both the normalizer and the inline resolver visit Header.schema, but skip Header.content.
    // Let them handle JSON unions before models are generated, retaining the original media type.
    private void prepareResponseHeaders() {
        if (openAPI == null || openAPI.getPaths() == null) {
            return;
        }
        for (var path : openAPI.getPaths().values()) {
            for (Operation operation : path.readOperations()) {
                if (operation.getResponses() == null) {
                    continue;
                }
                for (ApiResponse response : operation.getResponses().values()) {
                    ApiResponse resolved = ModelUtils.getReferencedApiResponse(openAPI, response);
                    if (resolved.getHeaders() != null) {
                        resolved.getHeaders().forEach((name, header) ->
                                prepareResponseHeader(name, ModelUtils.getReferencedHeader(openAPI, header)));
                    }
                }
            }
        }
    }

    private void prepareResponseHeader(String name, Header header) {
        Schema<?> schema = jsonResponseHeaderSchema(name, header);
        if (schema == null || schema.get$ref() != null || header.getSchema() != null) {
            return;
        }
        if (!hasOneOf(schema) && !hasAnyOf(schema) && ModelUtils.getTypes(schema).size() < 2) {
            return;
        }
        // The parser can share a schema with a non-nullable header.
        Schema<?> copy = ModelUtils.cloneSchema(schema, openAPI.getSpecVersion() == SpecVersion.V31);
        if (hasOneOf(copy) || hasAnyOf(copy)) {
            List<Schema> choices = hasOneOf(copy) ? copy.getOneOf() : copy.getAnyOf();
            copy = ModelUtils.simplifyOneOfAnyOfWithOnlyOneNonNullSubSchema(openAPI, copy, choices);
            if (choices.isEmpty()) {
                ModelUtils.setType(copy, "null");
            }
        } else if (ModelUtils.isNullType(copy) && copy.getTypes().size() == 2) {
            copy.getTypes().remove("null");
            copy.setNullable(true);
        }
        responseHeaderContents.put(header, header.getContent());
        header.setSchema(copy);
        header.setContent(null);
    }

    @Override
    public void preprocessOpenAPI(OpenAPI openAPI) {
        responseHeaderContents.forEach((header, content) -> {
            content.values().iterator().next().setSchema(header.getSchema());
            header.setSchema(null);
            header.setContent(content);
        });
        responseHeaderContents.clear();
        super.preprocessOpenAPI(openAPI);
    }

    private Schema<?> jsonResponseHeaderSchema(String name, Header header) {
        if ("Content-Type".equalsIgnoreCase(name) || header.getContent() == null || header.getContent().size() != 1) {
            return null;
        }
        var entry = header.getContent().entrySet().iterator().next();
        String mediaType = StringUtils.substringBefore(entry.getKey(), ";").trim();
        return isJsonMimeType(mediaType) || StringUtils.endsWithIgnoreCase(mediaType, "+json")
                ? entry.getValue().getSchema() : null;
    }

    @Override
    public CodegenResponse fromResponse(String responseCode, ApiResponse response) {
        CodegenResponse result = super.fromResponse(responseCode, response);
        for (CodegenProperty property : result.headers) {
            Header header = ModelUtils.getReferencedHeader(openAPI, response.getHeaders().get(property.baseName));
            Schema<?> schema = jsonResponseHeaderSchema(property.baseName, header);
            if (schema != null) {
                Schema<?> resolved = ModelUtils.getReferencedSchemaChain(openAPI, schema);
                Set<String> types = ModelUtils.getTypes(resolved);
                boolean hasNull = types.remove("null");
                property.isNull = hasNull && types.isEmpty();
                if (hasNull && types.size() != 1) {
                    property.dataType = "interface{}";
                }
                property.vendorExtensions.put("x-go-json-response-header-nullable",
                        hasNull || ModelUtils.isNullable(schema) || ModelUtils.isNullable(resolved));
            }
        }
        return result;
    }

    @Override
    public void addOperationToGroup(String tag, String resourcePath, Operation operation, CodegenOperation op,
                                    Map<String, List<CodegenOperation>> operations) {
        // Use the mapped operation ID before the core generator adds order-dependent suffixes.
        String operationName = StringUtils.capitalize(op.operationId);
        super.addOperationToGroup(tag, resourcePath, operation, op, operations);
        if (generateInterfaces) {
            responseHeaderNames.add(toApiName(tag));
        }
        Map<String, List<ResponseHeaderParser>> byHeader = new HashMap<>();
        for (CodegenResponse response : op.responses) {
            for (CodegenProperty header : response.headers) {
                if (header.vendorExtensions.containsKey("x-go-json-response-header-nullable")) {
                    String status = response.isDefault ? "Default" : response.code;
                    byHeader.computeIfAbsent(header.nameInPascalCase, k -> new ArrayList<>())
                            .add(new ResponseHeaderParser(op, status, header));
                }
            }
        }
        // Qualify by status only when a normalized name occurs on different responses.
        byHeader.forEach((name, parsers) -> {
            boolean qualify = parsers.stream().map(p -> p.status).distinct().count() > 1;
            for (ResponseHeaderParser parser : parsers) {
                String stem = operationName + name + (qualify ? parser.status : "");
                responseHeaderParsers.computeIfAbsent(stem, k -> new ArrayList<>()).add(parser);
            }
        });
    }

    // All operations have been grouped when the first API is processed. Allocate the whole package
    // before rendering it, independently of the order of paths, tags, responses and wire names.
    private void allocateResponseHeaderNames(Collection<CodegenModel> models) {
        // Only declarations capable of matching Parse...Header[digits] compete with parsers.
        // API interfaces are reserved during grouping. New... constructors and ...Request/Service types cannot match.
        for (CodegenModel model : models) {
            responseHeaderNames.add(model.classname);
            model.oneOf.forEach(type -> responseHeaderNames.add(typeToName(type) + "As" + model.classname));
            if (!enumClassPrefix && model.isEnum && model.allowableValues != null && getEnumVars(model.allowableValues) != null) {
                getEnumVars(model.allowableValues).forEach(v -> responseHeaderNames.add((String) v.getEnumName()));
            }
        }

        Comparator<ResponseHeaderParser> order = Comparator
                .comparing((ResponseHeaderParser p) -> p.operation.baseName)
                .thenComparing(p -> p.operation.path)
                .thenComparing(p -> p.operation.httpMethod)
                .thenComparing(p -> p.status)
                .thenComparing(p -> p.header.baseName);
        responseHeaderParsers.forEach((stem, parsers) -> {
            parsers.sort(order);
            boolean qualify = parsers.stream().map(p -> p.operation.baseName).distinct().count() > 1;
            for (ResponseHeaderParser parser : parsers) {
                String group = qualify ? toApiName(parser.operation.baseName) : "";
                String base = "Parse" + group + stem + "Header";
                String name = base;
                int suffix = 2;
                while (!responseHeaderNames.add(name)) {
                    name = base + suffix++;
                }
                parser.header.vendorExtensions.put("x-go-header-parser", name);
            }
        });
        responseHeaderParsers.clear();
    }

    @Override
    public OperationsMap postProcessOperationsWithModels(OperationsMap objs, List<ModelMap> allModels) {
        objs = super.postProcessOperationsWithModels(objs, allModels);
        OperationMap operations = objs.getOperations();
        HashMap<String, CodegenModel> modelMaps = ModelMap.toCodegenModelMap(allModels);
        HashMap<String, ArrayList<Integer>> processedModelMaps = new HashMap<>();

        if (!responseHeaderParsers.isEmpty()) {
            allocateResponseHeaderNames(modelMaps.values());
        }
        List<CodegenOperation> operationList = operations.getOperation();
        List<Map<String, String>> imports = objs.getImports();
        for (CodegenOperation op : operationList) {
            List<Map<String, Object>> jsonHeaders = new ArrayList<>();
            for (CodegenResponse response : op.responses) {
                if (response.headers.isEmpty()) {
                    continue;
                }
                // Keep the order of declarations and documentation stable within each response.
                List<CodegenProperty> headers = new ArrayList<>(response.headers);
                headers.sort(Comparator.comparing(h -> h.baseName));
                for (CodegenProperty header : headers) {
                    if (!header.vendorExtensions.containsKey("x-go-json-response-header-nullable")) {
                        continue;
                    }
                    Map<String, Object> jsonHeader = new HashMap<>();
                    jsonHeader.put("functionName", header.vendorExtensions.get("x-go-header-parser"));
                    jsonHeader.put("status", response.isDefault ? "default" : response.code);
                    jsonHeader.put("headerName", escapeText(header.baseName));
                    jsonHeader.put("dataType", responseHeaderDataType(header, imports));
                    jsonHeader.put("required", header.required);
                    jsonHeader.put("nullOnly", header.isNull);
                    jsonHeader.put("nullable", header.vendorExtensions.get("x-go-json-response-header-nullable"));
                    jsonHeader.put("statusCondition", responseHeaderStatusCondition(response, op.responses));
                    jsonHeaders.add(jsonHeader);
                }
            }
            if (!jsonHeaders.isEmpty()) {
                additionalProperties.put("x-go-has-json-response-header", true);
                op.vendorExtensions.put("x-go-json-response-headers", jsonHeaders);
            }
            for (CodegenParameter p : op.allParams) {
                p.vendorExtensions.put("x-go-example", constructExampleCode(p, modelMaps, processedModelMaps));
            }
            processedModelMaps.clear();
        }

        for (CodegenOperation operation : operationList) {
            for (CodegenParameter cp : operation.allParams) {
                cp.vendorExtensions.put("x-go-example", constructExampleCode(cp, modelMaps, processedModelMaps));
            }
            if (processedModelMaps.containsKey("time.Time")) {
                operation.vendorExtensions.put("x-go-import", "    \"time\"");
            }
            processedModelMaps.clear();
        }

        return objs;
    }

    private String responseHeaderDataType(CodegenProperty header, List<Map<String, String>> imports) {
        CodegenProperty item = getMostInnerItems(header);
        String type = item.dataType;
        if (item.getRef() != null) {
            // DefaultGenerator skips models replaced by a schema mapping or a type with an import mapping.
            String ref = ModelUtils.getSimpleRef(item.getRef());
            String mapped = typeMapping.getOrDefault(ref, type);
            type = schemaMapping.getOrDefault(ref, importMapping.containsKey(mapped) ? mapped : type);
        }

        String pkg = importMapping.getOrDefault(type,
                "time.Time".equals(type) ? "time" : "*os.File".equals(type) ? "os" : null);
        if (pkg != null) {
            imports.add(createMapping("import", pkg));
        }
        // Keep the Go slice, map and pointer prefixes when replacing the element type.
        return type.equals(item.dataType) ? header.dataType : StringUtils.removeEnd(header.dataType, item.dataType) + type;
    }

    // Exact statuses take precedence over ranges, and default applies only to otherwise undeclared statuses.
    private String responseHeaderStatusCondition(CodegenResponse response, List<CodegenResponse> responses) {
        String condition = response.isDefault ? "true" : response.isRange()
                ? "response.StatusCode / 100 == " + response.code.charAt(0)
                : "response.StatusCode == " + response.code;
        if (response.isDefault || response.isRange()) {
            for (CodegenResponse other : responses) {
                if (!other.isDefault && !other.isRange()) {
                    condition += " && response.StatusCode != " + other.code;
                } else if (response.isDefault && other.isRange()) {
                    condition += " && response.StatusCode / 100 != " + other.code.charAt(0);
                }
            }
        }
        return condition;
    }

    private String constructExampleCode(CodegenParameter codegenParameter, HashMap<String, CodegenModel> modelMaps, HashMap<String, ArrayList<Integer>> processedModelMap) {
        if (codegenParameter.isArray) { // array
            String prefix = codegenParameter.dataType;
            String dataType = StringUtils.removeStart(codegenParameter.dataType, "[]");
            if (modelMaps.containsKey(dataType)) {
                prefix = "[]" + goImportAlias + "." + dataType;
            }
            return prefix + "{" + constructExampleCode(codegenParameter.items, modelMaps, processedModelMap, 0) + "}";
        } else if (codegenParameter.isMap) {
            String prefix = codegenParameter.dataType;
            String dataType = StringUtils.removeStart(codegenParameter.dataType, "map[string][]");
            if (modelMaps.containsKey(dataType)) {
                prefix = "map[string][]" + goImportAlias + "." + dataType;
            }
            if (codegenParameter.items == null) {
                return prefix + "{ ... }";
            }
            return prefix + "{\"key\": " + constructExampleCode(codegenParameter.items, modelMaps, processedModelMap, 0) + "}";
        } else if (codegenParameter.isPrimitiveType) { // primitive type
            if (codegenParameter.isString) {
                if (!StringUtils.isEmpty(codegenParameter.example) && !"null".equals(codegenParameter.example)) {
                    return "\"" + escapeText(codegenParameter.example) + "\"";
                } else {
                    return "\"" + codegenParameter.paramName + "_example\"";
                }
            } else if (codegenParameter.isBoolean) { // boolean
                if (Boolean.parseBoolean(codegenParameter.example)) {
                    return "true";
                } else {
                    return "false";
                }
            } else if (codegenParameter.isUri) { // URL
                return "\"https://example.com\"";
            } else if (codegenParameter.isDateTime || codegenParameter.isDate) { // datetime or date
                ArrayList<Integer> v = new ArrayList<>();
                v.add(1);
                processedModelMap.put("time.Time", v);
                return "time.Now()";
            } else if (codegenParameter.isFile) {
                return "os.NewFile(1234, \"some_file\")";
            } else { // numeric
                if (!StringUtils.isEmpty(codegenParameter.example) && !"null".equals(codegenParameter.example)) {
                    return codegenParameter.dataType + "(" + codegenParameter.example + ")";
                } else {
                    return codegenParameter.dataType + "(987)";
                }
            }
        } else { // model
            // look up the model
            if (modelMaps.containsKey(codegenParameter.dataType)) {
                return constructExampleCode(modelMaps.get(codegenParameter.dataType), modelMaps, processedModelMap, 0);
            } else if (codegenParameter.isEmail) { // email
                if (!StringUtils.isEmpty(codegenParameter.example) && !"null".equals(codegenParameter.example)) {
                    return "\"" + escapeText(codegenParameter.example) + "\"";
                } else {
                    return "\"" + codegenParameter.paramName + "@example.com\"";
                }
            } else if (codegenParameter.isDateTime || codegenParameter.isDate) { // datetime or date
                ArrayList<Integer> v = new ArrayList<>();
                v.add(1);
                processedModelMap.put("time.Time", v);
                return "time.Now()";
            } else {
                //LOGGER.error("Error in constructing examples. Failed to look up the model " + codegenParameter.dataType);
                return "TODO";
            }
        }
    }

    private String constructExampleCode(CodegenProperty codegenProperty, HashMap<String, CodegenModel> modelMaps, HashMap<String, ArrayList<Integer>> processedModelMap, int depth) {
        if (codegenProperty.isArray) { // array
            String prefix = codegenProperty.dataType;
            String dataType = StringUtils.removeStart(codegenProperty.dataType, "[]");
            if (modelMaps.containsKey(dataType)) {
                prefix = "[]" + goImportAlias + "." + dataType;
            }
            if (codegenProperty.items.isNullable) {
                // We can't easily generate a pointer inline, so just use nil in that case
                return prefix + "{nil}";
            }
            return prefix + "{" + constructExampleCode(codegenProperty.items, modelMaps, processedModelMap, depth + 1) + "}";
        } else if (codegenProperty.isMap) { // map
            String prefix = codegenProperty.dataType;
            String dataType = StringUtils.removeStart(codegenProperty.dataType, "map[string][]");
            if (modelMaps.containsKey(dataType)) {
                prefix = "map[string][]" + goImportAlias + "." + dataType;
            }
            if (codegenProperty.items == null) {
                return prefix + "{ ... }";
            }
            return prefix + "{\"key\": " + constructExampleCode(codegenProperty.items, modelMaps, processedModelMap, depth + 1) + "}";
        } else if (codegenProperty.isPrimitiveType) { // primitive type
            if (codegenProperty.isString) {
                if (!StringUtils.isEmpty(codegenProperty.example) && !"null".equals(codegenProperty.example)) {
                    return "\"" + escapeText(codegenProperty.example) + "\"";
                } else {
                    return "\"" + codegenProperty.name + "_example\"";
                }
            } else if (codegenProperty.isBoolean) { // boolean
                if (Boolean.parseBoolean(codegenProperty.example)) {
                    return "true";
                } else {
                    return "false";
                }
            } else if (codegenProperty.isUri) { // URL
                return "\"https://example.com\"";
            } else if (codegenProperty.isDateTime || codegenProperty.isDate) { // datetime or date
                ArrayList<Integer> v = new ArrayList<>();
                v.add(1);
                processedModelMap.put("time.Time", v);
                return "time.Now()";
            } else { // numeric
                String example;
                if (!StringUtils.isEmpty(codegenProperty.example) && !"null".equals(codegenProperty.example)) {
                    example = codegenProperty.example;
                } else {
                    example = "123";
                }

                return codegenProperty.dataType + "(" + example + ")";
            }
        } else {
            // look up the model
            if (modelMaps.containsKey(codegenProperty.dataType)) {
                return constructExampleCode(modelMaps.get(codegenProperty.dataType), modelMaps, processedModelMap, depth + 1);
            } else if (codegenProperty.isEmail) { // email
                if (!StringUtils.isEmpty(codegenProperty.example) && !"null".equals(codegenProperty.example)) {
                    return "\"" + escapeText(codegenProperty.example) + "\"";
                } else {
                    return "\"" + codegenProperty.name + "@example.com\"";
                }
            } else if (codegenProperty.isDateTime || codegenProperty.isDate) { // datetime or date
                ArrayList<Integer> v = new ArrayList<>();
                v.add(1);
                processedModelMap.put("time.Time", v);
                return "time.Now()";
            } else {
                //LOGGER.error("Error in constructing examples. Failed to look up the model " + codegenProperty.dataType);
                return "\"TODO\"";
            }
        }
    }

    private String constructExampleCode(CodegenModel codegenModel, HashMap<String, CodegenModel> modelMaps, HashMap<String, ArrayList<Integer>> processedModelMap, int depth) {
        // break infinite recursion. Return, in case a model is already processed in the current context.
        String model = codegenModel.name;
        if (processedModelMap.containsKey(model)) {
            ArrayList<Integer> depthList = processedModelMap.get(model);
            if (depthList.size() == 1) {
                if (depthList.get(0) != depth) {
                    depthList.add(depth);
                    processedModelMap.put(model, depthList);
                }
            } else if (depthList.size() == 2) {
                return "";
            } else {
                throw new RuntimeException("Invalid count when constructing example: " + depthList.size());
            }
        } else if (codegenModel.isEnum) {
            List<Object> values = getEnumValues(codegenModel.allowableValues);
            String example = String.valueOf(values.get(0));
            if (codegenModel.isString) {
                example = "\"" + example + "\"";
            }
            return goImportAlias + "." + model + "(" + example + ")";
        } else if (codegenModel.oneOf != null && !codegenModel.oneOf.isEmpty()) {
            String subModel = (String) codegenModel.oneOf.toArray()[0];
            String oneOf;
            if (modelMaps.get(subModel) == null) {
                oneOf = "new(" + subModel + ")";// a primitive type
            } else {
                oneOf = StringUtils.removeStart(constructExampleCode(modelMaps.get(subModel), modelMaps, processedModelMap, depth + 1), "*");
            }
            return goImportAlias + "." + model + "{" + typeToName(subModel) + ": " + oneOf + "}";
        } else {
            ArrayList<Integer> v = new ArrayList<>();
            v.add(depth);
            processedModelMap.put(model, v);
        }

        List<String> propertyExamples = new ArrayList<>();
        for (CodegenProperty codegenProperty : codegenModel.requiredVars) {
            propertyExamples.add(constructExampleCode(codegenProperty, modelMaps, processedModelMap, depth + 1));
        }
        return "*" + goImportAlias + ".New" + toModelName(model) + "(" + StringUtils.join(propertyExamples, ", ") + ")";
    }

    private String typeToName(String content) {
        content = content.trim().replace("[]", "array_of_");
        content = content.trim().replace("[", "map_of_");
        content = content.trim().replace("]", "");
        content = content.trim().replace("interface{}", "Any");
        return camelize(content);
    }
}
