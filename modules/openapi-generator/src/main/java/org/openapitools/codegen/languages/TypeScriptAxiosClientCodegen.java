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

import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.parser.util.SchemaTypeUtil;
import lombok.Getter;
import lombok.Setter;
import org.apache.commons.lang3.StringUtils;
import org.openapitools.codegen.*;
import org.openapitools.codegen.meta.features.DocumentationFeature;
import org.openapitools.codegen.meta.features.SecurityFeature;
import org.openapitools.codegen.model.ModelMap;
import org.openapitools.codegen.model.ModelsMap;
import org.openapitools.codegen.model.OperationMap;
import org.openapitools.codegen.model.OperationsMap;
import org.openapitools.codegen.utils.ModelUtils;

import java.io.File;
import java.util.ArrayList;
import java.util.Collection;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;

/**
 * <p>Mustache templates are located in {@code src/main/resources/typescript-axios/}.
 */
public class TypeScriptAxiosClientCodegen extends AbstractTypeScriptClientCodegen {

    public static final String NPM_REPOSITORY = "npmRepository";
    public static final String WITH_INTERFACES = "withInterfaces";
    public static final String SEPARATE_MODELS_AND_API = "withSeparateModelsAndApi";
    public static final String WITHOUT_PREFIX_ENUMS = "withoutPrefixEnums";
    public static final String USE_SINGLE_REQUEST_PARAMETER = "useSingleRequestParameter";
    public static final String WITH_NODE_IMPORTS = "withNodeImports";
    public static final String STRING_ENUMS = "stringEnums";
    public static final String STRING_ENUMS_DESC = "Generate string enums instead of objects for enum values.";
    public static final String IMPORT_FILE_EXTENSION_SWITCH = "importFileExtension";
    public static final String IMPORT_FILE_EXTENSION_SWITCH_DESC = "File extension to use with relative imports. Set it to '.js' or '.mjs' when using [ESM](https://nodejs.org/api/esm.html).";
    public static final String USE_SQUARE_BRACKETS_IN_ARRAY_NAMES = "useSquareBracketsInArrayNames";
    public static final String AXIOS_VERSION = "axiosVersion";
    public static final String DEFAULT_AXIOS_VERSION = "^1.18.0";
    public static final String WITH_AWSV4_SIGNATURE = "withAWSV4Signature";
    public static final String GENERATE_ANY_OF_AS_UNION = "generateAnyOfAsUnion";
    public static final String GENERATE_ANY_OF_AS_UNION_DESC = "Generate anyOf schemas as TypeScript union types instead of one interface merging the properties of all members. An anyOf schema that also declares its own properties, required, or additionalProperties, or that is combined with allOf or oneOf, stays an interface.";
    // Marks the models that are rendered as a union of their anyOf members. It is set in fromModel, where the schema is still available.
    private static final String X_ANY_OF_AS_UNION = "x-typescript-axios-any-of-as-union";

    @Getter @Setter
    protected String npmRepository = null;
    protected Boolean stringEnums = false;
    protected String importFileExtension = "";

    @Getter @Setter
    protected String axiosVersion = DEFAULT_AXIOS_VERSION;
    protected boolean withAWSV4Signature = false;
    @Getter @Setter
    protected boolean generateAnyOfAsUnion = false;

    private String tsModelPackage = "";

    protected String apiDocPath = "docs/";
    protected String modelDocPath = "docs/";

    public TypeScriptAxiosClientCodegen() {
        super();

        modifyFeatureSet(features -> features
                .includeDocumentationFeatures(DocumentationFeature.Readme)
                .includeSecurityFeatures(SecurityFeature.BearerToken, SecurityFeature.AWSV4Signature));

        // clear import mapping (from default generator) as TS does not use it
        // at the moment
        importMapping.clear();

        reservedWords.add("options");

        outputFolder = "generated-code/typescript-axios";
        embeddedTemplateDir = templateDir = "typescript-axios";

        this.cliOptions.add(new CliOption(NPM_REPOSITORY, "Use this property to set an url of your private npmRepo in the package.json"));
        this.cliOptions.add(new CliOption(WITH_INTERFACES, "Setting this property to true will generate interfaces next to the default class implementations.", SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.FALSE.toString()));
        this.cliOptions.add(new CliOption(SEPARATE_MODELS_AND_API, "Put the model and api in separate folders and in separate classes. This requires in addition a value for 'apiPackage' and 'modelPackage'", SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.FALSE.toString()));
        this.cliOptions.add(new CliOption(CodegenConstants.MODEL_PACKAGE, CodegenConstants.MODEL_PACKAGE_DESC));
        this.cliOptions.add(new CliOption(CodegenConstants.API_PACKAGE, CodegenConstants.API_PACKAGE_DESC));
        this.cliOptions.add(new CliOption(WITHOUT_PREFIX_ENUMS, "Don't prefix enum names with class names", SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.FALSE.toString()));
        this.cliOptions.add(new CliOption(USE_SINGLE_REQUEST_PARAMETER, "Setting this property to true will generate functions with a single argument containing all API endpoint parameters instead of one argument per parameter.", SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.FALSE.toString()));
        this.cliOptions.add(new CliOption(WITH_NODE_IMPORTS, "Setting this property to true adds imports for NodeJS", SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.FALSE.toString()));
        this.cliOptions.add(new CliOption(STRING_ENUMS, STRING_ENUMS_DESC).defaultValue(String.valueOf(this.stringEnums)));
        this.cliOptions.add(new CliOption(IMPORT_FILE_EXTENSION_SWITCH, IMPORT_FILE_EXTENSION_SWITCH_DESC, SchemaTypeUtil.STRING_TYPE).defaultValue(this.importFileExtension));
        this.cliOptions.add(new CliOption(USE_SQUARE_BRACKETS_IN_ARRAY_NAMES, "Setting this property to true will add brackets to array attribute names, e.g. my_values[].", SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.FALSE.toString()));
        this.cliOptions.add(new CliOption(AXIOS_VERSION, "Use this property to override the axios version in package.json").defaultValue(DEFAULT_AXIOS_VERSION));
        this.cliOptions.add(new CliOption(WITH_AWSV4_SIGNATURE, "whether to include AWS v4 signature support", SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.FALSE.toString()));
        this.cliOptions.add(new CliOption(GENERATE_ANY_OF_AS_UNION, GENERATE_ANY_OF_AS_UNION_DESC, SchemaTypeUtil.BOOLEAN_TYPE).defaultValue(Boolean.FALSE.toString()));
        // Templates have no mapping between formatted property names and original base names so use only "original" and remove this option
        removeOption(CodegenConstants.MODEL_PROPERTY_NAMING);
    }

    @Override
    public String getName() {
        return "typescript-axios";
    }

    @Override
    public String getHelp() {
        return "Generates a TypeScript client library using axios.";
    }

    private static String getRelativeToRoot(String path) {
        StringBuilder sb = new StringBuilder();
        int slashCount = path.split("/").length;
        if (slashCount == 0) {
            sb.append("./");
        } else {
            for (int i = 0; i < slashCount; ++i) {
                sb.append("../");
            }
        }
        return sb.toString();
    }

    @Override
    public void processOpts() {
        super.processOpts();
        tsModelPackage = modelPackage.replaceAll("\\.", "/");
        String tsApiPackage = apiPackage.replaceAll("\\.", "/");

        String modelRelativeToRoot = getRelativeToRoot(tsModelPackage);
        String apiRelativeToRoot = getRelativeToRoot(tsApiPackage);

        additionalProperties.put("tsModelPackage", tsModelPackage);
        additionalProperties.put("tsApiPackage", tsApiPackage);
        additionalProperties.put("apiRelativeToRoot", apiRelativeToRoot);
        additionalProperties.put("modelRelativeToRoot", modelRelativeToRoot);
        additionalProperties.put("apiDocPath", apiDocPath);
        additionalProperties.put("modelDocPath", modelDocPath);

        modelDocTemplateFiles.put("model_doc.mustache", ".md");
        apiDocTemplateFiles.put("api_doc.mustache", ".md");

        supportingFiles.add(new SupportingFile("index.mustache", "", "index.ts"));
        supportingFiles.add(new SupportingFile("baseApi.mustache", "", "base.ts"));
        supportingFiles.add(new SupportingFile("common.mustache", "", "common.ts"));
        supportingFiles.add(new SupportingFile("api.mustache", "", "api.ts"));
        supportingFiles.add(new SupportingFile("configuration.mustache", "", "configuration.ts"));
        supportingFiles.add(new SupportingFile("git_push.sh.mustache", "", "git_push.sh"));
        supportingFiles.add(new SupportingFile("gitignore", "", ".gitignore"));
        supportingFiles.add(new SupportingFile("npmignore", "", ".npmignore"));

        if (additionalProperties.containsKey(SEPARATE_MODELS_AND_API)) {
            boolean separateModelsAndApi = Boolean.parseBoolean(additionalProperties.get(SEPARATE_MODELS_AND_API).toString());
            if (separateModelsAndApi) {
                if (StringUtils.isAnyBlank(modelPackage, apiPackage)) {
                    throw new RuntimeException("apiPackage and modelPackage must be defined");
                }
                modelTemplateFiles.put("model.mustache", ".ts");
                apiTemplateFiles.put("apiInner.mustache", ".ts");
                supportingFiles.add(new SupportingFile("modelIndex.mustache", tsModelPackage, "index.ts"));
            }
        }

        if (additionalProperties.containsKey(STRING_ENUMS)) {
            this.stringEnums = Boolean.parseBoolean(additionalProperties.get(STRING_ENUMS).toString());
            additionalProperties.put("stringEnums", this.stringEnums);
        }

        if (additionalProperties.containsKey(IMPORT_FILE_EXTENSION_SWITCH)) {
            this.importFileExtension = additionalProperties.get(IMPORT_FILE_EXTENSION_SWITCH).toString();
            if (!this.importFileExtension.isEmpty() && !this.importFileExtension.startsWith(".")) {
                this.importFileExtension = "." + this.importFileExtension;
            }
            additionalProperties.put("importFileExtension", this.importFileExtension);
        }

        if (additionalProperties.containsKey(NPM_NAME)) {
            addNpmPackageGeneration();
        }

        if (additionalProperties.containsKey(AXIOS_VERSION)) {
            setAxiosVersion(additionalProperties.get(AXIOS_VERSION).toString());
        }
        additionalProperties.put("axiosVersion", getAxiosVersion());
        if (additionalProperties.containsKey(CodegenConstants.WITH_AWSV4_SIGNATURE_COMMENT)) {
            this.setWithAWSV4Signature(Boolean.parseBoolean(additionalProperties.get(CodegenConstants.WITH_AWSV4_SIGNATURE_COMMENT).toString()));
        }
        additionalProperties.put(CodegenConstants.WITH_AWSV4_SIGNATURE_COMMENT, withAWSV4Signature);

        if (additionalProperties.containsKey(GENERATE_ANY_OF_AS_UNION)) {
            this.setGenerateAnyOfAsUnion(convertPropertyToBoolean(GENERATE_ANY_OF_AS_UNION));
        }
    }

    @Override
    public OperationsMap postProcessOperationsWithModels(OperationsMap objs, List<ModelMap> allModels) {
        objs = super.postProcessOperationsWithModels(objs, allModels);
        this.updateOperationParameterForEnum(objs);
        OperationMap vals = objs.getOperations();
        List<CodegenOperation> operations = vals.getOperation();
        /*
            Filter all the operations that are multipart/form-data operations and set the vendor extension flag
            'multipartFormData' for the template to work with.
         */
        operations.stream()
                .filter(op -> op.hasConsumes)
                .filter(op -> op.consumes.stream().anyMatch(opc -> opc.values().stream().anyMatch("multipart/form-data"::equals)))
                .forEach(op -> op.vendorExtensions.putIfAbsent("multipartFormData", true));

        return objs;
    }

    private void updateOperationParameterForEnum(OperationsMap operations) {
        // This method will add extra information as to whether or not we have enums and
        // update their names with the operation.id prefixed.
        // It will also set the uniqueId status if provided.
        for (CodegenOperation op : operations.getOperations().getOperation()) {
            for (CodegenParameter param : op.allParams) {
                if (Boolean.TRUE.equals(param.isEnum)) {
                    param.datatypeWithEnum = param.datatypeWithEnum
                            .replace(param.enumName, op.operationIdCamelCase + param.enumName);
                }
            }
        }
    }

    @Override
    public void postProcessParameter(CodegenParameter parameter) {
        super.postProcessParameter(parameter);
        if (isBinaryFormArray(parameter)) {
            parameter.isFile = true;
            parameter.isCollectionFormatMulti = true;
        }
    }

    @Override
    public Map<String, ModelsMap> postProcessAllModels(Map<String, ModelsMap> objs) {
        Map<String, ModelsMap> result = super.postProcessAllModels(objs);
        Map<String, CodegenModel> allModels = getAllModels(result);
        Set<String> literalDiscriminators = new HashSet<>();
        for (CodegenModel union : allModels.values()) {
            if (stringEnums && union.discriminator != null
                    && (!union.oneOf.isEmpty() || union.vendorExtensions.containsKey(X_ANY_OF_AS_UNION))) {
                union.discriminator.getMappedModels().forEach(mapped -> collectDiscriminators(
                        mapped.getModelName(), union.discriminator.getPropertyName(), allModels, literalDiscriminators));
            }
        }
        for (ModelsMap entry : result.values()) {
            for (ModelMap model : entry.getModels()) {
                CodegenModel codegenModel = model.getModel();
                if (Boolean.TRUE.equals(codegenModel.vendorExtensions.get(X_ANY_OF_AS_UNION))
                        && !codegenModel.isEnum
                        && !codegenModel.anyOf.isEmpty()) {
                    // The oneOf templates render a union of the members, which is what an anyOf describes as a type.
                    codegenModel.oneOf.addAll(codegenModel.anyOf);
                }
                if (!codegenModel.allOf.isEmpty()) {
                    Collection<CodegenProperty> properties = getAllOfOwnProperties(
                            codegenModel, allModels, literalDiscriminators);
                    if (!properties.isEmpty()) {
                        codegenModel.vendorExtensions.put("x-all-of-own-properties", Map.of(
                                "vars", properties,
                                "hasEnums", properties.stream().anyMatch(property -> property.isEnum)));
                    }
                }
                model.put("hasAllOf", codegenModel.allOf.size() > 0);
                model.put("hasOneOf", codegenModel.oneOf.size() > 0);
                if (!codegenModel.oneOf.isEmpty()) {
                    Schema schema = getModelNameToSchemaCache().get(codegenModel.classname);
                    if (schema != null) {
                        // vars also contains properties from the union's branches. Only sibling
                        // properties apply to every alternative and belong in the intersection.
                        List<CodegenProperty> properties = new ArrayList<>();
                        if (schema.getProperties() != null) {
                            codegenModel.vars.stream()
                                    .filter(property -> schema.getProperties().containsKey(property.baseName))
                                    .forEach(properties::add);
                        }
                        if (schema.getRequired() != null) {
                            for (Object required : schema.getRequired()) {
                                String name = (String) required;
                                if (schema.getProperties() == null || !schema.getProperties().containsKey(name)) {
                                    // required constrains presence even without a sibling property schema.
                                    // unknown preserves each branch's own type through the intersection.
                                    CodegenProperty property = new CodegenProperty();
                                    property.baseName = name;
                                    property.required = true;
                                    property.dataType = "unknown";
                                    properties.add(property);
                                }
                            }
                        }
                        if (!properties.isEmpty()) {
                            codegenModel.vendorExtensions.put("x-one-of-sibling-properties", Map.of(
                                    "vars", properties,
                                    "hasEnums", properties.stream().anyMatch(property -> property.isEnum)));
                        }
                    }
                }
            }
        }
        return result;
    }


    @Override
    public CodegenModel fromModel(String name, Schema schema) {
        CodegenModel codegenModel = super.fromModel(name, schema);
        if (generateAnyOfAsUnion && isPlainAnyOf(schema)) {
            codegenModel.vendorExtensions.put(X_ANY_OF_AS_UNION, true);
        }
        return codegenModel;
    }

    /**
     * Whether the schema is only a list of anyOf members. The union template renders no
     * properties, so an anyOf that declares properties, required or additionalProperties next
     * to its members stays an interface. The same holds when it is combined with enum, allOf
     * or oneOf, as those members would either duplicate declarations or be dropped.
     */
    private static boolean isPlainAnyOf(Schema schema) {
        return schema != null
                && schema.getAnyOf() != null && !schema.getAnyOf().isEmpty()
                && (schema.getEnum() == null || schema.getEnum().isEmpty())
                && (schema.getAllOf() == null || schema.getAllOf().isEmpty())
                && (schema.getOneOf() == null || schema.getOneOf().isEmpty())
                && (schema.getProperties() == null || schema.getProperties().isEmpty())
                && (schema.getRequired() == null || schema.getRequired().isEmpty())
                && !ModelUtils.isMapSchema(schema);
    }

    /**
     * Lists what an allOf schema adds to the models it references: the properties it declares itself or in
     * inline members, and the inherited optional properties that it makes required.
     */
    private Collection<CodegenProperty> getAllOfOwnProperties(
            CodegenModel model, Map<String, CodegenModel> allModels, Set<String> literalDiscriminators) {
        Set<String> declared = new HashSet<>();
        Set<String> required = new HashSet<>();
        collectOwnNames(getModelNameToSchemaCache().get(model.classname), declared, required);
        Map<String, CodegenProperty> properties = new LinkedHashMap<>();
        model.vars.stream()
                .filter(property -> declared.contains(property.baseName))
                .forEach(property -> properties.put(property.baseName, property));
        for (String name : model.allOf) {
            CodegenModel referenced = allModels.get(name);
            if (referenced == null) {
                continue;
            }
            for (CodegenProperty inherited : referenced.allVars) {
                CodegenProperty own = properties.get(inherited.baseName);
                if (own != null && ("any".equals(own.dataType)
                        || stringEnums && own.getIsEnumOrRef() && inherited.getIsEnumOrRef())) {
                    // any would hide the inherited type, and two different string enums intersect to never.
                    properties.remove(inherited.baseName);
                }
                if (!inherited.required && required.contains(inherited.baseName)) {
                    // This type only removes undefined from the inherited one.
                    CodegenProperty property = new CodegenProperty();
                    property.baseName = inherited.baseName;
                    property.required = true;
                    property.dataType = "{} | null";
                    properties.putIfAbsent(property.baseName, property);
                }
            }
        }
        properties.replaceAll((name, own) -> {
            if (!own.getIsEnumOrRef() || !literalDiscriminators.contains(model.classname + "." + name)) {
                return own;
            }
            CodegenProperty property = own.clone();
            property.isEnum = false;
            property.dataType = "string";
            return property;
        });
        return properties.values();
    }

    /**
     * A mapped union intersects its members with the discriminator value as a string literal. A string enum
     * would turn that into never, so remember the property for the member and everything it references.
     */
    private static void collectDiscriminators(String model, String property, Map<String, CodegenModel> allModels, Set<String> found) {
        if (found.add(model + "." + property) && allModels.containsKey(model)) {
            allModels.get(model).allOf.forEach(name -> collectDiscriminators(name, property, allModels, found));
        }
    }

    private static void collectOwnNames(Schema<?> schema, Set<String> declared, Set<String> required) {
        if (schema == null || schema.get$ref() != null) {
            return;
        }
        if (schema.getProperties() != null) {
            declared.addAll(schema.getProperties().keySet());
        }
        if (schema.getRequired() != null) {
            required.addAll(schema.getRequired());
        }
        if (schema.getAllOf() != null) {
            schema.getAllOf().forEach(member -> collectOwnNames(member, declared, required));
        }
    }

    @Override
    protected void addAdditionPropertiesToCodeGenModel(CodegenModel codegenModel, Schema schema) {
        codegenModel.additionalPropertiesType = getTypeDeclaration(ModelUtils.getAdditionalProperties(schema));
        addImport(codegenModel, codegenModel.additionalPropertiesType);
    }

    @Override
    public ModelsMap postProcessModels(ModelsMap objs) {
        List<ModelMap> models = postProcessModelsEnum(objs).getModels();

        boolean withoutPrefixEnums = false;
        if (additionalProperties.containsKey(WITHOUT_PREFIX_ENUMS)) {
            withoutPrefixEnums = Boolean.parseBoolean(additionalProperties.get(WITHOUT_PREFIX_ENUMS).toString());
        }

        for (ModelMap mo : models) {
            CodegenModel cm = mo.getModel();

            // Type is already any
            if (cm.getAdditionalPropertiesIsAnyType() && "any".equals(cm.getAdditionalPropertiesType())) {
                cm.setAdditionalPropertiesIsAnyType(false);
            }

            // Deduce the model file name in kebab case
            cm.classFilename = cm.classname.replaceAll("([a-z0-9])([A-Z])", "$1-$2").toLowerCase(Locale.ROOT);

            //processed enum names
            if (!withoutPrefixEnums) {
                cm.imports = new TreeSet<>(cm.imports);
                // name enum with model name, e.g. StatusEnum => PetStatusEnum
                for (CodegenProperty var : cm.vars) {
                    if (Boolean.TRUE.equals(var.isEnum)) {
                        var.datatypeWithEnum = var.datatypeWithEnum.replace(var.enumName, cm.classname + var.enumName);
                        var.enumName = var.enumName.replace(var.enumName, cm.classname + var.enumName);
                    }
                }
                if (cm.parent != null) {
                    for (CodegenProperty var : cm.allVars) {
                        if (Boolean.TRUE.equals(var.isEnum)) {
                            var.datatypeWithEnum = var.datatypeWithEnum.replace(var.enumName, cm.classname + var.enumName);
                            var.enumName = var.enumName.replace(var.enumName, cm.classname + var.enumName);
                        }
                    }
                }
            }
        }

        // Apply the model file name to the imports as well
        for (Map<String, String> m : objs.getImports()) {
            String javaImport = m.get("import").substring(modelPackage.length() + 1);
            String tsImport = tsModelPackage + "/" + javaImport;
            m.put("tsImport", tsImport);
            m.put("class", javaImport);
            m.put("filename", javaImport.replaceAll("([a-z0-9])([A-Z])", "$1-$2").toLowerCase(Locale.ROOT));
        }
        return objs;
    }

    @Override
    public String apiDocFileFolder() {
        return (outputFolder + "/" + apiDocPath).replace('/', File.separatorChar);
    }

    @Override
    public String modelDocFileFolder() {
        return (outputFolder + "/" + modelDocPath).replace('/', File.separatorChar);
    }

    public void setWithAWSV4Signature(boolean withAWSV4Signature) {
        this.withAWSV4Signature = withAWSV4Signature;
    }

    /**
     * Overriding toRegularExpression() to avoid escapeText() being called,
     * as it would return a broken regular expression if any escaped character / metacharacter were present.
     */
    @Override
    public String toRegularExpression(String pattern) {
        return addRegularExpressionDelimiter(pattern);
    }

    @Override
    public String toModelFilename(String name) {
        return super.toModelFilename(name).replaceAll("([a-z0-9])([A-Z])", "$1-$2").toLowerCase(Locale.ROOT);
    }

    @Override
    public String toApiFilename(String name) {
        return super.toApiFilename(name).replaceAll("([a-z0-9])([A-Z])", "$1-$2").toLowerCase(Locale.ROOT);
    }

    private void addNpmPackageGeneration() {

        if (additionalProperties.containsKey(NPM_REPOSITORY)) {
            this.setNpmRepository(additionalProperties.get(NPM_REPOSITORY).toString());
        }

        //Files for building our lib
        supportingFiles.add(new SupportingFile("README.mustache", "", "README.md"));
        supportingFiles.add(new SupportingFile("package.mustache", "", "package.json"));
        supportingFiles.add(new SupportingFile("tsconfig.mustache", "", "tsconfig.json"));
        // in case ECMAScript 6 is supported add another tsconfig for an ESM (ECMAScript Module)
        if (supportsES6) {
            supportingFiles.add(new SupportingFile("tsconfig.esm.mustache", "", "tsconfig.esm.json"));
        }
    }

    @Override
    protected void updatePropertyForAnyType(CodegenProperty property, Schema p) {
        // The 'null' value is allowed when the OAS schema is 'any type'.
        // See https://github.com/OAI/OpenAPI-Specification/issues/1389
        // custom line here, do not set property.isNullable = true
        if (languageSpecificPrimitives.contains(property.dataType)) {
            property.isPrimitiveType = true;
        }
        if (ModelUtils.isMapSchema(p)) {
            // an object or anyType composed schema that has additionalProperties set
            // some of our code assumes that any type schema with properties defined will be a map
            // even though it should allow in any type and have map constraints for properties
            updatePropertyForMap(property, p);
        }
    }

    @Override
    protected void addImport(Schema composed, Schema childSchema, CodegenModel model, String modelName) {
        // import everything (including child schema of a composed schema)
        addImport(model, modelName);
    }
}
