/*
 * Copyright 2018 OpenAPI-Generator Contributors (https://openapi-generator.tech)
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

import com.github.curiousoddman.rgxgen.RgxGen;
import com.google.common.collect.ImmutableMap;
import com.samskivert.mustache.Mustache;
import io.swagger.v3.core.util.Json;
import io.swagger.v3.oas.models.examples.Example;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.parameters.Parameter;
import lombok.Setter;
import org.apache.commons.io.FilenameUtils;
import org.apache.commons.lang3.StringUtils;
import org.openapitools.codegen.*;
import org.openapitools.codegen.meta.features.SecurityFeature;
import org.openapitools.codegen.meta.features.DataTypeFeature;
import org.openapitools.codegen.model.EnumVarMap;
import org.openapitools.codegen.model.ModelMap;
import org.openapitools.codegen.model.ModelsMap;
import org.openapitools.codegen.model.OperationMap;
import org.openapitools.codegen.model.OperationsMap;
import org.openapitools.codegen.model.WebhooksMap;
import org.openapitools.codegen.utils.ModelUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import javax.annotation.Nullable;
import java.io.File;
import java.util.*;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

import static org.openapitools.codegen.CodegenConstants.*;
import static org.openapitools.codegen.utils.EnumUtils.getEnumVars;
import static org.openapitools.codegen.utils.ModelUtils.*;
import static org.openapitools.codegen.utils.StringUtils.*;


public abstract class AbstractPythonCodegen extends DefaultCodegen implements CodegenConfig {
    private final Logger LOGGER = LoggerFactory.getLogger(AbstractPythonCodegen.class);

    public static final String MAP_NUMBER_TO = "mapNumberTo";
    public static final String PYDANTIC = "pydantic";
    public static final Set<String> SUPPORTED_NUMBER_MAPPINGS =
            Set.of("Union[StrictFloat, StrictInt]", "StrictFloat", "float", "Decimal");
    // https://docs.python.org/3/reference/lexical_analysis.html#keywords
    protected static final Set<String> PYTHON_KEYWORDS = Set.of(
            "False", "None", "True", "and", "as", "assert", "async", "await",
            "break", "class", "continue", "def", "del", "elif", "else", "except",
            "finally", "for", "from", "global", "if", "import", "in", "is",
            "lambda", "nonlocal", "not", "or", "pass", "raise", "return", "try",
            "while", "with", "yield");
    private static final Pattern PERL_DELIMITER_PATTERN =
            Pattern.compile("(?s)^/(?:\\\\.|[^/\\\\])+/[gimsuxl]*$");

    protected String packageName = "openapi_client";
    @Setter protected String packageVersion = "1.0.0";
    @Setter protected String projectName; // for setup.py, e.g. petstore-api
    protected boolean hasModelsToImport = Boolean.FALSE;
    protected String mapNumberTo = "Union[StrictFloat, StrictInt]";
    @Setter protected boolean generateScalarAnyOfAsUnion = false;
    protected Map<Character, String> regexModifiers;

    private Map<String, String> schemaKeyToModelNameCache = new HashMap<>();
    // map of set (model imports)
    private HashMap<String, HashSet<String>> circularImports = new HashMap<>();
    // map of codegen models
    private HashMap<String, CodegenModel> codegenModelMap = new HashMap<>();
    // anyOf models whose members are all scalars or enums, generated as a Union type alias
    private final Set<String> scalarUnions = new HashSet<>();
    protected static final String X_PY_SCALAR_UNION = "x-py-scalar-union";
    protected static final String X_PY_SCALAR_UNION_VALUE = "x-py-scalar-union-value";
    // members can be cached properties shared with other models, so they don't reuse x-py-typing
    protected static final String X_PY_UNION_MEMBER_TYPING = "x-py-union-member-typing";

    public AbstractPythonCodegen() {
        super();

        modifyFeatureSet(features -> features.securityFeatures(EnumSet.of(
                SecurityFeature.BasicAuth,
                SecurityFeature.BearerToken,
                SecurityFeature.ApiKey,
                SecurityFeature.OAuth2_Implicit
        )).includeDataTypeFeatures(
                DataTypeFeature.Uuid
        ));

        List<String> reservedWords = new ArrayList<>(PYTHON_KEYWORDS);
        reservedWords.addAll(Arrays.asList(
                // pydantic
                "field",
                // local variable name used in API methods (endpoints)
                "all_params", "resource_path", "path_params", "query_params",
                "header_params", "form_params", "local_var_files", "body_params", "auth_settings",
                // @property
                "property",
                // typing keywords
                "schema", "base64", "json",
                "date", "float",
                // Python 2 keywords and method receivers
                "print", "exec", "self"));
        setReservedWordsLowerCase(reservedWords);

        languageSpecificPrimitives.clear();
        languageSpecificPrimitives.add("int");
        languageSpecificPrimitives.add("float");
        languageSpecificPrimitives.add("list");
        languageSpecificPrimitives.add("dict");
        languageSpecificPrimitives.add("List");
        languageSpecificPrimitives.add("Dict");
        languageSpecificPrimitives.add("bool");
        languageSpecificPrimitives.add("str");
        languageSpecificPrimitives.add("datetime");
        languageSpecificPrimitives.add("date");
        languageSpecificPrimitives.add("object");
        // TODO file and binary is mapped as `file`
        languageSpecificPrimitives.add("file");
        languageSpecificPrimitives.add("bytes");
        languageSpecificPrimitives.add("UUID");

        typeMapping.clear();
        typeMapping.put("integer", "int");
        typeMapping.put("float", "float");
        typeMapping.put("number", "float");
        typeMapping.put("long", "int");
        typeMapping.put("double", "float");
        typeMapping.put("array", "list");
        typeMapping.put("set", "list");
        typeMapping.put("map", "dict");
        typeMapping.put("boolean", "bool");
        typeMapping.put("string", "str");
        typeMapping.put("date", "date");
        typeMapping.put("DateTime", "datetime");
        typeMapping.put("object", "object");
        typeMapping.put("AnyType", "object");
        typeMapping.put("file", "file");
        // TODO binary should be mapped to byte array
        // mapped to String as a workaround
        typeMapping.put("binary", "str");
        typeMapping.put("ByteArray", "str");
        typeMapping.put("UUID", "UUID");
        typeMapping.put("URI", "str");
        typeMapping.put("null", "none_type");

        regexModifiers = new HashMap<Character, String>();
        regexModifiers.put('i', "IGNORECASE");
        regexModifiers.put('l', "LOCALE");
        regexModifiers.put('m', "MULTILINE");
        regexModifiers.put('s', "DOTALL");
        regexModifiers.put('u', "UNICODE");
        regexModifiers.put('x', "VERBOSE");
    }

    @Override
    public void processOpts() {
        super.processOpts();

        if (StringUtils.isEmpty(System.getenv("PYTHON_POST_PROCESS_FILE"))) {
            LOGGER.info("Environment variable PYTHON_POST_PROCESS_FILE not defined so the Python code may not be properly formatted. To define it, try 'export PYTHON_POST_PROCESS_FILE=\"/usr/local/bin/yapf -i\"' (Linux/Mac)");
            LOGGER.info("NOTE: To enable file post-processing, 'enablePostProcessFile' must be set to `true` (--enable-post-process-file for CLI).");
        } else if (!this.isEnablePostProcessFile()) {
            LOGGER.info("Warning: Environment variable 'PYTHON_POST_PROCESS_FILE' is set but file post-processing is not enabled. To enable file post-processing, 'enablePostProcessFile' must be set to `true` (--enable-post-process-file for CLI).");
        }
    }

    @Override
    public String escapeReservedWord(String name) {
        if (this.reservedWordsMappings().containsKey(name)) {
            return this.reservedWordsMappings().get(name);
        }
        return "_" + name;
    }


    /**
     * Return the default value of the property
     *
     * @param p OpenAPI property object
     * @return string presentation of the default value of the property
     */
    @Override
    public String toDefaultValue(Schema p) {
        // If the Schema is a $ref, get the default value from the reference.
        String ref = ModelUtils.getSimpleRef(p.get$ref());
        if (ref != null) {
            Schema referencedSchema = ModelUtils.getSchemas(this.openAPI).get(ref);
            if (referencedSchema != null) {
                String defaultValue = toDefaultValue(referencedSchema);
                if (defaultValue != null) {
                    return defaultValue;
                }
                // No default was found for the $ref, so see if one has been defined locally.
            }
        }
        if (ModelUtils.isBooleanSchema(p)) {
            if (p.getDefault() != null) {
                if (!Boolean.valueOf(p.getDefault().toString()))
                    return "False";
                else
                    return "True";
            }
        } else if (ModelUtils.isDateSchema(p)) {
            // TODO
        } else if (ModelUtils.isDateTimeSchema(p)) {
            // TODO
        } else if (ModelUtils.isNumberSchema(p)) {
            if (p.getDefault() != null) {
                return p.getDefault().toString();
            }
        } else if (ModelUtils.isIntegerSchema(p)) {
            if (p.getDefault() != null) {
                return p.getDefault().toString();
            }
        } else if (ModelUtils.isEnumSchema(p)) {
            // Enum must come before string to use enum reference!
            if (p.getDefault() != null) {
                String defaultValue = String.valueOf(p.getDefault());
                if (defaultValue != null) {
                    // String enums (type: string + enum) must be quoted: templates embed defaultValue
                    // directly into Query()/Header()/Cookie() calls (e.g. Query('B', ...)). Without
                    // quotes, values like uploadTime or desc become bare identifiers and cause NameError.
                    // See https://github.com/OpenAPITools/openapi-generator/issues/23774
                    if (ModelUtils.isStringSchema(p)) {
                        return formatPythonStringLiteral(defaultValue);
                    }
                    return defaultValue;
                }
            }
        } else if (ModelUtils.isStringSchema(p)) {
            if (p.getDefault() != null) {
                String defaultValue = String.valueOf(p.getDefault());
                if (defaultValue != null) {
                    return formatPythonStringLiteral(defaultValue);
                }
            }
        } else if (ModelUtils.isArraySchema(p)) {
            if (p.getDefault() != null) {
                return p.getDefault().toString();
            } else {
                return null;
            }
        }
        return null;
    }

    /**
     * Format a string as a Python string literal (single-quoted).
     * Shared by plain string and string-enum default value paths in {@link #toDefaultValue(Schema)}.
     */
    protected String formatPythonStringLiteral(String defaultValue) {
        defaultValue = defaultValue.replace("\\", "\\\\")
                .replace("'", "\\'");
        if (Pattern.compile("\r\n|\r|\n").matcher(defaultValue).find()) {
            return "'''" + defaultValue + "'''";
        }
        return "'" + defaultValue + "'";
    }

    /**
     * If {@code value} is already a Python string literal, return the unescaped inner content.
     * Used when reconciling quoted defaults from {@link #toDefaultValue(Schema)} with enum-var
     * matching in {@link #getEnumDefaultValue(String, String)}.
     */
    protected String unwrapPythonStringLiteral(String value) {
        if (value == null) {
            return null;
        }
        if (value.length() >= 6 && value.startsWith("'''") && value.endsWith("'''")) {
            // formatPythonStringLiteral() escapes \ and ' for both single- and triple-quoted
            // forms; unwrap must reverse those escapes so enum-member matching still works.
            return value.substring(3, value.length() - 3)
                    .replace("\\'", "'")
                    .replace("\\\\", "\\");
        }
        if (value.length() >= 2 && value.startsWith("'") && value.endsWith("'")) {
            return value.substring(1, value.length() - 1)
                    .replace("\\'", "'")
                    .replace("\\\\", "\\");
        }
        return null;
    }

    /**
     * Normalize enum default values before matching against enum member literals.
     * {@link #toDefaultValue(Schema)} now quotes string-enum defaults (e.g. {@code 'B'}), but
     * {@code updateCodegenPropertyEnum} compares against unquoted enum values via
     * {@code toEnumValue}. Unwrap first so model properties still resolve to EnumClass.MEMBER.
     */
    @Override
    protected String getEnumDefaultValue(String defaultValue, String dataType) {
        if (isDataTypeString(dataType)) {
            String unquoted = unwrapPythonStringLiteral(defaultValue);
            if (unquoted != null) {
                defaultValue = unquoted;
            }
        }
        return super.getEnumDefaultValue(defaultValue, dataType);
    }

    @Override
    public String toVarName(String name) {
        // obtain the name from nameMapping directly if provided
        if (nameMapping.containsKey(name)) {
            return nameMapping.get(name);
        }

        return toVarNameWithoutNameMapping(name);
    }

    protected String toVarNameWithoutNameMapping(String name) {
        // sanitize name
        name = sanitizeName(name); // FIXME: a parameter should not be assigned. Also declare the methods parameters as 'final'.

        // remove dollar sign
        name = name.replace("$", "");

        // if it's all upper case, convert to lower case
        if (name.matches("^[A-Z_]*$")) {
            name = name.toLowerCase(Locale.ROOT);
        }

        // underscore the variable name
        // petId => pet_id
        name = underscore(name);

        // a name made only of underscores would be empty once the leading underscores are removed
        if (name.matches("^_+$")) {
            name = name.replace("_", "_underscore");
        }

        // remove leading underscore
        name = name.replaceAll("^_*", "");

        // for reserved word or word starting with number, append _
        if (isReservedWord(name) || name.matches("^\\d.*")) {
            name = escapeReservedWord(name);
        }

        return name;
    }

    @Override
    public String toRegularExpression(String pattern) {
        return addRegularExpressionDelimiter(pattern);
    }

    @Override
    public String toParamName(String name) {
        // obtain the name from parameterNameMapping directly if provided
        if (parameterNameMapping.containsKey(name)) {
            return parameterNameMapping.get(name);
        }

        // to avoid conflicts with 'callback' parameter for async call
        if ("callback".equals(name)) {
            return "param_callback";
        }

        // use variable-name normalization without model property mappings
        return toVarNameWithoutNameMapping(name);
    }

    @Override
    public String toOperationId(String operationId) {
        // throw exception if method name is empty (should not occur as an auto-generated method name will be used)
        if (StringUtils.isEmpty(operationId)) {
            throw new RuntimeException("Empty method name (operationId) not allowed");
        }

        // method name cannot use reserved keyword, e.g. return
        if (isReservedWord(operationId)) {
            LOGGER.warn("{} (reserved word) cannot be used as method name. Renamed to {}", operationId, underscore(sanitizeName("call_" + operationId)));
            operationId = "call_" + operationId;
        }

        // operationId starts with a number
        if (operationId.matches("^\\d.*")) {
            LOGGER.warn("{} (starting with a number) cannot be used as method name. Renamed to {}", operationId, underscore(sanitizeName("call_" + operationId)));
            operationId = "call_" + operationId;
        }

        return underscore(sanitizeName(operationId));
    }

    @Override
    public String escapeQuotationMark(String input) {
        // remove ' to avoid code injection
        return input.replace("'", "");
    }

    @Override
    public String escapeUnsafeCharacters(String input) {
        // remove multiline comment
        return input.replace("'''", "'_'_'");
    }

    @Override
    public void postProcessFile(File file, String fileType) {
        super.postProcessFile(file, fileType);
        if (file == null) {
            return;
        }
        String pythonPostProcessFile = System.getenv("PYTHON_POST_PROCESS_FILE");
        if (StringUtils.isEmpty(pythonPostProcessFile)) {
            return; // skip if PYTHON_POST_PROCESS_FILE env variable is not defined
        }

        // only process files with py extension
        if ("py".equals(FilenameUtils.getExtension(file.toString()))) {
            this.executePostProcessor(new String[]{pythonPostProcessFile, file.toString()});
        }
    }

    @Override
    public String toExampleValue(Schema schema) {
        return toExampleValueRecursive(schema, new ArrayList<>(), 5);
    }

    private String toExampleValueRecursive(Schema schema, List<Schema> includedSchemas, int indentation) {
        return toExampleValueRecursive(schema, includedSchemas, indentation, null);
    }

    private String toExampleValueRecursive(Schema schema, List<Schema> includedSchemas, int indentation, String referencedSchemaName) {
        boolean cycleFound = includedSchemas.stream().filter(s -> schema.equals(s)).count() > 1;
        if (cycleFound) {
            return "";
        }
        String indentationString = "";
        for (int i = 0; i < indentation; i++) indentationString += "    ";
        String example = null;
        if (schema.getExample() != null) {
            example = schema.getExample().toString();
        }

        if (ModelUtils.isNullType(schema) && null != example) {
            // The 'null' type is allowed in OAS 3.1 and above. It is not supported by OAS 3.0.x,
            // though this tooling supports it.
            return "None";
        }
        // correct "true"s into "True"s, since super.toExampleValue uses "toString()" on Java booleans
        if (ModelUtils.isBooleanSchema(schema) && null != example) {
            if ("false".equalsIgnoreCase(example)) example = "False";
            else example = "True";
        }

        // correct "&#39;"s into "'"s after toString()
        if (ModelUtils.isStringSchema(schema) && schema.getDefault() != null && !ModelUtils.isDateSchema(schema) && !ModelUtils.isDateTimeSchema(schema)) {
            example = String.valueOf(schema.getDefault());
        }

        if (StringUtils.isNotBlank(example) && !"null".equals(example)) {
            if (ModelUtils.isStringSchema(schema)) {
                example = "'" + example + "'";
            }
            return example;
        }

        if (isEnumSchema(schema)) {
            // Enum case:
            example = schema.getEnum().get(0).toString();
            if (ModelUtils.isStringSchema(schema)) {
                example = "'" + escapeTextInSingleQuotes(example) + "'";
            }
            if (null == example)
                LOGGER.warn("Empty enum. Cannot built an example!");

            return example;
        } else if (null != schema.get$ref()) {
            // $ref case:
            Map<String, Schema> allDefinitions = ModelUtils.getSchemas(this.openAPI);
            String ref = ModelUtils.getSimpleRef(schema.get$ref());
            if (allDefinitions != null) {
                Schema refSchema = allDefinitions.get(ref);
                if (null == refSchema) {
                    return "None";
                } else {
                    String refTitle = refSchema.getTitle();
                    if (StringUtils.isBlank(refTitle) || "null".equals(refTitle)) {
                        refSchema.setTitle(ref);
                    }
                    if (StringUtils.isNotBlank(schema.getTitle()) && !"null".equals(schema.getTitle())) {
                        includedSchemas.add(schema);
                    }
                    // The component key identifies the generated model; its title is descriptive metadata.
                    return toExampleValueRecursive(refSchema, includedSchemas, indentation, ref);
                }
            } else {
                LOGGER.warn("allDefinitions not defined in toExampleValue!\n");
            }
        }
        if (ModelUtils.isDateSchema(schema)) {
            example = "datetime.datetime.strptime('1975-12-30', '%Y-%m-%d').date()";
            return example;
        } else if (ModelUtils.isDateTimeSchema(schema)) {
            example = "datetime.datetime.strptime('2013-10-20 19:20:30.00', '%Y-%m-%d %H:%M:%S.%f')";
            return example;
        } else if (ModelUtils.isBinarySchema(schema)) {
            example = "bytes(b'blah')";
            return example;
        } else if (ModelUtils.isByteArraySchema(schema)) {
            example = "YQ==";
        } else if (ModelUtils.isStringSchema(schema)) {
            // a BigDecimal:
            if ("Number".equalsIgnoreCase(schema.getFormat())) {
                return "1";
            }
            if (StringUtils.isNotBlank(schema.getPattern())) {
                String pattern = schema.getPattern();
                RgxGen rgxGen = RgxGen.parse(patternCorrection(pattern));
                // this seed makes it so if we have [a-z] we pick a
                Random random = new Random(18);
                String sample = rgxGen.generate(random);
                // omit leading / and trailing /, omit trailing /i
                Pattern valueExtractor = Pattern.compile("^/\\^?(.+?)\\$?/.?$");
                Matcher m = valueExtractor.matcher(sample);
                if (m.find()) {
                    example = m.group(m.groupCount());
                } else {
                    example = sample;
                }
            }
            if (example == null) {
                example = "";
            }
            int len = 0;
            if (null != schema.getMinLength()) {
                len = schema.getMinLength().intValue();
                if (len < 1) {
                    example = "";
                } else {
                    for (int i = 0; i < len; i++) example += i;
                }
            }
        } else if (ModelUtils.isIntegerSchema(schema)) {
            if (schema.getMinimum() != null)
                example = schema.getMinimum().toString();
            else
                example = "56";
        } else if (ModelUtils.isNumberSchema(schema)) {
            if (schema.getMinimum() != null)
                example = schema.getMinimum().toString();
            else
                example = "1.337";
        } else if (ModelUtils.isBooleanSchema(schema)) {
            example = "True";
        } else if (ModelUtils.isArraySchema(schema)) {
            if (StringUtils.isNotBlank(schema.getTitle()) && !"null".equals(schema.getTitle())) {
                includedSchemas.add(schema);
            }
            example = "[\n" + indentationString + toExampleValueRecursive(ModelUtils.getSchemaItems(schema), includedSchemas, indentation + 1) + "\n" + indentationString + "]";
        } else if (ModelUtils.isMapSchema(schema)) {
            if (StringUtils.isNotBlank(schema.getTitle()) && !"null".equals(schema.getTitle())) {
                includedSchemas.add(schema);
            }
            Object additionalObject = schema.getAdditionalProperties();
            if (additionalObject instanceof Schema) {
                Schema additional = (Schema) additionalObject;
                String theKey = "'key'";
                if (isEnumSchema(additional)) {
                    theKey = additional.getEnum().get(0).toString();
                    if (ModelUtils.isStringSchema(additional)) {
                        theKey = "'" + escapeTextInSingleQuotes(theKey) + "'";
                    }
                }
                example = "{\n" + indentationString + theKey + " : " + toExampleValueRecursive(additional, includedSchemas, indentation + 1) + "\n" + indentationString + "}";
            } else {
                example = "{ }";
            }
        } else if (ModelUtils.isObjectSchema(schema)) {
            if (ModelUtils.isFreeFormObject(schema, this.openAPI)) {
                // free-form objects have no generated model, so the example is a plain dict
                return "{ }";
            }
            if (StringUtils.isBlank(schema.getTitle())) {
                example = "None";
                return example;
            }

            // I remove any property that is a discriminator, since it is not well supported by the python generator
            String toExclude = null;
            if (schema.getDiscriminator() != null) {
                toExclude = schema.getDiscriminator().getPropertyName();
            }

            String modelName = StringUtils.isNotBlank(referencedSchemaName) ? referencedSchemaName : schema.getTitle();
            example = packageName + ".models." + toModelFilename(modelName) + "." + toModelName(modelName) + "(";

            // if required only:
            // List<String> reqs = schema.getRequired();

            // if required and optionals
            List<String> reqs = new ArrayList<>();
            if (ModelUtils.hasProperties(schema)) {
                for (Object toAdd : schema.getProperties().keySet()) {
                    reqs.add((String) toAdd);
                }

                Map<String, Schema> properties = schema.getProperties();
                Set<String> propkeys = null;
                if (properties != null) propkeys = properties.keySet();
                if (toExclude != null && reqs.contains(toExclude)) {
                    reqs.remove(toExclude);
                }
                for (String toRemove : includedSchemas.stream().map(Schema::getTitle).collect(Collectors.toList())) {
                    if (reqs.contains(toRemove)) {
                        reqs.remove(toRemove);
                    }
                }
                if (StringUtils.isNotBlank(schema.getTitle()) && !"null".equals(schema.getTitle())) {
                    includedSchemas.add(schema);
                }
                if (null != schema.getRequired()) for (Object toAdd : schema.getRequired()) {
                    reqs.add((String) toAdd);
                }
                if (null != propkeys) for (String propname : propkeys) {
                    Schema schema2 = properties.get(propname);
                    if (reqs.contains(propname)) {
                        String refTitle = schema2.getTitle();
                        if (StringUtils.isBlank(refTitle) || "null".equals(refTitle)) {
                            schema2.setTitle(propname);
                        }
                        // Each property gets its own copy of the path: includedSchemas tracks the
                        // ancestors of the current schema for cycle detection, so siblings that
                        // reference the same model must not count as a cycle (#25047).
                        example += "\n" + indentationString + underscore(propname) + " = " +
                                toExampleValueRecursive(schema2, new ArrayList<>(includedSchemas), indentation + 1) + ", ";
                    }
                }
            }
            example += ")";
        } else {
            LOGGER.debug("Type {} not handled properly in toExampleValue", schema.getType());
        }

        if (ModelUtils.isStringSchema(schema)) {
            example = "'" + escapeTextInSingleQuotes(example) + "'";
        }

        return example;
    }

    @Override
    public void setParameterExampleValue(CodegenParameter p) {
        String example;

        if (p.defaultValue == null) {
            example = p.example;
        } else {
            p.example = p.defaultValue;
            return;
        }

        String type = p.baseType;
        if (type == null) {
            type = p.dataType;
        }

        if (Boolean.TRUE.equals(p.isUuid)) {
            if (example == null) {
                example = "38400000-8cf0-11bd-b23e-10b96e4ef00d";
            }
            example = "UUID('" + escapeTextInSingleQuotes(example) + "')";
        } else if ("String".equalsIgnoreCase(type) || "str".equalsIgnoreCase(type)) {
            if (example == null) {
                example = p.paramName + "_example";
            }
            example = "'" + escapeTextInSingleQuotes(example) + "'";
        } else if ("Integer".equals(type) || "int".equals(type)) {
            if (example == null) {
                example = "56";
            }
        } else if ("Float".equalsIgnoreCase(type) || "Double".equalsIgnoreCase(type)) {
            if (example == null) {
                example = "3.4";
            }
        } else if ("BOOLEAN".equalsIgnoreCase(type) || "bool".equalsIgnoreCase(type)) {
            if (example == null || "true".equalsIgnoreCase(example)) {
                example = "True";
            } else if ("false".equalsIgnoreCase(example)) {
                example = "False";
            }
        } else if ("file".equalsIgnoreCase(type)) {
            if (example == null) {
                example = "/path/to/file";
            }
            example = "'" + escapeTextInSingleQuotes(example) + "'";
        } else if ("Date".equalsIgnoreCase(type)) {
            if (example == null) {
                example = "2013-10-20";
            }
            example = "'" + escapeTextInSingleQuotes(example) + "'";
        } else if ("DateTime".equalsIgnoreCase(type)) {
            if (example == null) {
                example = "2013-10-20T19:20:30+01:00";
            }
            example = "'" + escapeTextInSingleQuotes(example) + "'";
        } else if (!languageSpecificPrimitives.contains(type)) {
            // type is a model class, e.g. User
            example = this.packageName + "." + type + "()";
        } else {
            LOGGER.debug("Type {} not handled properly in setParameterExampleValue", type);
        }

        if (example == null) {
            example = "None";
        } else if (Boolean.TRUE.equals(p.isArray)) {
            example = "[" + example + "]";
        } else if (Boolean.TRUE.equals(p.isMap)) {
            example = "{'key': " + example + "}";
        }

        p.example = example;
    }

    @Override
    public void setParameterExampleValue(CodegenParameter codegenParameter, Parameter parameter) {
        Schema schema = parameter.getSchema();

        if (parameter.getExample() != null) {
            codegenParameter.example = parameter.getExample().toString();
            codegenParameter.vendorExtensions.put(X_PY_EXAMPLE, toPythonLiteral(parameter.getExample()));
        } else if (parameter.getExamples() != null && !parameter.getExamples().isEmpty()) {
            Example example = parameter.getExamples().values().iterator().next();
            if (example.getValue() != null) {
                codegenParameter.example = example.getValue().toString();
                codegenParameter.vendorExtensions.put(X_PY_EXAMPLE, toPythonLiteral(example.getValue()));
            }
        } else if (schema != null && schema.getExample() != null) {
            codegenParameter.example = schema.getExample().toString();
            codegenParameter.vendorExtensions.put(X_PY_EXAMPLE, toPythonLiteral(schema.getExample()));
        }

        setParameterExampleValue(codegenParameter);
    }

    protected String toPythonExample(CodegenProperty cp) {
        if (cp == null) {
            return null;
        }

        Object example = getSchemaExample(cp.jsonSchema);
        if (example != null) {
            return toPythonLiteral(example);
        }

        return null;
    }

    protected String toPythonExample(CodegenParameter cp) {
        if (cp == null) {
            return null;
        }

        Object example = getSchemaExample(cp.jsonSchema);
        if (example != null) {
            return toPythonLiteral(example);
        }

        return null;
    }

    private Object getSchemaExample(String jsonSchema) {
        if (StringUtils.isEmpty(jsonSchema)) {
            return null;
        }
        try {
            Map<String, Object> schema = Json.mapper().readValue(jsonSchema, Map.class);
            Object example = schema.get("example");
            if (example != null) {
                return example;
            }
            Object examples = schema.get("examples");
            if (examples instanceof List && !((List<?>) examples).isEmpty()) {
                return ((List<?>) examples).get(0);
            }
            return null;
        } catch (Exception e) {
            return null;
        }
    }

    protected String toPythonLiteral(Object value) {
        if (value == null) {
            return "None";
        }
        if (value instanceof String) {
            return toPythonStringLiteral((String) value);
        }
        if (value instanceof Boolean) {
            return (Boolean) value ? "True" : "False";
        }
        if (value instanceof Number) {
            return value.toString();
        }
        if (value instanceof Map) {
            List<String> entries = new ArrayList<>();
            for (Map.Entry<?, ?> entry : ((Map<?, ?>) value).entrySet()) {
                entries.add(toPythonStringLiteral(String.valueOf(entry.getKey())) + ": " + toPythonLiteral(entry.getValue()));
            }
            return "{" + StringUtils.join(entries, ", ") + "}";
        }
        if (value instanceof Iterable) {
            List<String> items = new ArrayList<>();
            for (Object item : (Iterable<?>) value) {
                items.add(toPythonLiteral(item));
            }
            return "[" + StringUtils.join(items, ", ") + "]";
        }

        return toPythonStringLiteral(String.valueOf(value));
    }

    protected String toPythonStringLiteral(String value) {
        return PythonStringUtils.toPythonStringLiteral(value);
    }

    @Override
    public String sanitizeTag(String tag) {
        return sanitizeName(tag);
    }

    public String patternCorrection(String pattern) {
        if (StringUtils.isEmpty(pattern)) {
            return "";
        }
        // Java does not recognize starting and ending forward slashes and mode modifiers
        // It considers them as characters with no special meaning and tries to find them in the match string
        if (PERL_DELIMITER_PATTERN.matcher(pattern).matches()) {
            return pattern.substring(1, pattern.lastIndexOf('/'));
        }
        return pattern;
    }

    public void setPackageName(String packageName) {
        this.packageName = packageName;
        additionalProperties.put(CodegenConstants.PACKAGE_NAME, this.packageName);
    }

    @Override
    public String getTypeDeclaration(Schema p) {
        p = ModelUtils.unaliasSchema(openAPI, p);

        if (ModelUtils.isArraySchema(p)) {
            Schema inner = ModelUtils.getSchemaItems(p);
            return getSchemaType(p) + "[" + getCollectionItemTypeDeclaration(inner) + "]";
        } else if (ModelUtils.isMapSchema(p)) {
            Schema inner = ModelUtils.getAdditionalProperties(p);
            return getSchemaType(p) + "[str, " + getCollectionItemTypeDeclaration(inner) + "]";
        }

        String openAPIType = super.getSchemaType(p);
        
        if (openAPIType == null) {
            LOGGER.error("OpenAPI Type for {} is null. Default to UNKNOWN_OPENAPI_TYPE instead.", p.getName());
            openAPIType = "UNKNOWN_OPENAPI_TYPE";
        }

        if (typeMapping.containsKey(openAPIType)) {
            return typeMapping.get(openAPIType);
        }

        if (languageSpecificPrimitives.contains(openAPIType)) {
            return openAPIType;
        }

        return toModelName(openAPIType);
    }

    private String getCollectionItemTypeDeclaration(Schema inner) {
        String innerDeclaration = getTypeDeclaration(inner);
        if (Boolean.TRUE.equals(inner.getNullable())) {
            innerDeclaration = "Optional[" + innerDeclaration + "]";
        }
        return innerDeclaration;
    }

    @Override
    public String getSchemaType(Schema p) {
        String openAPIType = super.getSchemaType(p);
        String type;

        if (openAPIType == null) {
            LOGGER.error("OpenAPI Type for {} is null. Default to UNKNOWN_OPENAPI_TYPE instead.", p.getName());
            openAPIType = "UNKNOWN_OPENAPI_TYPE";
        }

        if (typeMapping.containsKey(openAPIType)) {
            type = typeMapping.get(openAPIType);
            if (type != null) {
                return type;
            }
        } else {
            type = openAPIType;
        }

        return toModelName(type);
    }

    @Override
    public String toModelName(String name) {
        // obtain the name from modelNameMapping directly if provided
        if (modelNameMapping.containsKey(name)) {
            return modelNameMapping.get(name);
        }

        // check if schema-mapping has a different model for this class, so we can use it
        // instead of the auto-generated one.
        if (schemaMapping.containsKey(name)) {
            return schemaMapping.get(name);
        }

        // memoization
        String origName = name;
        if (schemaKeyToModelNameCache.containsKey(origName)) {
            return schemaKeyToModelNameCache.get(origName);
        }

        String sanitizedName = sanitizeName(name); // FIXME: a parameter should not be assigned. Also declare the methods parameters as 'final'.
        // remove dollar sign
        sanitizedName = sanitizedName.replace("$", "");
        // remove whitespace
        sanitizedName = sanitizedName.replaceAll("\\s+", "");

        String nameWithPrefixSuffix = sanitizedName;
        if (!StringUtils.isEmpty(modelNamePrefix)) {
            // add '_' so that model name can be camelized correctly
            nameWithPrefixSuffix = modelNamePrefix + "_" + nameWithPrefixSuffix;
        }

        if (!StringUtils.isEmpty(modelNameSuffix)) {
            // add '_' so that model name can be camelized correctly
            nameWithPrefixSuffix = nameWithPrefixSuffix + "_" + modelNameSuffix;
        }

        // camelize the model name
        // phone_number => PhoneNumber
        String camelizedName = camelize(nameWithPrefixSuffix);

        // model name cannot use reserved keyword, e.g. return
        if (isReservedWord(camelizedName)) {
            String modelName = "Model" + camelizedName; // e.g. return => ModelReturn (after camelize)
            LOGGER.warn("{} (reserved word) cannot be used as model name. Renamed to {}", camelizedName, modelName);
            schemaKeyToModelNameCache.put(origName, modelName);
            return modelName;
        }

        // model name starts with number
        if (camelizedName.matches("^\\d.*")) {
            String modelName = "Model" + camelizedName; // e.g. return => ModelReturn (after camelize)
            LOGGER.warn("{} (model name starts with number) cannot be used as model name. Renamed to {}", camelizedName, modelName);
            schemaKeyToModelNameCache.put(origName, modelName);
            return modelName;
        }

        schemaKeyToModelNameCache.put(origName, camelizedName);
        return camelizedName;
    }

    @Override
    public String toModelFilename(String name) {
        // underscore the model file name
        // PhoneNumber => phone_number
        return underscore(dropDots(toModelName(name)));
    }

    @Override
    public String toModelTestFilename(String name) {
        return "test_" + toModelFilename(name);
    }

    @Override
    public String toApiFilename(String name) {
        // e.g. PhoneNumberApi.py => phone_number_api.py
        return underscore(toApiName(name));
    }

    @Override
    public String toApiTestFilename(String name) {
        return "test_" + toApiFilename(name);
    }

    @Override
    public String toApiName(String name) {
        return super.toApiName(name);
    }

    @Override
    public String toApiVarName(String name) {
        return underscore(toApiName(name));
    }

    protected static String dropDots(String str) {
        return str.replaceAll("\\.", "_");
    }

    @Override
    public GeneratorLanguage generatorLanguage() {
        return GeneratorLanguage.PYTHON;
    }

    @Override
    protected ImmutableMap.Builder<String, Mustache.Lambda> addMustacheLambdas() {
        return PythonStringUtils.addMustacheLambdas(super.addMustacheLambdas());
    }

    @Override
    public Map<String, ModelsMap> postProcessAllModels(Map<String, ModelsMap> objs) {
        final Map<String, ModelsMap> processed = super.postProcessAllModels(objs);

        for (Map.Entry<String, ModelsMap> entry : objs.entrySet()) {
            // create hash map of codegen model
            CodegenModel cm = ModelUtils.getModelByName(entry.getKey(), objs);
            codegenModelMap.put(cm.classname, ModelUtils.getModelByName(entry.getKey(), objs));
        }

        // create circular import
        for (String m : codegenModelMap.keySet()) {
            createImportMapOfSet(m, codegenModelMap);
        }

        if (generateScalarAnyOfAsUnion) {
            for (CodegenModel cm : codegenModelMap.values()) {
                if (isScalarAnyOf(cm)) {
                    scalarUnions.add(cm.classname);
                    cm.vendorExtensions.put(X_PY_SCALAR_UNION, true);
                }
            }
        }

        for (Map.Entry<String, ModelsMap> entry : processed.entrySet()) {
            entry.setValue(postProcessModelsMap(entry.getValue()));
        }

        // a scalar union value is the value itself, so (de)serialize it like a primitive rather than through
        // to_dict() and from_dict(). This runs after every model's typing, which imports the alias as a model.
        if (!scalarUnions.isEmpty()) {
            for (CodegenModel cm : codegenModelMap.values()) {
                for (List<CodegenProperty> vars : Arrays.asList(cm.vars, cm.allVars, cm.requiredVars,
                        cm.optionalVars, cm.readOnlyVars, cm.readWriteVars, cm.parentVars)) {
                    vars.forEach(this::markScalarUnionValues);
                }
                CodegenComposedSchemas composed = cm.getComposedSchemas();
                if (composed != null) {
                    for (List<CodegenProperty> members : Arrays.asList(composed.getOneOf(), composed.getAnyOf())) {
                        if (members != null) {
                            members.forEach(this::markScalarUnionValues);
                        }
                    }
                }
            }
        }

        return processed;
    }

    /**
     * An anyOf whose members are all enums or single values (strings, numbers, booleans, dates and UUIDs).
     * An object can match several anyOf members at once, which a Union of the members can't represent.
     */
    private boolean isScalarAnyOf(CodegenModel cm) {
        if (!ModelUtils.hasAnyOf(cm) || !cm.oneOf.isEmpty() || !cm.vars.isEmpty()
                || cm.getDiscriminator() != null || !StringUtils.isEmpty(cm.parent)) {
            return false;
        }
        return cm.getComposedSchemas().getAnyOf().stream().allMatch(member -> {
            if (member.isContainer || member.isFreeFormObject || member.isAnyType || member.isNull
                    || member.isBinary || member.isFile || member.isByteArray) {
                return false;
            }
            CodegenModel ref = codegenModelMap.get(member.dataType);
            if (ref != null) {
                return ref.isEnum;
            }
            return member.isString || member.isNumeric || member.isBoolean
                    || member.isDate || member.isDateTime || member.isUuid;
        });
    }

    private void markScalarUnionValues(CodegenProperty cp) {
        for (CodegenProperty p = cp; p != null; p = p.items) {
            if (!p.isContainer && scalarUnions.contains(p.dataType)) {
                p.isPrimitiveType = true;
                p.isModel = false;
                p.vendorExtensions.put(X_PY_SCALAR_UNION_VALUE, true);
            }
        }
    }

    private ModelsMap postProcessModelsMap(ModelsMap objs) {
        // process enum in models
        objs = postProcessModelsEnum(objs);

        // TODO: migrate almost (all?) everything to the `PythonImports` class.
        TreeSet<String> modelImports = new TreeSet<>();
        TreeSet<String> postponedModelImports = new TreeSet<>();

        for (ModelMap m : objs.getModels()) {
            TreeSet<String> exampleImports = new TreeSet<>();
            TreeSet<String> postponedExampleImports = new TreeSet<>();
            List<String> readOnlyFields = new ArrayList<>();
            hasModelsToImport = false;
            int property_count = 1;

            PythonImports moduleImports = new PythonImports();
            CodegenModel model = m.getModel();

            if (model.vendorExtensions.containsKey(X_PY_PREPROCESSES_INPUT_NAMES)) {
                moduleImports.add("collections.abc", "Mapping as _Mapping");
                moduleImports.add("typing", "cast as _cast");
            }
            if (model.vendorExtensions.containsKey(X_PY_VALIDATES_INPUT_NAMES)) {
                moduleImports.add(PYDANTIC, "model_validator as _model_validator");
                moduleImports.add(PYDANTIC,
                        "ModelWrapValidatorHandler as _ModelWrapValidatorHandler");
            }

            PydanticType pydantic = new PydanticType(
                    modelImports,
                    exampleImports,
                    postponedModelImports,
                    postponedExampleImports,
                    moduleImports,
                    model.classname
            );

            // handle null type in oneOf
            if (model.getComposedSchemas() != null && model.getComposedSchemas().getOneOf() != null
                    && !model.getComposedSchemas().getOneOf().isEmpty()) {
                int index = 0;
                List<CodegenProperty> oneOfs = model.getComposedSchemas().getOneOf();
                for (CodegenProperty oneOf : oneOfs) {
                    if ("none_type".equals(oneOf.dataType)) {
                        oneOfs.remove(index);
                        break; // return earlier assuming there's only 1 null type defined
                    }
                    index++;
                }
            }

            boolean scalarUnion = model.vendorExtensions.containsKey(X_PY_SCALAR_UNION);
            List<CodegenProperty> codegenProperties = null;
            if (hasOneOf(model)) {
                codegenProperties = model.getComposedSchemas().getOneOf();
                moduleImports.add("typing", "Any");
                moduleImports.add("typing", "List");
                moduleImports.add(PYDANTIC, "Field");
                moduleImports.add(PYDANTIC, "StrictStr");
                moduleImports.add(PYDANTIC, "ValidationError");
                moduleImports.add(PYDANTIC, "field_validator");
            } else if (scalarUnion) {
                codegenProperties = model.getComposedSchemas().getAnyOf();
                moduleImports.add("typing", "Union");
                moduleImports.add("typing_extensions", "Annotated");
                moduleImports.add(PYDANTIC, "Field");
            } else if (hasAnyOf(model)) {
                codegenProperties = model.getComposedSchemas().getAnyOf();
                moduleImports.add(PYDANTIC, "Field");
                moduleImports.add(PYDANTIC, "StrictStr");
                moduleImports.add(PYDANTIC, "ValidationError");
                moduleImports.add(PYDANTIC, "field_validator");
            } else { // typical model
                codegenProperties = model.vars;

                // if super class
                if (model.getDiscriminator() != null && model.getDiscriminator().getMappedModels() != null) {
                    moduleImports.add("typing", "Union");
                    moduleImports.add("importlib", "import_module");
                }
            }

            if (hasAllOf(model)) {
                for (CodegenProperty cp : model.allVars) {
                    if (!cp.isPrimitiveType || cp.isModel) {
                        if (cp.isArray || cp.isMap) { // if array or map
                            modelImports.add(cp.items.dataType);
                        } else { // if model
                            modelImports.add(cp.getDataType());
                        }
                    }
                }
            }

            // if model_generic.mustache is used
            if (model.oneOf.isEmpty() && model.anyOf.isEmpty() && !model.isEnum) {
                moduleImports.add("typing", "ClassVar");
                moduleImports.add("typing", "Dict");
                moduleImports.add("typing", "Any");
                if (this.disallowAdditionalPropertiesIfNotPresent || model.isAdditionalPropertiesTrue) {
                    moduleImports.add("typing", "List");
                }
            }

            // if pydantic model
            if (!model.isEnum && !scalarUnion) {
                moduleImports.add(PYDANTIC, "ConfigDict");
            }

            //loop through properties/schemas to set up typing, pydantic
            for (CodegenProperty cp : codegenProperties) {
                // is readOnly?
                if (cp.isReadOnly) {
                    readOnlyFields.add(cp.name);
                }

                if (cp.vendorExtensions.containsKey("x-python-not-string-enum-values")) {
                    moduleImports.add(PYDANTIC, "field_validator");
                }

                if (scalarUnion) {
                    cp.vendorExtensions.put(X_PY_UNION_MEMBER_TYPING, pydantic.getType(cp).asTypeConstraint(moduleImports));
                    continue;
                }

                String typing = pydantic.generatePythonType(cp);
                cp.vendorExtensions.put(X_PY_TYPING, typing);

                // setup x-py-name for each oneOf/anyOf schema
                if (hasOneOf(model)) {
                    cp.vendorExtensions.put(X_PY_NAME, String.format(Locale.ROOT, "oneof_schema_%d_validator", property_count++));
                } else if (hasAnyOf(model)) {
                    cp.vendorExtensions.put(X_PY_NAME, String.format(Locale.ROOT, "anyof_schema_%d_validator", property_count++));
                }
            }

            // add parent model to import
            if (!StringUtils.isEmpty(model.parent)) {
                modelImports.add(model.parent);
            } else if (!model.isEnum && !scalarUnion) {
                moduleImports.add(PYDANTIC, "BaseModel");
            }

            // set enum type in extensions and update `name` in enumVars
            if (model.isEnum) {
                for (EnumVarMap enumVars : getEnumVars(model.getAllowableValues())) {
                    if (enumVars.isString()) {
                        model.vendorExtensions.putIfAbsent(X_PY_ENUM_TYPE, "str");
                        // Do not overwrite the variable name if already set through x-enum-varnames
                        if (model.vendorExtensions.get(X_ENUM_VARNAMES) == null) {
                            enumVars.setEnumName(toEnumVariableName((String) enumVars.getEnumValue(), "str"));
                        }
                    } else {
                        model.vendorExtensions.putIfAbsent(X_PY_ENUM_TYPE, "int");
                        // Do not overwrite the variable name if already set through x-enum-varnames
                        if (model.vendorExtensions.get(X_ENUM_VARNAMES) == null) {
                            enumVars.setEnumName(toEnumVariableName((String) enumVars.getEnumValue(), "int"));
                        }
                    }
                }
            }

            // set the extensions if the key is absent
            model.getVendorExtensions().putIfAbsent(X_PY_READONLY, readOnlyFields);

            // remove the items of postponedModelImports in modelImports to avoid circular imports error
            if (!modelImports.isEmpty() && !postponedModelImports.isEmpty()) {
                modelImports.removeAll(postponedModelImports);
            }

            // import models one by one
            if (!modelImports.isEmpty()) {
                Set<String> modelsToImport = new TreeSet<>();
                for (String modelImport : modelImports) {
                    if (modelImport.equals(model.classname)) {
                        // skip self import
                        continue;
                    }
                    modelsToImport.add("from " + packageName + ".models." + underscore(modelImport) + " import " + modelImport);
                }

                if (!modelsToImport.isEmpty()) {
                    model.getVendorExtensions().putIfAbsent(X_PY_MODEL_IMPORTS, modelsToImport);
                }
            }

            if (!moduleImports.isEmpty()) {
                model.getVendorExtensions().putIfAbsent(X_PY_OTHER_IMPORTS, moduleImports.exports());
            }


            if (!postponedModelImports.isEmpty()) {
                Set<String> modelsToImport = new TreeSet<>();
                for (String modelImport : postponedModelImports) {
                    if (modelImport.equals(model.classname)) {
                        // skip self import
                        continue;
                    }
                    modelsToImport.add("from " + packageName + ".models." + underscore(modelImport) + " import " + modelImport);
                }

                model.getVendorExtensions().putIfAbsent(X_PY_POSTPONED_MODEL_IMPORTS, modelsToImport);
            }
        }

        return objs;
    }


    /*
     * Gets the pydantic type given a Codegen Property
     *
     * @param cp codegen property
     * @param modelImports model imports
     * @param exampleImports example imports
     * @param postponedModelImports postponed model imports
     * @param postponedExampleImports postponed example imports
     * @param classname class name
     * @return pydantic type
     *
     */
    private PythonType getPydanticType(CodegenProperty cp,
                                       Set<String> modelImports,
                                       Set<String> exampleImports,
                                       Set<String> postponedModelImports,
                                       Set<String> postponedExampleImports,
                                       PythonImports moduleImports,
                                       String classname) {
        PydanticType pt = new PydanticType(
                modelImports,
                exampleImports,
                postponedModelImports,
                postponedExampleImports,
                moduleImports,
                classname
        );

        return pt.getType(cp);
    }

    public void setMapNumberTo(String mapNumberTo) {
        if (SUPPORTED_NUMBER_MAPPINGS.contains(mapNumberTo)) {
            this.mapNumberTo = mapNumberTo;
        } else {
            throw new IllegalArgumentException(String.format(Locale.ROOT, "mapNumberTo supports %s", SUPPORTED_NUMBER_MAPPINGS));
        }
    }

    public String toEnumVariableName(String name, String datatype) {
        name = name.replace(".", "_DOT_");

        if ("int".equals(datatype)) {
            return "NUMBER_" + name.replace("-", "MINUS_");
        }

        // remove quote e.g. 'abc' => abc
        if (name.startsWith("'") && name.endsWith("'")) {
            name = name.substring(1, name.length() - 1);
        }

        if (name.length() == 0) {
            return "EMPTY";
        }

        if (" ".equals(name)) {
            return "SPACE";
        }

        if ("_".equals(name)) {
            return "UNDERSCORE";
        }

        if (reservedWords.contains(name)) {
            name = name.toUpperCase(Locale.ROOT);
        } else if (((CharSequence) name).chars().anyMatch(character -> specialCharReplacements.keySet().contains(String.valueOf((char) character)))) {
            name = underscore(escape(name, specialCharReplacements, Collections.singletonList("_"), "_")).toUpperCase(Locale.ROOT);
        } else {
            name = name.toUpperCase(Locale.ROOT);
        }

        name = name.replace(" ", "_");
        name = name.replaceFirst("^_", "");
        name = name.replaceFirst("_$", "");

        if (name.matches("\\d.*")) {
            name = "ENUM_" + name.toUpperCase(Locale.ROOT);
        }

        return name;
    }

    /**
     * Update circularImports with the model name (key) and its imports gathered recursively
     *
     * @param modelName       model name
     * @param codegenModelMap a map of CodegenModel
     */
    void createImportMapOfSet(String modelName, Map<String, CodegenModel> codegenModelMap) {
        HashSet<String> imports = new HashSet<>();
        circularImports.put(modelName, imports);

        CodegenModel cm = codegenModelMap.get(modelName);

        if (cm == null) {
            LOGGER.warn("Failed to lookup model in createImportMapOfSet: " + modelName);
            return;
        }

        List<CodegenProperty> codegenProperties = null;
        if (hasOneOf(cm)) {
            codegenProperties = cm.getComposedSchemas().getOneOf();
        } else if (hasAnyOf(cm)) {
            codegenProperties = cm.getComposedSchemas().getAnyOf();
        } else { // typical model
            codegenProperties = cm.vars;
        }

        for (CodegenProperty cp : codegenProperties) {
            String modelNameFromDataType = getModelNameFromDataType(cp);
            if (modelNameFromDataType != null) { // model
                imports.add(modelNameFromDataType); // update import
                // go through properties or sub-schemas of the model recursively to identify more (model) import if any
                updateImportsFromCodegenModel(modelNameFromDataType, codegenModelMap.get(modelNameFromDataType), imports);
            }
        }
    }

    /**
     * Returns the model name (if any) from data type of codegen property.
     * Returns null if it's not a model.
     *
     * @param cp Codegen property
     * @return model name
     */
    private String getModelNameFromDataType(CodegenProperty cp) {
        if (cp.isArray) {
            return getModelNameFromDataType(cp.items);
        } else if (cp.isMap) {
            return getModelNameFromDataType(cp.items);
        } else if (!cp.isPrimitiveType || cp.isModel) {
            return cp.getDataType();
        } else {
            return null;
        }
    }

    /**
     * Update set of imports from codegen model recursively
     *
     * @param modelName model name
     * @param cm        codegen model
     * @param imports   set of imports
     */
    public void updateImportsFromCodegenModel(String modelName, CodegenModel cm, Set<String> imports) {
        if (cm == null) {
            LOGGER.warn("Failed to lookup model in createImportMapOfSet " + modelName);
            return;
        }

        List<CodegenProperty> codegenProperties = null;
        if (hasOneOf(cm)) {
            codegenProperties = cm.getComposedSchemas().getOneOf();
        } else if (hasAnyOf(cm)) {
            codegenProperties = cm.getComposedSchemas().getAnyOf();
        } else { // typical model
            codegenProperties = cm.vars;
        }

        for (CodegenProperty cp : codegenProperties) {
            String modelNameFromDataType = getModelNameFromDataType(cp);
            if (modelNameFromDataType != null) { // model
                if (modelName.equals(modelNameFromDataType)) { // self referencing
                    continue;
                } else if (imports.contains(modelNameFromDataType)) { // circular import
                    continue;
                } else {
                    imports.add(modelNameFromDataType); // update import
                    // go through properties of the model recursively to identify more (model) import if any
                    updateImportsFromCodegenModel(modelNameFromDataType, codegenModelMap.get(modelNameFromDataType), imports);
                }
            }
        }
    }

    @Override
    public OperationsMap postProcessOperationsWithModels(OperationsMap objs, List<ModelMap> allModels) {
        objs.setImports(postProcessOperationsAndBuildImports(objs.getOperations()));
        return objs;
    }

    @Override
    public WebhooksMap postProcessWebhooksWithModels(WebhooksMap objs, List<ModelMap> allModels) {
        objs.setImports(postProcessOperationsAndBuildImports(objs.getWebhooks()));
        return objs;
    }

    protected List<Map<String, String>> postProcessOperationsAndBuildImports(OperationMap objectMap) {
        hasModelsToImport = false;

        TreeSet<String> modelImports = new TreeSet<>();
        TreeSet<String> postponedModelImports = new TreeSet<>();
        PythonImports moduleImports = new PythonImports();

        List<CodegenOperation> operations = objectMap.getOperation();

        for (CodegenOperation operation : operations) {
            TreeSet<String> exampleImports = new TreeSet<>(); // import for each operation to be show in sample code
            TreeSet<String> postponedExampleImports = new TreeSet<>(); // import for each operation to be show in sample code
            List<CodegenParameter> params = operation.allParams;

            for (CodegenParameter cp : params) {
                PydanticType pydantic = getPydanticParameterType(
                        cp,
                        modelImports,
                        exampleImports,
                        postponedModelImports,
                        postponedExampleImports,
                        moduleImports,
                        null
                );
                String typing = pydantic.generatePythonType(cp);
                cp.vendorExtensions.put(X_PY_TYPING, typing);
            }

            // update typing import for operation return type
            if (!StringUtils.isEmpty(operation.returnType)) {
                // Not interested in the result, only in the update of the imports
                getPydanticType(
                        operation.returnProperty,
                        modelImports,
                        exampleImports,
                        postponedModelImports,
                        postponedExampleImports,
                        moduleImports,
                        null
                );
            }

            // update typing import for operation responses type
            // only python-fastapi needs this at the moment
            if (this instanceof PythonFastAPIServerCodegen) {
                for (CodegenResponse response : operation.responses) {
                    // Not interested in the result, only in the update of the imports
                    getPydanticType(
                            response.returnProperty,
                            modelImports,
                            exampleImports,
                            postponedModelImports,
                            postponedExampleImports,
                            moduleImports,
                            null
                    );
                }
            }

            // add import for code samples
            // import models one by one
            if (!exampleImports.isEmpty()) {
                List<String> imports = new ArrayList<>();
                for (String exampleImport : exampleImports) {
                    imports.add("from " + packageName + ".models." + underscore(exampleImport) + " import " + exampleImport);
                }
                operation.vendorExtensions.put(X_PY_EXAMPLE_IMPORT, imports);
            }

            if (!postponedExampleImports.isEmpty()) {
                List<String> imports = new ArrayList<>();
                for (String exampleImport : postponedExampleImports) {
                    imports.add("from " + packageName + ".models." + underscore(exampleImport) + " import "
                            + exampleImport);
                }
                operation.vendorExtensions.put(X_PY_EXAMPLE_IMPORT, imports);
            }

            // Remove constant params from allParams list and add to constantParams
            handleConstantParams(operation);
        }

        List<Map<String, String>> newImports = new ArrayList<>();

        for (String importLine : moduleImports.exports()) {
            Map<String, String> item = new HashMap<>();
            item.put("import", importLine);
            newImports.add(item);
        }

        // import models one by one
        if (!modelImports.isEmpty()) {
            for (String modelImport : modelImports) {
                Map<String, String> item = new HashMap<>();
                item.put("import", "from " + packageName + ".models." + underscore(modelImport) + " import " + modelImport);
                newImports.add(item);
            }
        }

        if (!postponedModelImports.isEmpty()) {
            for (String modelImport : postponedModelImports) {
                Map<String, String> item = new HashMap<>();
                item.put("import", "from " + packageName + ".models." + underscore(modelImport) + " import " + modelImport);
                newImports.add(item);
            }
        }

        return newImports;
    }

    protected PydanticType getPydanticParameterType(CodegenParameter parameter,
                                                    Set<String> modelImports,
                                                    Set<String> exampleImports,
                                                    Set<String> postponedModelImports,
                                                    Set<String> postponedExampleImports,
                                                    PythonImports moduleImports,
                                                    String classname) {
        return new PydanticType(
                modelImports,
                exampleImports,
                postponedModelImports,
                postponedExampleImports,
                moduleImports,
                classname
        );
    }


    @Override
    public void postProcessParameter(CodegenParameter parameter) {
        postProcessPattern(parameter.pattern, parameter.vendorExtensions);
    }

    @Override
    public void postProcessModelProperty(CodegenModel model, CodegenProperty property) {
        property.vendorExtensions.put(
                X_PY_WIRE_NAME_LITERAL,
                toPythonStringLiteral(property.baseName));
        postProcessPattern(property.pattern, property.vendorExtensions);

        if (property.isArray) {
            postProcessPattern(property.items.pattern, property.items.vendorExtensions);
        }
    }

    /*
     * The OpenAPI pattern spec follows the Perl convention and style of modifiers. Python
     * does not support this in as natural a way so it needs to convert it. See
     * https://docs.python.org/2/howto/regex.html#compilation-flags for details.
     *
     * @param pattern (the String pattern to convert from python to Perl convention)
     * @param vendorExtensions (list of custom x-* properties for extra functionality-see https://swagger.io/docs/specification/openapi-extensions/)
     * @return void
     * @throws IllegalArgumentException if pattern does not follow the Perl /pattern/modifiers convention
     *
     * Includes fix for issue #6675
     */
    public void postProcessPattern(String pattern, Map<String, Object> vendorExtensions) {
        if (pattern != null) {
            pattern = addRegularExpressionDelimiter(pattern);
            int i = pattern.lastIndexOf('/');

            // TODO update the check below follow python convention
            //Must follow Perl /pattern/modifiers convention
            if (pattern.charAt(0) != '/' || i < 2) {
                throw new IllegalArgumentException("Pattern must follow the Perl "
                        + "/pattern/modifiers convention. " + pattern + " is not valid.");
            }

            String regex = pattern.substring(1, i).replace("'", "\\'");
            List<String> modifiers = new ArrayList<String>();

            for (char c : pattern.substring(i).toCharArray()) {
                if (regexModifiers.containsKey(c)) {
                    String modifier = regexModifiers.get(c);
                    modifiers.add(modifier);
                }
            }

            vendorExtensions.put(X_REGEX, escapeUnescapedDoubleQuotes(regex));
            vendorExtensions.put(X_PATTERN, escapeUnescapedDoubleQuotes(pattern));
            vendorExtensions.put(X_MODIFIERS, modifiers);
        }
    }

    private static String escapeUnescapedDoubleQuotes(String value) {
        StringBuilder escaped = new StringBuilder(value.length());
        int backslashes = 0;
        for (int index = 0; index < value.length(); index++) {
            char current = value.charAt(index);
            // A quote after an odd number of backslashes is already escaped in a raw Python string.
            if (current == '"' && backslashes % 2 == 0) {
                escaped.append('\\');
            }
            escaped.append(current);
            backslashes = current == '\\' ? backslashes + 1 : 0;
        }
        return escaped.toString();
    }

    @Override
    public String addRegularExpressionDelimiter(String pattern) {
        if (StringUtils.isEmpty(pattern)) {
            return pattern;
        }

        if (!PERL_DELIMITER_PATTERN.matcher(pattern).matches()) {
            // Escape each '/' only when preceded by an even number of backslashes.
            return "/" + pattern.replaceAll("((?<!\\\\)(?:\\\\\\\\)*)/", "$1\\\\/") + "/";
        }

        return pattern;
    }

    @Override
    public ModelsMap postProcessModels(ModelsMap objs) {
        // process enum in models
        return postProcessModelsEnum(objs);
    }

    @Override
    public String toEnumVarName(String name, String datatype) {
        if ("int".equals(datatype) || "float".equals(datatype)) {
            return name;
        } else {
            return "\'" + name + "\'";
        }
    }

    @Override
    public String toEnumValue(String value, String datatype) {
        if ("int".equals(datatype) || "float".equals(datatype)) {
            return value;
        } else {
            return "'" + escapeTextInSingleQuotes(value) + "'";
        }
    }

    @Override
    public String toEnumDefaultValue(CodegenProperty property, String value) {
        if (property.isEnumRef) {
            // Determine if it's a string by checking if the value has already been encapsulated in single quotes.
            String dataType = (value.startsWith("'") && value.endsWith("'")) ? "string" : "int";
            // If the property is an enum reference, then use the fully qualified name with the data type.
            return property.dataType + "." + toEnumVariableName(value, dataType);
        }
        return value;
    }

    /**
     * checks if the data should be classified as "string" in enum
     * e.g. double in C# needs to be double-quoted (e.g. "2.8") by treating it as a string
     * In the future, we may rename this function to "isEnumString"
     *
     * @param dataType data type
     * @return true if it's a enum string
     */
    @Override
    public boolean isDataTypeString(String dataType) {
        return "str".equals(dataType);
    }

    /* The definition for a Python type.
     *
     * This encapsulate all the type definition: the actual type, and potentially:
     *
     * * its type parameters if the actual type is a generic type
     * * the additional constraints on the type
     * * the additional annotations to give extra information about the type (description, alias, etc.)
     * * a default value for the variable associated with the type
     */
    class PythonType {
        private String type;
        private List<PythonType> typeParams;
        private Map<String, Object> annotations;
        private Map<String, Object> constraints;

        private String defaultValue;

        public PythonType() {
            this(null);
        }

        public PythonType(String type) {
            this.setType(type);
            this.defaultValue = null;
            this.typeParams = new ArrayList<>();
            this.annotations = new HashMap<>();
            this.constraints = new HashMap<>();
        }

        public PythonType setType(String type) {
            this.type = type;
            return this;
        }

        public PythonType setDefaultValue(boolean value) {
            if (value) {
                defaultValue = "True";
            } else {
                defaultValue = "False";
            }
            return this;
        }

        public PythonType setDefaultValue(Object value) {
            defaultValue = value.toString();
            return this;
        }

        public PythonType constrain(String name, String value) {
            return constrain(name, value, true);
        }

        public PythonType constrain(String name, String value, boolean quote) {
            if (quote) {
                // TODO:jon proper quoting
                value = "\"" + value + "\"";
            }
            constraints.put(name, value);
            return this;
        }

        public PythonType constrain(String name, boolean value) {
            if (value) {
                constraints.put(name, "True");
            } else {
                constraints.put(name, "False");
            }
            return this;
        }

        public PythonType constrain(String name, Object value) {
            constraints.put(name, value);
            return this;
        }

        /* Annotate a field with extra information.
         *
         * Annotation are made to add extra information about a field.
         *
         * If the information you need to add is a type constraint (to make the
         * type more specific), use `constrain` instead.
         */
        public PythonType annotate(String name, String value) {
            return annotate(name, value, true);
        }

        public PythonType annotate(String name, String value, boolean quote) {
            if (quote) {
                // TODO:jon proper quoting
                value = "\"" + value + "\"";
            }
            annotations.put(name, value);
            return this;
        }

        public PythonType annotate(String name, boolean value) {
            if (value) {
                annotations.put(name, "True");
            } else {
                annotations.put(name, "False");
            }
            return this;
        }

        public PythonType annotate(String name, Object value) {
            annotations.put(name, value);
            return this;
        }

        /* A "type param" is the parameter to a generic type (the `str` in `list[str]`).
         *
         * A Python type can have multiple type parameters: it assumes the
         * Python type on which the type parameter is added to is a generic
         * type.
         *
         * Type parameters can be as simple or as complex as needed. They are just
         * another list of `PythonType`.
         */
        public PythonType addTypeParam(PythonType typeParam) {
            this.typeParams.add(typeParam);
            return this;
        }

        /* The left-hand side of:
         *
         *      my_field: TypeConstraint = TypeAnnotations
         *
         *  A "type constraint" is a Python / Pydantic type, potentially
         *  annotated with extra constraints, such as "less than", "maximum
         *  number of items", etc.
         *
         *  The Python / Pydantic type can be as expressive as needed:
         *
         *  - it could simply be `str`
         *  - or something more complex like `Optional[List[Dict[str, List[int]]]]`.
         *
         *  Note that the default value (if available) and/or the metadata about
         *  the field / variable being defined are *not* part of the
         *  constraints but part of the "type value".
         */
        public String asTypeConstraint(PythonImports imports) {
            return asTypeConstraint(imports, false);
        }

        /* Generate the Python type, constraints + annotations
         *
         * This should be mostly used to build the type definition for a
         * function/method parameter, such as :
         *
         *      def f(my_param: TypeConstrainWithAnnotations):
         *          ...
         *
         *  Note that the default value is not managed here, but directly in
         *  the Mustache template.
         */
        public String asTypeConstraintWithAnnotations(PythonImports imports) {
            return asTypeConstraint(imports, true);
        }

        private String asTypeConstraint(PythonImports imports, boolean withAnnotations) {
            String typeParam = "";
            if (this.typeParams.size() > 0) {
                List<String> types = new ArrayList<>();
                for (PythonType t : this.typeParams) {
                    types.add(t.asTypeConstraint(imports));
                }
                typeParam = "[" + StringUtils.join(types, ", ") + "]";
            }

            String currentType = this.type + typeParam;


            // Build the parameters for the `Field`, possibly associated with
            // the type definition.
            // There can be no constraints nor annotations, in which case we
            // simply won't build a Field object.
            List<String> fieldParams = new ArrayList<>();
            for (Map.Entry<String, Object> entry : this.constraints.entrySet()) {
                String ans = entry.getKey() + "=";
                ans += entry.getValue().toString();
                fieldParams.add(ans);
            }

            if (withAnnotations) {
                for (Map.Entry<String, Object> entry : this.annotations.entrySet()) {
                    String ans = entry.getKey() + "=";
                    ans += entry.getValue().toString();
                    fieldParams.add(ans);
                }
            }

            if (fieldParams.size() > 0) {
                imports.add(PYDANTIC, "Field");
                imports.add("typing_extensions", "Annotated");
                currentType = "Annotated[" + currentType + ", Field(" + StringUtils.join(fieldParams, ", ") + ")]";
            }

            return currentType;
        }

        /* The right-hand side of:
         *
         *      my_field: TypeConstraint = TypeValue
         *
         *  A "type value" is either:
         *
         *  * The default value of a field, if no other information is available
         *  * A Pydantic `Field`, containing potentially the default value,
         *    plus all the extra metadata that defines what a field is (description, alias, etc.).
         *
         *  Constraints on the type are *not* part of the "type value", but are part of the "type constraints".
         */
        @Nullable
        public String asTypeValue(PythonImports imports) {
            String defaultValue = this.defaultValue;

            if (this.annotations.size() > 0) {
                String typeValue = "";

                List<String> ants = new ArrayList<>();

                if (defaultValue != null) {
                    // Keep the default value first, if possible.
                    ants.add("default=" + defaultValue);
                }

                for (Map.Entry<String, Object> entry : this.annotations.entrySet()) {
                    String ans = entry.getKey() + "=";
                    ans += entry.getValue().toString();
                    ants.add(ans);
                }

                imports.add(PYDANTIC, "Field");
                typeValue = "Field(" + StringUtils.join(ants, ", ") + ")";
                return typeValue;
            }

            return defaultValue;
        }
    }

    /* Track the list of resources to imports from where.
     *
     * PythonImports are tracked as a set of modules to import from, and actual
     * resources (classes, functions, etc.) to import.
     *
     * The same resource can be safely "imported" many times from the same
     * module; during the rendering of the actual Python imports, duplicated
     * entries will be automatically removed.
     *
     * */
    protected class PythonImports {
        private Map<String, Set<String>> imports;

        public PythonImports() {
            imports = new HashMap<>();
        }

        /* Add a new import:
         *
         *      from $from import $what
         *
         */
        private void add(String from, String what) {
            // Fetch the set of all the objects already imported from `from` (if any).
            Set<String> allImportsFrom = imports.get(from);
            if (allImportsFrom == null) {
                allImportsFrom = new TreeSet<>();
            }
            // Just one more thing to import from `from`.
            allImportsFrom.add(what);
            imports.put(from, allImportsFrom);
        }

        /* Export a list of import statements as:
         *
         *      from $from import $what
         *
         */
        public Set<String> exports() {
            Set<String> results = new TreeSet<>();

            for (Map.Entry<String, Set<String>> entry : imports.entrySet()) {
                String importLine = String.format(
                        Locale.ROOT, "from %s import %s",
                        entry.getKey(), StringUtils.join(entry.getValue(), ", "));
                results.add(importLine);
            }

            return results;
        }

        public boolean isEmpty() {
            return imports.isEmpty();
        }
    }

    protected class PydanticType {

        protected static final String TYPING = "typing";

        protected static final String DECIMAL = "Decimal";

        protected Set<String> modelImports;
        protected Set<String> exampleImports;
        protected Set<String> postponedModelImports;
        protected Set<String> postponedExampleImports;
        protected PythonImports moduleImports;
        protected String classname;

        public PydanticType(
                Set<String> modelImports,
                Set<String> exampleImports,
                Set<String> postponedModelImports,
                Set<String> postponedExampleImports,
                PythonImports moduleImports,
                String classname
        ) {
            this.modelImports = modelImports;
            this.exampleImports = exampleImports;
            this.postponedModelImports = postponedModelImports;
            this.postponedExampleImports = postponedExampleImports;
            this.moduleImports = moduleImports;
            this.classname = classname;
        }

        protected PythonType arrayType(IJsonSchemaValidationProperties cp) {
            PythonType pt = new PythonType();
            ConstraintApplier.applyConstraints(cp, pt, ConstraintType.ARRAY);
            if (cp.getUniqueItems()) {
                // A unique "array" is a set
                // TODO: pydantic v2: Pydantic suggest to convert this to a set, but this has some implications:
                // https://github.com/pydantic/pydantic-core/issues/296
                // Also, having a set instead of list creates complications:
                // random JSON serialization order, unable to easily serialize
                // to JSON, etc.
                //pt.setType("Set");
                //moduleImports.add("typing", "Set");
                pt.setType("List");
                moduleImports.add(TYPING, "List");
            } else {
                pt.setType("List");
                moduleImports.add(TYPING, "List");
            }
            pt.addTypeParam(collectionItemType(cp.getItems()));
            return pt;
        }

        protected PythonType collectionItemType(CodegenProperty itemCp) {
            PythonType itemPt = getType(itemCp);
            if (itemCp != null && !itemPt.type.equals("Any") && itemCp.isNullable) {
                moduleImports.add(TYPING, "Optional");
                PythonType opt = new PythonType("Optional");
                opt.addTypeParam(itemPt);
                itemPt = opt;
            }
            return itemPt;
        }

        protected PythonType stringType(IJsonSchemaValidationProperties cp) {

            if (cp.getHasValidation()) {
                PythonType pt = new PythonType("str");

                // e.g. constr(regex=r'/[a-z]/i', strict=True)
                pt.constrain("strict", true);
                ConstraintApplier.applyConstraints(cp, pt, ConstraintType.STRING);

                if (cp.getPattern() != null) {
                    moduleImports.add(PYDANTIC, "field_validator");
                    // use validator instead as regex doesn't support flags, e.g. IGNORECASE
                    //fieldCustomization.add(Locale.ROOT, String.format(Locale.ROOT, "regex=r'%s'", cp.getPattern()));
                }
                return pt;
            } else {
                if ("password".equals(cp.getFormat())) { // TODO avoid using format, use `is` boolean flag instead
                    moduleImports.add(PYDANTIC, "SecretStr");
                    return new PythonType("SecretStr");
                } else {
                    moduleImports.add(PYDANTIC, "StrictStr");
                    return new PythonType("StrictStr");
                }
            }
        }

        protected PythonType mapType(IJsonSchemaValidationProperties cp) {
            moduleImports.add(TYPING, "Dict");
            PythonType pt = new PythonType("Dict");
            pt.addTypeParam(new PythonType("str"));
            pt.addTypeParam(collectionItemType(cp.getItems()));
            return pt;
        }

        protected PythonType numberType(IJsonSchemaValidationProperties cp) {
            if (cp.getHasValidation()) {
                PythonType floatt = new PythonType("float");
                PythonType intt = new PythonType("int");

                ConstraintApplier.applyConstraints(cp, floatt, ConstraintType.NUMBER);
                ConstraintApplier.applyConstraints(cp, intt, ConstraintType.ROUNDED_NUMBER);

                if ("Union[StrictFloat, StrictInt]".equals(mapNumberTo)) {
                    floatt.constrain("strict", true);
                    intt.constrain("strict", true);

                    moduleImports.add(TYPING, "Union");
                    PythonType pt = new PythonType("Union");
                    pt.addTypeParam(floatt);
                    pt.addTypeParam(intt);
                    return pt;
                } else if ("StrictFloat".equals(mapNumberTo)) {
                    floatt.constrain("strict", true);
                    return floatt;
                } else if (DECIMAL.equals(mapNumberTo)) {
                    return decimalType(cp);
                } else { // float
                    return floatt;
                }
            } else {
                if ("Union[StrictFloat, StrictInt]".equals(mapNumberTo)) {
                    moduleImports.add(TYPING, "Union");
                    moduleImports.add(PYDANTIC, "StrictFloat");
                    moduleImports.add(PYDANTIC, "StrictInt");
                    PythonType pt = new PythonType("Union");
                    pt.addTypeParam(new PythonType("StrictFloat"));
                    pt.addTypeParam(new PythonType("StrictInt"));
                    return pt;
                } else if ("StrictFloat".equals(mapNumberTo)) {
                    moduleImports.add(PYDANTIC, "StrictFloat");
                    return new PythonType("StrictFloat");
                } else if (DECIMAL.equals(mapNumberTo)) {
                    moduleImports.add("decimal", DECIMAL);
                    return new PythonType(DECIMAL);
                } else {
                    return new PythonType("float");
                }
            }
        }

        protected PythonType intType(IJsonSchemaValidationProperties cp) {
            if (cp.getHasValidation()) {
                PythonType pt = new PythonType("int");
                // e.g. conint(ge=10, le=100, strict=True)
                pt.constrain("strict", true);
                ConstraintApplier.applyConstraints(cp, pt, ConstraintType.NUMBER);
                return pt;
            } else {
                moduleImports.add(PYDANTIC, "StrictInt");
                return new PythonType("StrictInt");
            }
        }

        protected PythonType binaryType(IJsonSchemaValidationProperties cp) {
            if (cp.getHasValidation()) {
                PythonType bytest = new PythonType("bytes");
                PythonType strt = new PythonType("str");

                // e.g. conbytes(min_length=2, max_length=10)
                bytest.constrain("strict", true);
                strt.constrain("strict", true);
                ConstraintApplier.applyConstraints(cp, bytest, ConstraintType.BINARY);
                ConstraintApplier.applyConstraints(cp, strt, ConstraintType.BINARY);
                if (cp.getPattern() != null) {
                    moduleImports.add(PYDANTIC, "field_validator");
                    // use validator instead as regex doesn't support flags, e.g. IGNORECASE
                    //fieldCustomization.add(Locale.ROOT, String.format(Locale.ROOT, "regex=r'%s'", cp.getPattern()));
                }

                moduleImports.add(TYPING, "Union");

                PythonType pt = new PythonType("Union");
                pt.addTypeParam(bytest);
                pt.addTypeParam(strt);

                if (cp.getIsBinary()) {
                    moduleImports.add(TYPING, "Tuple");

                    PythonType tt = new PythonType("Tuple");
                    // this string is a filename, not a validated value
                    tt.addTypeParam(new PythonType("str"));
                    tt.addTypeParam(bytest);

                    pt.addTypeParam(tt);
                }

                return pt;
            } else {
                // same as above which has validation
                moduleImports.add(PYDANTIC, "StrictBytes");
                moduleImports.add(PYDANTIC, "StrictStr");
                moduleImports.add(TYPING, "Union");

                PythonType pt = new PythonType("Union");
                pt.addTypeParam(new PythonType("StrictBytes"));
                pt.addTypeParam(new PythonType("StrictStr"));

                if (cp.getIsBinary()) {
                    moduleImports.add(TYPING, "Tuple");

                    PythonType tt = new PythonType("Tuple");
                    tt.addTypeParam(new PythonType("StrictStr"));
                    tt.addTypeParam(new PythonType("StrictBytes"));

                    pt.addTypeParam(tt);
                }

                return pt;
            }
        }

        protected PythonType boolType(IJsonSchemaValidationProperties cp) {
            moduleImports.add(PYDANTIC, "StrictBool");
            return new PythonType("StrictBool");
        }

        protected PythonType decimalType(IJsonSchemaValidationProperties cp) {
            PythonType pt = new PythonType(DECIMAL);
            moduleImports.add("decimal", DECIMAL);

            if (cp.getHasValidation()) {
                // e.g. condecimal(ge=10, le=100, strict=True)
                pt.constrain("strict", true);
                ConstraintApplier.applyConstraints(cp, pt, ConstraintType.NUMBER);
            }

            return pt;
        }

        protected PythonType anyType(IJsonSchemaValidationProperties cp) {
            moduleImports.add(TYPING, "Any");
            return new PythonType("Any");
        }

        protected PythonType dateType(IJsonSchemaValidationProperties cp) {
            if (cp.getIsDate()) {
                moduleImports.add("datetime", "date");
            }
            if (cp.getIsDateTime()) {
                moduleImports.add("datetime", "datetime");
            }

            return new PythonType(cp.getDataType());
        }

        protected PythonType uuidType(IJsonSchemaValidationProperties cp) {
            moduleImports.add("uuid", "UUID");
            return new PythonType("UUID");
        }

        protected PythonType modelType(IJsonSchemaValidationProperties cp) {
            // add model prefix
            hasModelsToImport = true;
            modelImports.add(cp.getDataType());
            exampleImports.add(cp.getDataType());
            return new PythonType(cp.getDataType());
        }

        protected PythonType fromCommon(IJsonSchemaValidationProperties cp) {
            if (cp == null) {
                // if codegen property (e.g. map/dict of undefined type) is null, default to string
                LOGGER.warn("Codegen property is null (e.g. map/dict of undefined type). Default to typing.Any.");
                moduleImports.add(TYPING, "Any");
                return new PythonType("Any");
            }

            if (cp.getIsEnum()) {
                moduleImports.add(PYDANTIC, "field_validator");
            }

            if (cp.getPattern() != null) {
                moduleImports.add(PYDANTIC, "field_validator");
            }

            if (cp.getIsArray()) {
                return arrayType(cp);
            } else if (cp.getIsMap() || cp.getIsFreeFormObject()) {
                return mapType(cp);
            } else if (cp.getIsUuid()) {
                return uuidType(cp);
            } else if (cp.getIsString()) {
                return stringType(cp);
            } else if (cp.getIsNumber() || cp.getIsFloat() || cp.getIsDouble()) {
                return numberType(cp);
            } else if (cp.getIsInteger() || cp.getIsLong() || cp.getIsShort() || cp.getIsUnboundedInteger()) {
                return intType(cp);
            } else if (cp.getIsBinary() || cp.getIsByteArray()) {
                return binaryType(cp);
            } else if (cp.getIsBoolean()) {
                return boolType(cp);
            } else if (cp.getIsDecimal()) {
                return decimalType(cp);
            } else if (cp.getIsAnyType()) {
                return anyType(cp);
            } else if (cp.getIsDate() || cp.getIsDateTime()) {
                return dateType(cp);
            }

            return null;
        }

        public String generatePythonType(CodegenProperty cp) {
            PythonType pt = this.getType(cp);
            if (!cp.required || cp.isNullable) {
                moduleImports.add(TYPING, "Optional");
                PythonType opt = new PythonType("Optional");
                opt.addTypeParam(pt);
                pt = opt;
            }
            if (cp.vendorExtensions.containsKey(X_PY_PUBLIC_NAME_DIFFERS_FROM_STORAGE)) {
                cp.vendorExtensions.put(X_PY_PUBLIC_NAME_TYPING,
                        pt.asTypeConstraint(moduleImports));
            }
            return this.finalizeType(cp, pt);
        }

        protected PythonType getType(CodegenProperty cp) {
            PythonType result = fromCommon(cp);

            /* comment out the following since Literal requires python 3.8
               also need to put cp.isEnum check after isArray, isMap check
            if (cp.isEnum) {
                // use Literal for inline enum
                moduleImports.add(TYPING, "Literal");
                List<String> values = new ArrayList<>();
                List<Map<String, Object>> enumVars = (List<Map<String, Object>>) cp.allowableValues.get("enumVars");
                if (enumVars != null) {
                    for (Map<String, Object> enumVar : enumVars) {
                        values.add((String) enumVar.get("value"));
                    }
                }
                return String.format(Locale.ROOT, "%sEnum", cp.nameInPascalCase);
            } else*/

            if (result == null) {
                // TODO: Cleanup
                if (!cp.isPrimitiveType || cp.isModel) { // model
                    // skip import if it's a circular reference
                    if (classname == null) {
                        // for parameter model, import directly
                        hasModelsToImport = true;
                        modelImports.add(cp.getDataType());
                        exampleImports.add(cp.getDataType());
                    } else {
                        if (circularImports.containsKey(cp.getDataType())) {
                            if (circularImports.get(cp.getDataType()).contains(classname)) {
                                hasModelsToImport = true;
                                postponedModelImports.add(cp.getDataType());
                                postponedExampleImports.add(cp.getDataType());
                                // cp.getDataType() import map of set contains this model (classname), don't import
                                LOGGER.debug("Skipped importing {} in {} due to circular import.", cp.getDataType(), classname);
                            } else {
                                // not circular import, so ok to import it
                                hasModelsToImport = true;
                                modelImports.add(cp.getDataType());
                                exampleImports.add(cp.getDataType());
                            }
                        } else {
                            LOGGER.error("Failed to look up {} from the imports (map of set) of models.", cp.getDataType());
                        }
                    }
                    result = new PythonType(cp.getDataType());
                } else {
                    throw new RuntimeException("Error! Codegen Property not yet supported in getPydanticType: " + cp);
                }
            }

            return result;
        }

        private String finalizeType(CodegenProperty cp, PythonType pt) {
            if (!StringUtils.isEmpty(cp.description)) { // has description
                pt.annotate("description", cp.description);
            }

            // field
            String publicName = (String) cp.vendorExtensions.get(X_PY_PUBLIC_NAME);
            if (publicName != null) {
                String aliasName = cp.vendorExtensions.containsKey(X_PY_EXPLICIT_PUBLIC_NAME)
                        || cp.vendorExtensions.containsKey(X_PY_LEGACY_PUBLIC_NAME)
                        ? publicName
                        : cp.baseName;
                if (!aliasName.equals(cp.name)) {
                    pt.annotate("alias", toPythonStringLiteral(aliasName), false);
                }
                if (!publicName.equals(cp.baseName)) {
                    moduleImports.add(PYDANTIC, "AliasChoices");
                    pt.annotate("validation_alias", String.format(Locale.ROOT, "AliasChoices(%s, %s)",
                            toPythonStringLiteral(cp.baseName), toPythonStringLiteral(publicName)), false);
                    pt.annotate("serialization_alias", toPythonStringLiteral(cp.baseName), false);
                }
            } else if (cp.baseName != null && !cp.baseName.equals(cp.name)) {
                pt.annotate("alias", toPythonStringLiteral(cp.baseName), false);
            }

            String example = toPythonExample(cp);
            if (example != null) {
                pt.annotate("json_schema_extra", "{\"examples\": [" + example + "]}", false);
            }

            //String defaultValue = null;
            if (!cp.required) { //optional
                if (cp.defaultValue == null) {
                    pt.setDefaultValue("None");
                } else {
                    if (cp.isArray || cp.isMap) {
                        // TODO handle default value for array/map
                        pt.setDefaultValue("None");
                    } else {
                        //defaultValue = ;
                        pt.setDefaultValue(cp.defaultValue);
                    }
                }
            }

            String typeConstraint = pt.asTypeConstraint(moduleImports);
            String typeValue = pt.asTypeValue(moduleImports);

            if (typeValue == null) {
                return typeConstraint;
            } else {
                return typeConstraint + " = " + typeValue;
            }
        }

        public String generatePythonType(CodegenParameter cp) {
            PythonType pt = this.getType(cp);
            return this.finalizeType(cp, pt);
        }

        protected PythonType getType(CodegenParameter cp) {
            // TODO: cleanup
            PythonType result = fromCommon(cp);

            if (result == null) {
                if (!cp.isPrimitiveType) {
                    // add model prefix
                    hasModelsToImport = true;
                    modelImports.add(cp.getDataType());
                    exampleImports.add(cp.getDataType());
                    result = new PythonType(cp.getDataType());
                } else if (cp.getContent() != null) {
                    LinkedHashMap<String, CodegenMediaType> contents = cp.getContent();
                    for (String key : contents.keySet()) {
                        CodegenMediaType cmt = contents.get(key);
                        // TODO process the first one only at the moment
                        if (cmt != null)
                            // TODO: don't loop back to the deprecated getPydanticType method
                            return getPydanticType(cmt.getSchema(), modelImports, exampleImports, postponedModelImports, postponedExampleImports, moduleImports, classname);
                    }
                    throw new RuntimeException("Error! Failed to process getPydanticType when getting the content: " + cp);
                } else {
                    throw new RuntimeException("Error! Codegen Parameter not yet supported in getPydanticType: " + cp);
                }
            }

            return result;
        }

        private String finalizeType(CodegenParameter cp, PythonType pt) {
            if (!cp.required || cp.isNullable) {
                moduleImports.add(TYPING, "Optional");
                PythonType opt = new PythonType("Optional");
                opt.addTypeParam(pt);
                pt = opt;
            }

            if (!StringUtils.isEmpty(cp.description)) { // has description
                pt.annotate("description", cp.description);
            }

            //return pt.asTypeConstraint(moduleImports);
            return pt.asTypeConstraintWithAnnotations(moduleImports);
        }
    }

    private enum ConstraintType {
        ARRAY, BINARY, STRING, NUMBER, ROUNDED_NUMBER
    }

    private static class ConstraintApplier {

        private static final String MAX_LENGTH = "max_length";
        private static final String MIN_LENGTH = "min_length";
        private static final String LESS_THAN = "lt";
        private static final String GREATER_THAN = "gt";
        private static final String GREATER_OR_EQUAL_TO = "ge";
        private static final String LESS_OR_EQUAL_TO = "le";
        private static final String MULTIPLE_OF = "multiple_of";

        static void applyConstraints(IJsonSchemaValidationProperties cp, PythonType pythonType, ConstraintType type) {
            if (cp == null || pythonType == null) {
                return;
            }

            switch (type) {
                case ARRAY:
                    if (cp.getMaxItems() != null) {
                        pythonType.constrain(MAX_LENGTH, cp.getMaxItems());
                    }
                    if (cp.getMinItems() != null) {
                        pythonType.constrain(MIN_LENGTH, cp.getMinItems());
                    }
                case BINARY:
                case STRING:
                    if (cp.getMaxLength() != null) {
                        pythonType.constrain(MAX_LENGTH, cp.getMaxLength());
                    }
                    if (cp.getMinLength() != null) {
                        pythonType.constrain(MIN_LENGTH, cp.getMinLength());
                    }
                    break;
                case NUMBER:
                case ROUNDED_NUMBER:
                    applyNumericConstraints(cp, pythonType, type == ConstraintType.ROUNDED_NUMBER);
                    break;
            }
        }

        private static void applyNumericConstraints(IJsonSchemaValidationProperties cp, PythonType pythonType, boolean rounded) {
            if (cp.getMaximum() != null) {
                if (rounded) {
                    if (cp.getExclusiveMaximum()) {
                        pythonType.constrain(LESS_THAN, ceilValue(cp.getMaximum())); // e.g. < 7.59 => < 8
                    } else {
                        pythonType.constrain(LESS_OR_EQUAL_TO, floorValue(cp.getMaximum())); // e.g. <= 7.59 => <= 7
                    }
                } else {
                    if (cp.getExclusiveMaximum()) {
                        pythonType.constrain(LESS_THAN, cp.getMaximum(), false);
                    } else {
                        pythonType.constrain(LESS_OR_EQUAL_TO, cp.getMaximum(), false);
                    }
                }
            }

            if (cp.getMinimum() != null) {
                if (rounded) {
                    if (cp.getExclusiveMinimum()) {
                        pythonType.constrain(GREATER_THAN, floorValue(cp.getMinimum())); // e.g. > 7.59 => > 7
                    } else {
                        pythonType.constrain(GREATER_OR_EQUAL_TO, ceilValue(cp.getMinimum()));  // e.g. >= 7.59 => >= 8
                    }
                } else {
                    if (cp.getExclusiveMinimum()) {
                        pythonType.constrain(GREATER_THAN, cp.getMinimum(), false);
                    } else {
                        pythonType.constrain(GREATER_OR_EQUAL_TO, cp.getMinimum(), false);
                    }
                }
            }

            if (!rounded && cp.getMultipleOf() != null) {
                pythonType.constrain(MULTIPLE_OF, cp.getMultipleOf());
            }
        }

        private static int ceilValue(String value) {
            return (int) Math.ceil(Double.parseDouble(value));
        }

        private static int floorValue(String value) {
            return (int) Math.floor(Double.parseDouble(value));
        }
    }

    /**
     * Pydantic type generator for values that arrive over the wire as strings — server-bound request
     * parameters in path, query, header, and cookie position. These rely on Pydantic's automatic coercion
     * (e.g. {@code "3" -> 3}); the strict types emitted by the base {@link PydanticType}
     * ({@code StrictInt}/{@code StrictStr}/{@code StrictFloat}, {@code strict=True}) disable that
     * coercion and make FastAPI reject otherwise-valid requests with a 422. See issue #21905.
     *
     * <p>Request bodies and models are <em>not</em> wire-string values — they carry real JSON types —
     * so they keep the strict base behaviour.
     */
    protected class PydanticCoercibleType extends PydanticType {
        public PydanticCoercibleType(
                Set<String> modelImports,
                Set<String> exampleImports,
                Set<String> postponedModelImports,
                Set<String> postponedExampleImports,
                PythonImports moduleImports,
                String classname
        ) {
            super(modelImports, exampleImports, postponedModelImports, postponedExampleImports, moduleImports, classname);
        }

        @Override
        protected PythonType stringType(IJsonSchemaValidationProperties cp) {
            if (cp.getHasValidation()) {
                PythonType pt = new PythonType("str");
                ConstraintApplier.applyConstraints(cp, pt, ConstraintType.STRING);
                if (cp.getPattern() != null) {
                    moduleImports.add(PYDANTIC, "field_validator");
                }
                return pt;
            } else if ("password".equals(cp.getFormat())) { // TODO avoid using format, use `is` boolean flag instead
                moduleImports.add(PYDANTIC, "SecretStr");
                return new PythonType("SecretStr");
            }

            return new PythonType("str");
        }

        @Override
        protected PythonType numberType(IJsonSchemaValidationProperties cp) {
            if (cp.getHasValidation()) {
                PythonType floatt = new PythonType("float");
                PythonType intt = new PythonType("int");

                ConstraintApplier.applyConstraints(cp, floatt, ConstraintType.NUMBER);
                ConstraintApplier.applyConstraints(cp, intt, ConstraintType.ROUNDED_NUMBER);

                if ("Union[StrictFloat, StrictInt]".equals(mapNumberTo)) {
                    moduleImports.add(TYPING, "Union");
                    PythonType pt = new PythonType("Union");
                    pt.addTypeParam(floatt);
                    pt.addTypeParam(intt);
                    return pt;
                } else if ("StrictFloat".equals(mapNumberTo)) {
                    return floatt;
                } else if (DECIMAL.equals(mapNumberTo)) {
                    return decimalType(cp);
                }

                return floatt;
            } else if ("Union[StrictFloat, StrictInt]".equals(mapNumberTo)) {
                moduleImports.add(TYPING, "Union");
                PythonType pt = new PythonType("Union");
                pt.addTypeParam(new PythonType("float"));
                pt.addTypeParam(new PythonType("int"));
                return pt;
            } else if ("StrictFloat".equals(mapNumberTo)) {
                return new PythonType("float");
            } else if (DECIMAL.equals(mapNumberTo)) {
                moduleImports.add("decimal", DECIMAL);
                return new PythonType(DECIMAL);
            }

            return new PythonType("float");
        }

        @Override
        protected PythonType intType(IJsonSchemaValidationProperties cp) {
            PythonType pt = new PythonType("int");
            if (cp.getHasValidation()) {
                ConstraintApplier.applyConstraints(cp, pt, ConstraintType.NUMBER);
            }
            return pt;
        }

        @Override
        protected PythonType boolType(IJsonSchemaValidationProperties cp) {
            return new PythonType("bool");
        }

        @Override
        protected PythonType decimalType(IJsonSchemaValidationProperties cp) {
            PythonType pt = new PythonType(DECIMAL);
            moduleImports.add("decimal", DECIMAL);

            if (cp.getHasValidation()) {
                ConstraintApplier.applyConstraints(cp, pt, ConstraintType.NUMBER);
            }

            return pt;
        }
    }
}
