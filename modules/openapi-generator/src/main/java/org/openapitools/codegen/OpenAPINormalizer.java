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

package org.openapitools.codegen;

import io.swagger.v3.oas.models.*;
import io.swagger.v3.oas.models.callbacks.Callback;
import io.swagger.v3.oas.models.headers.Header;
import io.swagger.v3.oas.models.info.Info;
import io.swagger.v3.oas.models.media.*;
import io.swagger.v3.oas.models.parameters.Parameter;
import io.swagger.v3.oas.models.parameters.RequestBody;
import io.swagger.v3.oas.models.responses.ApiResponse;
import io.swagger.v3.oas.models.responses.ApiResponses;
import io.swagger.v3.oas.models.security.SecurityScheme;
import io.swagger.v3.oas.models.security.SecurityRequirement;
import org.apache.commons.lang3.StringUtils;
import org.openapitools.codegen.utils.EnumUtils;
import org.openapitools.codegen.utils.ModelUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.lang.reflect.Constructor;
import java.math.BigDecimal;
import java.util.*;
import java.util.function.Function;
import java.util.stream.Collectors;

import static org.openapitools.codegen.CodegenConstants.*;
import static org.openapitools.codegen.utils.EnumUtils.ANY_OF;
import static org.openapitools.codegen.utils.EnumUtils.ONE_OF;
import static org.openapitools.codegen.utils.ModelUtils.*;
import static org.openapitools.codegen.utils.StringUtils.getUniqueString;

public class OpenAPINormalizer {
    protected OpenAPI openAPI;
    private Map<String, String> inputRules = new HashMap<>();
    private Map<String, Boolean> rules = new HashMap<>();

    private TreeSet<String> anyTypeTreeSet = new TreeSet<>();

    protected static final Logger LOGGER = LoggerFactory.getLogger(OpenAPINormalizer.class);
    protected static final String APPLICATION_OCTET_STREAM = "application/octet-stream";

    Set<String> ruleNames = new TreeSet<>();
    Set<String> rulesDefaultToTrue = new TreeSet<>();

    // ============= a list of rules =============
    // when set to true, all rules (true or false) are enabled
    final String ENABLE_ALL = "ENABLE_ALL";
    boolean enableAll;

    // when set to true, all rules (true or false) are disabled
    final String DISABLE_ALL = "DISABLE_ALL";
    boolean disableAll;

    // when defined, use the class name to instantiate the normalizer
    public static final String NORMALIZER_CLASS = "NORMALIZER_CLASS";

    // when set to true, $ref in allOf is treated as parent so that x-parent: true will be added
    // to the schema in $ref (if x-parent is not present)
    final String REF_AS_PARENT_IN_ALLOF = "REF_AS_PARENT_IN_ALLOF";

    // when set to true, only keep the first tag in operation if there are more than one tag defined.
    final String KEEP_ONLY_FIRST_TAG_IN_OPERATION = "KEEP_ONLY_FIRST_TAG_IN_OPERATION";

    // when set to true, complex composed schemas (a mix of oneOf/anyOf/anyOf and properties) with
    // oneOf/anyOf containing only `required` and no properties (these are properties inter-dependency rules)
    // are removed as most generators cannot handle such case at the moment
    final String REMOVE_ANYOF_ONEOF_AND_KEEP_PROPERTIES_ONLY = "REMOVE_ANYOF_ONEOF_AND_KEEP_PROPERTIES_ONLY";

    // when set to true, oneOf is removed and is converted into mappings in a discriminator mapping
    final String REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING = "REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING";

    final String REMOVE_ALLOF_TO_PARENT_WITH_ONEOF_AND_DISCRIMINATOR = "REMOVE_ALLOF_TO_PARENT_WITH_ONEOF_AND_DISCRIMINATOR";


    // when set to true, oneOf/anyOf with either string or enum string as sub schemas will be simplified
    // to just string
    final String SIMPLIFY_ANYOF_STRING_AND_ENUM_STRING = "SIMPLIFY_ANYOF_STRING_AND_ENUM_STRING";

    // when set to true, oneOf/anyOf schema with only one sub-schema is simplified to just the sub-schema
    // and if sub-schema contains "null", remove it and set nullable to true instead
    // and if sub-schema contains enum of "null", remove it and set nullable to true instead
    final String SIMPLIFY_ONEOF_ANYOF = "SIMPLIFY_ONEOF_ANYOF";

    // when set to true, boolean enum will be converted to just boolean
    final String SIMPLIFY_BOOLEAN_ENUM = "SIMPLIFY_BOOLEAN_ENUM";

    // when set to true, oneOf/anyOf with enum sub-schemas containing single values will be converted to a single enum
    final String SIMPLIFY_ONEOF_ANYOF_ENUM = "SIMPLIFY_ONEOF_ANYOF_ENUM";

    // when set to a string value, tags in all operations will be reset to the string value provided
    final String SET_TAGS_FOR_ALL_OPERATIONS = "SET_TAGS_FOR_ALL_OPERATIONS";
    String setTagsForAllOperations;

    // when set to true, tags in all operations will be set to operationId or "default" if operationId
    // is empty
    final String SET_TAGS_TO_OPERATIONID = "SET_TAGS_TO_OPERATIONID";
    String setTagsToOperationId;

    // when set to a string value, tags will be set to the value of the provided vendor extension
    final String SET_TAGS_TO_VENDOR_EXTENSION = "SET_TAGS_TO_VENDOR_EXTENSION";
    String setTagsToVendorExtension;

    // when set to true, tags in all operations will be set to operationId or "default" if operationId
    // is empty
    final String FIX_DUPLICATED_OPERATIONID = "FIX_DUPLICATED_OPERATIONID";
    String fixDuplicatedOperationId;
    HashSet<String> operationIdSet = new HashSet<>();

    // when set to true, if a securityScheme is found with the specified name, it will be converted to bearerAuth
    final String SET_BEARER_AUTH_FOR_NAME = "SET_BEARER_AUTH_FOR_NAME";
    String bearerAuthSecuritySchemeName;

    // when set to true, auto fix integer with maximum value 4294967295 (2^32-1) or long with 18446744073709551615 (2^64-1)
    // by adding x-unsigned to the schema
    final String ADD_UNSIGNED_TO_INTEGER_WITH_INVALID_MAX_VALUE = "ADD_UNSIGNED_TO_INTEGER_WITH_INVALID_MAX_VALUE";

    // when set to true, refactor schema with allOf and properties in the same level to a schema with allOf only and
    // the allOf contains a new schema containing the properties in the top level
    final String REFACTOR_ALLOF_WITH_PROPERTIES_ONLY = "REFACTOR_ALLOF_WITH_PROPERTIES_ONLY";

    // when set to true, remove the "properties" of a schema with type other than "object"
    final String REMOVE_PROPERTIES_FROM_TYPE_OTHER_THAN_OBJECT = "REMOVE_PROPERTIES_FROM_TYPE_OTHER_THAN_OBJECT";

    // when set to true, normalize OpenAPI 3.1 spec to make it work with the generator
    final String NORMALIZE_31SPEC = "NORMALIZE_31SPEC";

    // when set to true, remove x-internal: true from models, operations
    final String REMOVE_X_INTERNAL = "REMOVE_X_INTERNAL";
    boolean removeXInternal;

    // when set (e.g. operationId:getPetById|addPet), filter out (or remove) everything else
    final String FILTER = "FILTER";

    // when set (e.g. type:http|oauth2), filter out (or remove) everything else
    final String SECURITY_SCHEMES_FILTER = "SECURITY_SCHEMES_FILTER";

    // when set (e.g. operationId:getPetById|addPet), filter out (or remove) everything else
    final String SET_CONTAINER_TO_NULLABLE = "SET_CONTAINER_TO_NULLABLE";
    HashSet<String> setContainerToNullable = new HashSet<>();
    boolean updateArrayToNullable;
    boolean updateSetToNullable;
    boolean updateMapToNullable;

    // when set (e.g. operationId:getPetById|addPet), filter out (or remove) everything else
    final String SET_PRIMITIVE_TYPES_TO_NULLABLE = "SET_PRIMITIVE_TYPES_TO_NULLABLE";
    HashSet<String> setPrimitiveTypesToNullable = new HashSet<>();
    boolean updateStringToNullable;
    boolean updateIntegerToNullable;
    boolean updateNumberToNullable;
    boolean updateBooleanToNullable;

    // when set to true, sort model properties by name to ensure deterministic output
    final String SORT_MODEL_PROPERTIES = "SORT_MODEL_PROPERTIES";

    // when set to true, some more schema definitions are considered as `null` in 3.1 spec
    final String LOOSE_NULL_DEFINITIONS = "LOOSE_NULL_DEFINITIONS";

    // ============= end of rules =============

    private static final String ONE_OF_ANY_OF_ENUM_SIMPLIFIED = "Simplified {} with enum sub-schemas to single enum: {} since rule {} was enabled";

    /**
     * Factory constructor for OpenAPINormalizer.
     *
     * Default can be overriden by setting the NORMALIZER_CLASS rule
     */
    public static OpenAPINormalizer createNormalizer(OpenAPI openAPI, Map<String, String> inputRules) {
        if (inputRules.containsKey(NORMALIZER_CLASS)) {
            String className = inputRules.get(NORMALIZER_CLASS);
            if (StringUtils.isBlank(className)) {
                throw new IllegalArgumentException(
                        "Custom " + NORMALIZER_CLASS + " must not be null or blank.");
            }
            Class<?> clazz;
            try {
                clazz = loadNormalizerClass(className);
            } catch (ClassNotFoundException e) {
                throw new RuntimeException(
                        "Failed to load custom " + NORMALIZER_CLASS + " '" + className + "'. This class must be "
                                + "visible on the generation runtime classpath (i.e. resolvable either by the "
                                + "current thread's context classloader or by the classloader that loaded "
                                + "openapi-generator itself). Ensure the class (and its dependencies) is on the "
                                + "classpath used to launch the generator.", e);
            }
            if (!OpenAPINormalizer.class.isAssignableFrom(clazz)) {
                throw new IllegalArgumentException(
                        "Custom " + NORMALIZER_CLASS + " '" + className + "' must extend "
                                + OpenAPINormalizer.class.getName());
            }
            try {
                Constructor<?> constructor = clazz.getConstructor(OpenAPI.class, Map.class);
                return (OpenAPINormalizer) constructor.newInstance(openAPI, inputRules);
            } catch (ReflectiveOperationException e) {
                throw new RuntimeException(
                        "Failed to instantiate custom " + NORMALIZER_CLASS + " '" + className + "'. The class was "
                                + "found but could not be constructed; it must declare a public constructor "
                                + "accepting (OpenAPI, Map<String, String>) and that constructor must not throw.", e);
            }
        } else {
            return new OpenAPINormalizer(openAPI, inputRules);
        }
    }

    /**
     * Loads a custom normalizer class, preferring the current thread's context classloader (which
     * frameworks such as Gradle's Worker API set to a classloader that includes any user-supplied
     * classpath) and falling back to the classloader that defined {@link OpenAPINormalizer} itself
     * (the original, pre-existing behavior) so that normalizers already visible on the default
     * classpath keep working unchanged.
     *
     * @param className fully qualified name of the custom {@link OpenAPINormalizer} subclass
     * @return the resolved {@link Class}
     * @throws ClassNotFoundException if the class cannot be resolved via either classloader
     */
    private static Class<?> loadNormalizerClass(String className) throws ClassNotFoundException {
        ClassLoader contextClassLoader = Thread.currentThread().getContextClassLoader();
        if (contextClassLoader != null) {
            try {
                return Class.forName(className, false, contextClassLoader);
            } catch (ClassNotFoundException ignored) {
                // fall through and try the defining classloader below
            }
        }
        return Class.forName(className, false, OpenAPINormalizer.class.getClassLoader());
    }

    /**
     * Initializes OpenAPI Normalizer with a set of rules
     *
     * @param openAPI    OpenAPI
     * @param inputRules a map of rules
     */
    public OpenAPINormalizer(OpenAPI openAPI, Map<String, String> inputRules) {
        this.openAPI = openAPI;
        this.inputRules = inputRules;

        if (Boolean.parseBoolean(inputRules.get(DISABLE_ALL))) {
            this.disableAll = true;
            return; // skip the rest
        }

        // a set of ruleNames
        ruleNames.add(NORMALIZER_CLASS);
        ruleNames.add(REF_AS_PARENT_IN_ALLOF);
        ruleNames.add(REMOVE_ANYOF_ONEOF_AND_KEEP_PROPERTIES_ONLY);
        ruleNames.add(SIMPLIFY_ANYOF_STRING_AND_ENUM_STRING);
        ruleNames.add(SIMPLIFY_ONEOF_ANYOF);
        ruleNames.add(SIMPLIFY_BOOLEAN_ENUM);
        ruleNames.add(KEEP_ONLY_FIRST_TAG_IN_OPERATION);
        ruleNames.add(SET_TAGS_FOR_ALL_OPERATIONS);
        ruleNames.add(SET_TAGS_TO_OPERATIONID);
        ruleNames.add(SET_TAGS_TO_VENDOR_EXTENSION);
        ruleNames.add(FIX_DUPLICATED_OPERATIONID);
        ruleNames.add(SET_BEARER_AUTH_FOR_NAME);
        ruleNames.add(ADD_UNSIGNED_TO_INTEGER_WITH_INVALID_MAX_VALUE);
        ruleNames.add(REFACTOR_ALLOF_WITH_PROPERTIES_ONLY);
        ruleNames.add(NORMALIZE_31SPEC);
        ruleNames.add(REMOVE_X_INTERNAL);
        ruleNames.add(FILTER);
        ruleNames.add(SECURITY_SCHEMES_FILTER);
        ruleNames.add(SET_CONTAINER_TO_NULLABLE);
        ruleNames.add(SET_PRIMITIVE_TYPES_TO_NULLABLE);
        ruleNames.add(SIMPLIFY_ONEOF_ANYOF_ENUM);
        ruleNames.add(REMOVE_PROPERTIES_FROM_TYPE_OTHER_THAN_OBJECT);
        ruleNames.add(SORT_MODEL_PROPERTIES);
        ruleNames.add(LOOSE_NULL_DEFINITIONS);
        ruleNames.add(REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING);
        ruleNames.add(REMOVE_ALLOF_TO_PARENT_WITH_ONEOF_AND_DISCRIMINATOR);

        // rules that are default to true
        rules.put(SIMPLIFY_ONEOF_ANYOF, true);
        rules.put(SIMPLIFY_BOOLEAN_ENUM, true);
        rules.put(SIMPLIFY_ONEOF_ANYOF_ENUM, true);
        rules.put(REFACTOR_ALLOF_WITH_PROPERTIES_ONLY, true);

        processRules(inputRules);

        // represent any type in tree set
        anyTypeTreeSet.add("string");
        anyTypeTreeSet.add("number");
        anyTypeTreeSet.add("integer");
        anyTypeTreeSet.add("boolean");
        anyTypeTreeSet.add("object");
        anyTypeTreeSet.add("array");
    }

    /**
     * Get the rule.
     *
     * @param ruleName the name of the rule
     * @return true if the rule is set
     */
    public boolean getRule(String ruleName) {
        if (!rules.containsKey(ruleName)) {
            return false;
        }
        return rules.get(ruleName);
    }

    /**
     * Process the rules.
     *
     * @param inputRules a map of rules
     */
    public void processRules(Map<String, String> inputRules) {
        if (Boolean.TRUE.equals(rules.get("enableAll"))) {
            enableAll = true;
        }

        // loop through all the rules
        for (Map.Entry<String, String> rule : inputRules.entrySet()) {
            LOGGER.debug("processing rule {} => {}", rule.getKey(), rule.getValue());
            if (!ruleNames.contains(rule.getKey())) { // invalid rule name
                LOGGER.warn("Invalid openapi-normalizer rule name: {}", rule.getKey());
            } else if (enableAll) {
                rules.put(rule.getKey(), true); // set rule
            } else {
                rules.put(rule.getKey(), Boolean.parseBoolean(rule.getValue()));
            }
        }

        // non-boolean rule(s)
        setTagsForAllOperations = inputRules.get(SET_TAGS_FOR_ALL_OPERATIONS);
        if (setTagsForAllOperations != null) {
            rules.put(SET_TAGS_FOR_ALL_OPERATIONS, true);
        }

        setTagsToVendorExtension = inputRules.get(SET_TAGS_TO_VENDOR_EXTENSION);
        if (setTagsToVendorExtension != null) {
            rules.put(SET_TAGS_TO_VENDOR_EXTENSION, true);
        }

        if (inputRules.get(FILTER) != null) {
            rules.put(FILTER, true);
            // actual parsing is delayed to allow customization of the Filter processing
        }

        if (inputRules.get(SECURITY_SCHEMES_FILTER) != null) {
            rules.put(SECURITY_SCHEMES_FILTER, true);
            // actual parsing is delayed to allow customization of the Filter processing
        }

        if (inputRules.get(SET_CONTAINER_TO_NULLABLE) != null) {
            rules.put(SET_CONTAINER_TO_NULLABLE, true);
            setContainerToNullable = new HashSet<>(Arrays.asList(inputRules.get(SET_CONTAINER_TO_NULLABLE).split("[|]")));
            if (setContainerToNullable.contains("array")) {
                updateArrayToNullable = true;
            }
            if (setContainerToNullable.contains("set")) {
                updateSetToNullable = true;
            }
            if (setContainerToNullable.contains("map")) {
                updateMapToNullable = true;
            }
            if (!updateArrayToNullable && !updateSetToNullable && !updateMapToNullable) {
                LOGGER.error("SET_CONTAINER_TO_NULLABLE rule must be in the form of `array|set|map`, e.g. `set`, `array|map`: {}", inputRules.get(SET_CONTAINER_TO_NULLABLE));
            }
        }

        if (inputRules.get(SET_PRIMITIVE_TYPES_TO_NULLABLE) != null) {
            rules.put(SET_PRIMITIVE_TYPES_TO_NULLABLE, true);
            setPrimitiveTypesToNullable = new HashSet<>(Arrays.asList(inputRules.get(SET_PRIMITIVE_TYPES_TO_NULLABLE).split("[|]")));
            if (setPrimitiveTypesToNullable.contains("string")) {
                updateStringToNullable = true;
            }
            if (setPrimitiveTypesToNullable.contains("integer")) {
                updateIntegerToNullable = true;
            }
            if (setPrimitiveTypesToNullable.contains("number")) {
                updateNumberToNullable = true;
            }
            if (setPrimitiveTypesToNullable.contains("boolean")) {
                updateBooleanToNullable = true;
            }
            if (!updateStringToNullable && !updateIntegerToNullable && !updateNumberToNullable && !updateBooleanToNullable) {
                LOGGER.error("SET_PRIMITIVE_TYPES_TO_NULLABLE rule must be in the form of `string|integer|number|boolean`, e.g. `string`, `integer|number`: {}", inputRules.get(SET_PRIMITIVE_TYPES_TO_NULLABLE));
            }
        }

        bearerAuthSecuritySchemeName = inputRules.get(SET_BEARER_AUTH_FOR_NAME);
        if (bearerAuthSecuritySchemeName != null) {
            rules.put(SET_BEARER_AUTH_FOR_NAME, true);
        }

        // update ModelUtils to allow loose null definitions if the normalizer rule LOOSE_NULL_DEFINITIONS is set
        if (Boolean.TRUE.equals(rules.get(LOOSE_NULL_DEFINITIONS))) {
            ModelUtils.looseNullDefinitions = true;
        }
    }

    /**
     * Create the operations filter to process the FILTER normalizer.
     * Override this to create a custom filter normalizer.
     *
     * @param openApi Contract used in the filtering (could be used for customization).
     * @param input full input value
     *
     * @return an Filter containing the parsed filters.
     */
    protected Filter createFilter(OpenAPI openApi, String input) {
        return new Filter(input);
    }

    /**
     * Create the security schemes filter to process the FILTER normalizer.
     * Override this to create a custom filter normalizer.
     *
     * @param openApi Contract used in the filtering (could be used for customization).
     * @param input full input value
     *
     * @return an SecuritySchemesFilter containing the parsed filters.
     */
    protected SecuritySchemesFilter createSecuritySchemesFilter(OpenAPI openApi, String input) {
        return new SecuritySchemesFilter(input);
    }

    /**
     * Normalizes the OpenAPI input, which may not perfectly conform to
     * the specification.
     */
    protected void normalize() {
        if (rules == null || rules.isEmpty() || disableAll) {
            return;
        }

        if (this.openAPI.getComponents() == null) {
            this.openAPI.setComponents(new Components());
        }

        if (this.openAPI.getComponents().getSchemas() == null) {
            this.openAPI.getComponents().setSchemas(new HashMap<String, Schema>());
        }

        normalizeInfo();
        normalizePaths();
        normalizeComponentsSecuritySchemes();
        normalizeComponentsSchemas();
        normalizeComponentsResponses();
        normalizeComponentsHeaders();
    }

    /**
     * Pre-populate info if it's not defined.
     */
    protected void normalizeInfo() {
        if (this.openAPI.getInfo() == null) {
            Info info = new Info();
            info.setTitle("OpenAPI");
            info.setVersion("0.0.1");
            info.setDescription("OpenAPI");
            this.openAPI.setInfo(info);
        }
    }

    /**
     * Normalizes inline models in Paths
     */
    protected void normalizePaths() {
        Paths paths = openAPI.getPaths();
        if (paths == null) {
            return;
        }

        Filter filter = null;
        if (Boolean.TRUE.equals(getRule(FILTER))) {
            String filters = inputRules.get(FILTER);
            filter = createFilter(this.openAPI, filters);
            if (!filter.parse()) {
                filter = null;
            }
        }

        for (Map.Entry<String, PathItem> pathsEntry : paths.entrySet()) {
            PathItem path = pathsEntry.getValue();
            List<Operation> operations = new ArrayList<>(path.readOperations());

            Map<String, Function<PathItem, Operation>> methodMap = Map.of(
                    "get", PathItem::getGet,
                    "put", PathItem::getPut,
                    "head", PathItem::getHead,
                    "post", PathItem::getPost,
                    "delete", PathItem::getDelete,
                    "patch", PathItem::getPatch,
                    "options", PathItem::getOptions,
                    "trace", PathItem::getTrace
            );

            if (filter != null && filter.hasFilter()) {
                // Iterates over each HTTP method in methodMap, retrieves the corresponding Operations from the PathItem,
                // and marks it as internal (`x-internal=true`) if the method/operationId/tag/path is not in the filters.
                filter.apply(pathsEntry.getKey(), path, methodMap);
            }

            // Include callback operation as well
            for (Operation operation : path.readOperations()) {
                Map<String, Callback> callbacks = operation.getCallbacks();
                if (callbacks != null) {
                    operations.addAll(callbacks.values().stream()
                            .flatMap(callback -> callback.values().stream())
                            .flatMap(pathItem -> pathItem.readOperations().stream())
                            .collect(Collectors.toList()));
                }
            }

            // normalize PathItem common parameters
            normalizeParameters(path.getParameters());

            for (Operation operation : operations) {
                normalizeOperation(operation);
                normalizeRequestBody(operation);
                normalizeParameters(operation.getParameters());
                normalizeResponses(operation);
            }
        }
    }

    /**
     * Normalizes operation
     *
     * @param operation Operation
     */
    protected void normalizeOperation(Operation operation) {
        processRemoveXInternalFromOperation(operation);

        processKeepOnlyFirstTagInOperation(operation);

        processSetTagsForAllOperations(operation);

        processSetTagsToOperationId(operation);

        processSetTagsToVendorExtension(operation);

        processFixDuplicatedOperationId(operation);
    }

    /**
     * Normalizes schemas in content
     *
     * @param content target content
     */
    protected void normalizeContent(Content content) {
        if (content == null || content.isEmpty()) {
            return;
        }

        for (String contentType : content.keySet()) {
            MediaType mediaType = content.get(contentType);
            if (mediaType == null) {
                continue;
            } else if (mediaType.getSchema() == null) {
                continue;
            } else {
                Schema newSchema = normalizeSchema(mediaType.getSchema(), new HashSet<>());
                mediaType.setSchema(newSchema);
            }
        }
    }


    /**
     * Normalizes schemas in RequestBody
     *
     * @param operation target operation
     */
    protected void normalizeRequestBody(Operation operation) {
        RequestBody requestBody = operation.getRequestBody();
        if (requestBody == null) {
            return;
        }

        // unalias $ref
        if (requestBody.get$ref() != null) {
            String ref = ModelUtils.getSimpleRef(requestBody.get$ref());
            requestBody = openAPI.getComponents().getRequestBodies().get(ref);

            if (requestBody == null) {
                return;
            }
        }

        normalizeContent(requestBody.getContent());
    }

    /**
     * Normalizes schemas in parameters
     *
     * @param parameters List parameters
     */
    protected void normalizeParameters(List<Parameter> parameters) {
        if (parameters == null) {
            return;
        }

        for (Parameter parameter : parameters) {
            // dereference parameter
            if (StringUtils.isNotEmpty(parameter.get$ref())) {
                parameter = ModelUtils.getReferencedParameter(openAPI, parameter);
            }

            if (parameter.getSchema() != null) {
                Schema newSchema = normalizeSchema(parameter.getSchema(), new HashSet<>());
                parameter.setSchema(newSchema);
            }
        }
    }

    /**
     * Normalizes schemas in ApiResponses
     *
     * @param operation target operation
     */
    protected void normalizeResponses(Operation operation) {
        ApiResponses responses = operation.getResponses();
        if (responses == null) {
            return;
        }

        for (Map.Entry<String, ApiResponse> responsesEntry : responses.entrySet()) {
            normalizeResponse(responsesEntry.getValue());
        }
    }

    /**
     * Normalizes schemas in ApiResponse
     *
     * @param apiResponse API response
     */
    protected void normalizeResponse(ApiResponse apiResponse) {
        if (apiResponse != null) {
            normalizeContent(ModelUtils.getReferencedApiResponse(openAPI, apiResponse).getContent());
            normalizeHeaders(ModelUtils.getReferencedApiResponse(openAPI, apiResponse).getHeaders());
        }
    }

    /**
     * Normalizes schemas in headers
     *
     * @param headers a map of headers
     */
    protected void normalizeHeaders(Map<String, Header> headers) {
        if (headers == null || headers.isEmpty()) {
            return;
        }

        for (String headerKey : headers.keySet()) {
            Header h = headers.get(headerKey);
            if (h.getSchema() != null) { // not a $ref header
                // example of header class
                //    description: null
                //    required: null
                //    deprecated: null
                //    style: null
                //    explode: null
                //    schema: null
                //    examples: null
                //    example: null
                //    content: null
                //    $ref: #/components/headers/Location
                Schema updatedHeader = normalizeSchema(h.getSchema(), new HashSet<>());
                h.setSchema(updatedHeader);
            }
        }
    }

    /**
     * Normalizes securitySchemes in components
     */
    protected void normalizeComponentsSecuritySchemes() {
        Map<String, SecurityScheme> schemes = openAPI.getComponents().getSecuritySchemes();
        if (schemes == null) {
            return;
        }

        SecuritySchemesFilter filter = null;
        if (Boolean.TRUE.equals(getRule(SECURITY_SCHEMES_FILTER))) {
            filter = createSecuritySchemesFilter(openAPI, inputRules.get(SECURITY_SCHEMES_FILTER));
            if (!filter.parse()) {
                filter = null;
            }
        }

        List<String> deletedSchemes = new ArrayList<>();
        Iterator<Map.Entry<String, SecurityScheme>> it = schemes.entrySet().iterator();
        while (it.hasNext()) {
            Map.Entry<String, SecurityScheme> entry = it.next();
            String schemeKey = entry.getKey();
            SecurityScheme scheme = entry.getValue();

            if (schemeKey.equals(bearerAuthSecuritySchemeName)) {
                scheme.setType(SecurityScheme.Type.HTTP);
                scheme.setScheme("bearer");
                scheme.setIn(null);
                scheme.setName(null);
                scheme.setBearerFormat(null);
                scheme.setFlows(null);
                scheme.setOpenIdConnectUrl(null);
                scheme.setExtensions(null);
                scheme.set$ref(null);
                schemes.put(schemeKey, scheme);
            }

            // At first we transform a scheme to HTTP bearer and then apply the filter.
            // It may happen that bearer scheme will be filtered out on this step.
            // To keep the scheme - change filter input.
            if (filter != null && filter.hasFilter()) {
                boolean keep = filter.apply(schemeKey, scheme);
                if (!keep) {
                    deletedSchemes.add(schemeKey);
                    it.remove();
                }
            }
        }

        // Cleanup all the references to schemes we just deleted.
        cleanupSecuritySchemeReferences(deletedSchemes);
    }

    /**
     * Cleans up the references to the security schemes that are removed by the filter.
     *
     * @param schemesToClean the security schemes keys to clean up
     */
    private void cleanupSecuritySchemeReferences(Iterable<String> schemesToClean) {
        if (schemesToClean == null) {
            return;
        }

        // Global security requirements
        if (openAPI.getSecurity() != null) {
            List<SecurityRequirement> cleanRequirements = cleanupSecurityRequirements(openAPI.getSecurity(),
                    schemesToClean);
            if (cleanRequirements.size() != openAPI.getSecurity().size()) {
                openAPI.setSecurity(cleanRequirements);
            }
        }

        // Paths
        if (openAPI.getPaths() != null) {
            for (PathItem path : openAPI.getPaths().values()) {
                cleanupPathItemSecuritySchemes(path, schemesToClean);
            }
        }

        // Webhooks
        if (openAPI.getWebhooks() != null) {
            for (PathItem path : openAPI.getWebhooks().values()) {
                cleanupPathItemSecuritySchemes(path, schemesToClean);
            }
        }

        // Callbacks from Components
        if (openAPI.getComponents() != null && openAPI.getComponents().getCallbacks() != null) {
            Map<String, Callback> callbacks = openAPI.getComponents().getCallbacks();
            for (Callback callback : callbacks.values()) {
                if (callback == null)
                    continue;

                for (PathItem path : callback.values()) {
                    cleanupPathItemSecuritySchemes(path, schemesToClean);
                }
            }
        }

        // Path items from Components
        if (openAPI.getComponents() != null && openAPI.getComponents().getPathItems() != null) {
            Map<String, PathItem> pathItems = openAPI.getComponents().getPathItems();
            for (PathItem path : pathItems.values()) {
                cleanupPathItemSecuritySchemes(path, schemesToClean);
            }
        }
    }

    /**
     * Cleans up the references to the security schemes that are removed by the
     * filter in a given PathItem.
     *
     * @param path           the PathItem to clean up
     * @param schemesToClean the security schemes keys to remove
     */
    private void cleanupPathItemSecuritySchemes(PathItem path, Iterable<String> schemesToClean) {
        if (path == null || schemesToClean == null) {
            return;
        }

        List<Operation> operations = new LinkedList<>(path.readOperations());
        // An infinite loop is impossible here because it is impossible without using
        // references from components and we clean up components separately
        while (!operations.isEmpty()) {
            Operation operation = operations.remove(0);
            Map<String, Callback> callbacks = operation.getCallbacks();
            if (callbacks != null) {
                for (Callback callback : callbacks.values()) {
                    for (PathItem callbackPath : callback.values()) {
                        operations.addAll(callbackPath.readOperations());
                    }
                }
            }

            if (operation.getSecurity() == null) {
                continue;
            }

            List<SecurityRequirement> cleanRequirements = cleanupSecurityRequirements(operation.getSecurity(),
                    schemesToClean);
            if (cleanRequirements.size() != operation.getSecurity().size()) {
                operation.setSecurity(cleanRequirements);
            }
        }
    }

    /**
     * Removes given security schemes from the list of security requirements and remove the requirement if it becomes empty after the cleanup.
     *
     * @param requirements the list of security requirements to clean up
     * @param schemesToClean the security schemes keys to clean up
     * @return the cleaned list of security requirements
     */
    private List<SecurityRequirement> cleanupSecurityRequirements(List<SecurityRequirement> requirements, Iterable<String> schemesToClean) {
        if (requirements == null || schemesToClean == null) {
            return requirements;
        }

        List<SecurityRequirement> cleanRequirements = new ArrayList<>();
        for (SecurityRequirement req : requirements) {
            boolean hasSchemeToClean = false;
            for (String schemeKey : schemesToClean) {
                if (req.containsKey(schemeKey)) {
                    req.remove(schemeKey);
                    hasSchemeToClean = true;
                }
            }
            // Remove the requirement if it becomes empty after the cleanup.
            // The requirement could be empty from the beginning we leave it in such a case.
            if (!req.isEmpty() || !hasSchemeToClean) {
                cleanRequirements.add(req);
            }
        }
        return cleanRequirements;
    }

    /**
     * Normalizes schemas in components
     */
    protected void normalizeComponentsSchemas() {
        Map<String, Schema> schemas = openAPI.getComponents().getSchemas();
        if (schemas == null) {
            return;
        }

        List<String> schemaNames = new ArrayList<String>(schemas.keySet());
        for (String schemaName : schemaNames) {
            Schema schema = schemas.get(schemaName);
            if (schema == null) {
                LOGGER.warn("{} not found in openapi/components/schemas.", schemaName);
            } else {
                // remove x-internal if needed
                if (schema.getExtensions() != null && getRule(REMOVE_X_INTERNAL)) {
                    if (Boolean.parseBoolean(String.valueOf(schema.getExtensions().get(X_INTERNAL)))) {
                        schema.getExtensions().remove(X_INTERNAL);
                    }
                }

                // auto fix self reference schema to avoid stack overflow
                fixSelfReferenceSchema(schemaName, schema);

                // normalize the schemas
                schemas.put(schemaName, normalizeSchema(schema, new HashSet<>()));
            }
        }
    }

    /**
     * Normalizes schemas in component's responses.
     */
    protected void normalizeComponentsResponses() {
        Map<String, ApiResponse> apiResponses = openAPI.getComponents().getResponses();
        if (apiResponses == null) {
            return;
        }

        for (Map.Entry<String, ApiResponse> entry : apiResponses.entrySet()) {
            normalizeResponse(entry.getValue());
        }
    }

    /**
     * Normalizes schemas in component's headers.
     */
    protected void normalizeComponentsHeaders() {
        Map<String, Header> headers = openAPI.getComponents().getHeaders();
        if (headers == null) {
            return;
        }

        normalizeHeaders(headers);
    }

    /**
     * Auto fix a self referencing schema using any type to replace the self-referencing sub-item.
     *
     * @param name   Schema name
     * @param schema Schema
     */
    public void fixSelfReferenceSchema(String name, Schema schema) {
        if (ModelUtils.isArraySchema(schema)) {
            if (isSelfReference(name, schema.getItems())) {
                LOGGER.error("Array schema {} has a sub-item referencing itself. Worked around the self-reference schema using any type instead.", name);
                schema.setItems(new Schema<>());
            }
        }

        if (ModelUtils.isOneOf(schema)) {
            for (int i = 0; i < schema.getOneOf().size(); i++) {
                if (isSelfReference(name, (Schema) schema.getOneOf().get(i))) {
                    LOGGER.error("oneOf schema {} has a sub-item referencing itself. Worked around the self-reference schema by removing it.", name);
                    schema.getOneOf().remove(i);
                }
            }
        }

        if (ModelUtils.isAnyOf(schema)) {
            for (int i = 0; i < schema.getAnyOf().size(); i++) {
                if (isSelfReference(name, (Schema) schema.getAnyOf().get(i))) {
                    LOGGER.error("anyOf schema {} has a sub-item referencing itself. Worked around the self-reference schema by removing it.", name);
                    schema.getAnyOf().remove(i);
                }
            }
        }

        if (schema.getAdditionalProperties() != null && schema.getAdditionalProperties() instanceof Schema) {
            if (isSelfReference(name, (Schema) schema.getAdditionalProperties())) {
                LOGGER.error("Schema {} (with additional properties) has a sub-item referencing itself. Worked around the self-reference schema using any type instead.", name);
                schema.setAdditionalProperties(new Schema<>());
            }
        }

    }

    protected boolean isSelfReference(String name, Schema subSchema) {
        if (subSchema != null && name.equals(ModelUtils.getSimpleRef(subSchema.get$ref()))) {
            return true;
        } else {
            return false;
        }
    }

    /**
     * Normalizes a schema
     *
     * @param schema         Schema
     * @param visitedSchemas a set of visited schemas
     * @return Schema
     */
    public Schema normalizeSchema(Schema schema, Set<Schema> visitedSchemas) {
        // normalize reference schema
        if (schema != null && StringUtils.isNotEmpty(schema.get$ref())) {
            normalizeReferenceSchema(schema);
        }

        if (skipNormalization(schema, visitedSchemas)) {
            return schema;
        }

        // Normalize contentMediaType-only schemas before type-less JsonSchema instances
        // are treated as empty/null schemas.
        normalizeBinaryContentSchema31(schema);

        if (ModelUtils.isNullTypeSchema(openAPI, schema)) {
            return schema;
        }

        markSchemaAsVisited(schema, visitedSchemas);

        processNormalizeOtherThanObjectWithProperties(schema);

        if (ModelUtils.isArraySchema(schema)) { // array
            Schema result = normalizeArraySchema(schema);
            normalizeSchema(result.getItems(), visitedSchemas);
            return result;
        } else if (ModelUtils.isOneOf(schema)) { // oneOf
            return normalizeOneOf(schema, visitedSchemas);
        } else if (ModelUtils.isAnyOf(schema)) { // anyOf
            return normalizeAnyOf(schema, visitedSchemas);
        } else if (ModelUtils.isAllOfWithProperties(schema)) { // allOf with properties
            schema = normalizeAllOfWithProperties(schema, visitedSchemas);
        } else if (ModelUtils.isAllOf(schema)) { // allOf
            return normalizeAllOf(schema, visitedSchemas);
        } else if (ModelUtils.isComposedSchema(schema)) { // composed schema
            if (ModelUtils.isComplexComposedSchema(schema)) {
                schema = normalizeComplexComposedSchema(schema, visitedSchemas);
            }

            if (ModelUtils.hasAllOf(schema)) {
                return normalizeAllOf(schema, visitedSchemas);
            }

            if (ModelUtils.hasOneOf(schema)) {
                return normalizeOneOf(schema, visitedSchemas);
            }

            if (ModelUtils.hasAnyOf(schema)) {
                return normalizeAnyOf(schema, visitedSchemas);
            }

            if (ModelUtils.hasProperties(schema)) {
                normalizeProperties(schema, visitedSchemas);
            }

            if (schema.getAdditionalProperties() != null) {
                // normalizeAdditionalProperties(m);
            }

            return schema;
        } else if (ModelUtils.hasProperties(schema)) {
            // OAS 3.1: if the type array includes "null", extract it and set nullable:true
            // on the parent schema before normalizing its child properties.
            // We intentionally do NOT call the full processNormalize31Spec here because
            // that method can replace a JsonSchema with properties (but no explicit type)
            // with an empty schema, discarding all properties.
            if (getRule(NORMALIZE_31SPEC) && schema.getTypes() != null && schema.getTypes().contains("null")) {
                schema.setNullable(true);
                schema.getTypes().remove("null");
                if (schema.getTypes().size() == 1) {
                    schema.setType(String.valueOf(schema.getTypes().iterator().next()));
                }
            }
            normalizeProperties(schema, visitedSchemas);
        } else if (schema.getAdditionalProperties() instanceof Schema) { // map
            Schema result = normalizeMapSchema(schema);
            Schema additionalProperties = (Schema) result.getAdditionalProperties();
            if (getRule(NORMALIZE_31SPEC) && ModelUtils.isNullTypeSchema(openAPI, additionalProperties)) {
                // OAS 3.1 allows a map value schema of `type: "null"` (e.g.
                // `additionalProperties: { type: "null" }`). There's no OAS 3.0 equivalent type,
                // so generators emit a fictional `Null` / `ModelNull` value type that fails to
                // compile. Normalize it to an any-type nullable schema so the map value is
                // generated as a normal (nullable) object instead.
                Schema anyTypeNullable = new Schema();
                anyTypeNullable.setNullable(true);
                result.setAdditionalProperties(anyTypeNullable);
            } else {
                Schema normalized = normalizeSchema(additionalProperties, visitedSchemas);
                if (getRule(NORMALIZE_31SPEC)) {
                    // capture the normalized value schema (e.g. an OAS 3.1 `type: [array, "null"]`
                    // value is rewritten to a proper array schema), which would otherwise be lost.
                    result.setAdditionalProperties(normalized);
                }
            }

            return result;
        } else if (schema instanceof BooleanSchema) {
            normalizeBooleanSchema(schema, visitedSchemas);
        } else if (schema instanceof IntegerSchema) {
            normalizeIntegerSchema(schema, visitedSchemas);
        } else if (schema instanceof Schema) {
            return normalizeSimpleSchema(schema, visitedSchemas);
        } else {
            throw new RuntimeException("Unknown schema type found in normalizer: " + schema);
        }
        return schema;
    }

    /**
     * Normalize reference schema with allOf to support sibling properties
     *
     * @param schema         Schema
     */
    protected void normalizeReferenceSchema(Schema schema) {
        if (schema.getType() != null || schema.getTypes() != null && !schema.getTypes().isEmpty()) {
            // clears type(s) given that $ref is set
            schema.setType(null);
            schema.setTypes(null);
            LOGGER.warn("Type(s) cleared (set to null) given $ref is set to {}.", schema.get$ref());
        }

        if (schema.getTitle() != null || schema.getDescription() != null
                || schema.getNullable() != null || schema.getDefault() != null || schema.getDeprecated() != null
                || schema.getMaximum() != null || schema.getMinimum() != null
                || schema.getExclusiveMaximum() != null || schema.getExclusiveMinimum() != null
                || schema.getMaxItems() != null || schema.getMinItems() != null
                || schema.getMaxProperties() != null || schema.getMinProperties() != null
                || schema.getMaxLength() != null || schema.getMinLength() != null
                || schema.getWriteOnly() != null || schema.getReadOnly() != null
                || schema.getExample() != null || (schema.getExamples() != null && !schema.getExamples().isEmpty())
                || schema.getMultipleOf() != null || schema.getPattern() != null
                || (schema.getExtensions() != null && !schema.getExtensions().isEmpty())
        ) {
            // create allOf with a $ref schema
            schema.addAllOfItem(new Schema<>().$ref(schema.get$ref()));
            // clear $ref in original schema
            schema.set$ref(null);
        }
    }

    /**
     * Check if normalization is needed.
     *
     * No normalization needed if the schema is null or is a $ref or already processed.
     *
     * @param schema         Schema
     * @param visitedSchemas a set of visited schemas
     * @return false if normalization is needed
     */
    protected boolean skipNormalization(Schema schema, Set<Schema> visitedSchemas) {
        if (schema == null) {
            return true;
        }

        if (StringUtils.isNotEmpty(schema.get$ref())) {
            // no need to process $ref
            return true;
        }

        if (visitedSchemas.contains(schema)) {
            return true; // skip due to circular reference
        } else {
            return false;
        }
    }

    /**
     * Add the schema to the collection of visited schemas.
     *
     * @param schema schema to add
     * @param visitedSchemas current visited schemas
     */
    protected void markSchemaAsVisited(Schema schema, Set<Schema> visitedSchemas) {
        if (schema != null) {
            visitedSchemas.add(schema);
        }
    }

    protected Schema normalizeArraySchema(Schema schema) {
        Schema result = processNormalize31Spec(schema, new HashSet<>());

        processExtensionsInRefItems(result);
        return processSetArraytoNullable(result);
    }

    /**
     * Move the extensions starting with x-items to the items.extensions.
     *
     * @param schema the array schema to process
     */
    protected void processExtensionsInRefItems(Schema schema) {
        if (schema == null || schema.getItems() == null) {
            return;
        }

        Map<String, Object> extensions = schema.getExtensions();
        if (extensions != null) {
            Map<String, Object> itemsExtensions = schema.getItems().getExtensions();
            for  (Iterator<String> it = extensions.keySet().iterator(); it.hasNext(); ) {
                String key = it.next();
                if (key.startsWith("x-items-")) {
                    if (itemsExtensions == null) {
                        itemsExtensions = new LinkedHashMap<>();
                        schema.getItems().setExtensions(itemsExtensions);
                    }
                    String newKey = key.substring("x-items-".length());
                    itemsExtensions.put(newKey, extensions.get(key));
                    it.remove();
                }
            }
        }
    }

    protected Schema normalizeMapSchema(Schema schema) {
        Schema result = processNormalize31Spec(schema, new HashSet<>());
        return processSetMapToNullable(result);
    }

    protected Schema normalizeSimpleSchema(Schema schema, Set<Schema> visitedSchemas) {
        Schema result = processNormalize31Spec(schema, visitedSchemas);
        return processSetPrimitiveTypesToNullable(result);
    }

    protected void normalizeBooleanSchema(Schema schema, Set<Schema> visitedSchemas) {
        processSimplifyBooleanEnum(schema);
        processSetPrimitiveTypesToNullable(schema);
    }

    protected void normalizeIntegerSchema(Schema schema, Set<Schema> visitedSchemas) {
        processAddUnsignedToIntegerWithInvalidMaxValue(schema);
        processSetPrimitiveTypesToNullable(schema);
    }

    protected void normalizeProperties(Schema schema, Set<Schema> visitedSchemas) {
        Map<String, Schema> properties = schema.getProperties();
        if (properties == null) {
            return;
        }

        // Sort properties by name if rule is enabled
        if (getRule(SORT_MODEL_PROPERTIES)) {
            Map<String, Schema> sortedProperties = new TreeMap<>(properties);
            schema.setProperties(sortedProperties);
            properties = sortedProperties;
        }

        for (Map.Entry<String, Schema> propertiesEntry : properties.entrySet()) {
            Schema property = propertiesEntry.getValue();

            // remove x-internal if needed (same logic as normalizeComponentsSchemas)
            if (property.getExtensions() != null && getRule(REMOVE_X_INTERNAL)) {
                Object xInternalValue = property.getExtensions().get(X_INTERNAL);
                boolean isInternal = false;
                if (xInternalValue instanceof Boolean) {
                    isInternal = (Boolean) xInternalValue;
                } else if (xInternalValue instanceof String) {
                    isInternal = Boolean.parseBoolean((String) xInternalValue);
                }
                if (isInternal) {
                    property.getExtensions().remove(X_INTERNAL);
                }
            }
            Schema newProperty = normalizeSchema(property, new HashSet<>());
            propertiesEntry.setValue(newProperty);
        }
    }

    protected void refactorAllOfWithMetadataOnlySchemas(Schema schema) {
        if (schema.getAllOf() == null) {
            return;
        }

        // Check if there are metadata schemas.
        // For example, there may be an `description` only schema that is used to override the descrption.
        List<Schema> nonMetadataOnlySchemas = new ArrayList<>();
        List<Schema> metadataOnlySchemas = new ArrayList<>();

        for (Object s: schema.getAllOf()) {
            if (s instanceof Schema) {
                if (ModelUtils.isMetadataOnlySchema((Schema) s)) {
                    metadataOnlySchemas.add((Schema) s);
                } else {
                    nonMetadataOnlySchemas.add((Schema) s);
                }
            }
        }

        //      ReferenceNumber:
        //       allOf:
        //       - $ref: '#/components/schemas/IEAN8'
        //       - description: Product Ref
        //       - example: IEAN1234
        //
        // becomes the following after the following code block
        //
        //     ReferenceNumber:
        //      allOf:
        //      - $ref: '#/components/schemas/IEAN8'
        //      description: Product Ref
        //      example: IEAN1234
        //
        // which can be further processed by the generator
        if (nonMetadataOnlySchemas.size() > 0) {
            // keep the non metadata schema(s)
            schema.setAllOf(nonMetadataOnlySchemas);

            // copy metadata to the allOf schema
            for (Schema metadataOnlySchema: metadataOnlySchemas) {
                ModelUtils.copyMetadata(metadataOnlySchema, schema);
            }
        }
    }

    /*
     * Remove unsupported schemas (e.g. if, then) from allOf.
     *
     * @param schema Schema
     */
    protected void removeUnsupportedSchemasFromAllOf(Schema schema) {
        if (schema.getAllOf() == null) {
            return;
        }

        Iterator<Schema> iterator = schema.getAllOf().iterator();
        while (iterator.hasNext()) {
            Schema item = iterator.next();

            // remove unsupported schemas (e.g. if, then)
            if (ModelUtils.isUnsupportedSchema(openAPI, item)) {
                LOGGER.debug("Removed allOf sub-schema that's not yet supported: {}", item);
                iterator.remove();
            }
        }

        if (schema.getAllOf().size() == 0) {
            // no more schema in allOf so reset to null instead
            LOGGER.info("Unset/Removed allOf after cleaning up allOf sub-schemas that are not yet supported.");
            schema.setAllOf(null);
        }
    }

    protected Schema normalizeAllOf(Schema schema, Set<Schema> visitedSchemas) {
        removeUnsupportedSchemasFromAllOf(schema);

        refactorAllOfWithMetadataOnlySchemas(schema);

        if (schema.getAllOf() == null) {
            return schema;
        }

        for (Object item : schema.getAllOf()) {
            if (!(item instanceof Schema)) {
                throw new RuntimeException("Error! allOf schema is not of the type Schema: " + item);
            }
            // normalize allOf sub schemas one by one
            normalizeSchema((Schema) item, visitedSchemas);
        }

        // process rules here
        processUseAllOfRefAsParent(schema);

        return schema;
    }

    protected Schema normalizeAllOfWithProperties(Schema schema, Set<Schema> visitedSchemas) {
        removeUnsupportedSchemasFromAllOf(schema);

        if (schema.getAllOf() == null) {
            return schema;
        }

        // process rule to refactor properties into allOf sub-schema
        schema = processRefactorAllOfWithPropertiesOnly(schema);

        for (Object item : schema.getAllOf()) {
            if (!(item instanceof Schema)) {
                throw new RuntimeException("Error! allOf schema is not of the type Schema: " + item);
            }
            // normalize allOf sub schemas one by one
            normalizeSchema((Schema) item, visitedSchemas);
        }

        return schema;
    }

    protected Schema normalizeOneOf(Schema schema, Set<Schema> visitedSchemas) {
        // Remove duplicate oneOf entries
        ModelUtils.deduplicateOneOfSchema(schema);

        schema = processSimplifyOneOfEnum(schema);

        // simplify first as the schema may no longer be a oneOf after processing the rule below
        schema = processSimplifyOneOf(schema);

        // if it's still a oneOf, loop through the sub-schemas
        if (schema.getOneOf() != null) {
            for (int i = 0; i < schema.getOneOf().size(); i++) {
                // normalize oneOf sub schemas one by one
                Object item = schema.getOneOf().get(i);

                if (item == null) {
                    continue;
                }
                if (!(item instanceof Schema)) {
                    throw new RuntimeException("Error! oneOf schema is not of the type Schema: " + item);
                }

                // update sub-schema with the updated schema
                schema.getOneOf().set(i, normalizeSchema((Schema) item, visitedSchemas));
            }
            if (getRule(REMOVE_ALLOF_TO_PARENT_WITH_ONEOF_AND_DISCRIMINATOR)) {
                schema = removeAllOfToParentOneOfAndDiscriminator(schema);
            }
            schema = processReplaceOneOfByMapping(schema);
        } else {
            // normalize it as it's no longer an oneOf
            schema = normalizeSchema(schema, visitedSchemas);
        }

        return schema;
    }

    protected Schema normalizeAnyOf(Schema schema, Set<Schema> visitedSchemas) {
        //transform anyOf into enums if needed
        schema = processSimplifyAnyOfEnum(schema);
        if (schema.getAnyOf() == null) {
            return schema;
        }

        for (int i = 0; i < schema.getAnyOf().size(); i++) {
            // normalize anyOf sub schemas one by one
            Object item = schema.getAnyOf().get(i);

            if (item == null) {
                continue;
            }

            if (!(item instanceof Schema)) {
                throw new RuntimeException("Error! anyOf schema is not of the type Schema: " + item);
            }

            // update sub-schema with the updated schema
            schema.getAnyOf().set(i, normalizeSchema((Schema) item, visitedSchemas));
        }

        // process rules here
        schema = processSimplifyAnyOf(schema);

        // last rule to process as the schema may become String schema (not "anyOf") after the completion
        return normalizeSchema(processSimplifyAnyOfStringAndEnumString(schema), visitedSchemas);
    }

    protected Schema normalizeComplexComposedSchema(Schema schema, Set<Schema> visitedSchemas) {
        // loop through properties, if any
        if (ModelUtils.hasProperties(schema)) {
            normalizeProperties(schema, visitedSchemas);
        }

        processRemoveAnyOfOneOfAndKeepPropertiesOnly(schema);

        return normalizeSchema(schema, visitedSchemas);
    }

    // ===================== a list of rules =====================
    // all rules (functions ) start with the word "process"

    /**
     * Child schemas in `allOf` is considered a parent if it's a `$ref` (instead of inline schema).
     *
     * @param schema Schema
     */
    protected void processUseAllOfRefAsParent(Schema schema) {
        if (!getRule(REF_AS_PARENT_IN_ALLOF)) {
            return;
        }

        if (schema.getAllOf() == null) {
            return;
        }

        if (schema.getAllOf().size() == 1) {
            return;
        }

        for (Object item : schema.getAllOf()) {
            if (!(item instanceof Schema)) {
                throw new RuntimeException("Error! allOf schema is not of the type Schema: " + item);
            }
            Schema s = (Schema) item;

            if (StringUtils.isNotEmpty(s.get$ref())) {
                String ref = ModelUtils.getSimpleRef(s.get$ref());
                // TODO need to check for requestBodies?
                Schema refSchema = openAPI.getComponents().getSchemas().get(ref);
                if (refSchema == null) {
                    throw new RuntimeException("schema cannot be null with ref " + ref);
                }
                if (refSchema.getExtensions() == null) {
                    refSchema.setExtensions(new HashMap<>());
                }

                if (refSchema.getExtensions().containsKey(X_PARENT)) {
                    // doing nothing as x-parent already exists
                } else {
                    refSchema.getExtensions().put(X_PARENT, true);
                }

                LOGGER.debug("processUseAllOfRefAsParent added `x-parent: true` to {}", refSchema);
            }
        }
    }

    /**
     * Remove/hide the x-internal in operations and model.
     *
     * @param operation Operation
     */
    protected void processRemoveXInternalFromOperation(Operation operation) {
        if (!getRule(REMOVE_X_INTERNAL)) {
            return;
        }

        if (operation.getExtensions() == null) {
            return;
        }

        if (Boolean.parseBoolean(String.valueOf(operation.getExtensions().get(X_INTERNAL)))) {
            operation.getExtensions().remove(X_INTERNAL);
        }
    }

    /**
     * Keep only first tag in the operation if the operation has more than
     * one tag.
     *
     * @param operation Operation
     */
    protected void processKeepOnlyFirstTagInOperation(Operation operation) {
        if (!getRule(KEEP_ONLY_FIRST_TAG_IN_OPERATION)) {
            return;
        }

        if (operation.getTags() != null && !operation.getTags().isEmpty() && operation.getTags().size() > 1) {
            // has more than 1 tag
            String firstTag = operation.getTags().get(0);
            operation.setTags(null);
            operation.addTagsItem(firstTag);
        }
    }

    /**
     * Set the tag name for all operations
     *
     * @param operation Operation
     */
    protected void processSetTagsForAllOperations(Operation operation) {
        if (StringUtils.isEmpty(setTagsForAllOperations)) {
            return;
        }

        operation.setTags(null);
        operation.addTagsItem(setTagsForAllOperations);
    }

    /**
     * Set the tag name to operationId (or "default" if operationId is empty)
     *
     * @param operation Operation
     */
    protected void processSetTagsToOperationId(Operation operation) {
        if (!getRule(SET_TAGS_TO_OPERATIONID)) {
            return;
        }

        operation.setTags(null);
        if (StringUtils.isNotEmpty(operation.getOperationId())) {
            operation.addTagsItem(operation.getOperationId());
        } else { // default to "default" if operationId is empty
            operation.addTagsItem("default");
        }
    }

    /**
     * Set the tag name to the value of the provided vendor extension
     *
     * @param operation Operation
     */
    protected void processSetTagsToVendorExtension(Operation operation) {
        if (StringUtils.isEmpty(setTagsToVendorExtension)) {
            return;
        }

        if (operation.getExtensions() == null) {
            return;
        }

        if (operation.getExtensions().containsKey(setTagsToVendorExtension)) {
            operation.setTags(null);
            Object argObj = operation.getExtensions().get(setTagsToVendorExtension);
            if (argObj instanceof List) {
                List<String> tags = (List<String>) argObj;
                for (String tag : tags) {
                    operation.addTagsItem(tag);
                }
            } else {
                operation.addTagsItem(String.valueOf(argObj));
            }
        }
    }

    protected void processFixDuplicatedOperationId(Operation operation) {
        if (!getRule(FIX_DUPLICATED_OPERATIONID)) {
            return;
        }

        // skip null as default codegen will automatically generate one using path, http verb, etc
        if (operation.getOperationId() == null) {
            return;
        }

        String uniqueName = getUniqueString(operationIdSet, operation.getOperationId());

        if (!uniqueName.equals(operation.getOperationId())) {
            LOGGER.info("operationId {} renamed to {} to ensure uniqueness (enabled by openapi normalizer rule `FIX_DUPLICATED_OPERATIONID`)", operation.getOperationId(), uniqueName);
            operation.setOperationId(uniqueName);
        }
    }

    /**
     * If the schema contains anyOf/oneOf and properties, remove oneOf/anyOf as these serve as rules to
     * ensure inter-dependency between properties. It's a workaround as such validation is not supported at the moment.
     *
     * @param schema Schema
     */
    protected void processRemoveAnyOfOneOfAndKeepPropertiesOnly(Schema schema) {
        if (!getRule(REMOVE_ANYOF_ONEOF_AND_KEEP_PROPERTIES_ONLY)) {
            return;
        }

        boolean hasAnyOfOrOneOf = ModelUtils.hasOneOf(schema) || ModelUtils.hasAnyOf(schema);
        boolean notAllOf = schema.getAllOf() == null;
        if (hasAnyOfOrOneOf && ModelUtils.hasProperties(schema) && notAllOf) {
            // clear oneOf, anyOf
            schema.setOneOf(null);
            schema.setAnyOf(null);
        }
    }

    /**
     * If the schema is anyOf and the sub-schemas are either string or enum of string,
     * then simplify it to just enum of string as many generators do not yet support anyOf.
     *
     * @param schema Schema
     * @return Schema
     */
    protected Schema processSimplifyAnyOfStringAndEnumString(Schema schema) {
        if (!getRule(SIMPLIFY_ANYOF_STRING_AND_ENUM_STRING)) {
            return schema;
        }

        if (schema.getAnyOf() == null) {
            // ComposedSchema, Schema with `type: null`
            return schema;
        }

        Schema result = null, s0 = null, s1 = null;
        if (schema.getAnyOf().size() == 2) {
            s0 = ModelUtils.unaliasSchema(openAPI, (Schema) schema.getAnyOf().get(0));
            s1 = ModelUtils.unaliasSchema(openAPI, (Schema) schema.getAnyOf().get(1));
        } else {
            return schema;
        }

        s0 = ModelUtils.getReferencedSchema(openAPI, s0);
        s1 = ModelUtils.getReferencedSchema(openAPI, s1);

        // find the string schema (enum)
        if (s0 instanceof StringSchema && s1 instanceof StringSchema) {
            if (isEnum((StringSchema) s0)) { // s0 is enum, s1 is string
                result = (StringSchema) s0;
            } else if (isEnum((StringSchema) s1)) { // s1 is enum, s0 is string
                result = (StringSchema) s1;
            } else { // both are string
                result = schema;
            }
        } else {
            result = schema;
        }

        // set nullable
        if (schema.getNullable() != null) {
            result.setNullable(schema.getNullable());
        }

        // set default
        if (schema.getDefault() != null) {
            result.setDefault(schema.getDefault());
        }

        return result;
    }


    /**
     * If the schema is anyOf and all sub-schemas are enums (with one or more values),
     * then simplify it to a single enum schema containing all the values.
     *
     * @param schema Schema
     * @return Schema
     */
    protected Schema processSimplifyAnyOfEnum(Schema schema) {
        if (!getRule(SIMPLIFY_ONEOF_ANYOF_ENUM)) {
            return schema;
        }

        if (schema.getAnyOf() == null || schema.getAnyOf().isEmpty()) {
            return schema;
        }
        if(ModelUtils.hasOneOf(schema) || ModelUtils.hasAllOf(schema) || schema.getNot() != null) {
            //only convert to enum if anyOf is the only composition
            return schema;
        }

        return simplifyComposedSchemaWithEnums(schema, schema.getAnyOf(), "anyOf");
    }

    /**
     * If the schema is oneOf and all sub-schemas are enums (with one or more values),
     * then simplify it to a single enum schema containing all the values.
     *
     * @param schema Schema
     * @return Schema
     */
    protected Schema processSimplifyOneOfEnum(Schema schema) {
        if (!getRule(SIMPLIFY_ONEOF_ANYOF_ENUM)) {
            return schema;
        }

        if (schema.getOneOf() == null || schema.getOneOf().isEmpty()) {
            return schema;
        }
        if(ModelUtils.hasAnyOf(schema) || ModelUtils.hasAllOf(schema) || schema.getNot() != null) {
            //only convert to enum if oneOf is the only composition
            return schema;
        }

        return simplifyComposedSchemaWithEnums(schema, schema.getOneOf(), "oneOf");
    }

    /**
     * Simplifies a composed schema (oneOf/anyOf) where all sub-schemas are enums
     * to a single enum schema containing all the values.
     *
     * @param schema Schema to modify
     * @param subSchemas List of sub-schemas to check
     * @param composedType Type of composed schema ("oneOf" or "anyOf")
     * @return Simplified schema
     */
    protected Schema simplifyComposedSchemaWithEnums(Schema schema, List<Object> subSchemas, String composedType) {
        Schema enumSchema = EnumUtils.simplifyComposedSchemaWithEnums(schema, subSchemas, composedType, openAPI);
        if (hasComposedSchemaWithEnumsBeenSimplified(schema, composedType)) {
            LOGGER.debug(ONE_OF_ANY_OF_ENUM_SIMPLIFIED, composedType, enumSchema, SIMPLIFY_ONEOF_ANYOF_ENUM);
        }
        return enumSchema;
    }

    private boolean hasComposedSchemaWithEnumsBeenSimplified(Schema schema, String composedType) {
        boolean oneOfSimplified = ONE_OF.equals(composedType) && schema.getOneOf() == null;
        boolean anyOfSimplified = ANY_OF.equals(composedType) && schema.getAnyOf() == null;
        return oneOfSimplified || anyOfSimplified;
    }

    /**
     * If the schema is oneOf and the sub-schemas is null, set `nullable: true`
     * instead.
     * If there's only one sub-schema, simply return the sub-schema directly.
     *
     * @param schema Schema
     * @return Schema
     */
    protected Schema processSimplifyOneOf(Schema schema) {
        if (!getRule(SIMPLIFY_ONEOF_ANYOF)) {
            return schema;
        }

        List<Schema> oneOfSchemas = schema.getOneOf();
        if (oneOfSchemas != null) {
            // simplify any type with 6 sub-schemas (string, integer, etc) in oneOf
            if (oneOfSchemas.size() == 6) {
                TreeSet<String> ts = new TreeSet<>();
                for (Schema s : oneOfSchemas) {
                    s = ModelUtils.getReferencedSchema(openAPI, s);
                    String type = ModelUtils.getType(s);
                    if (type == null) {
                        LOGGER.debug("Error null type found in schema when simplifying any type with 6 sub-schemas: {}", s);
                    } else {
                        ts.add(type);
                    }
                }

                if (ts.equals(anyTypeTreeSet)) {
                    Schema anyType = new Schema();
                    anyType.setDescription(schema.getDescription());
                    anyType.setNullable(schema.getNullable());
                    anyType.setExtensions(schema.getExtensions());
                    anyType.setTitle(schema.getTitle());
                    anyType.setExample(schema.getExample());
                    anyType.setExamples(schema.getExamples());
                    anyType.setDefault(schema.getDefault());
                    anyType.setDeprecated(schema.getDeprecated());
                    return anyType;
                }
            }

            schema = simplifyOneOfAnyOfWithOnlyOneNonNullSubSchema(openAPI, schema, oneOfSchemas);
            clearOneOf(schema);
        }

        return schema;
    }

    /**
     * Removes the {@code oneOf} from the schema if it is considered to not contain information that the generator can
     * currently act upon. The schema is left untouched if all the {@code oneOf} branches contain an OAS 3.1 {@code const}.
     * This since that structure can potentially be used for enum interpretation.
     */
    private void clearOneOf(Schema schema) {
        if (ModelUtils.isIntegerSchema(schema) || ModelUtils.isNumberSchema(schema) || ModelUtils.isStringSchema(schema)) {
            if (!isOneOfOfConsts(schema)) {
                schema.setOneOf(null);
            }
        }
    }

    /**
     * Ensure inheritance is correctly defined for OneOf and Discriminators.
     *
     * For schemas containing oneOf and discriminator.propertyName:
     * <ul>
     *  <li>Create the mappings as $refs</li>
     *  <li>Remove OneOf</li>
     * </ul>
     */
    protected Schema processReplaceOneOfByMapping(Schema parent) {
        if (!getRule(REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING) || parent.getOneOf() == null) {
            return parent;
        }
        Discriminator discriminator = parent.getDiscriminator();
        if (discriminator == null) {
            return parent;
        }
        boolean inlineSchema = isInlineSchema(parent);
        if (inlineSchema) {
            LOGGER.warn("Inline oneOf schema not supported by REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING normalization");
            return parent;
        }
        if (getRule(REMOVE_ALLOF_TO_PARENT_WITH_ONEOF_AND_DISCRIMINATOR)) {
            // only use this rule if there are more properties
            Set<String> allProperties = getAllProperties(parent, new LinkedHashSet<>());
            if (allProperties.size() == 1 && allProperties.contains(discriminator.getPropertyName())) {
                return parent;
            }
        }
        boolean hasMapping = discriminator.getMapping() != null;
        boolean hasProperty = findProperty(parent, discriminator.getPropertyName(), false, new HashSet<>()) != null;
        if (ModelUtils.hasOneOf(parent)) {
            Map<String, String> mappings = new TreeMap<>();
            for (Schema child : ((List<Schema>) parent.getOneOf())) {
                if (ModelUtils.hasRef(child)) {
                    String ref = child.get$ref();
                    String simpleRef = ModelUtils.getSimpleRef(ref);
                    String key = null;
                    if (hasMapping) {
                        key = discriminator.getMapping().entrySet().stream()
                                .filter(entry -> ref.equals(entry.getValue()) || simpleRef.equals(entry.getValue()))
                                .map(Map.Entry::getKey)
                                .findAny()
                                .orElse(null);
                    }
                    if (key == null) {
                        String keyInChild = getDiscriminatorValue(ref, discriminator.getPropertyName(), hasProperty, new LinkedHashSet<>(List.of(parent)));
                        key = keyInChild;
                    }
                    if (key == null) {
                        key = simpleRef;
                    }
                    mappings.put(key, ref);
                }
            }
            discriminator.setMapping(mappings);
            String parentName = openAPI.getComponents().getSchemas().entrySet().stream()
                    .filter(entry -> entry.getValue() == parent)
                    .map(Map.Entry::getKey)
                    .findAny()
                    .orElse(null);
            if (parentName != null) {
                for (String mapping : discriminator.getMapping().values()) {
                    String refSchemaName = ModelUtils.getSimpleRef(mapping);
                    Schema child = ModelUtils.getSchema(openAPI, refSchemaName);
                    if (child == null) {
                        child = ModelUtils.getSchema(openAPI, mapping);
                    }
                    if (child != null) {
                        ensureInheritanceForDiscriminatorMapping(parent, child, parentName, new HashSet<>());
                    }
                }
                parent.setOneOf(null);
            }
        }
        return parent;
    }

    private boolean isInlineSchema(Schema schema) {
        if (openAPI.getComponents()!=null && openAPI.getComponents().getSchemas()!=null) {
            int identity = System.identityHashCode(schema);
            for (Schema componentSchema: openAPI.getComponents().getSchemas().values()) {
                if (System.identityHashCode(componentSchema) == identity) {
                    return false;
                }
            }
        }
        return true;
    }

    /**
     * Best effort to retrieve a good discriminator value.
     * By order of precedence:
     * <ul>
     *  <li>x-discriminator-value</li>
     *  <li>single enum value for attribute used by the discriminator.propertyName</li>
     *  <li>hame of the schema</li>
     * </ul>
     *
     * @param refSchema $ref value like #/components/schemas/Dog
     * @param discriminatorPropertyName name of the property used in the discriminator mapping
     * @param propertyAlreadyPresent if true, delete the property in the referenced schemas to avoid duplicates
     *
     * @return the name
     */
    protected String getDiscriminatorValue(String refSchema, String discriminatorPropertyName, boolean propertyAlreadyPresent, Set<Schema> visitedSchemas) {
        String schemaName = ModelUtils.getSimpleRef(refSchema);
        Schema schema = ModelUtils.getSchema(openAPI, schemaName);
        Schema property = findProperty(schema, discriminatorPropertyName, propertyAlreadyPresent, visitedSchemas);
        if (schema != null && schema.getExtensions() != null) {
            Object discriminatorValue = schema.getExtensions().get("x-discriminator-value");
            if (discriminatorValue != null) {
                return discriminatorValue.toString();
            }
        }

        // find the discriminator value as a unique enum value
        property = ModelUtils.getReferencedSchema(openAPI, property);
        if (property != null) {
            List enums = property.getEnum();
            if (enums != null && enums.size() == 1) {
                return enums.get(0).toString();
            }
        }

        return schemaName;
    }

    /**
     * find a property under the schema.
     *
     * @param schema
     * @param propertyName property to find
     * @param toDelete if true delete the found property
     * @param visitedSchemas avoid infinite recursion
     * @return found property or null if not found.
     */
    private Schema findProperty(Schema schema, String propertyName, boolean toDelete, Set<Schema> visitedSchemas) {
        schema = ModelUtils.getReferencedSchema(openAPI, schema);
        if (propertyName == null || schema == null || visitedSchemas.contains(schema)) {
            return null;
        }
        visitedSchemas.add(schema);
        Map<String, Schema>  properties = schema.getProperties();
        if (properties != null) {
            Schema property = ModelUtils.getReferencedSchema(openAPI, properties.get(propertyName));
            if (property != null) {
                if (toDelete) {
                    if (schema.getProperties().remove(propertyName) != null) {
                        LOGGER.info("property " + propertyName + " has been removed in REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING normalization");
                        if (schema.getProperties().isEmpty()) {
                            schema.setProperties(null);
                        }
                    }
                }
                return property;
            }
        }
        List<Schema> allOfs = schema.getAllOf();
        if (allOfs != null) {
            for (Schema child : allOfs) {
                Schema found = findProperty(child, propertyName, toDelete, visitedSchemas);
                if (found != null) {
                    return found;
                }
            }
        }

        return null;
    }


    protected Schema removeAllOfToParentOneOfAndDiscriminator(Schema parent) {
        if (ModelUtils.hasOneOf(parent)) {
            Discriminator discriminator = parent.getDiscriminator();
            if (discriminator == null || discriminator.getPropertyName() == null) {
                return parent;
            }
            if (getRule(REPLACE_ONE_OF_BY_DISCRIMINATOR_MAPPING)) {
                // only use this rule if the discriminatorProperty is the only property
                Set<String> allProperties = getAllProperties(parent, new LinkedHashSet<>());
                if (allProperties.size() > 1 || !allProperties.contains(discriminator.getPropertyName())) {
                    return parent;
                }
            }
            List<Schema> children = ((List<Schema>)parent.getOneOf()).stream()
                    .map(child-> getChildReferencingParent(parent, child, null, new LinkedHashSet<Schema>()))
                    .filter(Objects::nonNull)
                    .collect(Collectors.toList());
            if (children.size() == parent.getOneOf().size()) {
                if (((List<Schema>)parent.getOneOf()).stream().allMatch(ModelUtils::hasRef)) {
                    Map<String, String> mappings = new TreeMap<>();
                    for (Schema child: ((List<Schema>)parent.getOneOf())) {
                        String discriminatorValue = null;
                        String childRef = child.get$ref();
                        if (discriminator.getMapping() != null) {
                            String simpleChildRef = ModelUtils.getSimpleRef(childRef);
                            for (Map.Entry<String, String> entry : discriminator.getMapping().entrySet()) {
                                String ref = entry.getValue();
                                if (childRef.equals(ref) || simpleChildRef.equals(ref)) {
                                    /* matching predefined mapping
                                    * for example:
                                    * mapping:
                                    *   dog: Dog
                                    *
                                    * or
                                    * mapping:
                                    *   dog: #/components/schemas/Dog
                                    */
                                    discriminatorValue = entry.getKey();
                                    break;
                                }
                            }
                        }
                        if (discriminatorValue == null) {
                            discriminatorValue = getDiscriminatorValue(childRef, discriminator.getPropertyName(), false, new LinkedHashSet<>());
                        }
                        mappings.put(discriminatorValue, childRef);

                    }
                    if (mappings.size() == parent.getOneOf().size()) {
                        discriminator.setMapping(mappings);

                        // remove the allOf to the parent
                        LOGGER.info("Removing allOf, oneOf takes precedence");
                        for (Schema child : children) {
                            ((List<Schema>) child.getAllOf()).removeIf(s -> ModelUtils.hasRef(s) && ModelUtils.getReferencedSchema(openAPI, s) == parent);
                        }
                    }
                }

            }
        }
        return parent;
    }

    private Set<String> getAllProperties(Schema schema, LinkedHashSet<Object> visitedSchema) {
        if (!visitedSchema.add(schema)) {
            return Collections.emptySet();
        }
        HashSet<String> properties = new HashSet<>();
        if (ModelUtils.hasProperties(schema)) {
            properties.addAll(schema.getProperties().keySet());
        }
        if (ModelUtils.hasAllOf(schema)) {
            for (Schema s: (List<Schema>)schema.getAllOf()) {
                properties.addAll(getAllProperties(ModelUtils.getReferencedSchema(openAPI, s), visitedSchema));
            }
        }
        return properties;
    }

//    protected Schema findChildWithAllOfToSchema(Schema parent, Schema child, Set<Schema> visitedSchemas) {
//        if (child == null) {
//            return null;
//        }
//        if (!visitedSchemas.add(child)) {
//            return null;
//        }
//        if (ModelUtils.hasAllOf(child)) {
//            for (Schema s: (List<Schema>)child.getAllOf()) {
//                if (s == parent) {
//                    return child;
//                }
//                Schema found = findChildWithAllOfToSchema(s, child, visitedSchemas);
//                if (found != null) {
//                    return found;
//                }
//            }
//        }
//        return null;
//    }

//    /**
//     * ensure that all schemas referenced in the discriminator mapping has an allOf to the parent schema.
//     *
//     * This allows DefaultCodeGen to detect inheritance.
//     *
//     * @param parent parent schma
//     * @param parentName name of the parent schema
//     */
//    protected void ensureInheritanceForDiscriminatorMappings(Schema parent) {
//        Discriminator discriminator = parent.getDiscriminator();
//        if (discriminator == null) {
//            return;
//        }
//        if (discriminator.getMapping() != null) {
//            for (String mapping : discriminator.getMapping().values()) {
//                String refSchemaName = ModelUtils.getSimpleRef(mapping);
//                Schema child = ModelUtils.getSchema(openAPI, refSchemaName);
//                if (child != null) {
//                    if (parentName != null) {
//                        ensureInheritanceForDiscriminatorMapping(parent, child, parentName, new HashSet<>());
//                    }
//                }
//            }
//        }
//        parent.setOneOf(null);
//    }

    /**
     * If not already present, add in the child an allOf referencing the parent.
     */
    protected void ensureInheritanceForDiscriminatorMapping(Schema parent, Schema child, String parentName, Set<Schema> visitedSchemas) {
        String reference = "#/components/schemas/" + parentName;
        List<Schema> allOf = child.getAllOf();
        if (allOf != null) {
            if (isParentReferencedInChild(parent, child, reference, visitedSchemas)) {
                // already done, so no need to add
                return;
            }
            Schema refToParent = new Schema<>().$ref(reference);
            allOf.add(refToParent);
        } else {
            allOf = new ArrayList<>();
            child.setAllOf(allOf);
            Schema refToParent = new Schema<>().$ref(reference);
            allOf.add(refToParent);
            Map<String, Schema> childProperties = child.getProperties();
            if (childProperties != null) {
                // move the properties inside the new allOf.
                Schema newChildProperties = new Schema<>()
                        .properties(childProperties)
                        .additionalProperties(child.getAdditionalProperties());
                ModelUtils.copyMetadata(child, newChildProperties);
                allOf.add(newChildProperties);
                child.properties(null)
                        .type(null)
                        .additionalProperties(null)
                        .description(null)
                        ._default(null)
                        .deprecated(null)
                        .example(null)
                        .examples(null)
                        .readOnly(null)
                        .writeOnly(null)
                        .title(null);
            }
        }
    }

    private Schema getChildReferencingParent(Schema parent, Schema child, String reference, Set<Schema> visitedSchemas) {
        if (child == null || visitedSchemas.contains(child)) {
            return null;
        }
        if (reference != null && child.get$ref() != null && (child.get$ref().equals(reference) || ModelUtils.getSimpleRef(child.get$ref()).equals(reference))) {
            return child;
        }
        child = ModelUtils.getReferencedSchema(openAPI, child);
        if (!visitedSchemas.add(child)) {
            return null;
        }
        List<Schema> allOf = child.getAllOf();
        if (allOf != null) {
            for (Schema  schema : allOf) {
                schema = ModelUtils.getReferencedSchema(openAPI, schema);
                if (schema == parent) {
                    return child;
                }
                Schema found  = getChildReferencingParent(parent, schema, reference, visitedSchemas);
                if (found != null) {
                    return found;
                }
            }
        }
        return null;
    }

        /**
         * return true if the child as an allOf referencing the parent schema.
         */
    private boolean isParentReferencedInChild(Schema parent, Schema child, String reference, Set<Schema> visitedSchemas) {
        return getChildReferencingParent(parent, child, reference, visitedSchemas) != null;
    }

    /**
     * Set nullable to true in array/set if needed.
     *
     * @param schema Schema
     * @return Schema
     */
    protected Schema processSetArraytoNullable(Schema schema) {
        if (!getRule(SET_CONTAINER_TO_NULLABLE)) {
            return schema;
        }

        if (Boolean.TRUE.equals(schema.getUniqueItems())) { // a set
            if (updateSetToNullable) {
                return setNullable(schema);
            }
        } else { // array
            if (updateArrayToNullable) {
                return setNullable(schema);
            }
        }

        return schema;
    }

    /**
     * Set nullable to true in primitive types (e.g. string) if needed.
     *
     * @param schema Schema
     * @return Schema
     */
    protected Schema processSetPrimitiveTypesToNullable(Schema schema) {
        if (!getRule(SET_PRIMITIVE_TYPES_TO_NULLABLE)) {
            return schema;
        }

        if (updateStringToNullable && "string".equals(schema.getType())) {
            return setNullable(schema);
        } else if (updateIntegerToNullable && "integer".equals(schema.getType())) {
            return setNullable(schema);
        } else if (updateNumberToNullable && "number".equals(schema.getType())) {
            return setNullable(schema);
        } else if (updateBooleanToNullable && "boolean".equals(schema.getType())) {
            return setNullable(schema);
        }

        return schema;
    }

    protected Schema setNullable(Schema schema) {
        if (schema.getNullable() != null || (schema.getExtensions() != null && schema.getExtensions().containsKey(X_NULLABLE))) {
            // already set, don't overwrite
            return schema;
        }
        schema.setNullable(true);
        return schema;
    }

    /**
     * Set nullable to true in map if needed.
     *
     * @param schema Schema
     * @return Schema
     */
    protected Schema processSetMapToNullable(Schema schema) {
        if (!getRule(SET_CONTAINER_TO_NULLABLE)) {
            return schema;
        }

        if (updateMapToNullable) {
            return setNullable(schema);
        }

        return schema;
    }

    /**
     * If the schema is anyOf and the sub-schemas is null, set `nullable: true` instead.
     * If there's only one sub-schema, simply return the sub-schema directly.
     *
     * @param schema Schema
     * @return Schema
     */
    protected Schema processSimplifyAnyOf(Schema schema) {
        if (!getRule(SIMPLIFY_ONEOF_ANYOF)) {
            return schema;
        }

        List<Schema> anyOfSchemas = schema.getAnyOf();
        if (anyOfSchemas != null) {
            // simplify any type with 6 sub-schemas (string, integer, etc) in anyOf
            if (anyOfSchemas.size() == 6) {
                TreeSet<String> ts = new TreeSet<>();
                for (Schema s : anyOfSchemas) {
                    s = ModelUtils.getReferencedSchema(openAPI, s);
                    String type = ModelUtils.getType(s);
                    if (type == null) {
                        LOGGER.debug("Error null type found in schema when simplifying any type with 6 sub-schemas: {}", s);
                    } else {
                        ts.add(type);
                    }
                }

                if (ts.equals(anyTypeTreeSet)) {
                    Schema anyType = new Schema();
                    anyType.setDescription(schema.getDescription());
                    anyType.setNullable(schema.getNullable());
                    anyType.setExtensions(schema.getExtensions());
                    anyType.setTitle(schema.getTitle());
                    anyType.setExample(schema.getExample());
                    anyType.setExamples(schema.getExamples());
                    anyType.setDefault(schema.getDefault());
                    anyType.setDeprecated(schema.getDeprecated());
                    return anyType;
                }
            }

            schema = simplifyOneOfAnyOfWithOnlyOneNonNullSubSchema(openAPI, schema, anyOfSchemas);
        }

        return schema;
    }

    /**
     * If the schema is boolean and its enum is defined,
     * then simply it to just boolean.
     *
     * @param schema Schema
     */
    protected void processSimplifyBooleanEnum(Schema schema) {
        if (!getRule(SIMPLIFY_BOOLEAN_ENUM)) {
            return;
        }

        if (schema instanceof BooleanSchema) {
            BooleanSchema bs = (BooleanSchema) schema;
            if (isEnumSchema(bs)) {
                bs.setEnum(null);
            }
        }
    }

    /**
     * If the schema is integer and the max value is invalid (out of bound)
     * then add x-unsigned to use unsigned integer/long instead.
     *
     * @param schema Schema
     */
    protected void processAddUnsignedToIntegerWithInvalidMaxValue(Schema schema) {
        if (!getRule(ADD_UNSIGNED_TO_INTEGER_WITH_INVALID_MAX_VALUE)) {
            return;
        }

        if (schema instanceof IntegerSchema) {
            if (ModelUtils.isLongSchema(schema)) {
                if ("18446744073709551615".equals(String.valueOf(schema.getMaximum())) &&
                        "0".equals(String.valueOf(schema.getMinimum()))) {
                    schema.addExtension("x-unsigned", true);
                }
            } else {
                if ("4294967295".equals(String.valueOf(schema.getMaximum())) &&
                        "0".equals(String.valueOf(schema.getMinimum()))) {
                    schema.addExtension("x-unsigned", true);
                }
            }
        }
    }

    /**
     * When set to true, refactor schema with allOf and properties in the same level to a schema with allOf only and
     * the allOf contains a new schema containing the properties in the top level.
     *
     * @param schema Schema
     * @return Schema
     */
    protected Schema processRefactorAllOfWithPropertiesOnly(Schema schema) {
        if (!getRule(REFACTOR_ALLOF_WITH_PROPERTIES_ONLY)) {
            return schema;
        }

        Map<String, Schema> originalProperties = schema.getProperties();
        List<String> originalRequired = schema.getRequired();

        ObjectSchema os = new ObjectSchema();
        // set the properties, etc of the new schema to the properties of schema
        os.setProperties(originalProperties);
        os.setAdditionalProperties(schema.getAdditionalProperties());
        os.setNullable(schema.getNullable());
        os.setDescription(schema.getDescription());
        os.setDeprecated(schema.getDeprecated());
        os.setExample(schema.getExample());
        os.setExamples(schema.getExamples());
        os.setTitle(schema.getTitle());

        // Schema#setRequired only keeps names present in properties, so clear them first to retain inherited required names
        schema.setProperties(null);

        // Split required properties between local and inherited
        if (originalRequired != null) {
            List<String> localRequired = new ArrayList<>();
            List<String> inheritedRequired = new ArrayList<>();
            
            for (String req : originalRequired) {
                if (originalProperties != null && originalProperties.containsKey(req)) {
                    localRequired.add(req);
                } else {
                    inheritedRequired.add(req);
                }
            }
            
            if (!localRequired.isEmpty()) {
                os.setRequired(localRequired);
            }
            
            if (!inheritedRequired.isEmpty()) {
                schema.setRequired(inheritedRequired);
            } else {
                schema.setRequired(null);
            }
        }

        schema.getAllOf().add(os);  // move new schema as a child schema of allOf
        // clean up by removing properties, etc
        schema.setAdditionalProperties(null);
        schema.setNullable(null);
        schema.setDescription(null);
        schema.setDeprecated(null);
        schema.setExample(null);
        schema.setExamples(null);
        schema.setTitle(null);

        // at this point the schema becomes a simple allOf (no properties) with an additional schema containing
        // the properties. Normalize it before returning.
        return normalizeSchema(schema, new HashSet<>());
    }

    /**
     * When set to true, normalize schema so that it works well with the generator.
     *
     * @param schema         Schema
     * @param visitedSchemas a set of visited schemas
     * @return Schema
     */
    protected Schema processNormalize31Spec(Schema schema, Set<Schema> visitedSchemas) {
        if (!getRule(NORMALIZE_31SPEC)) {
            return schema;
        }

        if (schema == null) {
            return null;
        }

        normalizeExclusiveMinMax31(schema);

        if (schema instanceof JsonSchema &&
                schema.get$schema() == null && schema.getTypes() == null && schema.getType() == null) {
            // convert any type in v3.1 to empty schema (any type in v3.0 spec), any type example:
            // components:
            //  schemas:
            //    any_type: {}
            Schema sc = new Schema<>();

            // copy description, title, etc
            ModelUtils.copyMetadata(schema, sc);

            // additional properties set?
            if (schema.getAdditionalProperties() != null) {
                sc.setAdditionalProperties(schema.getAdditionalProperties());
            }

            return sc;
        }

        // return schema if nothing in 3.1 spec types to normalize
        if (schema.getTypes() == null) {
            return schema;
        }

        // process null
        if (schema.getTypes().contains("null")) {
            schema.setNullable(true);
            schema.getTypes().remove("null");
        }

        // process const
        if (schema.getConst() != null) {
            schema.setEnum(Arrays.asList(schema.getConst()));
            schema.setConst(null);
        }

        // only one item (type) left
        if (schema.getTypes().size() == 1) {
            String type = String.valueOf(schema.getTypes().iterator().next());
            if (ModelUtils.isArraySchema(schema)) {
                ArraySchema as = new ArraySchema();
                as.setDescription(schema.getDescription());
                as.setDefault(schema.getDefault());
                as.setTitle(schema.getTitle());
                if (schema.getExample() != null) {
                    as.setExample(schema.getExample());
                }
                if (schema.getExamples() != null) {
                    as.setExamples(schema.getExamples());
                }
                as.setMinItems(schema.getMinItems());
                as.setMaxItems(schema.getMaxItems());
                as.setExtensions(schema.getExtensions());
                as.setXml(schema.getXml());
                as.setNullable(schema.getNullable());
                as.setUniqueItems(schema.getUniqueItems());
                as.setDeprecated(schema.getDeprecated());
                as.setReadOnly(schema.getReadOnly());
                as.setWriteOnly(schema.getWriteOnly());
                if (schema.getItems() != null) {
                    // `items` is also a json schema
                    if (StringUtils.isNotEmpty(schema.getItems().get$ref())) {
                        Schema ref = new Schema();
                        ref.set$ref(schema.getItems().get$ref());
                        as.setItems(ref);
                    } else { // inline schema (e.g. model, string, etc)
                        Schema updatedItems = normalizeSchema(schema.getItems(), visitedSchemas);
                        as.setItems(updatedItems);
                    }
                } else {
                    // when items is not defined, default to any type
                    as.setItems(new Schema());
                }

                return as;
            } else { // other primitive type such as string
                // set type (3.0 spec) directly
                schema.setType(type);
            }
        } else { // more than 1 item
            // convert to anyOf and keep all other attributes (e.g. nullable, description)
            // the same. No need to handle null as it should have been removed at this point.
            for (Object type : schema.getTypes()) {
                switch (String.valueOf(type)) {
                    case "string":
                        schema.addAnyOfItem(new StringSchema());
                        break;
                    case "integer":
                        schema.addAnyOfItem(new IntegerSchema());
                        break;
                    case "number":
                        schema.addAnyOfItem(new NumberSchema());
                        break;
                    case "boolean":
                        schema.addAnyOfItem(new BooleanSchema());
                        break;
                    default:
                        LOGGER.error("Type {} not yet supported in openapi-normalizer to process OpenAPI 3.1 spec with multiple types.", String.valueOf(type));
                        LOGGER.error("Please report the issue via https://github.com/OpenAPITools/openapi-generator/issues/new/.");
                }
            }
        }

        return schema;
    }

    /**
     * Normalizes OAS 3.1 binary content media schemas to the OAS 3.0 binary schema shape.
     *
     * @param schema Schema to normalize
     */
    protected void normalizeBinaryContentSchema31(Schema<?> schema) {
        if (!getRule(NORMALIZE_31SPEC)) {
            return;
        }
        if (schema == null || schema.get$ref() != null) {
            return;
        }
        if (StringUtils.isNotBlank(schema.getFormat()) || StringUtils.isNotBlank(schema.getContentEncoding())) {
            return;
        }
        if (!isContentMediaType(schema.getContentMediaType(), APPLICATION_OCTET_STREAM)) {
            return;
        }
        if (!isStringTypeOrTypeAbsent(schema)) {
            return;
        }

        if (schema.getTypes() != null && !schema.getTypes().isEmpty()) {
            schema.setType("string");
        } else {
            ModelUtils.setType(schema, "string");
        }
        schema.setFormat("binary");
    }

    /**
     * Checks whether the schema has no type or only string/null types.
     *
     * @param schema Schema to check
     * @return true if the schema can be treated as a string schema
     */
    protected boolean isStringTypeOrTypeAbsent(Schema<?> schema) {
        boolean hasType = StringUtils.isNotBlank(schema.getType());
        boolean hasTypes = schema.getTypes() != null && !schema.getTypes().isEmpty();
        if (!hasType && !hasTypes) {
            return true;
        }
        if (hasType) {
            return "string".equals(schema.getType());
        }
        return schema.getTypes().stream()
                .map(String::valueOf)
                .allMatch(type -> "string".equals(type) || "null".equals(type));
    }

    /**
     * Compares media types without parameters and case sensitivity.
     *
     * @param actualContentMediaType   Actual media type
     * @param expectedContentMediaType Expected media type
     * @return true if the media types match
     */
    protected boolean isContentMediaType(String actualContentMediaType, String expectedContentMediaType) {
        String normalizedContentMediaType = StringUtils.substringBefore(actualContentMediaType, ";");
        return StringUtils.equalsIgnoreCase(StringUtils.trim(normalizedContentMediaType), expectedContentMediaType);
    }

    private void normalizeExclusiveMinMax31(Schema<?> schema) {
        if (schema == null || schema.get$ref() != null) return;

        // OAS 3.1 numeric exclusiveMinimum
        BigDecimal exclusiveMinValue = schema.getExclusiveMinimumValue();
        if (exclusiveMinValue != null) {
            BigDecimal minimum = schema.getMinimum();

            if (minimum == null) {
                schema.setMinimum(exclusiveMinValue);
                schema.setExclusiveMinimum(Boolean.TRUE);
            } else {
                int cmp = exclusiveMinValue.compareTo(minimum);

                if (cmp > 0) {
                    schema.setMinimum(exclusiveMinValue);
                    schema.setExclusiveMinimum(Boolean.TRUE);
                } else if (cmp == 0) {
                    schema.setExclusiveMinimum(Boolean.TRUE);
                }
            }
        }

        // OAS 3.1 numeric exclusiveMaximum
        BigDecimal exclusiveMaxValue = schema.getExclusiveMaximumValue();
        if (exclusiveMaxValue != null) {
            BigDecimal maximum = schema.getMaximum();

            if (maximum == null) {
                schema.setMaximum(exclusiveMaxValue);
                schema.setExclusiveMaximum(Boolean.TRUE);
            } else {
                int cmp = exclusiveMaxValue.compareTo(maximum);

                if (cmp < 0) {
                    schema.setMaximum(exclusiveMaxValue);
                    schema.setExclusiveMaximum(Boolean.TRUE);
                } else if (cmp == 0) {
                    schema.setExclusiveMaximum(Boolean.TRUE);
                }
            }
        }
    }


    // ===================== end of rules =====================

    // Base class for filters. It provides parsing logic and utility functions for filters.
    // All filters should have the same syntax:
    // `filterName:value1|value2|value3` and multiple filters can be separated by `;`.
    protected static abstract class BaseFilter {
        protected boolean hasFilter;
        private final String input;
        // Key - filtering method, value - set of accepted values.
        // For example, to filter operations by method the key would be "method" and the value is a set of {"get", "post"}.
        protected Map<String, Set<String>> filteringMethodsMap = new HashMap<>();

        protected BaseFilter(String input) {
            this.input = input.trim();
        }

        public boolean hasFilter() {
            return hasFilter;
        }

        /**
         * Perform the parsing of the filter string.
         *
         * @return true if filters need to be processed
         */
        public boolean parse() {
            if (StringUtils.isEmpty(input)) {
                return false;
            }
            try {
                doParse();
                return hasFilter();
            } catch (RuntimeException e) {
                String usage = usageMessage();
                String message = String.format(Locale.ROOT, "%s Input: `%s`. Error: %s", usage, input, e.getMessage());
                // throw an exception. This is a breaking change compared to pre 7.16.0
                // Workaround: fix the syntax!
                throw new IllegalArgumentException(message);
            }
        }

        // Defines the filtering methods supported by the filter.
        // Can be overridden by child classes to customize filtering.
        public abstract Set<String> filteringMethods();

        // Defines the usage message for the filter. This is used for logging purposes when the filter syntax is incorrect.
        public abstract String usageMessage();

        private void doParse() {
            Set<String> filteringMethods = filteringMethods();
            for (String filter : input.split(";")) {
                filter = filter.trim();
                String[] filterStrs = filter.split(":");
                if (filterStrs.length != 2) { // only support filter with : at the moment
                    throw new IllegalArgumentException("filter with no value not supported :[" + filter + "]");
                } else {
                    String filterKey = filterStrs[0].trim();
                    String filterValue = filterStrs[1];
                    Set<String> parsedFilters = splitByPipe(filterValue);
                    hasFilter = true;

                    boolean found = false;
                    for (String method : filteringMethods) {
                        if (method.equals(filterKey)) {
                            found = true;
                            filteringMethodsMap.put(filterKey, parsedFilters);
                            break;
                        }
                    }
                    if (!found) {
                        parse(filterKey, filterValue);
                    }
                }
            }
        }

        /**
         * Split the filterValue by pipe.
         *
         * @return the split values.
         */
        protected Set<String> splitByPipe(String filterValue) {
            return Arrays.stream(filterValue.split("[|]"))
                    .filter(Objects::nonNull)
                    .map(String::trim)
                    .collect(Collectors.toCollection(HashSet::new));
        }

        /**
         * Parse non default filtering methods.
         *
         * Override this method to add custom parsing logic.
         *
         * By default throws IllegalArgumentException.
         *
         * @param filterName name of the filter
         * @param filterValue value of the filter
         */
        protected void parse(String filterName, String filterValue) {
            parseFails(filterName, filterValue);
        }

        protected void parseFails(String filterName, String filterValue) {
            throw new IllegalArgumentException("filter not supported :[" + filterName + ":" + filterValue + "]");
        }

        protected boolean logIfMatch(String filterName, String subjectId, boolean filterMatched) {
            if (filterMatched) {
                logMatch(filterName, subjectId);
            }
            return filterMatched;
        }

        protected abstract void logMatch(String filterName, String subjectId);

        protected Logger getLogger() {
            return OpenAPINormalizer.LOGGER;
        }
    }

    // Filter for API operations
    protected static class Filter extends BaseFilter {
        public static final String OPERATION_ID = "operationId";
        public static final String METHOD = "method";
        public static final String TAG = "tag";
        public static final String PATH = "path";
        // Keep next four fields for backward compatibility of custom made filters. New filters should use filteringMethodsMap directly.
        protected Set<String> operationIdFilters = Collections.emptySet();
        protected Set<String> methodFilters = Collections.emptySet();
        protected Set<String> tagFilters = Collections.emptySet();
        protected Set<String> pathStartingWithFilters = Collections.emptySet();

        protected Filter(String filters) {
            super(filters);
        }

        @Override
        public Set<String> filteringMethods() {
            return Set.of(OPERATION_ID, METHOD, TAG, PATH);
        }

        @Override
        public String usageMessage() {
            return String.format(Locale.ROOT,
                        "FILTER rule must be in the form of `%s:name1|name2|name3` or `%s:get|post|put` or `%s:tag1|tag2|tag3` or `%s:/v1|/v2`.",
                        Filter.OPERATION_ID, Filter.METHOD, Filter.TAG, Filter.PATH);
        }

        @Override
        protected void logMatch(String filterName, String subjectId) {
            getLogger().info("Operation `{}` matches the {} filter and remains", subjectId, filterName);
        }

        // Having that just to fill the fields for backward compatibility of custom made filters
        @Override
        public boolean parse() {
            boolean result = super.parse();
            operationIdFilters = filteringMethodsMap.getOrDefault(OPERATION_ID, Collections.emptySet());
            methodFilters = filteringMethodsMap.getOrDefault(METHOD, Collections.emptySet());
            tagFilters = filteringMethodsMap.getOrDefault(TAG, Collections.emptySet());
            pathStartingWithFilters = filteringMethodsMap.getOrDefault(PATH, Collections.emptySet());
            return result;
        }

        // Keep next two methods for backward compatibility of custom made filters.
        protected boolean logIfMatch(String filterName, Operation operation, boolean filterMatched) {
            if (filterMatched) {
                logMatch(filterName, operation);
            }
            return filterMatched;
        }

        protected void logMatch(String filterName, Operation operation) {
            getLogger().info("operation `{}` marked as internal only (x-internal: true) by the {} FILTER", operation.getOperationId(), filterName);
        }

        /**
         * Test if the OpenAPI contract match an extra filter.
         *
         * Override this method to add custom logic.
         *
         * @param operation  Openapi Operation
         * @param path  Path of the operation
         *
         * @return true if the operation of path match the filter
         */
        protected boolean hasCustomFilterMatch(String path, Operation operation) {
            return false;
        }

        public void apply(String path, PathItem pathItem, Map<String, Function<PathItem, Operation>> methodMap) {
            methodMap.forEach((method, getter) -> {
                Operation operation = getter.apply(pathItem);
                if (operation != null) {
                    boolean found = false;
                    String operationId = operation.getOperationId();
                    found |= logIfMatch(PATH, operationId, hasPathStarting(path));
                    found |= logIfMatch(TAG, operationId, hasTag(operation));
                    found |= logIfMatch(OPERATION_ID, operationId, hasOperationId(operation));
                    found |= logIfMatch(METHOD, operationId, hasMethod(method));
                    found |= hasCustomFilterMatch(path, operation);

                    operation.addExtension(X_INTERNAL, !found);
                    if (!found) {
                        getLogger().info("Operation `{}` does not match any filter and is marked as internal only (x-internal: true)", operationId);
                    }
                }
            });
        }

        private boolean hasPathStarting(String path) {
            Set<String> pathStartingWithFilters = filteringMethodsMap.getOrDefault(PATH, Collections.emptySet());
            return pathStartingWithFilters.stream().anyMatch(filter -> path.startsWith(filter));
        }

        private boolean hasTag(Operation operation) {
            Set<String> tagFilters = filteringMethodsMap.getOrDefault(TAG, Collections.emptySet());
            return operation.getTags() != null && operation.getTags().stream().anyMatch(tagFilters::contains);
        }

        private boolean hasOperationId(Operation operation) {
            Set<String> operationIdFilters = filteringMethodsMap.getOrDefault(OPERATION_ID, Collections.emptySet());
            return operationIdFilters.contains(operation.getOperationId());
        }

        private boolean hasMethod(String method) {
            Set<String> methodFilters = filteringMethodsMap.getOrDefault(METHOD, Collections.emptySet());
            return methodFilters.contains(method);
        }
    }

    protected static class SecuritySchemesFilter extends BaseFilter {
        public static final String KEY = "key";
        public static final String TYPE = "type";

        protected SecuritySchemesFilter(String filters) {
            super(filters);
        }

        @Override
        public Set<String> filteringMethods() {
            return Set.of(KEY, TYPE);
        }

        @Override
        public String usageMessage() {
            return String.format(Locale.ROOT,
                        "SECURITY_SCHEMES_FILTER rule must be in the form of `%s:key1|key2|key3` or `%s:apiKey|http|mutualTLS|oauth2|openIdConnect`.",
                        KEY, TYPE);
        }

        @Override
        protected void logMatch(String filterName, String subjectId) {
            getLogger().info("Security scheme `{}` matches the {} filter and remains", subjectId, filterName);
        }

        /**
         * Test if the OpenAPI contract match an extra filter.
         *
         * Override this method to add custom logic.
         *
         * @param schemeKey  Security scheme key
         * @param scheme  Security scheme
         *
         * @return true if the security scheme matches the filter
         */
        protected boolean hasCustomFilterMatch(String schemeKey, SecurityScheme scheme) {
            return false;
        }

        public boolean apply(String schemeKey, SecurityScheme scheme) {
            boolean found = false;
            found |= logIfMatch(KEY, schemeKey, hasKey(schemeKey));
            found |= logIfMatch(TYPE, schemeKey, scheme.getType() != null && hasType(scheme.getType().toString()));
            found |= hasCustomFilterMatch(schemeKey, scheme);

            if (!found) {
                getLogger().info("Security scheme `{}` does not match any filter and is removed", schemeKey);
            }
            return found;
        }

        private boolean hasKey(String key) {
            Set<String> keyFilters = filteringMethodsMap.getOrDefault(KEY, Collections.emptySet());
            return keyFilters.contains(key);
        }

        private boolean hasType(String type) {
            Set<String> typeFilters = filteringMethodsMap.getOrDefault(TYPE, Collections.emptySet());
            return typeFilters.contains(type);
        }
    }

    /**
     * When set to true, remove "properties" attribute on schema other than "object"
     * since it should be ignored and may result in odd generated code
     *
     * @param schema the schema to normalize
     */
    protected void processNormalizeOtherThanObjectWithProperties(Schema schema) {
        if (getRule(REMOVE_PROPERTIES_FROM_TYPE_OTHER_THAN_OBJECT)) {
            // Check object models / any type models / composed models for properties,
            // if the schema has a type defined that is not "object" it should not define
            // any properties
            if (schema.getType() != null && !ModelUtils.isObjectTypeOAS30(schema)) {
                schema.setProperties(null);
            }
        }
    }
}
