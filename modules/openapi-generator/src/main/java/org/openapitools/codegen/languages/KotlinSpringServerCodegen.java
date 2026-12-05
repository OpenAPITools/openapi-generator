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

import com.google.common.collect.ImmutableMap;
import com.samskivert.mustache.Mustache;
import com.samskivert.mustache.Mustache.Lambda;
import com.samskivert.mustache.Template;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.responses.ApiResponse;
import lombok.Getter;
import lombok.Setter;
import org.apache.commons.lang3.StringUtils;
import org.openapitools.codegen.*;
import org.openapitools.codegen.languages.features.BeanValidationFeatures;
import org.openapitools.codegen.languages.features.DocumentationProviderFeatures;
import org.openapitools.codegen.languages.features.SwaggerUIFeatures;
import org.openapitools.codegen.meta.features.*;
import org.openapitools.codegen.model.ModelMap;
import org.openapitools.codegen.model.ModelsMap;
import org.openapitools.codegen.model.OperationMap;
import org.openapitools.codegen.model.OperationsMap;
import org.openapitools.codegen.templating.SourceStringEscaper;
import org.openapitools.codegen.templating.mustache.SpringHttpStatusLambda;
import org.openapitools.codegen.utils.JsonAnnotationPolicyUtils;
import org.openapitools.codegen.utils.JsonIncludePolicy;
import org.openapitools.codegen.utils.ModelUtils;
import org.openapitools.codegen.utils.TriStateBoolean;
import org.openapitools.codegen.utils.URLPathUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.io.IOException;
import java.io.Writer;
import java.net.URL;
import java.util.*;
import java.util.regex.Matcher;
import java.util.stream.Collectors;
import java.util.stream.Stream;


import static org.openapitools.codegen.CodegenConstants.INTERFACE_ONLY;
import static org.openapitools.codegen.CodegenConstants.INTERFACE_ONLY_DESC;
import static org.openapitools.codegen.CodegenConstants.X_IS_JACKSON_OPTIONAL_NULLABLE;
import static org.openapitools.codegen.utils.CamelizeOption.LOWERCASE_FIRST_LETTER;
import static org.openapitools.codegen.utils.StringUtils.camelize;

/**
 * OpenAPI Generator codegen implementation for Kotlin + Spring.
 *
 * <p>Mustache templates are located in
 * {@code src/main/resources/kotlin-spring/} (root templates shared across all libraries) and
 * {@code src/main/resources/kotlin-spring/libraries/} (library-specific overrides).
 * A library-specific template shadows a root-level template of the same name.
 */
public class KotlinSpringServerCodegen extends AbstractKotlinCodegen
        implements BeanValidationFeatures, DocumentationProviderFeatures, SwaggerUIFeatures {

    private final Logger LOGGER =
            LoggerFactory.getLogger(KotlinSpringServerCodegen.class);

    // Deduplicates the "date/date-time default is not generated" warnings within one generation run.
    private final Set<String> temporalDefaultWarnings = new HashSet<>();
    // {location, name} of the parameters whose date/date-time default was cleared while the current
    // operation was built (postProcessParameter runs inside super.fromOperation). Kept outside
    // vendorExtensions so a specification cannot supply the marker; reported and reset in fromOperation.
    private final List<String[]> omittedTemporalDefaults = new ArrayList<>();

    private static final HashSet<String> VARIABLE_RESERVED_WORDS =
            new HashSet<>(Arrays.asList(
                    "ApiClient",
                    "ApiException",
                    "ApiResponse"
            ));

    public static final String TITLE = "title";
    public static final String SERVER_PORT = "serverPort";
    public static final String CONFIG_PACKAGE = "configPackage";
    public static final String BASE_PACKAGE = "basePackage";
    public static final String SPRING_BOOT = "spring-boot";
    public static final String SPRING_CLOUD_LIBRARY = "spring-cloud";
    public static final String SPRING_DECLARATIVE_HTTP_INTERFACE_LIBRARY = "spring-declarative-http-interface";
    public static final String EXCEPTION_HANDLER = "exceptionHandler";
    public static final String GRADLE_BUILD_FILE = "gradleBuildFile";
    public static final String SERVICE_INTERFACE = "serviceInterface";
    public static final String SERVICE_IMPLEMENTATION = "serviceImplementation";
    public static final String SKIP_DEFAULT_INTERFACE = "skipDefaultInterface";
    public static final String SKIP_DEFAULT_API_INTERFACE = "skipDefaultApiInterface";
    public static final String SKIP_DEFAULT_DELEGATE_INTERFACE = "skipDefaultDelegateInterface";
    public static final String REACTIVE = "reactive";
    private static final String REACTIVE_MULTIPART = "reactiveMultipart";
    public static final String USE_FEIGN_CLIENT_URL = "useFeignClientUrl";
    public static final String USE_FEIGN_CLIENT = "useFeignClient";
    public static final String DELEGATE_PATTERN = "delegatePattern";
    public static final String USE_TAGS = "useTags";
    public static final String BEAN_QUALIFIERS = "beanQualifiers";
    public static final String USE_RESPONSE_ENTITY = "useResponseEntity";
    public static final String GENERATE_GENERIC_RESPONSE_ENTITY = "generateGenericResponseEntity";
    public static final String DECLARATIVE_INTERFACE_REACTIVE_MODE = "declarativeInterfaceReactiveMode";
    public static final String CLIENT_REGISTRATION_ID = "clientRegistrationId";

    public static final String USE_SPRING_BOOT3 = "useSpringBoot3";
    public static final String USE_SPRING_BOOT4 = "useSpringBoot4";
    public static final String USE_SPRING_BUILT_IN_VALIDATION = "useSpringBuiltInValidation";
    public static final String INCLUDE_HTTP_REQUEST_CONTEXT = "includeHttpRequestContext";
    public static final String USE_FLOW_FOR_ARRAY_RETURN_TYPE = "useFlowForArrayReturnType";
    public static final String REQUEST_MAPPING_OPTION = "requestMappingMode";
    public static final String USE_REQUEST_MAPPING_ON_CONTROLLER = "useRequestMappingOnController";
    public static final String USE_REQUEST_MAPPING_ON_INTERFACE = "useRequestMappingOnInterface";
    public static final String AUTO_X_SPRING_PAGINATED = "autoXSpringPaginated";
    public static final String GENERATE_SORT_VALIDATION = "generateSortValidation";
    public static final String GENERATE_PAGEABLE_CONSTRAINT_VALIDATION = "generatePageableConstraintValidation";
    public static final String SUBSTITUTE_GENERIC_PAGED_MODEL = "substituteGenericPagedModel";
    public static final String USE_SEALED_RESPONSE_INTERFACES = "useSealedResponseInterfaces";
    public static final String USE_SEALED_DISCRIMINATOR_INTERFACES = "useSealedDiscriminatorInterfaces";
    public static final String COMPANION_OBJECT = "companionObject";
    public static final String SUSPEND_FUNCTIONS = "suspendFunctions";
    public static final String ADDITIONAL_ITEMS_ANNOTATIONS = "additionalItemsAnnotations";
    static final String X_KOTLIN_ITEMS_ANNOTATIONS = "x-kotlin-items-annotations";

    @Getter
    public enum DeclarativeInterfaceReactiveMode {
        coroutines("Use kotlin-idiomatic 'suspend' functions", "reactiveModeCoroutines"),
        reactor("Use reactor return wrappers 'Mono' and 'Flux'", "reactiveModeReactor");

        private final String description;
        private final String additionalPropertyName;

        DeclarativeInterfaceReactiveMode(String description, String additionalPropertyName) {
            this.description = description;
            this.additionalPropertyName = additionalPropertyName;
        }
    }

    @Getter
    public enum RequestMappingMode {
        api_interface("Generate the @RequestMapping annotation on the generated Api Interface."),
        controller("Generate the @RequestMapping annotation on the generated Api Controller Implementation."),
        none("Do not add a class level @RequestMapping annotation.");

        private final String description;

        RequestMappingMode(String description) {
            this.description = description;
        }
    }

    @Getter @Setter
    private String basePackage;
    @Getter @Setter
    protected String configPackage;
    @Getter @Setter
    private String invokerPackage;
    @Getter @Setter
    private String serverPort = "8080";
    private String title = "OpenAPI Kotlin Spring";
    private boolean useBeanValidation = true;
    @Getter @Setter private List<String> additionalItemsAnnotations = new ArrayList<>();
    @Setter private boolean skipDefaultInterface = false;
    @Setter private boolean skipDefaultApiInterface = false;
    @Setter private boolean skipDefaultDelegateInterface = false;
    @Setter private boolean exceptionHandler = true;
    @Setter private boolean gradleBuildFile = true;
    private boolean useSwaggerUI = true;
    @Setter private boolean serviceInterface = false;
    @Setter private boolean serviceImplementation = false;
    @Getter @Setter
    private boolean reactive = false;
    @Setter private boolean includeHttpRequestContext = false;
    @Getter @Setter
    private boolean useFlowForArrayReturnType = true;
    @Setter private boolean interfaceOnly = false;
    @Setter protected boolean useFeignClientUrl = true;
    @Setter protected boolean useFeignClient = false;
    @Setter private boolean delegatePattern = false;
    @Setter protected boolean useTags = false;
    @Setter private boolean beanQualifiers = false;
    @Setter private DeclarativeInterfaceReactiveMode declarativeInterfaceReactiveMode = DeclarativeInterfaceReactiveMode.coroutines;
    @Setter private boolean useResponseEntity = true;
    @Setter private boolean generateGenericResponseEntity = false;
    @Getter private String autoXSpringPaginated = SpringPageableScanUtils.AUTO_PAGINATION_MODE_NONE;
    @Getter private SpringPageableScanUtils.AutoPaginationMode autoXSpringPaginatedMode = SpringPageableScanUtils.AutoPaginationMode.NONE;
    /**
     * Configures automatic Spring Pageable detection using a canonical mode or legacy boolean alias.
     *
     * @param autoXSpringPaginated the configured mode
     */
    public void setAutoXSpringPaginated(String autoXSpringPaginated) {
        autoXSpringPaginatedMode = SpringPageableScanUtils.resolveAutoPaginationMode(autoXSpringPaginated);
        this.autoXSpringPaginated = autoXSpringPaginatedMode.getCanonicalValue();
    }

    /**
     * @deprecated Use {@link #setAutoXSpringPaginated(String)} with {@code page-size-sort} or
     * {@code none}.
     */
    @Deprecated
    public void setAutoXSpringPaginated(boolean autoXSpringPaginated) {
        setAutoXSpringPaginated(Boolean.toString(autoXSpringPaginated));
    }

    @Setter private boolean generateSortValidation = false;
    @Setter private boolean generatePageableConstraintValidation = false;
    @Setter private boolean substituteGenericPagedModel = false;
    @Setter private boolean useSealedResponseInterfaces = false;
    @Setter private boolean useSealedDiscriminatorInterfaces = true;
    @Setter private boolean companionObject = false;
    @Setter private boolean useEnumValueInterface = false;
    private String valuedEnumClassName = "ValuedEnum";
    @Setter private boolean suspendFunctions = false;
    @Getter @Setter private JsonIncludePolicy optionalNonNullPropertyJsonInclude = JsonIncludePolicy.NON_NULL;
    @Getter @Setter private JsonAnnotationPolicyUtils.JsonSetterNullsMode optionalNonNullPropertyJsonSetterNulls = null;
    @Getter @Setter private TriStateBoolean generateJsonIncludeAnnotations = TriStateBoolean.UNSET;
    @Getter @Setter private TriStateBoolean generateJsonSetterNullsAnnotations = TriStateBoolean.UNSET;
    @Getter @Setter private boolean openApiNullable = false;
    @Getter @Setter
    protected boolean useDeductionForOneOfInterfaces = false;

    private Map<String, String> typeInfoDefaultImpls = new HashMap<>();

    @Getter @Setter
    protected boolean useSpringBoot3 = false;
    @Getter @Setter
    protected boolean useSpringBoot4 = false;
    @Getter @Setter
    protected boolean useSpringBuiltInValidation = false;
    @Getter @Setter
    protected String clientRegistrationId = null;
    @Setter
    @Getter
    protected RequestMappingMode requestMappingMode = RequestMappingMode.controller;
    private DocumentationProvider documentationProvider;
    private AnnotationLibrary annotationLibrary;

    // Map to track which models implement which sealed response interfaces
    private final Map<String, List<String>> modelToSealedInterfaces = new HashMap<>();
    private final Map<String, String> sealedInterfaceToOperationId = new HashMap<>();
    private boolean sealedInterfacesFileWritten = false;

    // Map from schema name to detected paged-model info (populated when substituteGenericPagedModel=true)
    private Map<String, PagedModelScanUtils.DetectedPagedModel> pagedModelRegistry = new HashMap<>();
    // Simple class name of the PagedModel substitute (derived from importMapping; defaults to "PagedModel")
    private String pagedModelClassName = "PagedModel";

    // Holds scan results for Spring Pageable features (populated during preprocessOpenAPI)
    private final SpringPageableScanUtils pageableUtils = new SpringPageableScanUtils();

    public KotlinSpringServerCodegen() {
        super();

        modifyFeatureSet(features -> features
                .includeDocumentationFeatures(DocumentationFeature.Readme)
                .wireFormatFeatures(EnumSet.of(WireFormatFeature.JSON, WireFormatFeature.XML))
                .securityFeatures(EnumSet.of(
                        SecurityFeature.BasicAuth,
                        SecurityFeature.ApiKey,
                        SecurityFeature.OAuth2_Implicit,
                        SecurityFeature.OAuth2_ClientCredentials,
                        SecurityFeature.OAuth2_Password,
                        SecurityFeature.OAuth2_AuthorizationCode
                ))
                .excludeGlobalFeatures(
                        GlobalFeature.XMLStructureDefinitions,
                        GlobalFeature.Callbacks,
                        GlobalFeature.LinkObjects,
                        GlobalFeature.ParameterStyling
                )
                .includeSchemaSupportFeatures(
                        SchemaSupportFeature.Polymorphism,
                        SchemaSupportFeature.oneOf,
                        SchemaSupportFeature.allOf
                )
                .includeParameterFeatures(
                        ParameterFeature.Cookie
                )
        );

        reservedWords.addAll(VARIABLE_RESERVED_WORDS);

        // Enable oneOf interface generation (mirrors SpringCodegen behavior)
        useOneOfInterfaces = true;

        outputFolder = "generated-code/kotlin-spring";
        embeddedTemplateDir = templateDir = "kotlin-spring";

        artifactId = "openapi-spring";
        basePackage = invokerPackage = "org.openapitools";
        configPackage = "org.openapitools.configuration";
        apiPackage = "org.openapitools.api";
        modelPackage = "org.openapitools.model";

        // cliOptions default redefinition need to be updated
        updateOption(CodegenConstants.ARTIFACT_ID, this.artifactId);

        // Use lists instead of arrays
        typeMapping.put("array", "kotlin.collections.List");
        typeMapping.put("list", "kotlin.collections.List");

        // use resource for file handling
        typeMapping.put("file", "org.springframework.core.io.Resource");

        addOption(TITLE, "server title name or client service name", title);
        addOption(CONFIG_PACKAGE, "configuration package for generated code", this.getConfigPackage());
        addOption(BASE_PACKAGE, "base package (invokerPackage) for generated code", basePackage);
        addOption(SERVER_PORT, "configuration the port in which the sever is to run on", serverPort);
        addOption(CodegenConstants.MODEL_PACKAGE, "model package for generated code", modelPackage);
        addOption(CodegenConstants.API_PACKAGE, "api package for generated code", apiPackage);
        addSwitch(EXCEPTION_HANDLER, "generate default global exception handlers (not compatible with reactive. enabling reactive will disable exceptionHandler )", exceptionHandler);
        addSwitch(GRADLE_BUILD_FILE, "generate a gradle build file using the Kotlin DSL", gradleBuildFile);
        addSwitch(USE_SWAGGER_UI, "Open the OpenApi specification in swagger-ui. Will also import and configure needed dependencies", useSwaggerUI);
        addSwitch(SERVICE_INTERFACE, "generate service interfaces to go alongside controllers. In most " +
                "cases this option would be used to update an existing project, so not to override implementations. " +
                "Useful to help facilitate the generation gap pattern", serviceInterface);
        addSwitch(SERVICE_IMPLEMENTATION, "generate stub service implementations that extends service " +
                "interfaces. If this is set to true service interfaces will also be generated", serviceImplementation);
        addSwitch(USE_BEANVALIDATION, "Use BeanValidation API annotations to validate data types", useBeanValidation);
        cliOptions.add(CliOption.newString(ADDITIONAL_ITEMS_ANNOTATIONS, "Additional annotations for the element type of lists/sets, e.g. `List<@com.example.Audited Pet>`. List separated by semicolon(;) or new line (Linux or Windows). Element nullability is expressed by the Kotlin type (`?`) and enforced by the compiler and by Jackson 3 when deserializing; add `@NotNull` here only if Bean Validation itself must reject null items (e.g. with Jackson 2). Annotations must be fully qualified or imported (e.g. via `x-extra-imports`). Note: the Kotlin compiler only writes element-type annotations to bytecode, which runtime validation needs, with the `-Xemit-jvm-type-annotations` flag. The generated Gradle and Maven builds set it when `useBeanValidation` is enabled; add it yourself if you use your own build."));
        addSwitch(SKIP_DEFAULT_INTERFACE, "Whether to skip generation of default implementations for interfaces (Api interfaces or Delegate interfaces depending on the delegatePattern option)", skipDefaultInterface);
        addSwitch(REACTIVE, "use coroutines for reactive behavior", reactive);
        addSwitch(INTERFACE_ONLY, INTERFACE_ONLY_DESC, interfaceOnly);
        addSwitch(USE_FEIGN_CLIENT_URL, "Whether to generate Feign client with url parameter.", useFeignClientUrl);
        addSwitch(DELEGATE_PATTERN, "Whether to generate the server files using the delegate pattern", delegatePattern);
        addSwitch(USE_TAGS, "Whether to use tags for creating interface and controller class names", useTags);
        addSwitch(BEAN_QUALIFIERS, "Whether to add fully-qualifier class names as bean qualifiers in @Component and " +
                "@RestController annotations. May be used to prevent bean names clash if multiple generated libraries" +
                " (contexts) added to single project.", beanQualifiers);
        addSwitch(USE_SPRING_BOOT3, "Generate code and provide dependencies for use with Spring Boot ≥ 3 (use jakarta instead of javax in imports). Enabling this option will also enable `useJakartaEe`.", useSpringBoot3);
        addSwitch(USE_SPRING_BOOT4, "Generate code and provide dependencies for use with Spring Boot 4.x. Enabling this option will also enable `useJakartaEe`.", useSpringBoot4);
        addSwitch(USE_SPRING_BUILT_IN_VALIDATION, "Disable `@Validated` at the class level when using built-in validation.", useSpringBuiltInValidation);
        addSwitch(USE_JACKSON_3, "Use Jackson 3 dependencies (tools.jackson package). Only available with `useSpringBoot4`. Defaults to true when `useSpringBoot4` is enabled.", useJackson3);
        addSwitch(USE_FLOW_FOR_ARRAY_RETURN_TYPE, "Whether to use Flow for array/collection return types when reactive is enabled. If false, will use List instead.", useFlowForArrayReturnType);
        addSwitch(INCLUDE_HTTP_REQUEST_CONTEXT, "Whether to include HttpServletRequest (blocking) or ServerWebExchange (reactive) as additional parameter in generated methods.", includeHttpRequestContext);
        addSwitch(USE_RESPONSE_ENTITY,
                "Whether (when false) to return actual type (e.g. List<Fruit>) and handle non-happy path responses via exceptions flow or (when true) return entire ResponseEntity (e.g. ResponseEntity<List<Fruit>>). If disabled, method are annotated using a @ResponseStatus annotation, which has the status of the first response declared in the Api definition",
                useResponseEntity);
        addSwitch(GENERATE_GENERIC_RESPONSE_ENTITY,
                "Whether to use ResponseEntity<*> for generated API methods. Ignored when useResponseEntity=false.",
                generateGenericResponseEntity);
        addSwitch(USE_SEALED_RESPONSE_INTERFACES,
                "Generate sealed interfaces for endpoint responses that all possible response types implement. Allows controllers to return any valid response type in a type-safe manner (e.g., sealed interface CreateUserResponse implemented by User, ConflictResponse, ErrorResponse)",
                useSealedResponseInterfaces);
        addSwitch(USE_SEALED_DISCRIMINATOR_INTERFACES,
                "Generate sealed interfaces instead of plain interfaces for allOf discriminator parent models. " +
                "When true (default), discriminator parents rendered as `sealed interface`, enabling exhaustive " +
                "`when` matching and preventing external implementors (which cannot know all subtypes). " +
                "Set to false to restore the legacy plain `interface` behavior, e.g. when you implement " +
                "the generated interface from a module outside the generated package.",
                useSealedDiscriminatorInterfaces);
        addOption(X_KOTLIN_IMPLEMENTS_SKIP, "A list of fully qualified interfaces that should NOT be implemented despite their presence in vendor extension `x-kotlin-implements`. Example: yaml `xKotlinImplementsSkip: [com.some.pack.WithPhotoUrls]` skips implementing the interface in any schema", "empty list");
        addOption(X_KOTLIN_IMPLEMENTS_FIELDS_SKIP, "A list of fields per schema name that should NOT be created with `override` keyword despite their presence in vendor extension `x-kotlin-implements-fields` for the schema. Example: yaml `xKotlinImplementsFieldsSkip: Pet: [photoUrls]` skips `override` for `photoUrls` in schema `Pet`", "empty map");
        addOption(SCHEMA_IMPLEMENTS, "A map of single interface or a list of interfaces per schema name that should be implemented (serves similar purpose as `x-kotlin-implements`, but is fully decoupled from the api spec). Example: yaml `schemaImplements: {Pet: com.some.pack.WithId, Category: [com.some.pack.CategoryInterface], Dog: [com.some.pack.Canine, com.some.pack.OtherInterface]}` implements interfaces in schemas `Pet` (interface `com.some.pack.WithId`), `Category` (interface `com.some.pack.CategoryInterface`), `Dog`(interfaces `com.some.pack.Canine`, `com.some.pack.OtherInterface`)", "empty map");
        addOption(SCHEMA_IMPLEMENTS_FIELDS, "A map of single field or a list of fields per schema name that should be prepended with `override` (serves similar purpose as `x-kotlin-implements-fields`, but is fully decoupled from the api spec). Example: yaml `schemaImplementsFields: {Pet: id, Category: [name, id], Dog: [bark, breed]}` marks fields to be prepended with `override` in schemas `Pet` (field `id`), `Category` (fields `name`, `id`) and `Dog` (fields `bark`, `breed`)", "empty map");
        addOption(AUTO_X_SPRING_PAGINATED,
                "Automatically add x-spring-paginated to operations that have the given set of pagination query "
                + "parameters. 'page-size-sort' requires 'page', 'size', and 'sort'; 'page-size' requires only "
                + "'page' and 'size' (sort may be absent). Operations with x-spring-paginated explicitly set to "
                + "false will not be auto-detected. The legacy values 'true' (alias for 'page-size-sort') and "
                + "'false' (alias for 'none') are deprecated and will be removed in a future release.",
                autoXSpringPaginated, SpringPageableScanUtils.getAutoPaginationModeEnumValues());
        addSwitch(GENERATE_SORT_VALIDATION, "Generate a @ValidSort annotation and SortValidator class, and apply @ValidSort to the injected Pageable parameter of operations whose 'sort' parameter has enum values. The annotation validates that sort values in the Pageable object match the allowed enum values from the spec. The number of sort orders is bounded too: a scalar 'sort' allows at most one (maxItems = 1), an array 'sort' uses the minItems/maxItems its schema defines (none defined = unbounded). An unsorted Pageable is always accepted. Requires useBeanValidation=true and library is spring-boot or spring-cloud.", generateSortValidation);
        addSwitch(GENERATE_PAGEABLE_CONSTRAINT_VALIDATION, "Generate a @ValidPageable annotation and PageableConstraintValidator class, and apply @ValidPageable to the injected Pageable parameter of operations whose 'page' or 'size' parameter specifies a maximum constraint. The annotation enforces those constraints on the Pageable object that replaces the individual page/size query parameters. Requires useBeanValidation=true and library is spring-boot or spring-cloud.", generatePageableConstraintValidation);
        addSwitch(SUBSTITUTE_GENERIC_PAGED_MODEL,
                "Detect schemas that represent paginated responses (an object with a 'content' array property and a 'page' "
                + "pagination-metadata property) and replace their generated references with "
                + "PagedModel<T>. By default this uses a generated type in the config package (default 'org.openapitools.configuration'), but `importMappings.PagedModel` can override it to a custom/FQCN-mapped type. The detected page schemas and the pagination metadata "
                + "schema are suppressed from code generation.",
                substituteGenericPagedModel);
        addSwitch(COMPANION_OBJECT, "Whether to generate companion objects in data classes, enabling companion extensions.", companionObject);
        addSwitch(SUSPEND_FUNCTIONS, "Whether to generate suspend functions for API operations. Useful for Spring MVC with Kotlin coroutines without requiring the full reactive stack.", suspendFunctions);

        CliOption optionalNonNullPropertyJsonIncludeOpt = CliOption.newString(CodegenConstants.OPTIONAL_NON_NULL_PROPERTY_JSON_INCLUDE,
                JsonAnnotationPolicyUtils.OPTIONAL_NON_NULL_PROPERTY_JSON_INCLUDE_DESC);
        for (JsonIncludePolicy policy : JsonIncludePolicy.OPTIONAL_NON_NULL_POLICIES) {
            optionalNonNullPropertyJsonIncludeOpt.addEnum(policy.name(), policy.getDescription());
        }
        optionalNonNullPropertyJsonIncludeOpt.setDefault(optionalNonNullPropertyJsonInclude.name());
        cliOptions.add(optionalNonNullPropertyJsonIncludeOpt);

        CliOption optionalNonNullPropertyJsonSetterNullsOpt = CliOption.newString(CodegenConstants.OPTIONAL_NON_NULL_PROPERTY_JSON_SETTER_NULLS,
                JsonAnnotationPolicyUtils.OPTIONAL_NON_NULL_PROPERTY_JSON_SETTER_NULLS_DESC);
        optionalNonNullPropertyJsonSetterNullsOpt.addEnum(JsonAnnotationPolicyUtils.JsonSetterNullsMode.SKIP.name(),
                "Emit @JsonSetter(nulls = Nulls.SKIP): silently ignore an explicit JSON null, keeping the field's default.");
        optionalNonNullPropertyJsonSetterNullsOpt.addEnum(JsonAnnotationPolicyUtils.JsonSetterNullsMode.FAIL.name(),
                "Emit @JsonSetter(nulls = Nulls.FAIL): reject an explicit JSON null.");
        cliOptions.add(optionalNonNullPropertyJsonSetterNullsOpt);
        addSwitch(CodegenConstants.GENERATE_JSON_INCLUDE_ANNOTATIONS,
                JsonAnnotationPolicyUtils.GENERATE_JSON_INCLUDE_ANNOTATIONS_DESC, false);
        addSwitch(CodegenConstants.GENERATE_JSON_SETTER_NULLS_ANNOTATIONS,
                "Whether to generate @JsonSetter(nulls = ...) annotations on optional non-nullable model properties. "
                        + "When true, emits @JsonSetter (Nulls.FAIL when openApiNullable is true, otherwise Nulls.SKIP) so "
                        + "an explicit null in the payload is handled explicitly. When false, none are generated and "
                        + "deserialization null-handling defers to the global ObjectMapper. When left unset it defaults to "
                        + "false (7.23.0-equivalent output) and logs a warning; set it explicitly to silence the warning.", false);
        cliOptions.add(CliOption.newBoolean(CodegenConstants.USE_DEDUCTION_FOR_ONE_OF_INTERFACES, CodegenConstants.USE_DEDUCTION_FOR_ONE_OF_INTERFACES_DESC, useDeductionForOneOfInterfaces));
        cliOptions.add(CliOption.newBoolean(CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE, CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE_DESC).defaultValue("false"));

        addOption(CodegenConstants.TYPE_INFO_DEFAULT_IMPLS, CodegenConstants.TYPE_INFO_DEFAULT_IMPLS_DESC, "empty map");
        addSwitch(CodegenConstants.USE_ENUM_VALUE_INTERFACE, CodegenConstants.USE_ENUM_VALUE_INTERFACE_DESC, useEnumValueInterface);
        addSwitch(CodegenConstants.OPENAPI_NULLABLE,
                "Enable OpenAPI Jackson Nullable library (jackson-databind-nullable) for strict null handling. "
                + "Controls how optional + non-nullable properties (required: false, nullable: false) handle explicit JSON null: "
                + "when false (default), @JsonSetter(nulls = Nulls.SKIP) is used — explicit null is silently ignored "
                + "(lenient, protects any default value from being overridden); "
                + "when true, @JsonSetter(nulls = Nulls.FAIL) is used — explicit null causes deserialization to fail "
                + "(strict, enforces the non-nullable contract, useful for PATCH semantics). "
                + "Additionally, when true, optional + nullable properties (required: false, nullable: true) use "
                + "JsonNullable<T> = JsonNullable.undefined() to distinguish between a missing key and an explicit null. "
                + "Requires jackson-databind-nullable >= 0.2.10 when used with useJackson3.",
                openApiNullable);
        supportedLibraries.put(SPRING_BOOT, "Spring-boot Server application.");
        supportedLibraries.put(SPRING_CLOUD_LIBRARY,
                "Spring-Cloud-Feign client with Spring-Boot auto-configured settings.");
        supportedLibraries.put(SPRING_DECLARATIVE_HTTP_INTERFACE_LIBRARY,
                "Spring Declarative Interface client");
        setLibrary(SPRING_BOOT);

        CliOption cliOpt = new CliOption(CodegenConstants.LIBRARY, CodegenConstants.LIBRARY_DESC);
        cliOpt.setDefault(SPRING_BOOT);
        cliOpt.setEnum(supportedLibraries);
        cliOptions.add(cliOpt);

        CliOption requestMappingOpt = new CliOption(REQUEST_MAPPING_OPTION,
                "Where to generate the class level @RequestMapping annotation.")
                .defaultValue(requestMappingMode.name());
        for (RequestMappingMode mode : RequestMappingMode.values()) {
            requestMappingOpt.addEnum(mode.name(), mode.getDescription());
        }
        cliOptions.add(requestMappingOpt);

        CliOption declarativeInterfaceReactiveModeOpt = new CliOption(DECLARATIVE_INTERFACE_REACTIVE_MODE,
                "What type of reactive style to use in Spring Http declarative interface")
                .defaultValue(declarativeInterfaceReactiveMode.name());
        for (DeclarativeInterfaceReactiveMode mode : DeclarativeInterfaceReactiveMode.values()) {
            declarativeInterfaceReactiveModeOpt.addEnum(mode.name(), mode.getDescription());
        }
        cliOptions.add(declarativeInterfaceReactiveModeOpt);

        cliOptions.add(CliOption.newString(CLIENT_REGISTRATION_ID, "Client registration ID for OAuth2 in Spring HTTP Interface (@ClientRegistrationId annotation). Requires library=" + SPRING_DECLARATIVE_HTTP_INTERFACE_LIBRARY + " and useSpringBoot4=true (Spring Security 7)."));

        if (null != defaultDocumentationProvider()) {
            CliOption documentationProviderCliOption = new CliOption(DOCUMENTATION_PROVIDER,
                    "Select the OpenAPI documentation provider.")
                    .defaultValue(defaultDocumentationProvider().toCliOptValue());
            supportedDocumentationProvider().forEach(dp ->
                    documentationProviderCliOption.addEnum(dp.toCliOptValue(), dp.getDescription()));
            cliOptions.add(documentationProviderCliOption);

            CliOption annotationLibraryCliOption = new CliOption(ANNOTATION_LIBRARY,
                    "Select the complementary documentation annotation library.")
                    .defaultValue(defaultDocumentationProvider().getPreferredAnnotationLibrary().toCliOptValue());
            supportedAnnotationLibraries().forEach(al ->
                    annotationLibraryCliOption.addEnum(al.toCliOptValue(), al.getDescription()));
            cliOptions.add(annotationLibraryCliOption);
        }
    }

    @Override
    public DocumentationProvider getDocumentationProvider() {
        return documentationProvider;
    }

    @Override
    public void setDocumentationProvider(DocumentationProvider documentationProvider) {
        this.documentationProvider = documentationProvider;
    }

    @Override
    public AnnotationLibrary getAnnotationLibrary() {
        return annotationLibrary;
    }

    @Override
    public void setAnnotationLibrary(AnnotationLibrary annotationLibrary) {
        this.annotationLibrary = annotationLibrary;
    }

    @Override
    public DocumentationProvider defaultDocumentationProvider() {
        return DocumentationProvider.SPRINGDOC;
    }

    @Override
    public List<DocumentationProvider> supportedDocumentationProvider() {
        return Arrays.asList(
                DocumentationProvider.NONE,
                DocumentationProvider.SOURCE,
                DocumentationProvider.SPRINGDOC
        );
    }

    @Override
    public List<AnnotationLibrary> supportedAnnotationLibraries() {
        return Arrays.asList(
                AnnotationLibrary.NONE,
                AnnotationLibrary.SWAGGER1,
                AnnotationLibrary.SWAGGER2
        );
    }

    /**
     * Whether the selected {@link DocumentationProviderFeatures.DocumentationProvider} requires us to bootstrap and
     * configure swagger-ui by ourselves. Springdoc, for example ships its own swagger-ui integration.
     *
     * @return true if the selected DocumentationProvider requires us to bootstrap swagger-ui.
     */
    private boolean selectedDocumentationProviderRequiresSwaggerUiBootstrap() {
        return getDocumentationProvider().equals(DocumentationProvider.SOURCE);
    }

    public boolean getExceptionHandler() {
        return this.exceptionHandler;
    }

    public boolean getGradleBuildFile() {
        return this.gradleBuildFile;
    }

    public boolean getUseSwaggerUI() {
        return this.useSwaggerUI;
    }

    @Override
    public void setUseSwaggerUI(boolean useSwaggerUI) {
        this.useSwaggerUI = useSwaggerUI;
    }

    public boolean getServiceInterface() {
        return this.serviceInterface;
    }

    public boolean getServiceImplementation() {
        return this.serviceImplementation;
    }

    public boolean getUseBeanValidation() {
        return this.useBeanValidation;
    }

    @Override
    public void setUseBeanValidation(boolean useBeanValidation) {
        this.useBeanValidation = useBeanValidation;
    }

    @Override
    public CodegenType getTag() {
        return CodegenType.SERVER;
    }

    @Override
    public String getName() {
        return "kotlin-spring";
    }

    @Override
    public String getHelp() {
        return "Generates a Kotlin Spring application.";
    }

    @Override
    public void processOpts() {
        boolean springBoot4Enabled = useSpringBoot4
                || (additionalProperties.containsKey(USE_SPRING_BOOT4)
                    && convertPropertyToBoolean(USE_SPRING_BOOT4));
        if (springBoot4Enabled) {
            additionalProperties.put(USE_JACKSON_3, "true");
        }

        super.processOpts();

        if (null != defaultDocumentationProvider()) {
            documentationProvider = DocumentationProvider.ofCliOption(
                    (String) additionalProperties.getOrDefault(DOCUMENTATION_PROVIDER,
                            defaultDocumentationProvider().toCliOptValue())
            );

            if (!supportedDocumentationProvider().contains(documentationProvider)) {
                String msg = String.format(Locale.ROOT,
                        "The [%s] Documentation Provider is not supported by this generator",
                        documentationProvider.toCliOptValue());
                throw new IllegalArgumentException(msg);
            }

            annotationLibrary = AnnotationLibrary.ofCliOption(
                    (String) additionalProperties.getOrDefault(ANNOTATION_LIBRARY,
                            documentationProvider.getPreferredAnnotationLibrary().toCliOptValue())
            );

            if (!supportedAnnotationLibraries().contains(annotationLibrary)) {
                String msg = String.format(Locale.ROOT, "The Annotation Library [%s] is not supported by this generator",
                        annotationLibrary.toCliOptValue());
                throw new IllegalArgumentException(msg);
            }

            if (!documentationProvider.supportedAnnotationLibraries().contains(annotationLibrary)) {
                String msg = String.format(Locale.ROOT,
                        "The [%s] documentation provider does not support [%s] as complementary annotation library",
                        documentationProvider.toCliOptValue(), annotationLibrary.toCliOptValue());
                throw new IllegalArgumentException(msg);
            }

            additionalProperties.put(DOCUMENTATION_PROVIDER, documentationProvider.toCliOptValue());
            additionalProperties.put(documentationProvider.getPropertyName(), true);
            additionalProperties.put(ANNOTATION_LIBRARY, annotationLibrary.toCliOptValue());
            additionalProperties.put(annotationLibrary.getPropertyName(), true);
        } else {
            additionalProperties.put(DOCUMENTATION_PROVIDER, DocumentationProvider.NONE);
            additionalProperties.put(ANNOTATION_LIBRARY, AnnotationLibrary.NONE);
        }
        if (additionalProperties.containsKey(USE_SPRING_BOOT3)) {
            this.setUseSpringBoot3(convertPropertyToBoolean(USE_SPRING_BOOT3));
        }
        if (additionalProperties.containsKey(USE_SPRING_BOOT4)) {
            this.setUseSpringBoot4(convertPropertyToBoolean(USE_SPRING_BOOT4));
        }
        if (additionalProperties.containsKey(CLIENT_REGISTRATION_ID)) {
            this.setClientRegistrationId(additionalProperties.get(CLIENT_REGISTRATION_ID).toString());
        }
        if (additionalProperties.containsKey(USE_SPRING_BUILT_IN_VALIDATION)) {
            this.setUseSpringBuiltInValidation(convertPropertyToBoolean(USE_SPRING_BUILT_IN_VALIDATION));
            writePropertyBack(USE_SPRING_BUILT_IN_VALIDATION, useSpringBuiltInValidation);
        }
        if (additionalProperties.containsKey(INCLUDE_HTTP_REQUEST_CONTEXT)) {
            this.setIncludeHttpRequestContext(convertPropertyToBoolean(INCLUDE_HTTP_REQUEST_CONTEXT));
        }

        if (isModelMutable()) {
            typeMapping.put("array", "kotlin.collections.MutableList");
            typeMapping.put("list", "kotlin.collections.MutableList");
            typeMapping.put("set", "kotlin.collections.MutableSet");
            typeMapping.put("map", "kotlin.collections.MutableMap");
        }

        // Swagger import mappings
        importMapping.put("ApiModel", "io.swagger.annotations.ApiModel");
        importMapping.put("ApiModelProperty", "io.swagger.annotations.ApiModelProperty");

        // Jackson import mappings
        importMapping.put("JsonValue", "com.fasterxml.jackson.annotation.JsonValue");
        importMapping.put("JsonCreator", "com.fasterxml.jackson.annotation.JsonCreator");
        importMapping.put("JsonProperty", "com.fasterxml.jackson.annotation.JsonProperty");
        importMapping.put("JsonSubTypes", "com.fasterxml.jackson.annotation.JsonSubTypes");
        importMapping.put("JsonTypeInfo", "com.fasterxml.jackson.annotation.JsonTypeInfo");
        importMapping.put("JsonIgnoreProperties", "com.fasterxml.jackson.annotation.JsonIgnoreProperties");
        // import JsonCreator if JsonProperty is imported
        // used later in recursive import in postProcessingModels
        importMapping.put("com.fasterxml.jackson.annotation.JsonProperty", "com.fasterxml.jackson.annotation.JsonCreator");

        // Jackson 3.x intentionally kept jackson-annotations at 2.x (com.fasterxml.jackson.annotation).
        // Only jackson-databind moved to tools.jackson.databind in Jackson 3.x.
        importMapping.put("JsonSetter", "com.fasterxml.jackson.annotation.JsonSetter");
        importMapping.put("Nulls", "com.fasterxml.jackson.annotation.Nulls");
        importMapping.put("JsonInclude", "com.fasterxml.jackson.annotation.JsonInclude");
        // jackson-databind-nullable >= 0.2.10 supports both Jackson 2 and 3.
        importMapping.put("JsonNullable", "org.openapitools.jackson.nullable.JsonNullable");
        // JsonDeserialize lives in jackson-databind which moved packages in Jackson 3.x.
        importMapping.put("JsonDeserialize", (isUseJackson3() ? JACKSON3_PACKAGE : JACKSON2_PACKAGE) + ".databind.annotation.JsonDeserialize");

        // Spring-specific import mappings for x-spring-paginated support
        importMapping.put("ParameterObject", "org.springdoc.api.annotations.ParameterObject");
        importMapping.put("PageableAsQueryParam", "org.springdoc.core.converters.models.PageableAsQueryParam");
        if (useSpringBoot3) {
            importMapping.put("ParameterObject", "org.springdoc.core.annotations.ParameterObject");
        }

        if (!additionalProperties.containsKey(CodegenConstants.LIBRARY)) {
            additionalProperties.put(CodegenConstants.LIBRARY, library);
        }

        if (additionalProperties.containsKey(USE_RESPONSE_ENTITY)) {
            this.setUseResponseEntity(Boolean.parseBoolean(additionalProperties.get(USE_RESPONSE_ENTITY).toString()));
        }
        writePropertyBack(USE_RESPONSE_ENTITY, useResponseEntity);

        convertPropertyToBooleanAndWriteBack(GENERATE_GENERIC_RESPONSE_ENTITY, this::setGenerateGenericResponseEntity);
        writePropertyBack(GENERATE_GENERIC_RESPONSE_ENTITY, generateGenericResponseEntity);
        writePropertyBack("useGenericResponseEntity", useResponseEntity && generateGenericResponseEntity);

        if(additionalProperties.containsKey(USE_SEALED_RESPONSE_INTERFACES)) {
            this.setUseSealedResponseInterfaces(Boolean.parseBoolean(additionalProperties.get(USE_SEALED_RESPONSE_INTERFACES).toString()));
        }
        writePropertyBack(USE_SEALED_RESPONSE_INTERFACES, useSealedResponseInterfaces);

        if (additionalProperties.containsKey(USE_SEALED_DISCRIMINATOR_INTERFACES)) {
            this.setUseSealedDiscriminatorInterfaces(
                    Boolean.parseBoolean(additionalProperties.get(USE_SEALED_DISCRIMINATOR_INTERFACES).toString()));
        }
        writePropertyBack(USE_SEALED_DISCRIMINATOR_INTERFACES, useSealedDiscriminatorInterfaces);

        if (additionalProperties.containsKey(COMPANION_OBJECT)) {
            this.setCompanionObject(convertPropertyToBooleanAndWriteBack(COMPANION_OBJECT));
        } else {
            additionalProperties.put(COMPANION_OBJECT, companionObject);
        }

        convertPropertyToBooleanAndWriteBack(CodegenConstants.USE_DEDUCTION_FOR_ONE_OF_INTERFACES, this::setUseDeductionForOneOfInterfaces);

        if (additionalProperties.containsKey(CodegenConstants.TYPE_INFO_DEFAULT_IMPLS)) {
            typeInfoDefaultImpls.putAll(getPropertyAsStringMap(CodegenConstants.TYPE_INFO_DEFAULT_IMPLS));
        }

        additionalProperties.put("springHttpStatus", new SpringHttpStatusLambda());

        // Set basePackage from invokerPackage
        if (!additionalProperties.containsKey(BASE_PACKAGE)
                && additionalProperties.containsKey(CodegenConstants.INVOKER_PACKAGE)) {
            this.setBasePackage((String) additionalProperties.get(CodegenConstants.INVOKER_PACKAGE));
            this.setInvokerPackage((String) additionalProperties.get(CodegenConstants.INVOKER_PACKAGE));
            additionalProperties.put(BASE_PACKAGE, basePackage);
            LOGGER.info("Set base package to invoker package ({})", basePackage);
        }

        if (additionalProperties.containsKey(REQUEST_MAPPING_OPTION)) {
            RequestMappingMode optValue = RequestMappingMode.valueOf(
                    String.valueOf(additionalProperties.get(REQUEST_MAPPING_OPTION)));
            setRequestMappingMode(optValue);
            additionalProperties.remove(REQUEST_MAPPING_OPTION);
        }

        if (additionalProperties.containsKey(CONFIG_PACKAGE)) {
            this.setConfigPackage((String) additionalProperties.get(CONFIG_PACKAGE));
        } else {
            additionalProperties.put(CONFIG_PACKAGE, configPackage);
        }

        if (additionalProperties.containsKey(BASE_PACKAGE)) {
            this.setBasePackage((String) additionalProperties.get(BASE_PACKAGE));
        } else {
            additionalProperties.put(BASE_PACKAGE, basePackage);
        }

        if (additionalProperties.containsKey(SERVER_PORT)) {
            this.setServerPort((String) additionalProperties.get(SERVER_PORT));
        } else {
            additionalProperties.put(SERVER_PORT, serverPort);
        }

        if (additionalProperties.containsKey(EXCEPTION_HANDLER)) {
            this.setExceptionHandler(Boolean.parseBoolean(additionalProperties.get(EXCEPTION_HANDLER).toString()));
        }
        writePropertyBack(EXCEPTION_HANDLER, exceptionHandler);

        if (additionalProperties.containsKey(GRADLE_BUILD_FILE)) {
            this.setGradleBuildFile(Boolean.parseBoolean(additionalProperties.get(GRADLE_BUILD_FILE).toString()));
        }
        writePropertyBack(GRADLE_BUILD_FILE, gradleBuildFile);

        if (additionalProperties.containsKey(USE_SWAGGER_UI)) {
            this.setUseSwaggerUI(Boolean.parseBoolean(additionalProperties.get(USE_SWAGGER_UI).toString()));
        }
        if (getDocumentationProvider().equals(DocumentationProvider.NONE)) {
            this.setUseSwaggerUI(false);
        }
        writePropertyBack(USE_SWAGGER_UI, useSwaggerUI);

        if (additionalProperties.containsKey(SERVICE_INTERFACE)) {
            this.setServiceInterface(Boolean.parseBoolean(additionalProperties.get(SERVICE_INTERFACE).toString()));
        }
        writePropertyBack(SERVICE_INTERFACE, serviceInterface);

        if (additionalProperties.containsKey(SERVICE_IMPLEMENTATION)) {
            this.setServiceImplementation(Boolean.parseBoolean(additionalProperties.get(SERVICE_IMPLEMENTATION).toString()));
        }
        writePropertyBack(SERVICE_IMPLEMENTATION, serviceImplementation);

        if (additionalProperties.containsKey(USE_BEANVALIDATION)) {
            this.setUseBeanValidation(convertPropertyToBoolean(USE_BEANVALIDATION));
        }
        writePropertyBack(USE_BEANVALIDATION, useBeanValidation);

        if (additionalProperties.containsKey(ADDITIONAL_ITEMS_ANNOTATIONS)) {
            Object value = additionalProperties.get(ADDITIONAL_ITEMS_ANNOTATIONS);
            List<String> annotations = value instanceof Collection
                    ? getObjectAsStringList(value)
                    : Arrays.asList(String.valueOf(value).trim().split("\\s*(;|\\r?\\n)\\s*"));
            setAdditionalItemsAnnotations(annotations.stream()
                    .map(String::trim)
                    .filter(s -> !s.isEmpty())
                    .collect(Collectors.toList()));
        }

        if (additionalProperties.containsKey(SKIP_DEFAULT_INTERFACE)) {
            this.setSkipDefaultInterface(convertPropertyToBoolean(SKIP_DEFAULT_INTERFACE));
        }
        writePropertyBack(SKIP_DEFAULT_INTERFACE, skipDefaultInterface);

        
        if (additionalProperties.containsKey(CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE)) {
            setEnumUnknownDefaultCase(Boolean.parseBoolean(additionalProperties.get(CodegenConstants.ENUM_UNKNOWN_DEFAULT_CASE).toString()));
        }

        if (additionalProperties.containsKey(REACTIVE)) {
            if (SPRING_CLOUD_LIBRARY.equals(library)) {
                throw new IllegalArgumentException("Currently, reactive option doesn't supported by Spring Cloud");
            }
            if (library.equals(SPRING_BOOT)) {
                this.setReactive(convertPropertyToBoolean(REACTIVE));
                // spring webflux doesn't support @ControllerAdvice
                this.setExceptionHandler(false);

                if (additionalProperties.containsKey(USE_FLOW_FOR_ARRAY_RETURN_TYPE)) {
                    this.setUseFlowForArrayReturnType(convertPropertyToBoolean(USE_FLOW_FOR_ARRAY_RETURN_TYPE));
                }
            }
            if (library.equals(SPRING_DECLARATIVE_HTTP_INTERFACE_LIBRARY)) {
                this.setReactive(convertPropertyToBoolean(REACTIVE));
                if (additionalProperties.containsKey(USE_FLOW_FOR_ARRAY_RETURN_TYPE)) {
                    this.setUseFlowForArrayReturnType(convertPropertyToBoolean(USE_FLOW_FOR_ARRAY_RETURN_TYPE));
                }
                if (this.isUseFlowForArrayReturnType()) {
                    {
                        throw new IllegalArgumentException("Additional property '" + USE_FLOW_FOR_ARRAY_RETURN_TYPE + "' must be set to 'false' as it is not supported by Spring declarative HTTP interface");
                    }
                }
                if (additionalProperties.containsKey(DECLARATIVE_INTERFACE_REACTIVE_MODE)) {
                    try {
                        DeclarativeInterfaceReactiveMode optValue = DeclarativeInterfaceReactiveMode.valueOf(
                                String.valueOf(additionalProperties.get(DECLARATIVE_INTERFACE_REACTIVE_MODE)));
                        setDeclarativeInterfaceReactiveMode(optValue);
                        writePropertyBack(optValue.getAdditionalPropertyName(), true);
                        additionalProperties.remove(DECLARATIVE_INTERFACE_REACTIVE_MODE);
                    } catch (IllegalArgumentException e) {
                        throw new IllegalArgumentException(
                                "Invalid value for additional property '" + DECLARATIVE_INTERFACE_REACTIVE_MODE + "'. Supported values are " + Arrays.toString(DeclarativeInterfaceReactiveMode.values()) + "."
                        );
                    }
                }
            }
        }
        if (SPRING_DECLARATIVE_HTTP_INTERFACE_LIBRARY.equals(library)) {
            if (!isUseSpringBoot4()) {
                this.setUseSpringBoot3(true);
            }
            this.setInterfaceOnly(true);
            this.setUseFeignClient(false);
            this.setSkipDefaultInterface(true);

            writePropertyBack(USE_SPRING_BOOT3, useSpringBoot3);
            writePropertyBack(INTERFACE_ONLY, interfaceOnly);
            writePropertyBack(USE_FEIGN_CLIENT, useFeignClient);
            writePropertyBack(SKIP_DEFAULT_INTERFACE, skipDefaultInterface);
        }
        if (clientRegistrationId != null && !clientRegistrationId.isEmpty()) {
            if (!SPRING_DECLARATIVE_HTTP_INTERFACE_LIBRARY.equals(library)) {
                throw new IllegalArgumentException(CLIENT_REGISTRATION_ID + " is only supported with the " + SPRING_DECLARATIVE_HTTP_INTERFACE_LIBRARY + " library");
            }
            if (!isUseSpringBoot4()) {
                throw new IllegalArgumentException(CLIENT_REGISTRATION_ID + " requires " + USE_SPRING_BOOT4 + "=true because @ClientRegistrationId is provided by Spring Security 7");
            }
            additionalProperties.put(CLIENT_REGISTRATION_ID, clientRegistrationId);
        } else {
            additionalProperties.remove(CLIENT_REGISTRATION_ID);
        }
        writePropertyBack(REACTIVE, reactive);
        writePropertyBack(REACTIVE_MULTIPART, reactive && SPRING_BOOT.equals(library));
        writePropertyBack(EXCEPTION_HANDLER, exceptionHandler);
        writePropertyBack(USE_FLOW_FOR_ARRAY_RETURN_TYPE, useFlowForArrayReturnType);

        if (additionalProperties.containsKey(SUSPEND_FUNCTIONS)) {
            this.setSuspendFunctions(convertPropertyToBoolean(SUSPEND_FUNCTIONS));
        }
        writePropertyBack(SUSPEND_FUNCTIONS, suspendFunctions);

        if (additionalProperties.containsKey(CodegenConstants.GENERATE_JSON_INCLUDE_ANNOTATIONS)) {
            this.generateJsonIncludeAnnotations = TriStateBoolean.fromNullableBoolean(convertPropertyToBoolean(CodegenConstants.GENERATE_JSON_INCLUDE_ANNOTATIONS));
        }
        writePropertyBack(CodegenConstants.GENERATE_JSON_INCLUDE_ANNOTATIONS, generateJsonIncludeAnnotations.isTrue());
        if (additionalProperties.containsKey(CodegenConstants.GENERATE_JSON_SETTER_NULLS_ANNOTATIONS)) {
            this.generateJsonSetterNullsAnnotations = TriStateBoolean.fromNullableBoolean(convertPropertyToBoolean(CodegenConstants.GENERATE_JSON_SETTER_NULLS_ANNOTATIONS));
        }
        writePropertyBack(CodegenConstants.GENERATE_JSON_SETTER_NULLS_ANNOTATIONS, generateJsonSetterNullsAnnotations.isTrue());
        this.optionalNonNullPropertyJsonInclude = JsonAnnotationPolicyUtils.resolveOptionalNonNullPropertyJsonInclude(
                additionalProperties, optionalNonNullPropertyJsonInclude);
        writePropertyBack(CodegenConstants.OPTIONAL_NON_NULL_PROPERTY_JSON_INCLUDE, optionalNonNullPropertyJsonInclude.name());
        this.optionalNonNullPropertyJsonSetterNulls = JsonAnnotationPolicyUtils.resolveOptionalNonNullPropertyJsonSetterNulls(
                additionalProperties, optionalNonNullPropertyJsonSetterNulls);
        if (optionalNonNullPropertyJsonSetterNulls != null) {
            writePropertyBack(CodegenConstants.OPTIONAL_NON_NULL_PROPERTY_JSON_SETTER_NULLS, optionalNonNullPropertyJsonSetterNulls.name());
        }
        JsonAnnotationPolicyUtils.warnIfUnset(LOGGER, generateJsonIncludeAnnotations, generateJsonSetterNullsAnnotations);
        JsonAnnotationPolicyUtils.warnIfJsonSetterNullsDefaultRisky(LOGGER, generateJsonSetterNullsAnnotations,
                optionalNonNullPropertyJsonSetterNulls, openApiNullable, true);

        if (additionalProperties.containsKey(BEAN_QUALIFIERS) && library.equals(SPRING_BOOT)) {
            this.setBeanQualifiers(convertPropertyToBoolean(BEAN_QUALIFIERS));
        }
        writePropertyBack(BEAN_QUALIFIERS, beanQualifiers);

        if (additionalProperties.containsKey(INTERFACE_ONLY)) {
            this.setInterfaceOnly(Boolean.parseBoolean(additionalProperties.get(INTERFACE_ONLY).toString()));
        }

        if (library.equals(SPRING_CLOUD_LIBRARY)) {
            this.setInterfaceOnly(true);
            this.setUseFeignClient(true);
            additionalProperties.put(USE_FEIGN_CLIENT, true);
        }

        if (additionalProperties.containsKey(USE_FEIGN_CLIENT_URL)) {
            this.setUseFeignClientUrl(Boolean.parseBoolean(additionalProperties.get(USE_FEIGN_CLIENT_URL).toString()));
        }
        writePropertyBack(USE_FEIGN_CLIENT_URL, useFeignClientUrl);

        if (additionalProperties.containsKey(DELEGATE_PATTERN)) {
            this.setDelegatePattern(Boolean.parseBoolean(additionalProperties.get(DELEGATE_PATTERN).toString()));
        }

        if (skipDefaultInterface) {
            if (delegatePattern) {
                this.setSkipDefaultDelegateInterface(true);
            } else {
                this.setSkipDefaultApiInterface(true);
            }
        }
        writePropertyBack(SKIP_DEFAULT_API_INTERFACE, skipDefaultApiInterface);
        writePropertyBack(SKIP_DEFAULT_DELEGATE_INTERFACE, skipDefaultDelegateInterface);

        if (additionalProperties.containsKey(USE_TAGS)) {
            this.setUseTags(Boolean.parseBoolean(additionalProperties.get(USE_TAGS).toString()));
        }
        // Validate an explicitly supplied value for every library so typos are not silently ignored;
        // the resolved mode is only used (and written back) when Pageable is supported.
        if (additionalProperties.containsKey(AUTO_X_SPRING_PAGINATED)) {
            String rawAutoXSpringPaginated = String.valueOf(additionalProperties.get(AUTO_X_SPRING_PAGINATED));
            pageableUtils.warnIfDeprecatedAutoPaginationValue(rawAutoXSpringPaginated);
            setAutoXSpringPaginated(rawAutoXSpringPaginated);
            if (isPageableSupported()) {
                writePropertyBack(AUTO_X_SPRING_PAGINATED, autoXSpringPaginated);
            }
        }
        if (additionalProperties.containsKey(GENERATE_SORT_VALIDATION) && isPageableSupported()) {
            this.setGenerateSortValidation(convertPropertyToBoolean(GENERATE_SORT_VALIDATION));
        }
        writePropertyBack(GENERATE_SORT_VALIDATION, generateSortValidation);
        if (additionalProperties.containsKey(GENERATE_PAGEABLE_CONSTRAINT_VALIDATION) && isPageableSupported()) {
            this.setGeneratePageableConstraintValidation(convertPropertyToBoolean(GENERATE_PAGEABLE_CONSTRAINT_VALIDATION));
        }
        writePropertyBack(GENERATE_PAGEABLE_CONSTRAINT_VALIDATION, generatePageableConstraintValidation);
        if (additionalProperties.containsKey(SUBSTITUTE_GENERIC_PAGED_MODEL)) {
            this.setSubstituteGenericPagedModel(convertPropertyToBoolean(SUBSTITUTE_GENERIC_PAGED_MODEL));
        }
        writePropertyBack(SUBSTITUTE_GENERIC_PAGED_MODEL, substituteGenericPagedModel);
        if (additionalProperties.containsKey(CodegenConstants.USE_ENUM_VALUE_INTERFACE)) {
            this.setUseEnumValueInterface(convertPropertyToBoolean(CodegenConstants.USE_ENUM_VALUE_INTERFACE));
        }
        writePropertyBack(CodegenConstants.USE_ENUM_VALUE_INTERFACE, useEnumValueInterface);
        if (isUseSpringBoot3() && isUseSpringBoot4()) {
            throw new IllegalArgumentException("Choose between Spring Boot 3 and Spring Boot 4");
        }

        if (isUseJackson3() && !isUseSpringBoot4()) {
            throw new IllegalArgumentException("useJackson3 is only available with Spring Boot >= 4");
        }

        if (additionalProperties.containsKey(CodegenConstants.OPENAPI_NULLABLE)) {
            this.setOpenApiNullable(convertPropertyToBoolean(CodegenConstants.OPENAPI_NULLABLE));
        }
        writePropertyBack(CodegenConstants.OPENAPI_NULLABLE, openApiNullable);

        if (isUseSpringBoot3() || isUseSpringBoot4()) {
            if (AnnotationLibrary.SWAGGER1.equals(getAnnotationLibrary())) {
                throw new IllegalArgumentException(AnnotationLibrary.SWAGGER1.getPropertyName() + " is not supported with Spring Boot > 3.x");
            }
            useJakartaEe = true;
            additionalProperties.put(USE_JAKARTA_EE, useJakartaEe);
            applyJakartaPackage();
        }
        writePropertyBack(USE_SPRING_BOOT3, isUseSpringBoot3());
        writePropertyBack(USE_SPRING_BOOT4, isUseSpringBoot4());

        modelTemplateFiles.put("model.mustache", ".kt");

        if (!this.interfaceOnly && this.delegatePattern) {
            apiTemplateFiles.put("apiInterface.mustache", ".kt");
            apiTemplateFiles.put("apiController.mustache", "Controller.kt");
        } else if (interfaceOnly) {
            apiTemplateFiles.put("apiInterface.mustache", ".kt");
        } else {
            apiTemplateFiles.put("api.mustache", "Controller.kt");
            apiTestTemplateFiles.put("api_test.mustache", ".kt");
        }

        if (this.serviceInterface) {
            apiTemplateFiles.put("service.mustache", "Service.kt");
        } else if (this.serviceImplementation) {
            LOGGER.warn("If you set `serviceImplementation` to true, `serviceInterface` will also be set to true");
            additionalProperties.put(SERVICE_INTERFACE, true);
            apiTemplateFiles.put("service.mustache", "Service.kt");
            apiTemplateFiles.put("serviceImpl.mustache", "ServiceImpl.kt");
        }

        if (this.delegatePattern) {
            additionalProperties.put("isDelegate", "true");
            apiTemplateFiles.put("apiDelegate.mustache", "Delegate.kt");
        }

        supportingFiles.add(new SupportingFile("README.mustache", "", "README.md"));


        if (this.exceptionHandler && !(library.equals(SPRING_CLOUD_LIBRARY) || library.equals(SPRING_DECLARATIVE_HTTP_INTERFACE_LIBRARY))) {
            supportingFiles.add(new SupportingFile("exceptions.mustache",
                    sanitizeDirectory(sourceFolder + File.separator + apiPackage), "Exceptions.kt"));
        }

        if (library.equals(SPRING_BOOT)) {
            LOGGER.info("Setup code generator for Kotlin Spring Boot");

            supportingFiles.add(new SupportingFile("apiUtil.mustache",
                    (sourceFolder + File.separator + apiPackage).replace(".", java.io.File.separator), "ApiUtil.kt"));

            if (isUseSpringBoot4()) {
                supportingFiles.add(new SupportingFile("pom-sb4.mustache", "", "pom.xml"));
            } else if (isUseSpringBoot3()) {
                supportingFiles.add(new SupportingFile("pom-sb3.mustache", "", "pom.xml"));
            } else {
                supportingFiles.add(new SupportingFile("pom.mustache", "", "pom.xml"));
            }

            if (this.gradleBuildFile) {
                if (isUseSpringBoot4()) {
                    supportingFiles.add(new SupportingFile("buildGradle-sb4-Kts.mustache", "", "build.gradle.kts"));
                } else if (isUseSpringBoot3()) {
                    supportingFiles.add(new SupportingFile("buildGradle-sb3-Kts.mustache", "", "build.gradle.kts"));
                } else {
                    supportingFiles.add(new SupportingFile("buildGradleKts.mustache", "", "build.gradle.kts"));
                }
                supportingFiles.add(new SupportingFile("settingsGradle.mustache", "", "settings.gradle"));
                supportingFiles.add(new SupportingFile("gradle.properties.mustache", "", "gradle.properties"));

                String gradleWrapperPackage = "gradle.wrapper";
                supportingFiles.add(new SupportingFile("gradlew.mustache", "", "gradlew"));
                supportingFiles.add(new SupportingFile("gradlew.bat.mustache", "", "gradlew.bat"));
                supportingFiles.add(new SupportingFile("gradle-wrapper.properties.mustache",
                        gradleWrapperPackage.replace(".", File.separator), "gradle-wrapper.properties"));
                supportingFiles.add(new SupportingFile("gradle-wrapper.jar",
                        gradleWrapperPackage.replace(".", File.separator), "gradle-wrapper.jar"));
            }

            if (!this.interfaceOnly) {
                if (this.documentationProvider != DocumentationProvider.NONE) {
                    supportingFiles.add(new SupportingFile("homeController.mustache",
                            (sourceFolder + File.separator + basePackage).replace(".", java.io.File.separator),
                            "HomeController.kt"));
                    supportingFiles.add(new SupportingFile("openapi.mustache",
                            resourcesFolder.replace("/", java.io.File.separator), "openapi.yaml"));
                }

                supportingFiles.add(new SupportingFile("application.mustache", resourcesFolder, "application.yaml"));
                supportingFiles.add(new SupportingFile("springBootApplication.mustache",
                        sanitizeDirectory(sourceFolder + File.separator + basePackage), "Application.kt"));

                if (useSwaggerUI && selectedDocumentationProviderRequiresSwaggerUiBootstrap()) {
                    supportingFiles.add(new SupportingFile("swagger-ui.mustache",
                            resourcesFolder + "/static", "swagger-ui.html"));
                }
            }
        }

        if (library.equals(SPRING_CLOUD_LIBRARY)) {
            LOGGER.info("Setup code generator for Kotlin Spring Cloud Client");

            if (isUseSpringBoot4()) {
                supportingFiles.add(new SupportingFile("pom-sb4.mustache", "pom.xml"));
            } else if (isUseSpringBoot3()) {
                supportingFiles.add(new SupportingFile("pom-sb3.mustache", "pom.xml"));
            } else {
                supportingFiles.add(new SupportingFile("pom.mustache", "pom.xml"));
            }

            if (this.gradleBuildFile) {
                if (isUseSpringBoot4()) {
                    supportingFiles.add(new SupportingFile("buildGradle-sb4-Kts.mustache", "build.gradle.kts"));
                } else if (isUseSpringBoot3()) {
                    supportingFiles.add(new SupportingFile("buildGradle-sb3-Kts.mustache", "build.gradle.kts"));
                } else {
                    supportingFiles.add(new SupportingFile("buildGradleKts.mustache", "build.gradle.kts"));
                }
                supportingFiles.add(new SupportingFile("settingsGradle.mustache", "settings.gradle"));
                supportingFiles.add(new SupportingFile("gradle.properties.mustache", "", "gradle.properties"));

                String gradleWrapperPackage = "gradle.wrapper";
                supportingFiles.add(new SupportingFile("gradlew.mustache", "", "gradlew"));
                supportingFiles.add(new SupportingFile("gradlew.bat.mustache", "", "gradlew.bat"));
                supportingFiles.add(new SupportingFile("gradle-wrapper.properties.mustache",
                        gradleWrapperPackage.replace(".", File.separator), "gradle-wrapper.properties"));
                supportingFiles.add(new SupportingFile("gradle-wrapper.jar",
                        gradleWrapperPackage.replace(".", File.separator), "gradle-wrapper.jar"));
            }

            // @RequestMapping not supported with spring cloud openfeign.
            setRequestMappingMode(RequestMappingMode.none);

            supportingFiles.add(new SupportingFile("apiKeyRequestInterceptor.mustache",
                    (sourceFolder + File.separator + configPackage).replace(".", java.io.File.separator),
                    "ApiKeyRequestInterceptor.kt"));
            supportingFiles.add(new SupportingFile("clientConfiguration.mustache",
                    (sourceFolder + File.separator + configPackage).replace(".", java.io.File.separator),
                    "ClientConfiguration.kt"));
            apiTemplateFiles.put("apiClient.mustache", "Client.kt");

            apiTestTemplateFiles.clear();
        }
        if (library.equals(SPRING_DECLARATIVE_HTTP_INTERFACE_LIBRARY)) {
            LOGGER.info("Setup code generator for Kotlin Spring Declarative Http interface");

            if (isUseSpringBoot4()) {
                supportingFiles.add(new SupportingFile("pom-sb4.mustache", "pom.xml"));
            } else {
                supportingFiles.add(new SupportingFile("pom-sb3.mustache", "pom.xml"));
            }

            if (this.gradleBuildFile) {
                if (isUseSpringBoot4()) {
                    supportingFiles.add(new SupportingFile("buildGradle-sb4-Kts.mustache", "build.gradle.kts"));
                } else {
                    supportingFiles.add(new SupportingFile("buildGradle-sb3-Kts.mustache", "build.gradle.kts"));
                }
                supportingFiles.add(new SupportingFile("settingsGradle.mustache", "settings.gradle"));
                supportingFiles.add(new SupportingFile("gradle.properties.mustache", "", "gradle.properties"));

                String gradleWrapperPackage = "gradle.wrapper";
                supportingFiles.add(new SupportingFile("gradlew.mustache", "", "gradlew"));
                supportingFiles.add(new SupportingFile("gradlew.bat.mustache", "", "gradlew.bat"));
                supportingFiles.add(new SupportingFile("gradle-wrapper.properties.mustache",
                        gradleWrapperPackage.replace(".", File.separator), "gradle-wrapper.properties"));
                supportingFiles.add(new SupportingFile("gradle-wrapper.jar",
                        gradleWrapperPackage.replace(".", File.separator), "gradle-wrapper.jar"));
            }

            apiTemplateFiles.put("apiInterface.mustache", ".kt");
            apiTestTemplateFiles.clear();
        }

        if (!reactive && !(library.equals(SPRING_CLOUD_LIBRARY) || library.equals(SPRING_DECLARATIVE_HTTP_INTERFACE_LIBRARY))) {
            if (DocumentationProvider.SPRINGDOC.equals(getDocumentationProvider())) {
                supportingFiles.add(new SupportingFile("springdocDocumentationConfig.mustache",
                        (sourceFolder + File.separator + basePackage).replace(".", java.io.File.separator),
                        "SpringDocConfiguration.kt"));
            }
        }

        switch (getRequestMappingMode()) {
            case api_interface:
                additionalProperties.put(USE_REQUEST_MAPPING_ON_INTERFACE, true);
                break;
            case controller:
                additionalProperties.put(USE_REQUEST_MAPPING_ON_CONTROLLER, true);
                break;
            case none:
                additionalProperties.put(USE_REQUEST_MAPPING_ON_INTERFACE, false);
                additionalProperties.put(USE_REQUEST_MAPPING_ON_CONTROLLER, false);
                break;
        }

        // spring uses the jackson lib, and we disallow configuration.
        additionalProperties.put("jackson", "true");

        // add lambda for mustache templates
        additionalProperties.put("lambdaEscapeInNormalString",
                (Mustache.Lambda) (fragment, writer) -> writer.write(fragment.execute().replaceAll("([$\"\\\\])", "\\\\$1")));
        additionalProperties.put("lambdaRemoveLineBreak",
                (Mustache.Lambda) (fragment, writer) -> writer.write(fragment.execute().replaceAll("[\\r\\n]", "")));
    }

    @Override
    protected ImmutableMap.Builder<String, Lambda> addMustacheLambdas() {
        return super.addMustacheLambdas()
                .put("escapeDoubleQuote", new EscapeLambda("\"", "\\\""))
                .put("kotlinStringLiteral", (fragment, writer) -> writer.write(SourceStringEscaper.kotlinStringLiteral(fragment.execute())))
                .put("kotlinStringContent", (fragment, writer) -> writer.write(SourceStringEscaper.kotlinStringContent(fragment.execute())))
                .put("kotlinDocText", (fragment, writer) -> writer.write(SourceStringEscaper.docText(fragment.execute())));
    }

    @Override
    public String toDefaultValue(CodegenProperty property, Schema schema) {
        String value = super.toDefaultValue(property, schema);
        Schema resolved = ModelUtils.getReferencedSchema(openAPI, schema);
        if (resolved != null && ModelUtils.isURISchema(resolved)
                && resolved.getDefault() instanceof String) {
            return "java.net.URI.create(" + SourceStringEscaper.kotlinStringLiteral((String) resolved.getDefault()) + ")";
        }
        if (resolved != null && ModelUtils.isStringSchema(resolved)
                && !ModelUtils.isURISchema(resolved)
                && (resolved.getEnum() == null || resolved.getEnum().isEmpty())
                && resolved.getDefault() instanceof String) {
            return SourceStringEscaper.kotlinStringLiteral((String) resolved.getDefault());
        }
        return value;
    }

    /**
     * Keep the pattern unescaped: templates render it through {@code kotlinStringLiteral}, which is the
     * only escaping a regular expression needs inside a Kotlin string. The inherited text escaping also
     * rewrites comment delimiters and line breaks, which changes the expression.
     */
    @Override
    public String toRegularExpression(String pattern) {
        return pattern;
    }

    @Override
    public CodegenParameter fromFormProperty(String name, Schema propertySchema, Set<String> imports) {
        CodegenParameter parameter = super.fromFormProperty(name, propertySchema, imports);
        clearTemporalDefault(parameter);
        if (parameter.hasDefaultValue) {
            parameter.vendorExtensions.put("x-spring-form-default-not-applied", true);
            LOGGER.warn("OpenAPI default for form parameter '{}' is not applied when the field is omitted; "
                    + "the generated Spring binding does not apply it.", parameter.baseName);
        }
        return parameter;
    }

    @Override
    public void postProcessParameter(CodegenParameter parameter) {
        super.postProcessParameter(parameter);
        markJavaUuid(parameter.dataType, parameter.vendorExtensions);
        clearTemporalDefault(parameter);
    }

    /**
     * Date and date-time defaults are not emitted for parameters (the Kotlin generator has never
     * produced them): swagger-parser materializes {@code format: date} defaults as a
     * {@link java.util.Date}, losing the lexical value, so the raw default cannot be rendered reliably.
     */
    private void clearTemporalDefault(CodegenParameter parameter) {
        if (parameter.isDate || parameter.isDateTime) {
            if (parameter.hasDefaultValue) {
                // Reported per operation in fromOperation, where the operation is known.
                String location = parameter.isFormParam ? "form" : parameter.isQueryParam ? "query"
                        : parameter.isHeaderParam ? "header" : parameter.isCookieParam ? "cookie"
                        : parameter.isPathParam ? "path" : "body";
                omittedTemporalDefaults.add(new String[]{location, parameter.baseName});
            }
            parameter.hasDefaultValue = false;
            parameter.defaultValue = null;
            parameter.rawDefaultValue = null;
            parameter.rawDefaultValueText = null;
        }
    }

    private void warnOmittedTemporalDefaults(CodegenOperation operation) {
        for (String[] omitted : omittedTemporalDefaults) {
            String location = omitted[0];
            String name = omitted[1];
            if (temporalDefaultWarnings.add("parameter:" + operation.operationId + ":" + location + ":" + name)) {
                LOGGER.warn("OpenAPI default for date/date-time {} parameter '{}' of operation '{}' is not generated "
                        + "(date/date-time defaults are not supported); the parameter is null when omitted.",
                        location, name, operation.operationId);
            }
        }
        omittedTemporalDefaults.clear();
    }

    @Override
    public void addOperationToGroup(String tag, String resourcePath, Operation operation, CodegenOperation co, Map<String, List<CodegenOperation>> operations) {
        if ((library.equals(SPRING_BOOT) || library.equals(SPRING_DECLARATIVE_HTTP_INTERFACE_LIBRARY)) && !useTags) {
            String basePath = resourcePath;
            if (basePath.startsWith("/")) {
                basePath = basePath.substring(1);
            }
            int pos = basePath.indexOf("/");
            if (pos > 0) {
                basePath = basePath.substring(0, pos);
            }

            if (basePath.isEmpty()) {
                basePath = "default";
            } else {
                co.subresourceOperation = !co.path.isEmpty();
            }
            if (SPRING_DECLARATIVE_HTTP_INTERFACE_LIBRARY.equals(library)) {
                super.addOperationToGroup(getUniquePathGroupName(basePath, operations), resourcePath, operation, co, operations);
                return;
            }
            List<CodegenOperation> opList = operations.computeIfAbsent(basePath, k -> new ArrayList<>());
            opList.add(co);
            co.baseName = basePath;
        } else {
            super.addOperationToGroup(tag, resourcePath, operation, co, operations);
        }
    }

    private String getUniquePathGroupName(String basePath, Map<String, List<CodegenOperation>> operations) {
        String sanitizedBasePath = sanitizeName(basePath);
        if (sanitizedBasePath.isEmpty()) {
            sanitizedBasePath = "Path";
        } else if (sanitizedBasePath.matches("^\\d.*")) {
            sanitizedBasePath = "Class" + sanitizedBasePath;
        }
        String groupName = camelize(sanitizedBasePath, LOWERCASE_FIRST_LETTER);
        String uniqueGroupName = groupName;
        int suffix = 2;
        while (operations.containsKey(uniqueGroupName)
                && !getFirstPathSegment(operations.get(uniqueGroupName).get(0).path).equals(basePath)) {
            uniqueGroupName = groupName + suffix++;
        }
        return uniqueGroupName;
    }

    private String getFirstPathSegment(String path) {
        String basePath = path.startsWith("/") ? path.substring(1) : path;
        int pos = basePath.indexOf("/");
        basePath = pos > 0 ? basePath.substring(0, pos) : basePath;
        return basePath.isEmpty() ? "default" : basePath;
    }

    /**
     * Whether the current library supports the {@code x-spring-paginated} extension (i.e. a
     * Spring Data {@code Pageable} parameter). Supported for the {@code spring-boot} server and
     * the {@code spring-cloud} (Feign) client, which handles {@code Pageable} through
     * {@code org.springframework.cloud.openfeign.support.PageableSpringEncoder}.
     */
    private boolean isPageableSupported() {
        return SPRING_BOOT.equals(library) || SPRING_CLOUD_LIBRARY.equals(library);
    }

    /**
     * Processes operations to support the x-spring-paginated vendor extension.
     *
     * When x-spring-paginated is set to true on an operation, this method:
     * - Adds org.springframework.data.domain.Pageable parameter to the method signature
     * - Removes the default Spring Data Web pagination query parameters (page, size, sort)
     * - Adds appropriate imports (Pageable, ParameterObject for springdoc)
     *
     * Auto-detection (when autoXSpringPaginated is enabled):
     * - Automatically detects operations with 'page', 'size', and 'sort' query parameters (case-sensitive)
     * - Applies x-spring-paginated behavior to these operations automatically
     * - Respects manual x-spring-paginated: false setting (manual override takes precedence)
     * - Only applies when library supports Pageable (spring-boot, spring-cloud)
     *
     * Note: x-spring-paginated is applied for spring-boot (server) and spring-cloud (Feign client).
     * The spring-declarative-http-interface client needs actual query parameters to send over HTTP,
     * so the extension is ignored for it.
     *
     * Parameter ordering in generated methods:
     * 1. Regular OpenAPI parameters (allParams)
     * 2. Optional HttpServletRequest/ServerWebExchange (if includeHttpRequestContext is enabled)
     * 3. Pageable parameter (if x-spring-paginated is true and library supports Pageable)
     *
     * This implementation mirrors the behavior in SpringCodegen for consistency.
     *
     * @param path the operation path
     * @param httpMethod the HTTP method
     * @param operation the OpenAPI operation
     * @param servers the list of servers
     * @return the processed CodegenOperation
     */
    @Override
    public CodegenOperation fromOperation(String path, String httpMethod, Operation operation, List<io.swagger.v3.oas.models.servers.Server> servers) {
        // Auto-detect pagination parameters and set x-spring-paginated if autoXSpringPaginated is enabled.
        // Must be done BEFORE super.fromOperation() so that the base codegen populates
        // codegenOperation.vendorExtensions from the extension we just set on 'operation'.
        // Only for libraries that support Pageable; respect manual x-spring-paginated: false override.
        if (isPageableSupported()) {
            SpringPageableScanUtils.applyAutoXSpringPaginatedIfNeeded(
                    openAPI, operation, autoXSpringPaginatedMode);
        }

        omittedTemporalDefaults.clear();
        CodegenOperation codegenOperation = super.fromOperation(path, httpMethod, operation, servers);
        warnOmittedTemporalDefaults(codegenOperation);

        // For libraries that do not support Pageable (e.g. spring-declarative-http-interface)
        // x-spring-paginated cannot be honored: they need explicit query parameters for HTTP calls,
        // not a Pageable object. Strip the extension so the template does not render Pageable, and warn.
        if (!isPageableSupported() && codegenOperation.vendorExtensions.remove("x-spring-paginated") != null) {
            LOGGER.warn("x-spring-paginated on operation '{}' is ignored for library '{}'; "
                    + "Pageable is only supported for spring-boot and spring-cloud. "
                    + "Individual page/size/sort query parameters will be used instead.",
                    codegenOperation.operationId, library);
        }

        Map<String, Object> extensions = codegenOperation.vendorExtensions;
        String xAccepts = VendorExtension.X_ACCEPTS.getName();
        String xContentType = VendorExtension.X_CONTENT_TYPE.getName();

        // A content-type variant is narrowed to one media type on each split axis, which must win over the
        // x-content-type / x-accepts it inherited from the operation it was split from
        if (contentTypeVariantMediaType(operation, CodegenConstants.X_CONTENT_TYPE_VARIANT_REQUEST) != null) {
            extensions.remove(xContentType);
        }
        if (contentTypeVariantMediaType(operation, CodegenConstants.X_CONTENT_TYPE_VARIANT_RESPONSE) != null) {
            extensions.remove(xAccepts);
        }

        // x-accepts may be authored as a single string or a list; templates iterate it as a list
        if (extensions.containsKey(xAccepts)) {
            List<String> accepts = getObjectAsStringList(extensions.get(xAccepts)).stream()
                    .filter(StringUtils::isNotBlank).collect(Collectors.toList());
            if (accepts.isEmpty()) {
                extensions.remove(xAccepts);
            } else {
                extensions.put(xAccepts, accepts);
            }
        }
        if (extensions.containsKey(xContentType)
                && !(extensions.get(xContentType) instanceof String && StringUtils.isNotBlank((String) extensions.get(xContentType)))) {
            LOGGER.warn("x-content-type on operation '{}' must be a single media type string; ignoring {}",
                    codegenOperation.operationId, extensions.get(xContentType));
            extensions.remove(xContentType);
        }

        // Like the Java clients, the declarative client sends the first consumes media type as Content-Type
        // and all produces media types as Accept, unless the spec sets x-content-type / x-accepts.
        // Content-Type cannot be a wildcard such as image/*, so those consumes entries are skipped.
        if (SPRING_DECLARATIVE_HTTP_INTERFACE_LIBRARY.equals(library)) {
            if (codegenOperation.hasConsumes) {
                codegenOperation.consumes.stream()
                        .map(c -> c.get("rawMediaType"))
                        .filter(m -> !m.split(";", 2)[0].contains("*"))
                        .findFirst()
                        .ifPresent(m -> extensions.putIfAbsent(xContentType, m));
            }
            if (codegenOperation.hasProduces) {
                extensions.putIfAbsent(xAccepts,
                        codegenOperation.produces.stream().map(p -> p.get("rawMediaType")).collect(Collectors.toList()));
            }
        }

        if (isPageableSupported()
                && Boolean.TRUE.equals(SpringPageableScanUtils.getXSpringPaginated(operation))) {
            // add Pageable import only if x-spring-paginated explicitly used AND the library supports it
            // this allows to use a custom Pageable schema without importing Spring Pageable.
            importMapping.putIfAbsent("Pageable", "org.springframework.data.domain.Pageable");

            // add org.springframework.data.domain.Pageable import when needed
            codegenOperation.imports.add("Pageable");
            SpringPageableScanUtils.applySpringDocPageableAnnotation(
                    codegenOperation,
                    SpringPageableScanUtils.AnnotationSyntax.KOTLIN,
                    DocumentationProvider.SPRINGDOC.equals(getDocumentationProvider()));

            // #8315 Remove matching Spring Data Web default query params if 'x-spring-paginated' with Pageable is used
            // Build and attach pageable parameter annotations
            SpringPageableScanUtils.removePageableQueryParams(codegenOperation);
            pageableUtils.applyPageableAnnotations(
                    codegenOperation,
                    generatePageableConstraintValidation,
                    useBeanValidation,
                    generateSortValidation,
                    SpringPageableScanUtils.AnnotationSyntax.KOTLIN);
        }

        // If substituteGenericPagedModel is enabled, replace paged-model return types
        // with org.springframework.data.web.PagedModel<T>.
        if (substituteGenericPagedModel && !pagedModelRegistry.isEmpty()
                && codegenOperation.returnBaseType != null) {
            PagedModelScanUtils.DetectedPagedModel detected =
                    pagedModelRegistry.get(codegenOperation.returnBaseType);
            if (detected != null) {
                String oldType = codegenOperation.returnType;
                // Run through toModelName so that schemaMappings (e.g. User → com.example.MyUser)
                // are honored: the mapped name is used both in the type arg and for import resolution.
                String itemType = toModelName(detected.itemSchemaName);
                codegenOperation.returnType = pagedModelClassName + "<" + itemType + ">";
                codegenOperation.returnBaseType = pagedModelClassName;
                // Clear any container flag — PagedModel is not itself a List/array
                codegenOperation.returnContainer = null;
                // Add item type import (needed for PagedModel<T> in method signature)
                codegenOperation.imports.add(itemType);
                codegenOperation.imports.add(pagedModelClassName);
                // Remove paged schema import when no annotations are generated —
                // the class is suppressed and not referenced anywhere
                if (getAnnotationLibrary() == AnnotationLibrary.NONE) {
                    codegenOperation.imports.remove(detected.schemaName);
                }
                LOGGER.info("substituteGenericPagedModel: operation '{}': replacing return type '{}' with {}<{}>",
                        codegenOperation.operationId, oldType, pagedModelClassName, itemType);
            }
        }

        return codegenOperation;
    }

    @Override
    public void preprocessOpenAPI(OpenAPI openAPI) {
        super.preprocessOpenAPI(openAPI);

        if (SPRING_BOOT.equals(library) && ModelUtils.containsEnums(this.openAPI)) {
            supportingFiles.add(new SupportingFile("converter.mustache",
                (sourceFolder + File.separator + configPackage).replace(".", java.io.File.separator), "EnumConverterConfiguration.kt"));
        }

        if (isPageableSupported()) {
            pageableUtils.scanAll(openAPI, autoXSpringPaginatedMode);

            if (generateSortValidation && useBeanValidation && !pageableUtils.sortValidationEnums.isEmpty()) {
                importMapping.putIfAbsent("ValidSort", configPackage + ".ValidSort");
                supportingFiles.add(new SupportingFile("validSort.mustache",
                        (sourceFolder + File.separator + configPackage).replace(".", File.separator), "ValidSort.kt"));
            }

            if (!pageableUtils.pageableDefaultsRegistry.isEmpty()) {
                importMapping.putIfAbsent("PageableDefault", "org.springframework.data.web.PageableDefault");
                importMapping.putIfAbsent("SortDefault", "org.springframework.data.web.SortDefault");
                importMapping.putIfAbsent("Sort", "org.springframework.data.domain.Sort");
            }

            if (generatePageableConstraintValidation && useBeanValidation && !pageableUtils.pageableConstraintsRegistry.isEmpty()) {
                importMapping.putIfAbsent("ValidPageable", configPackage + ".ValidPageable");
                supportingFiles.add(new SupportingFile("validPageable.mustache",
                        (sourceFolder + File.separator + configPackage).replace(".", File.separator), "ValidPageable.kt"));
            }
        }

        if (substituteGenericPagedModel) {
            pagedModelRegistry = PagedModelScanUtils.scanPagedModels(openAPI, this::toModelName);
            if (!pagedModelRegistry.isEmpty()) {
                boolean customMapping = importMapping.containsKey("PagedModel");
                importMapping.putIfAbsent("PagedModel", configPackage + ".PagedModel");
                if (!customMapping) {
                    // No custom class provided — generate the simple PagedModel into the config package.
                    supportingFiles.add(new SupportingFile("pagedModel.mustache",
                            (sourceFolder + File.separator + configPackage).replace(".", File.separator), "PagedModel.kt"));
                }
                // Derive the actual simple class name from the FQN in importMapping so that a
                // custom mapping (e.g. "PagedModel" → "com.example.MyPagedModel") is respected.
                // The simple name of the FQN becomes the token used in generated code, and is
                // registered in importMapping so that template import resolution works.
                String fqn = importMapping.get("PagedModel");
                pagedModelClassName = fqn.substring(fqn.lastIndexOf('.') + 1);
                if (!pagedModelClassName.equals("PagedModel")) {
                    importMapping.putIfAbsent(pagedModelClassName, fqn);
                }
                LOGGER.info("substituteGenericPagedModel: detected {} paged-model schema(s): {}",
                        pagedModelRegistry.size(), pagedModelRegistry.keySet());
            }
        }

        if (useEnumValueInterface) {
            valuedEnumClassName = EnumValueInterfaceUtils.setupInPreprocessOpenAPI(
                    importMapping, additionalProperties, supportingFiles,
                    sourceFolder, configPackage,
                    "enumValueInterface.mustache", "ValuedEnum.kt");
        }

        if (!additionalProperties.containsKey(TITLE)) {
            // The purpose of the title is for:
            // - README documentation
            // - The spring.application.name
            // - And linking the @RequestMapping
            // This is an additional step we add when pre-processing the API spec, if
            // there is no user configuration set for the `title` of the project,
            // we try build and normalise a title from the API spec itself.
            String title = openAPI.getInfo().getTitle();

            // Drop any API suffix
            if (title != null) {
                title = title.trim().replace(" ", "-");
                if (title.toUpperCase(Locale.ROOT).endsWith("API"))
                    title = title.substring(0, title.length() - 3);

                this.title = camelize(sanitizeName(title), LOWERCASE_FIRST_LETTER);
            }
            additionalProperties.put(TITLE, this.title);
        }

        if (!additionalProperties.containsKey(SERVER_PORT)) {
            URL url = URLPathUtils.getServerURL(openAPI, serverVariableOverrides());
            this.additionalProperties.put(SERVER_PORT, URLPathUtils.getPort(url, 8080));
        }

        // Build modelToSealedInterfaces map early, before models are processed
        // Note: We check additionalProperties here because processOpts() hasn't been called yet
        boolean shouldUseSealedInterfaces = additionalProperties.containsKey(USE_SEALED_RESPONSE_INTERFACES)
            && Boolean.parseBoolean(additionalProperties.get(USE_SEALED_RESPONSE_INTERFACES).toString());
        if (shouldUseSealedInterfaces && openAPI.getPaths() != null) {
            openAPI.getPaths().forEach((pathName, pathItem) -> {
                pathItem.readOperations().forEach(operation -> {
                    if (operation.getOperationId() != null && operation.getResponses() != null) {
                        String sealedInterfaceName = camelize(operation.getOperationId()) + "Response";

                        operation.getResponses().forEach((statusCode, response) -> {
                            if (response.getContent() != null) {
                                response.getContent().forEach((mediaType, content) -> {
                                    if (content.getSchema() != null && content.getSchema().get$ref() != null) {
                                        String ref = content.getSchema().get$ref();
                                        String modelName = ModelUtils.getSimpleRef(ref);
                                        List<String> interfaces = modelToSealedInterfaces.computeIfAbsent(modelName, k -> new ArrayList<>());
                                        // Only add if not already present to avoid duplicates
                                        if (!interfaces.contains(sealedInterfaceName)) {
                                            interfaces.add(sealedInterfaceName);
                                        }
                                    }
                                });
                            }
                        });

                        // Only register sealed interface if at least one model implements it
                        // This prevents generating empty sealed interfaces for operations with no response content
                        if (modelToSealedInterfaces.values().stream().anyMatch(list -> list.contains(sealedInterfaceName))) {
                            sealedInterfaceToOperationId.put(sealedInterfaceName, operation.getOperationId());
                        }
                    }
                });
            });
        }

        // TODO: Handle tags
    }

    /**
     * Element annotations are left out of response types. Return values are wrapped (ResponseEntity, Mono,
     * Flow), and once the annotations are in the bytecode Hibernate Validator rejects such signatures
     * with HV000197 because it has no value extractor for those wrappers.
     */
    private boolean renderingResponseType = false;

    @Override
    protected void handleMethodResponse(Operation operation, Map<String, Schema> schemas, CodegenOperation op,
                                        ApiResponse methodResponse, Map<String, String> schemaMappings) {
        boolean previous = renderingResponseType;
        renderingResponseType = true;
        try {
            super.handleMethodResponse(operation, schemas, op, methodResponse, schemaMappings);
        } finally {
            renderingResponseType = previous;
        }
    }

    @Override
    public CodegenResponse fromResponse(String responseCode, ApiResponse response) {
        boolean previous = renderingResponseType;
        renderingResponseType = true;
        try {
            return super.fromResponse(responseCode, response);
        } finally {
            renderingResponseType = previous;
        }
    }

    /**
     * Extra annotations for the element type of a list/set: {@code additionalItemsAnnotations} followed by
     * {@code x-field-extra-annotation} declared on the items schema (string or list). Applied regardless of
     * {@code useBeanValidation}, as in the Java generators.
     */
    @Override
    protected String getExtraListAnnotation(Schema<?> items) {
        if (renderingResponseType) {
            return "";
        }
        List<String> customAnnotations = getObjectAsStringList(
                VendorExtension.X_FIELD_EXTRA_ANNOTATION.getValue(items.getExtensions()));
        if (additionalItemsAnnotations.isEmpty() && customAnnotations.isEmpty()) {
            return "";
        }
        Set<String> annotations = new LinkedHashSet<>(additionalItemsAnnotations);
        annotations.addAll(customAnnotations);
        return String.join(" ", annotations);
    }

    @Override
    protected void updateParameterForString(CodegenParameter codegenParameter, Schema parameterSchema) {
        super.updateParameterForString(codegenParameter, parameterSchema);
        if (ModelUtils.isURISchema(parameterSchema)) {
            codegenParameter.isUri = true;
        }
    }

    /**
     * Bean validation for the element type of a list/set, following the rules of
     * {@code AbstractJavaCodegen#getBeanValidation} and rendered in the format of {@code beanValidationCore.mustache}.
     */
    @Override
    protected String getItemsBeanValidation(Schema<?> items) {
        if (!useBeanValidation || items == null || renderingResponseType) {
            return "";
        }
        if (ModelUtils.isTypeObjectSchema(items)) {
            // free-form or inline object: nothing to cascade into
            return "";
        }

        String itemsRef = items.get$ref();
        if (itemsRef == null && items.getAllOf() != null && items.getAllOf().size() == 1) {
            // $ref with siblings is wrapped by the normalizer into allOf: [$ref]
            itemsRef = items.getAllOf().get(0).get$ref();
        }
        if (itemsRef != null) {
            Map<String, Schema> schemas = openAPI != null && openAPI.getComponents() != null
                    ? openAPI.getComponents().getSchemas() : null;
            String ref = ModelUtils.getSimpleRef(itemsRef);
            if (ref != null) {
                Schema<?> schema = schemas == null ? null : schemas.get(ref);
                boolean composedModel = ModelUtils.isComposedSchema(schema) && !ModelUtils.isOneOfOfConsts(schema);
                if (schema == null || ModelUtils.isObjectSchema(schema) || composedModel) {
                    return "@Valid";
                }
                items = schema;
            }
        }

        if (ModelUtils.isEnumSchema(items)) {
            return "";
        }
        if (ModelUtils.isStringSchema(items)) {
            return getItemsStringBeanValidation(items);
        }
        if (ModelUtils.isNumberSchema(items)) {
            return getItemsDecimalBeanValidation(items);
        }
        if (ModelUtils.isLongSchema(items)) {
            return getItemsIntegerBeanValidation(items, "L");
        }
        if (ModelUtils.isIntegerSchema(items)) {
            return getItemsIntegerBeanValidation(items, "");
        }
        return "";
    }

    private String getItemsStringBeanValidation(Schema<?> items) {
        if (ModelUtils.shouldIgnoreBeanValidation(items)
                || ModelUtils.isDateSchema(items)
                || ModelUtils.isDateTimeSchema(items)
                || isJavaUuid(getTypeDeclaration(items))) {
            return "";
        }
        List<String> annotations = new ArrayList<>();
        if (ModelUtils.isEmailSchema(items)) {
            annotations.add("@Email");
        }
        if (StringUtils.isNotEmpty(items.getPattern())) {
            annotations.add("@Pattern(regexp=" + SourceStringEscaper.kotlinStringLiteral(items.getPattern())
                    + validationMessage(items, "x-pattern-message") + ")");
        }
        if (ModelUtils.isDecimalSchema(items)) {
            annotations.add(getItemsDecimalBeanValidation(items));
        } else if (items.getMinLength() != null && items.getMaxLength() != null) {
            annotations.add("@Size(min=" + items.getMinLength() + ",max=" + items.getMaxLength()
                    + validationMessage(items, "x-size-message") + ")");
        } else if (items.getMinLength() != null) {
            annotations.add("@Size(min=" + items.getMinLength() + validationMessage(items, "x-size-message") + ")");
        } else if (items.getMaxLength() != null) {
            annotations.add("@Size(max=" + items.getMaxLength() + validationMessage(items, "x-size-message") + ")");
        }
        return joinAnnotations(annotations.toArray(new String[0]));
    }

    private String getItemsIntegerBeanValidation(Schema<?> items, String suffix) {
        List<String> annotations = new ArrayList<>();
        if (items.getMinimum() != null) {
            annotations.add("@Min(value=" + items.getMinimum() + suffix + validationMessage(items, "x-minimum-message") + ")");
        }
        if (items.getMaximum() != null) {
            annotations.add("@Max(value=" + items.getMaximum() + suffix + validationMessage(items, "x-maximum-message") + ")");
        }
        return String.join(" ", annotations);
    }

    private String getItemsDecimalBeanValidation(Schema<?> items) {
        List<String> annotations = new ArrayList<>();
        if (items.getMinimum() != null) {
            annotations.add("@DecimalMin(value=\"" + items.getMinimum() + "\""
                    + (Boolean.TRUE.equals(items.getExclusiveMinimum()) ? ", inclusive=false" : "")
                    + validationMessage(items, "x-minimum-message") + ")");
        }
        if (items.getMaximum() != null) {
            annotations.add("@DecimalMax(value=\"" + items.getMaximum() + "\""
                    + (Boolean.TRUE.equals(items.getExclusiveMaximum()) ? ", inclusive=false" : "")
                    + validationMessage(items, "x-maximum-message") + ")");
        }
        return String.join(" ", annotations);
    }

    private static String validationMessage(Schema<?> items, String extension) {
        Object message = items.getExtensions() == null ? null : items.getExtensions().get(extension);
        return message == null ? "" : ", message=" + SourceStringEscaper.kotlinStringLiteral(String.valueOf(message));
    }

    @Override
    public CodegenProperty fromProperty(String name, Schema p, boolean required, boolean schemaIsFromAdditionalProperties) {
        CodegenProperty property = super.fromProperty(name, p, required, schemaIsFromAdditionalProperties);
        if (property == null) {
            return null;
        }
        markJavaUuid(property.dataType, property.vendorExtensions);
        // Model templates render arrays of inline enums as `{{baseType}}<{{classname}}.{{nameInPascalCase}}>`
        // instead of `{{dataType}}`, so expose the element annotations separately for that branch.
        if (property.isArray && property.isEnum && p != null) {
            Schema<?> schema = ModelUtils.getReferencedSchema(openAPI, p);
            Schema<?> items = ModelUtils.getSchemaItems(schema);
            if (items != null) {
                String annotations = joinAnnotations(getExtraListAnnotation(items), getItemsBeanValidation(items));
                if (!annotations.isEmpty()) {
                    property.vendorExtensions.put(X_KOTLIN_ITEMS_ANNOTATIONS, annotations);
                }
            }
        }
        return property;
    }

    private void markJavaUuid(String dataType, Map<String, Object> vendorExtensions) {
        // A UUID schema mapped to kotlin.String still supports string validation.
        if (isJavaUuid(dataType)) {
            vendorExtensions.put("x-is-java-uuid", true);
        }
    }

    private boolean isJavaUuid(String dataType) {
        return UUID.class.getName().equals(importMapping.getOrDefault(dataType, dataType));
    }

    @Override
    public void postProcessModelProperty(CodegenModel model, CodegenProperty property) {
        super.postProcessModelProperty(model, property);

        if ("null".equals(property.example)) {
            property.example = null;
        }

        // Emit @JsonSetter(nulls = ...) for optional, non-nullable properties (and honor a per-property
        // x-jackson-json-setter-nulls override) when enabled; see JsonAnnotationPolicyUtils#resolveJsonSetterNulls
        // for the full precedence/SKIP/FAIL rules. kotlin-spring's default path supports both SKIP and FAIL
        // (failModeSupported=true), unlike spring.
        JsonAnnotationPolicyUtils.resolveJsonSetterNulls(model, property, generateJsonSetterNullsAnnotations,
                optionalNonNullPropertyJsonSetterNulls, openApiNullable, true);

        // Scenario 4: optional + nullable with openApiNullable → use JsonNullable<T> = JsonNullable.undefined()
        // so callers can distinguish between a missing key and an explicitly provided null.
        if (openApiNullable && !property.required && property.isNullable) {
            property.vendorExtensions.put(X_IS_JACKSON_OPTIONAL_NULLABLE, true);
            model.imports.add("JsonNullable");
        }

        resolveJsonIncludePolicy(model, property);

        //Add imports for Jackson
        if (!model.isEnum) {
            model.imports.add("JsonProperty");
            if (model.hasEnums) {
                model.imports.add("JsonValue");
                model.imports.add("JsonCreator");
            }
        } else {
            //Needed imports for Jackson's JsonCreator
            if (additionalProperties.containsKey("jackson")) {
                model.imports.add("JsonCreator");
            }
        }

        if (model.discriminator != null && additionalProperties.containsKey("jackson")) {
            model.imports.addAll(Arrays.asList("JsonSubTypes", "JsonTypeInfo", "JsonIgnoreProperties"));
        }
    }

    /**
     * Resolve the {@code @JsonInclude} policy into the single universal
     * {@code x-jackson-json-include-policy} vendor extension the template emits. See
     * {@link JsonAnnotationPolicyUtils#resolveJsonIncludePolicy} for the full precedence rules; here, required
     * properties (nullable or not) always resolve to {@code ALWAYS} since Kotlin's non-nullable types can
     * never hold null.
     */
    private void resolveJsonIncludePolicy(CodegenModel model, CodegenProperty property) {
        JsonAnnotationPolicyUtils.resolveJsonIncludePolicy(model, property, generateJsonIncludeAnnotations,
                optionalNonNullPropertyJsonInclude, JsonIncludePolicy.ALWAYS, JsonIncludePolicy.ALWAYS);
    }

    @Override
    public void addImportsToOneOfInterface(List<Map<String, String>> imports) {
        if (additionalProperties.containsKey("jackson")) {
            for (String i : Arrays.asList("JsonSubTypes", "JsonTypeInfo", "JsonIgnoreProperties")) {
                Map<String, String> oneImport = new HashMap<>();
                oneImport.put("import", importMapping.get(i));
                if (!imports.contains(oneImport)) {
                    imports.add(oneImport);
                }
            }
        }
    }

    /**
     * Reads the {@code x-extra-imports} vendor extension from the given vendor-extension map and
     * appends its values to {@code target}. The extension accepts either a single string or a list
     * of strings; parsing is delegated to {@link #getObjectAsStringList(Object)} for consistency with
     * how the sibling {@code x-*-extra-annotation} extensions are handled. Values are preserved
     * verbatim (Kotlin alias imports are supported); no validation, trimming, or conflict detection is
     * performed. Exact-duplicate handling is left to the caller's collection (typically a
     * {@link LinkedHashSet} to keep insertion order while removing duplicates).
     *
     * @param vendorExtensions vendor extensions of a model, property, operation, or parameter (may be {@code null})
     * @param target           collection to which extracted import directives are added
     */
    private void collectExtraImports(Map<String, Object> vendorExtensions, Collection<String> target) {
        if (vendorExtensions == null) {
            return;
        }
        target.addAll(getObjectAsStringList(vendorExtensions.get(VendorExtension.X_EXTRA_IMPORTS.getName())));
    }

    /**
     * Appends the given import directives to an {@code imports}-style list (a list of maps each
     * holding a single {@code "import"} entry, as rendered by the {@code {{#imports}}} template
     * blocks), skipping directives whose exact text already appears in the list.
     *
     * @param imports      existing import list to extend (must be mutable)
     * @param extraImports import directives to add, in insertion order
     */
    private void appendExtraImports(List<Map<String, String>> imports, Collection<String> extraImports) {
        Set<String> existing = imports.stream()
                .map(m -> m.get("import"))
                .filter(Objects::nonNull)
                .collect(Collectors.toCollection(HashSet::new));
        for (String imp : extraImports) {
            if (existing.add(imp)) {
                Map<String, String> item = new HashMap<>();
                item.put("import", imp);
                imports.add(item);
            }
        }
    }

    @Override
    public ModelsMap postProcessModels(ModelsMap objs) {
        objs = super.postProcessModels(objs);

        // AbstractKotlinCodegen.toDefaultValue does not emit date/date-time defaults; say so once per
        // property declared on the model (inherited properties are reported on their own model).
        for (ModelMap mo : objs.getModels()) {
            CodegenModel cm = mo.getModel();
            if (cm == null || cm.vars == null) {
                continue;
            }
            for (CodegenProperty property : cm.vars) {
                if ((property.isDate || property.isDateTime) && property.hasDefaultValue
                        && temporalDefaultWarnings.add("property:" + cm.name + "." + property.baseName)) {
                    LOGGER.warn("OpenAPI default for date/date-time property '{}.{}' is not generated "
                            + "(date/date-time defaults are not supported).", cm.name, property.baseName);
                }
            }
        }

        // Collect x-extra-imports declared on each model and its properties, and add them to the
        // model file's import list so custom class/field annotations can be referenced by short name.
        // Each ModelsMap corresponds to a single generated model file, so this stays file-scoped.
        Set<String> extraImports = new LinkedHashSet<>();
        for (ModelMap mo : objs.getModels()) {
            CodegenModel cm = mo.getModel();
            if (cm == null) {
                continue;
            }
            collectExtraImports(cm.vendorExtensions, extraImports);
            // allVars is the complete property set (own + inherited); vars is included for safety.
            // The LinkedHashSet collapses any overlap between the two lists.
            Stream.of(cm.vars, cm.allVars)
                    .filter(Objects::nonNull)
                    .flatMap(List::stream)
                    .forEach(p -> collectExtraImports(p.vendorExtensions, extraImports));
        }
        if (!extraImports.isEmpty()) {
            List<Map<String, String>> imports = objs.getImports();
            if (imports == null) {
                imports = new ArrayList<>();
                objs.setImports(imports);
            }
            appendExtraImports(imports, extraImports);
        }
        return objs;
    }

    @Override
    public Map<String, ModelsMap> postProcessAllModels(Map<String, ModelsMap> objs) {
        objs = super.postProcessAllModels(objs);

        Map<String, CodegenModel> allModelsMap = getAllModels(objs);

        // Resolve x-jackson-default-impl and typeInfoDefaultImpls into x-jackson-resolved-default-impl
        // on each model. This drives defaultImpl = ... in @JsonTypeInfo for both deduction-based
        // and discriminator-based oneOf interfaces.
        for (CodegenModel cm : allModelsMap.values()) {
            String resolved = JacksonDefaultImplResolver.resolve(
                    typeInfoDefaultImpls, cm, this::toModelName, allModelsMap.keySet(), LOGGER::warn);
            if (resolved != null && !resolved.isBlank()) {
                cm.vendorExtensions.put(JacksonDefaultImplResolver.RESOLVED_DEFAULT_IMPL, resolved);
                // When a discriminator is present, the typeInfoAnnotation partial is rendered
                // inside {{#discriminator}}, so JMustache resolves 'vendorExtensions' against
                // CodegenDiscriminator (not CodegenModel). Store there too.
                if (cm.discriminator != null) {
                    cm.discriminator.getVendorExtensions().put(JacksonDefaultImplResolver.RESOLVED_DEFAULT_IMPL, resolved);
                }
            }
        }

        // For each oneOf interface with a discriminator, mark the discriminator property
        // as inherited in each subtype and set its default value from the discriminator mapping
        for (CodegenModel cm : allModelsMap.values()) {
            if (Boolean.TRUE.equals(cm.vendorExtensions.get(CodegenConstants.X_IS_ONE_OF_INTERFACE))
                    && cm.discriminator != null) {
                String discrimBaseName = cm.discriminator.getPropertyBaseName();
                String discrimType = cm.discriminator.getPropertyType();
                boolean isEnumDiscriminator = cm.discriminator.getIsEnum();

                // Build child name -> mapping name lookup from discriminator mappings
                Map<String, String> childToMappingName = new HashMap<>();
                for (CodegenDiscriminator.MappedModel mm : cm.discriminator.getMappedModels()) {
                    childToMappingName.put(mm.getModelName(), mm.getMappingName());
                }

                for (String childName : cm.oneOf) {
                    CodegenModel child = allModelsMap.get(childName);
                    if (child != null) {
                        String mappingName = childToMappingName.get(childName);
                        markPropertyAsInherited(child, discrimBaseName, discrimType, mappingName, isEnumDiscriminator);
                    }
                }
            }
        }

        // Multi-level allOf inheritance: detect "mid-level" models — models that (a) have at least
        // one child via allOf and (b) are themselves a child (have a parent) but are NOT a
        // discriminator root. A data class cannot be subclassed, so these must become `open class`
        // for their own subclasses to compile.
        // Example: Animal (interface) <- Dog (open class, has child BigDog) <- BigDog (data class)
        for (CodegenModel cm : allModelsMap.values()) {
            boolean isMidLevel = cm.hasChildren
                    && cm.discriminator == null
                    && cm.parent != null
                    && !Boolean.TRUE.equals(cm.vendorExtensions.get(CodegenConstants.X_IS_ONE_OF_INTERFACE));
            if (isMidLevel) {
                // Mark for `open class` rendering in the template
                cm.vendorExtensions.put("x-is-open-class", true);
                // Mark every *own* (non-inherited) property as `open` so subclasses can override it.
                // Inherited properties (override) are implicitly open in an open class.
                Stream.of(cm.vars, cm.requiredVars, cm.optionalVars, cm.allVars)
                        .flatMap(List::stream)
                        .filter(p -> !p.isInherited)
                        .forEach(p -> p.vendorExtensions.put("x-is-open-property", true));
                // An open class gets none of the compiler-generated data class members, so the
                // template writes equals/hashCode/toString/copy itself. They must list properties
                // in the same order the constructor declares them (required before optional), so
                // that positional arguments to copy() bind to the properties the caller expects.
                List<CodegenProperty> constructorOrder = new ArrayList<>(cm.getRequiredVars());
                constructorOrder.addAll(cm.getOptionalVars());
                // toString() prints the property name as a label. Kotlin back-ticks names that are
                // not valid identifiers (`2ndField`), but the back-ticks are only source syntax and
                // a data class does not print them, so strip them for the label.
                constructorOrder.forEach(p -> p.vendorExtensions.put(
                        "x-open-class-label", p.getName().replace("`", "")));
                cm.vendorExtensions.put("x-open-class-vars", constructorOrder);
            }
        }

        // For children of open (non-interface) parent classes, build a parent constructor call
        // so the template can emit `: Dog(className = className, ...)`. This is a second pass
        // because it reads x-is-open-class on the *parent*, which the loop above must have
        // finished setting for every model first.
        // x-parent-is-class tells the template the parent requires `()` (even when arg list is empty);
        // x-parent-ctor-args holds the argument string. Kept separate so a parent with no properties
        // still generates `: ParentClass()` rather than the compile-error `: ParentClass` (no parens).
        for (CodegenModel cm : allModelsMap.values()) {
            if (cm.parent != null) {
                CodegenModel parentModel = allModelsMap.get(cm.parent);
                if (parentModel != null
                        && Boolean.TRUE.equals(parentModel.vendorExtensions.get("x-is-open-class"))) {
                    cm.vendorExtensions.put("x-parent-is-class", true);
                    List<String> ctorArgs = new ArrayList<>();
                    for (CodegenProperty prop : parentModel.getRequiredVars()) {
                        ctorArgs.add(prop.getName() + " = " + prop.getName());
                    }
                    for (CodegenProperty prop : parentModel.getOptionalVars()) {
                        ctorArgs.add(prop.getName() + " = " + prop.getName());
                    }
                    if (!ctorArgs.isEmpty()) {
                        cm.vendorExtensions.put("x-parent-ctor-args", String.join(", ", ctorArgs));
                    }
                }
            }
        }

        if (substituteGenericPagedModel && !pagedModelRegistry.isEmpty()) {
            if (getAnnotationLibrary() == AnnotationLibrary.NONE) {
                // No @ApiResponse annotations are generated when annotationLibrary=none,
                // so paged schemas are not referenced anywhere → safe to suppress.
                // metaSchemasToCheck maps transformed name (for imports check) → raw name (for objs.remove)
                Map<String, String> metaSchemasToCheck = new LinkedHashMap<>();
                for (PagedModelScanUtils.DetectedPagedModel detected : pagedModelRegistry.values()) {
                    if (detected.metaSchemaName != null) {
                        metaSchemasToCheck.put(detected.metaSchemaName, detected.rawMetaSchemaName);
                    }
                }
                // Remove paged schemas first so reference checks below reflect the post-suppression state.
                for (Map.Entry<String, PagedModelScanUtils.DetectedPagedModel> entry : pagedModelRegistry.entrySet()) {
                    PagedModelScanUtils.DetectedPagedModel detected = entry.getValue();
                    // objs is keyed by raw schema name (DefaultGenerator uses the raw OpenAPI name as key)
                    if (objs.remove(detected.rawSchemaName) != null) {
                        LOGGER.info("substituteGenericPagedModel: suppressing model '{}' — replaced by PagedModel<{}>",
                                detected.rawSchemaName, detected.itemSchemaName);
                    }
                }
                // Suppress meta schemas only when no remaining (non-suppressed) schema references them.
                // Example: if SearchResult has a 'page: PageMeta' property, PageMeta must be kept.
                for (Map.Entry<String, String> metaEntry : metaSchemasToCheck.entrySet()) {
                    String metaName = metaEntry.getKey();       // transformed — matches cm.imports values
                    String rawMetaName = metaEntry.getValue();  // raw — matches objs key
                    boolean referencedElsewhere = objs.values().stream()
                            .flatMap(mm -> mm.getModels().stream())
                            .map(ModelMap::getModel)
                            .anyMatch(cm -> cm.imports.contains(metaName));
                    if (referencedElsewhere) {
                        LOGGER.info("substituteGenericPagedModel: keeping pagination metadata model '{}'"
                                + " — referenced by a non-paged schema", metaName);
                    } else if (objs.remove(rawMetaName) != null) {
                        LOGGER.info("substituteGenericPagedModel: suppressing pagination metadata model '{}'"
                                + " — replaced by PagedModel.PageMetadata", metaName);
                    }
                }
            } else {
                LOGGER.info("substituteGenericPagedModel: keeping paged-model schemas (annotationLibrary={}) — @ApiResponse annotations reference them",
                        getAnnotationLibrary().toCliOptValue());
            }
        }

        return objs;
    }

    /**
     * Marks the discriminator property as inherited on a subtype and sets its default value
     * from the discriminator mapping, so the constructor has the correct default.
     */
    private void markPropertyAsInherited(CodegenModel model, String baseName, String dataType,
                                         String discriminatorValue, boolean isEnumDiscriminator) {
        Stream.of(model.vars, model.requiredVars, model.optionalVars, model.allVars)
                .flatMap(List::stream)
                .filter(p -> baseName.equals(p.baseName))
                .forEach(p -> {
                    p.isInherited = true;
                    // Discriminator properties must match the parent interface type (non-null, required)
                    if (dataType != null) {
                        p.dataType = dataType;
                        p.datatypeWithEnum = dataType;
                        p.isNullable = false;
                        p.required = true;
                    }
                    if (discriminatorValue != null) {
                        if (isEnumDiscriminator) {
                            p.defaultValue = dataType + "." + toEnumVarName(discriminatorValue, dataType);
                        } else {
                            p.defaultValue = SourceStringEscaper.kotlinStringLiteral(discriminatorValue);
                        }
                    }
                });
        // Move discriminator property from optionalVars to requiredVars if needed.
        // Safe to modify optionalVars here — the stream above has fully completed.
        if (dataType != null) {
            model.optionalVars.stream()
                    .filter(p -> baseName.equals(p.baseName))
                    .findFirst()
                    .ifPresent(p -> {
                        model.optionalVars.remove(p);
                        model.requiredVars.add(p);
                    });
            model.hasRequired = !model.requiredVars.isEmpty();
            model.hasOptional = !model.optionalVars.isEmpty();
        }
    }

    @Override
    public ModelsMap postProcessModelsEnum(ModelsMap objs) {
        objs = super.postProcessModelsEnum(objs);

        //Add imports for Jackson
        List<Map<String, String>> imports = objs.getImports();

        // Set 4-state nullable/required vendor extensions on optionalVars instances.
        // optionalVars are cloned independently from vars by removeAllDuplicatedProperty(),
        // so they require a separate pass here — postProcessModelProperty only covers vars.
        for (ModelMap mo : objs.getModels()) {
            CodegenModel cm = mo.getModel();
            for (CodegenProperty var : cm.optionalVars) {
                // Scenario 3: optional + non-nullable → emit @JsonSetter when generateJsonSetterNullsAnnotations is enabled,
                // honoring any per-property x-jackson-json-setter-nulls override and the optionalNonNullPropertyJsonSetterNulls option.
                JsonAnnotationPolicyUtils.resolveJsonSetterNulls(cm, var, generateJsonSetterNullsAnnotations,
                        optionalNonNullPropertyJsonSetterNulls, openApiNullable, true);
                // Scenario 4: optional + nullable with openApiNullable → use JsonNullable<T>
                if (openApiNullable && !var.required && var.isNullable) {
                    var.vendorExtensions.put(X_IS_JACKSON_OPTIONAL_NULLABLE, true);
                }
                resolveJsonIncludePolicy(cm, var);
            }
            for (CodegenProperty var : cm.requiredVars) {
                // Honor a per-property x-jackson-json-setter-nulls override even on required properties
                // (the automatic path emits nothing for required vars).
                JsonAnnotationPolicyUtils.resolveJsonSetterNulls(cm, var, generateJsonSetterNullsAnnotations,
                        optionalNonNullPropertyJsonSetterNulls, openApiNullable, true);
                resolveJsonIncludePolicy(cm, var);
            }
        }

        objs.getModels().stream()
                .map(ModelMap::getModel)
                .filter(cm -> cm.isEnum && cm.allowableValues != null)
                .forEach(cm -> {
                    cm.imports.add(importMapping.get("JsonValue"));
                    cm.imports.add(importMapping.get("JsonCreator"));
                    cm.imports.add(importMapping.get("JsonProperty"));
                    Map<String, String> itemJsonValue = new HashMap<>();
                    itemJsonValue.put("import", importMapping.get("JsonValue"));
                    imports.add(itemJsonValue);
                    Map<String, String> itemJsonCreator = new HashMap<>();
                    itemJsonCreator.put("import", importMapping.get("JsonCreator"));
                    imports.add(itemJsonCreator);
                    Map<String, String> itemJsonProperty = new HashMap<>();
                    itemJsonProperty.put("import", importMapping.get("JsonProperty"));
                    imports.add(itemJsonProperty);
                });

        // Add sealed interface implementations to models if enabled
        // Note: We check additionalProperties here because processOpts() may not have been called yet
        boolean shouldUseSealedInterfaces = additionalProperties.containsKey(USE_SEALED_RESPONSE_INTERFACES)
            && Boolean.parseBoolean(additionalProperties.get(USE_SEALED_RESPONSE_INTERFACES).toString());
        if (shouldUseSealedInterfaces) {
            objs.getModels().stream()
                    .map(ModelMap::getModel)
                    .forEach(cm -> {
                        String modelName = cm.classname;
                        if (modelToSealedInterfaces.containsKey(modelName)) {
                            List<String> sealedInterfaces = modelToSealedInterfaces.get(modelName);
                            cm.vendorExtensions.put("x-implements-sealed-interfaces", sealedInterfaces);
                            // Templates render all supertypes from x-kotlin-implements, so the sealed interfaces are
                            // appended there as well. x-implements-sealed-interfaces is kept for custom templates.
                            List<String> kotlinImplements = new ArrayList<>(
                                    (List<String>) cm.vendorExtensions.getOrDefault(VendorExtension.X_KOTLIN_IMPLEMENTS.getName(), List.of()));
                            sealedInterfaces.stream()
                                    .filter(sealedInterface -> !kotlinImplements.contains(sealedInterface))
                                    .forEach(kotlinImplements::add);
                            cm.vendorExtensions.put(VendorExtension.X_KOTLIN_IMPLEMENTS.getName(), kotlinImplements);

                            // Add imports for each sealed interface
                            for (String sealedInterface : sealedInterfaces) {
                                String importStatement = modelPackage + "." + sealedInterface;
                                cm.imports.add(sealedInterface);
                                Map<String, String> item = new HashMap<>();
                                item.put("import", importStatement);
                                imports.add(item);
                            }
                        }
                    });

            // Write sealed interfaces file once
            if (!sealedInterfacesFileWritten && !sealedInterfaceToOperationId.isEmpty()) {
                List<Map<String, String>> sealedInterfacesList = new ArrayList<>();
                sealedInterfaceToOperationId.forEach((sealedInterfaceName, operationId) -> {
                    Map<String, String> sealedInterface = new HashMap<>();
                    sealedInterface.put("name", sealedInterfaceName);
                    sealedInterface.put("operationId", operationId);
                    sealedInterfacesList.add(sealedInterface);
                });

                Map<String, Object> sealedInterfacesData = new HashMap<>();
                sealedInterfacesData.put("package", modelPackage);
                sealedInterfacesData.put("sealedInterfaces", sealedInterfacesList);

                additionalProperties.put("sealedInterfacesData", sealedInterfacesData);
                supportingFiles.add(new SupportingFile("sealedResponseInterfaces.mustache",
                        (sourceFolder + File.separator + modelPackage).replace(".", File.separator),
                        "SealedResponseInterfaces.kt"));

                sealedInterfacesFileWritten = true;
            }
        }

        if (useEnumValueInterface) {
            EnumValueInterfaceUtils.injectInPostProcessModelsEnum(
                    objs, valuedEnumClassName, importMapping.get("ValuedEnum"),
                    VendorExtension.X_KOTLIN_IMPLEMENTS.getName());
        }

        return objs;
    }

    @Override
    public OperationsMap postProcessOperationsWithModels(OperationsMap objs, List<ModelMap> allModels) {
        OperationMap operations = objs.getOperations();
        if (operations != null) {
            List<CodegenOperation> ops = operations.getOperation();
            ops.forEach(operation -> {
                List<CodegenResponse> responses = operation.responses;
                if (responses != null) {
                    responses.forEach(resp -> {

                        if ("0".equals(resp.code)) {
                            resp.code = "200";
                        }

                        // This is necessary in case 'modelMutable' is enabled,
                        // to prevent Spring Request handlers from being generated with
                        // the ApiResponse annotation configured with the Mutable container type.
                        // See https://github.com/OpenAPITools/openapi-generator/pull/11154#discussion_r793108068
                        resp.baseType = getNonMutableContainerTypeIfNeeded(resp.baseType);

                        doDataTypeAssignment(resp.dataType, new DataTypeAssigner() {
                            @Override
                            public void setIsVoid(Boolean isVoid) {
                                resp.isVoid = isVoid;
                            }

                            @Override
                            public void setReturnType(final String returnType) {
                                resp.dataType = returnType;
                            }

                            @Override
                            public void setReturnContainer(final String returnContainer) {
                                resp.containerType = returnContainer;
                            }
                        });
                    });
                }

                final List<CodegenParameter> allParams = operation.allParams;
                if (allParams != null) {
                    allParams.forEach(param ->
                            // This is necessary in case 'modelMutable' is enabled,
                            // to prevent Spring Request handlers from being generated with
                            // parameters using their Mutable container types.
                            // See https://github.com/OpenAPITools/openapi-generator/pull/11154#discussion_r793094727
                            param.dataType = getNonMutableContainerTypeIfNeeded(param.dataType));
                }

                doDataTypeAssignment(operation.returnType, new DataTypeAssigner() {
                    @Override
                    public void setIsVoid(Boolean isVoid) {
                        operation.isVoid = isVoid;
                    }

                    @Override
                    public void setReturnType(final String returnType) {
                        operation.returnType = returnType;
                    }

                    @Override
                    public void setReturnContainer(final String returnContainer) {
                        operation.returnContainer = returnContainer;
                    }
                });

                // Flow<String> is broken — StringDecoder intercepts String and returns the entire
                // JSON array as a single blob instead of using Jackson. Fix by switching
                // array-of-string operations to List<String> (with suspend).
                // See https://github.com/spring-projects/spring-framework/issues/22662
                // Note: check operation.returnType (set by doDataTypeAssignment) which holds the
                // unwrapped inner type, e.g. "kotlin.String" for List<kotlin.String> arrays.
                // The declarative-http-interface library forces useFlowForArrayReturnType=false,
                // so this condition only fires for the spring-boot coroutines path.
                if (reactive && useFlowForArrayReturnType
                        && operation.isArray && "kotlin.String".equals(operation.returnType)) {
                    operation.vendorExtensions.put("x-reactive-array-string-return", true);
                }

                // Generate sealed response interface metadata if enabled
                if (useSealedResponseInterfaces && responses != null && !responses.isEmpty()) {
                    // Generate sealed interface name from operation ID
                    String sealedInterfaceName = camelize(operation.operationId) + "Response";

                    // Only add vendor extension if the sealed interface was actually generated
                    // (i.e., the operation has at least one response with content)
                    if (sealedInterfaceToOperationId.containsKey(sealedInterfaceName)) {
                        operation.vendorExtensions.put("x-sealed-response-interface", sealedInterfaceName);

                        // Collect all unique response base types (models)
                        List<String> responseTypes = responses.stream()
                                .map(r -> r.baseType)
                                .filter(baseType -> baseType != null && !baseType.isEmpty())
                                .distinct()
                                .collect(Collectors.toList());

                        operation.vendorExtensions.put("x-sealed-response-types", responseTypes);

                        // Track which models should implement this sealed interface
                        for (String responseType : responseTypes) {
                            modelToSealedInterfaces.computeIfAbsent(responseType, k -> new ArrayList<>())
                                    .add(sealedInterfaceName);
                        }
                    }
                }
            });

            // Add imports for sealed interfaces if feature is enabled
            if (useSealedResponseInterfaces) {
                Set<String> sealedInterfacesToImport = new HashSet<>();
                ops.forEach(operation -> {
                    if (operation.vendorExtensions.containsKey("x-sealed-response-interface")) {
                        String sealedInterfaceName = (String) operation.vendorExtensions.get("x-sealed-response-interface");
                        operation.imports.add(sealedInterfaceName);
                        sealedInterfacesToImport.add(sealedInterfaceName);
                    }
                });

                // Add import statements to the operations imports map
                List<Map<String, String>> imports = objs.getImports();
                for (String sealedInterfaceName : sealedInterfacesToImport) {
                    String importStatement = modelPackage + "." + sealedInterfaceName;
                    Map<String, String> item = new HashMap<>();
                    item.put("import", importStatement);
                    imports.add(item);
                }
            }
        }

        handleImplicitHeaders(objs);

        // Collect x-extra-imports declared on operations and their parameters for this API group.
        // Grouping (by tag or by path segment, per useTags) is already reflected in this OperationsMap,
        // so the imports are scoped to exactly the API file(s) that render these operations. They are
        // exposed under a dedicated key (not the shared "imports" list) so that only templates which
        // render the related annotations (api.mustache / apiInterface.mustache) emit them, while
        // delegate, controller-wrapper, service and test templates do not (unless they render custom
        // element-type annotations, see elementTypeExtraImports).
        if (operations != null) {
            Set<String> elementAnnotations = operations.getOperation().stream()
                    .flatMap(operation -> elementAnnotationNames(operation).stream())
                    .collect(Collectors.toCollection(TreeSet::new));
            Set<String> operationExtraImports = new LinkedHashSet<>();
            for (CodegenOperation operation : operations.getOperation()) {
                collectExtraImports(operation.vendorExtensions, operationExtraImports);
                if (operation.allParams != null) {
                    operation.allParams.forEach(param -> collectExtraImports(param.vendorExtensions, operationExtraImports));
                }
                // Implicit header params are moved out of allParams by handleImplicitHeaders above,
                // so scan them separately to avoid dropping their declared imports.
                if (operation.implicitHeadersParams != null) {
                    operation.implicitHeadersParams.forEach(param -> collectExtraImports(param.vendorExtensions, operationExtraImports));
                }
            }
            // Drop any import already present in the shared imports list (e.g. produced from an
            // operation's types) so the file keeps the documented once-per-file deduplication.
            Set<String> existingImports = objs.getImports().stream()
                    .map(m -> m.get("import"))
                    .filter(Objects::nonNull)
                    .collect(Collectors.toCollection(HashSet::new));
            operationExtraImports.removeAll(existingImports);
            if (!operationExtraImports.isEmpty()) {
                List<Map<String, String>> extraImportList = new ArrayList<>();
                for (String imp : operationExtraImports) {
                    Map<String, String> item = new HashMap<>();
                    item.put("import", imp);
                    extraImportList.add(item);
                }
                objs.put("operationExtraImports", extraImportList);
                // Element-type annotations (List<@Foo T>) are also rendered in delegate, service and test
                // signatures; emit the extra imports there only when such a custom annotation is present.
                if (elementAnnotations.stream().anyMatch(name -> !BEAN_VALIDATION_ANNOTATIONS.contains(name))) {
                    objs.put("elementTypeExtraImports", true);
                }
            }
            // Delegate, service and test templates import only the validation annotations their element types use.
            List<Map<String, String>> elementValidationImports = elementAnnotations.stream()
                    .filter(BEAN_VALIDATION_ANNOTATIONS::contains)
                    .map(name -> additionalProperties.get(JAVAX_PACKAGE) + ".validation."
                            + ("Valid".equals(name) ? "" : "constraints.") + name)
                    .sorted()
                    .map(fullName -> Map.of("import", fullName))
                    .collect(Collectors.toList());
            if (!elementValidationImports.isEmpty()) {
                objs.put("elementTypeValidationImports", elementValidationImports);
            }
        }

        return objs;
    }

    private static final Set<String> BEAN_VALIDATION_ANNOTATIONS =
            Set.of("Valid", "Size", "Pattern", "Email", "Min", "Max", "DecimalMin", "DecimalMax", "NotNull");
    private static final java.util.regex.Pattern ELEMENT_ANNOTATION = java.util.regex.Pattern.compile("[<\\s]@([\\w.]+)");

    /** Names of the annotations rendered on collection element types in an operation's signature. */
    private static Set<String> elementAnnotationNames(CodegenOperation operation) {
        List<String> types = new ArrayList<>();
        types.add(operation.returnType == null ? null : " " + operation.returnType);
        Stream.of(operation.allParams, operation.implicitHeadersParams)
                .filter(Objects::nonNull)
                .flatMap(List::stream)
                .forEach(param -> types.add(param.dataType));
        Set<String> names = new TreeSet<>();
        types.stream().filter(Objects::nonNull).forEach(type -> {
            Matcher matcher = ELEMENT_ANNOTATION.matcher(type);
            while (matcher.find()) {
                names.add(matcher.group(1));
            }
        });
        return names;
    }

    @Override
    public Map<String, Object> postProcessSupportingFileData(Map<String, Object> objs) {
        generateYAMLSpecFile(objs);

        // Add sealed interfaces data if available
        if (additionalProperties.containsKey("sealedInterfacesData")) {
            objs.putAll((Map<String, Object>) additionalProperties.get("sealedInterfacesData"));
        }

        return objs;
    }


    private String getNonMutableContainerTypeIfNeeded(String type) {
        if (type != null && type.contains("kotlin.collections.Mutable")) {
            return type.replaceAll("kotlin\\.collections\\.Mutable", "kotlin.collections.");
        }
        return type;
    }

    private static String sanitizeDirectory(String in) {
        return in.replace(".", File.separator);
    }

    // TODO could probably be made more generic, and moved to the `mustache` package if required by other components.
    private static class EscapeLambda implements Mustache.Lambda {
        private final String from;
        private final String to;

        EscapeLambda(final String from, final String to) {
            this.from = from;
            this.to = Matcher.quoteReplacement(to);
        }

        @Override
        public void execute(Template.Fragment fragment, Writer writer) throws IOException {
            writer.write(fragment.execute().replaceAll(from, to));
        }
    }

    /**
     * Output the proper model name (capitalized).
     * In case the name belongs to the TypeSystem it won't be renamed.
     *
     * @param name the name of the model
     * @return capitalized model name
     */
    @Override
    public String toModelName(final String name) {
        // Allow for explicitly configured spring.*
        if (name.startsWith("org.springframework.")) {
            return name;
        }
        return super.toModelName(name);
    }

    /**
     * Check the type to see if it needs import the library/module/package
     *
     * @param type name of the type
     * @return true if the library/module/package of the corresponding type needs to be imported
     */
    @Override
    protected boolean needToImport(String type) {
        // provides extra protection against improperly trying to import language primitives and java types
        return !type.startsWith("org.springframework.") && super.needToImport(type);
    }

    @Override
    public List<VendorExtension> getSupportedVendorExtensions() {
        List<VendorExtension> extensions = super.getSupportedVendorExtensions();
        extensions.add(VendorExtension.X_ACCEPTS);
        extensions.add(VendorExtension.X_CLASS_EXTRA_ANNOTATION);
        extensions.add(VendorExtension.X_CONTENT_TYPE);
        extensions.add(VendorExtension.X_DISCRIMINATOR_VALUE);
        extensions.add(VendorExtension.X_FIELD_EXTRA_ANNOTATION);
        extensions.add(VendorExtension.X_JACKSON_DEFAULT_IMPL);
        extensions.add(VendorExtension.X_OPERATION_EXTRA_ANNOTATION);
        extensions.add(VendorExtension.X_EXTRA_IMPORTS);
        extensions.add(VendorExtension.X_PATTERN_MESSAGE);
        extensions.add(VendorExtension.X_SIZE_MESSAGE);
        extensions.add(VendorExtension.X_MINIMUM_MESSAGE);
        extensions.add(VendorExtension.X_MAXIMUM_MESSAGE);
        extensions.add(VendorExtension.X_KOTLIN_IMPLEMENTS);
        extensions.add(VendorExtension.X_KOTLIN_IMPLEMENTS_FIELDS);
        extensions.add(VendorExtension.X_SPRING_PAGINATED);
        extensions.add(VendorExtension.X_JACKSON_JSON_INCLUDE_POLICY);
        extensions.add(VendorExtension.X_JACKSON_JSON_SETTER_NULLS);
        return extensions;
    }

}
