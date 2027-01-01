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

import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.servers.Server;
import lombok.AccessLevel;
import lombok.Getter;
import lombok.Setter;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.text.StringEscapeUtils;
import org.openapitools.codegen.*;
import org.openapitools.codegen.languages.features.BeanValidationFeatures;
import org.openapitools.codegen.languages.features.GzipFeatures;
import org.openapitools.codegen.languages.features.PerformBeanValidationFeatures;
import org.openapitools.codegen.meta.features.DocumentationFeature;
import org.openapitools.codegen.meta.features.GlobalFeature;
import org.openapitools.codegen.meta.features.SecurityFeature;
import org.openapitools.codegen.model.EnumVarMap;
import org.openapitools.codegen.model.ModelMap;
import org.openapitools.codegen.model.ModelsMap;
import org.openapitools.codegen.model.OperationMap;
import org.openapitools.codegen.model.OperationsMap;
import org.openapitools.codegen.templating.mustache.CaseFormatLambda;
import org.openapitools.codegen.utils.EnumUtils;
import org.openapitools.codegen.utils.ProcessUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.util.*;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static com.google.common.base.CaseFormat.LOWER_CAMEL;
import static com.google.common.base.CaseFormat.UPPER_UNDERSCORE;
import static java.util.Collections.sort;
import static org.openapitools.codegen.CodegenConstants.*;
import static org.openapitools.codegen.utils.CamelizeOption.LOWERCASE_FIRST_LETTER;
import static org.openapitools.codegen.utils.ModelUtils.hasAnyOf;
import static org.openapitools.codegen.utils.ModelUtils.hasOneOf;
import static org.openapitools.codegen.utils.StringUtils.camelize;

/**
 * <p>Mustache templates are located in
 * {@code src/main/resources/Java/} (root templates shared across all libraries) and
 * {@code src/main/resources/Java/libraries/} (library-specific overrides).
 * A library-specific template shadows a root-level template of the same name.
 */
public class JavaClientCodegen extends AbstractJavaCodegen
        implements BeanValidationFeatures, PerformBeanValidationFeatures, GzipFeatures {

    static final String MEDIA_TYPE = "mediaType";
    private static final int GSON_ADAPTERS_PER_BATCH = 200;
    // Container variants may capture both a type token and an adapter.
    private static final int GSON_ONEOF_FIELD_THRESHOLD = 100;
    private static final int JACKSON_ONEOF_VARIANTS_PER_METHOD = 100;

    private final Logger LOGGER = LoggerFactory.getLogger(JavaClientCodegen.class);

    public static final String USE_RX_JAVA2 = "useRxJava2";
    public static final String USE_RX_JAVA3 = "useRxJava3";
    public static final String DO_NOT_USE_RX = "doNotUseRx";
    public static final String USE_VERTX_5 = "useVertx5";
    public static final String USE_PLAY_WS = "usePlayWS";
    public static final String ASYNC_NATIVE = "asyncNative";
    public static final String CONFIG_KEY = "configKey";
    public static final String CONFIG_KEY_FROM_CLASS_NAME = "configKeyFromClassName";
    public static final String PARCELABLE_MODEL = "parcelableModel";
    public static final String USE_RUNTIME_EXCEPTION = "useRuntimeException";
    public static final String USE_REFLECTION_EQUALS_HASHCODE = "useReflectionEqualsHashCode";
    public static final String CASE_INSENSITIVE_RESPONSE_HEADERS = "caseInsensitiveResponseHeaders";
    public static final String MICROPROFILE_FRAMEWORK = "microprofileFramework";
    public static final String MICROPROFILE_MUTINY = "microprofileMutiny";
    public static final String MICROPROFILE_GLOBAL_EXCEPTION_MAPPER = "microprofileGlobalExceptionMapper";
    public static final String MICROPROFILE_REGISTER_EXCEPTION_MAPPER = "microprofileRegisterExceptionMapper";
    public static final String USE_ABSTRACTION_FOR_FILES = "useAbstractionForFiles";
    public static final String DYNAMIC_OPERATIONS = "dynamicOperations";
    public static final String SUPPORT_STREAMING = "supportStreaming";
    public static final String SUPPORT_URL_QUERY = "supportUrlQuery";
    public static final String GENERATE_INSECURE_TLS_HOOK = "generateInsecureTlsHook";
    public static final String GRADLE_PROPERTIES = "gradleProperties";
    public static final String ERROR_OBJECT_TYPE = "errorObjectType";

    public static final String FEIGN = "feign";
    public static final String FEIGN_HC5 = "feign-hc5";
    public static final String GOOGLE_API_CLIENT = "google-api-client";
    public static final String JERSEY2 = "jersey2";
    public static final String JERSEY3 = "jersey3";
    public static final String NATIVE = "native";
    public static final String OKHTTP_GSON = "okhttp-gson";
    public static final String OKHTTP = "okhttp";
    private static final Set<String> OKHTTP_GSON_CALL_LOCALS = Set.of("basePath", "localBasePaths", "localCustomBaseUrl", "localHostIndex");
    public static final String RESTEASY = "resteasy";
    public static final String RESTTEMPLATE = "resttemplate";
    public static final String WEBCLIENT = "webclient";
    public static final String RESTCLIENT = "restclient";
    public static final String REST_ASSURED = "rest-assured";
    public static final String RETROFIT_2 = "retrofit2";
    public static final String VERTX = "vertx";
    public static final String MICROPROFILE = "microprofile";
    public static final String APACHE = "apache-httpclient";
    public static final String MICROPROFILE_REST_CLIENT_VERSION = "microprofileRestClientVersion";
    public static final String MICROPROFILE_REST_CLIENT_DEFAULT_VERSION = "2.0";
    public static final String MICROPROFILE_REST_CLIENT_DEFAULT_ROOT_PACKAGE = "javax";
    public static final String MICROPROFILE_DEFAULT = "default";
    public static final String MICROPROFILE_KUMULUZEE = "kumuluzee";
    public static final String WEBCLIENT_BLOCKING_OPERATIONS = "webclientBlockingOperations";
    public static final String USE_ENUM_CASE_INSENSITIVE = "useEnumCaseInsensitive";
    public static final String FAIL_ON_UNKNOWN_PROPERTIES = "failOnUnknownProperties";
    public static final String SUPPORT_VERTX_FUTURE = "supportVertxFuture";
    public static final String USE_SEALED_ONE_OF_INTERFACES = "useSealedOneOfInterfaces";
    public static final String USE_UNARY_INTERCEPTOR = "useUnaryInterceptor";
    public static final String USE_JACKSON_3 = "useJackson3";
    public static final String USE_JACKSON_DESCRIPTIONS = "useJacksonDescriptions";

    // Internal configurations
    public static final String SINGLE_REQUEST_PARAMETER = "singleRequestParameter";
    public static final String STATIC_REQUEST = "staticRequest";
    public static final String JAVA_17 = "java17";

    public static final String SERIALIZATION_LIBRARY_GSON = "gson";
    public static final String SERIALIZATION_LIBRARY_JACKSON = "jackson";
    public static final String SERIALIZATION_LIBRARY_JSONB = "jsonb";

    public static final String USE_SPRING_BOOT4 = "useSpringBoot4";
    private static final String JACKSON2_PACKAGE = "com.fasterxml.jackson";
    private static final String JACKSON3_PACKAGE = "tools.jackson";
    private static final String JACKSON_PACKAGE = "jacksonPackage";

    public static final String GENERATE_CLIENT_AS_BEAN = "generateClientAsBean";

    protected String gradleWrapperPackage = "gradle.wrapper";
    protected boolean useRxJava = false;
    protected boolean useRxJava2 = false;
    protected boolean useRxJava3 = false;
    @Setter protected boolean useVertx5 = false;
    // backwards compatibility for openapi configs that specify neither rx1 nor rx2
    // (mustache does not allow for boolean operators so we need this extra field)
    @Setter protected boolean doNotUseRx = true;
    @Setter protected boolean usePlayWS = false;
    @Setter protected String microprofileFramework = MICROPROFILE_DEFAULT;
    @Setter protected String microprofileRestClientVersion = MICROPROFILE_REST_CLIENT_DEFAULT_VERSION;
    @Setter protected boolean microprofileMutiny = false;
    @Setter protected boolean microProfileGlobalExceptionMapper = true;
    @Setter protected boolean microProfileRegisterExceptionMapper = true;
    @Setter protected String configKey = null;
    @Setter(AccessLevel.PRIVATE) protected boolean configKeyFromClassName = false;
    @Setter protected boolean asyncNative = false;
    @Setter protected boolean parcelableModel = false;
    @Setter protected boolean performBeanValidation = false;
    @Setter protected boolean useGzipFeature = false;
    @Setter protected boolean useRuntimeException = false;
    @Setter protected boolean useReflectionEqualsHashCode = false;
    protected boolean caseInsensitiveResponseHeaders = false;
    @Setter protected boolean useAbstractionForFiles = false;
    @Setter protected boolean dynamicOperations = false;
    @Setter protected boolean supportStreaming = false;
    @Setter protected boolean withAWSV4Signature = false;
    @Setter protected String gradleProperties;
    @Setter protected String errorObjectType;
    @Getter @Setter protected boolean failOnUnknownProperties = false;
    @Setter protected boolean supportVertxFuture = false;
    @Setter protected boolean useSealedOneOfInterfaces = false;
    @Setter protected boolean useUnaryInterceptor = false;
    @Getter @Setter protected boolean useJackson3 = false;
    @Getter @Setter protected boolean useJacksonDescriptions = false;

    protected String authFolder;
    /**
     * Serialization library.
     */
    @Getter protected String serializationLibrary = null;
    @Getter @Setter protected boolean useSpringBoot4 = false;
    @Setter protected boolean useOneOfDiscriminatorLookup = false; // use oneOf discriminator's mapping for model lookup
    protected String rootJavaEEPackage;
    protected Map<String, MpRestClientVersion> mpRestClientVersions = new LinkedHashMap<>();
    @Setter(AccessLevel.PRIVATE) protected String useSingleRequestParameter = "false";
    protected boolean webclientBlockingOperations = false;
    /** Classnames of the variants of a tagged oneOf interface; they stay classes under useRecords. */
    private final Set<String> taggedOneOfVariants = new HashSet<>();
    @Setter protected boolean generateClientAsBean = false;
    @Setter protected boolean useEnumCaseInsensitive = false;

    @Setter protected int maxAttemptsForRetry = 1;
    @Setter protected long waitTimeMillis = 10l;
    private final Set<String> JSPECIFY_SUPPORTED_LIBRARIES = new TreeSet<>(Arrays.asList(MICROPROFILE, RESTCLIENT, WEBCLIENT, NATIVE, RESTTEMPLATE, OKHTTP));

    private static class MpRestClientVersion {
        public final String rootPackage;
        public final String pomTemplate;

        public MpRestClientVersion(String rootPackage, String pomTemplate) {
            this.rootPackage = rootPackage;
            this.pomTemplate = pomTemplate;
        }
    }

    @Override
    public DocumentationProvider defaultDocumentationProvider() {
        return DocumentationProvider.SOURCE;
    }

    @Override
    protected boolean useBeanValidationOnMapValueType() {
        // The Java templates place container element validation on the type argument
        // (List<@Valid T>, Map<String, @Valid V>) rather than the deprecated
        // container-level @Valid (HV000271).
        return true;
    }

    @Override
    public List<DocumentationProvider> supportedDocumentationProvider() {
        List<DocumentationProvider> documentationProviders = new ArrayList<>();
        documentationProviders.add(DocumentationProvider.NONE);
        documentationProviders.add(DocumentationProvider.SOURCE);
        return documentationProviders;
    }

    @Override
    public List<AnnotationLibrary> supportedAnnotationLibraries() {
        List<AnnotationLibrary> annotationLibraries = new ArrayList<>();
        annotationLibraries.add(AnnotationLibrary.NONE);
        annotationLibraries.add(AnnotationLibrary.SWAGGER1);
        annotationLibraries.add(AnnotationLibrary.SWAGGER2);
        return annotationLibraries;
    }

    public JavaClientCodegen() {
        super();

        // TODO: Move GlobalFeature.ParameterizedServer to library: jersey after moving featureSet to generatorMetadata
        modifyFeatureSet(features -> features
                .includeDocumentationFeatures(DocumentationFeature.Readme)
                .includeGlobalFeatures(GlobalFeature.ParameterizedServer)
                .includeSecurityFeatures(SecurityFeature.OAuth2_AuthorizationCode,
                        SecurityFeature.OAuth2_ClientCredentials,
                        SecurityFeature.OAuth2_Password,
                        SecurityFeature.SignatureAuth,//jersey only
                        SecurityFeature.AWSV4Signature)//okhttp-gson only
        );

        outputFolder = "generated-code" + File.separator + "java";
        embeddedTemplateDir = templateDir = "Java";
        invokerPackage = "org.openapitools.client";
        artifactId = "openapi-java-client";
        apiPackage = "org.openapitools.client.api";
        modelPackage = "org.openapitools.client.model";
        rootJavaEEPackage = MICROPROFILE_REST_CLIENT_DEFAULT_ROOT_PACKAGE;

        // cliOptions default redefinition need to be updated
        updateOption(CodegenConstants.INVOKER_PACKAGE, this.getInvokerPackage());
        updateOption(CodegenConstants.ARTIFACT_ID, this.getArtifactId());
        updateOption(CodegenConstants.API_PACKAGE, apiPackage);
        updateOption(CodegenConstants.MODEL_PACKAGE, modelPackage);

        modelTestTemplateFiles.put("model_test.mustache", ".java");

        cliOptions.add(CliOption.newBoolean(USE_RX_JAVA2, "Whether to use the RxJava2 adapter with the retrofit2 library. IMPORTANT: This option has been deprecated."));
        cliOptions.add(CliOption.newBoolean(USE_RX_JAVA3, "Whether to use the RxJava3 adapter with the retrofit2 library. IMPORTANT: This option has been deprecated."));
        addUseRecordsOption("Generate eligible models as Java records with component accessors. Supported by the "
                + "restclient, webclient, resttemplate, native, jersey2, jersey3 and apache-httpclient libraries (Jackson) only. Models with inheritance or unsupported components stay classes "
                + "and the reason is logged. Records with additionalProperties require Jackson 2.18 or later. "
                + "Not supported with withXml, Lombok annotations in additionalModelTypeAnnotations, "
                + "useReflectionEqualsHashCode, parcelableModel, supportUrlQuery outside the native and apache-httpclient libraries, "
                + "generateBuilders, or a "
                + "serializationLibrary other than jackson.");
        cliOptions.add(CliOption.newBoolean(PARCELABLE_MODEL, "Whether to generate models for Android that implement Parcelable with the okhttp-gson library."));
        cliOptions.add(CliOption.newBoolean(USE_VERTX_5, "Whether to use Vert.x 5 syntax."));
        cliOptions.add(CliOption.newBoolean(USE_PLAY_WS, "Use Play! Async HTTP client (Play WS API)"));
        cliOptions.add(CliOption.newBoolean(USE_BEANVALIDATION, "Use BeanValidation API annotations"));
        cliOptions.add(CliOption.newBoolean(PERFORM_BEANVALIDATION, "Perform BeanValidation"));
        cliOptions.add(CliOption.newBoolean(USE_GZIP_FEATURE, "Send gzip-encoded requests"));
        cliOptions.add(CliOption.newBoolean(USE_RUNTIME_EXCEPTION, "Use RuntimeException instead of Exception. Only jersey2, jersey3, okhttp-gson, vertx, microprofile support this option."));
        cliOptions.add(CliOption.newBoolean(ASYNC_NATIVE, "If true, async handlers will be used, instead of the sync version"));
        cliOptions.add(CliOption.newBoolean(USE_REFLECTION_EQUALS_HASHCODE, "Use org.apache.commons.lang3.builder for equals and hashCode in the models. WARNING: This will fail under a security manager, unless the appropriate permissions are set up correctly and also there's potential performance impact."));
        cliOptions.add(CliOption.newBoolean(CASE_INSENSITIVE_RESPONSE_HEADERS, "Make API response's headers case-insensitive. Available on " + OKHTTP_GSON + ", " + JERSEY2 + " libraries"));
        cliOptions.add(CliOption.newString(MICROPROFILE_FRAMEWORK, "Framework for microprofile. Possible values \"kumuluzee\""));
        cliOptions.add(CliOption.newString(MICROPROFILE_MUTINY, "Whether to use async types for microprofile (currently only Smallrye Mutiny is supported)."));
        cliOptions.add(CliOption.newString(MICROPROFILE_REGISTER_EXCEPTION_MAPPER, "Should generated API Clients be annotated with @RegisterProvider(ApiExceptionMapper.class).").defaultValue("true"));
        cliOptions.add(CliOption.newString(MICROPROFILE_GLOBAL_EXCEPTION_MAPPER, "Should ApiExceptionMapper be annotated with @Provider making it a global exception mapper").defaultValue("true"));
        cliOptions.add(CliOption.newBoolean(USE_ABSTRACTION_FOR_FILES,
                "Use Spring's `Resource` in place of `java.io.File` for file parameters and responses with `resttemplate`, `webclient` or `restclient`. "
                        + "See [how to upload a stream or byte array](https://openapi-generator.tech/docs/faq-generators/#how-can-i-upload-a-file-without-writing-it-to-disk)."));
        cliOptions.add(CliOption.newBoolean(DYNAMIC_OPERATIONS, "Generate operations dynamically at runtime from an OAS", this.dynamicOperations));
        cliOptions.add(CliOption.newBoolean(SUPPORT_STREAMING, "Support streaming endpoint (beta)", this.supportStreaming));
        cliOptions.add(CliOption.newBoolean(CodegenConstants.WITH_AWSV4_SIGNATURE_COMMENT, CodegenConstants.WITH_AWSV4_SIGNATURE_COMMENT_DESC + " (only available for okhttp-gson library)", this.withAWSV4Signature));
        cliOptions.add(CliOption.newString(GRADLE_PROPERTIES, "Append additional Gradle properties to the gradle.properties file"));
        cliOptions.add(CliOption.newString(ERROR_OBJECT_TYPE, "Error Object type. (This option is for okhttp-gson only)"));
        cliOptions.add(CliOption.newString(CONFIG_KEY, "Config key in @RegisterRestClient. Default to none. Only `microprofile` supports this option."));
        cliOptions.add(CliOption.newString(CONFIG_KEY_FROM_CLASS_NAME, "If true, set tag as key in @RegisterRestClient. Default to false. Only `microprofile` supports this option."));
        cliOptions.add(CliOption.newBoolean(CodegenConstants.USE_ONEOF_DISCRIMINATOR_LOOKUP, CodegenConstants.USE_ONEOF_DISCRIMINATOR_LOOKUP_DESC + " Only jersey2, jersey3, native, okhttp-gson support this option."));
        cliOptions.add(CliOption.newString(MICROPROFILE_REST_CLIENT_VERSION, "Version of MicroProfile Rest Client API."));
        cliOptions.add(CliOption.newString(CodegenConstants.USE_SINGLE_REQUEST_PARAMETER, "Setting this property to \"true\" will generate functions with a single argument containing all API endpoint parameters instead of one argument per parameter. ONLY native, jersey2, jersey3, okhttp-gson, microprofile, Spring RestClient, Spring WebClient support this option. Setting this property to \"static\" does the same as \"true\", but also makes the generated arguments class static with single parameter instantiation.").defaultValue("false"));
        cliOptions.add(CliOption.newBoolean(WEBCLIENT_BLOCKING_OPERATIONS, "Making all WebClient operations blocking(sync). Note that if on operation 'x-webclient-blocking: false' then such operation won't be sync", this.webclientBlockingOperations));
        cliOptions.add(CliOption.newBoolean(GENERATE_CLIENT_AS_BEAN, "For resttemplate, restclient and webclient, configure whether to create `ApiClient.java` and Apis clients as bean (with `@Component` annotation).", this.generateClientAsBean));
        cliOptions.add(CliOption.newBoolean(SUPPORT_URL_QUERY, "Generate toUrlQueryString in POJO (default to true). Available on `native`, `apache-httpclient` libraries."));
        cliOptions.add(CliOption.newBoolean(GENERATE_INSECURE_TLS_HOOK, "Generate the hook that disables TLS certificate validation and trusts all certificates (default to true): ApiClient.disableCertificateValidation on jersey2/jersey3, ApiClient.setVerifyingSsl(false) on okhttp. Set to false to omit it, e.g. when static analysis flags the trust-all TrustManager it contains. Available on `jersey2`, `jersey3`, `okhttp` libraries.", true));
        cliOptions.add(CliOption.newBoolean(USE_ENUM_CASE_INSENSITIVE, "Use `equalsIgnoreCase` when String for enum comparison", useEnumCaseInsensitive));
        cliOptions.add(CliOption.newBoolean(FAIL_ON_UNKNOWN_PROPERTIES, "Fail Jackson de-serialization on unknown properties", this.failOnUnknownProperties));
        cliOptions.add(CliOption.newBoolean(USE_JACKSON_3, "Use Jackson 3 instead of Jackson 2. Supported for 'native', 'apache-httpclient', 'jersey3', 'okhttp', and 'rest-assured' libraries (requires Java 17+), for the 'microprofile' library (requires microprofileRestClientVersion=3.0) and for Spring 'resttemplate', 'webclient', and 'restclient' libraries (require useSpringBoot4=true).", this.useJackson3));
        cliOptions.add(CliOption.newBoolean(USE_JACKSON_DESCRIPTIONS, "Generate `@JsonClassDescription` and `@JsonPropertyDescription` from model and property descriptions when using Jackson.", useJacksonDescriptions));
        cliOptions.add(CliOption.newBoolean(SUPPORT_VERTX_FUTURE, "Also generate api methods that return a vertx Future instead of taking a callback. Only `vertx` supports this option. Requires vertx 4 or greater.", this.supportVertxFuture));
        cliOptions.add(CliOption.newBoolean(USE_SEALED_ONE_OF_INTERFACES, "Generate the oneOf interfaces as sealed interfaces. Only supported for WebClient, RestClient and Microprofile (with Jackson).", this.useSealedOneOfInterfaces));
        cliOptions.add(CliOption.newBoolean(USE_UNARY_INTERCEPTOR, "If true it will generate ResponseInterceptors using a UnaryOperator. This can be usefull for manipulating the request before it gets passed, for example doing your own decryption", this.useUnaryInterceptor));
        cliOptions.add(CliOption.newBoolean(USE_JSPECIFY, "Use Jspecify for null checks. Only supported for " + JSPECIFY_SUPPORTED_LIBRARIES, useJspecify));
        cliOptions.add(CliOption.newBoolean(USE_DEDUCTION_FOR_ONE_OF_INTERFACES, USE_DEDUCTION_FOR_ONE_OF_INTERFACES_DESC, useDeductionForOneOfInterfaces));
        cliOptions.add(new CliOption(TYPE_INFO_DEFAULT_IMPLS, TYPE_INFO_DEFAULT_IMPLS_DESC).defaultValue("empty map"));

        supportedLibraries.put(JERSEY2, "HTTP client: Jersey client 2.25.1. JSON processing: Jackson 2.18.9");
        supportedLibraries.put(JERSEY3, "HTTP client: Jersey client 3.1.11. JSON processing: Jackson 2.x (3.x if `useJackson3=true`, requires Java 17+)");
        supportedLibraries.put(FEIGN, "HTTP client: OpenFeign 13.2.1. JSON processing: Jackson 2.18.9 or Gson 2.10.1");
        supportedLibraries.put(FEIGN_HC5, "HTTP client: OpenFeign 13.2.1/HttpClient5 5.4.2. JSON processing: Jackson 2.18.9 or Gson 2.10.1");
        supportedLibraries.put(OKHTTP_GSON, "[DEFAULT] HTTP client: OkHttp 4.11.0. JSON processing: Gson 2.10.1. Enable Parcelable models on Android using '-DparcelableModel=true'. Enable gzip request encoding using '-DuseGzipFeature=true'.");
        supportedLibraries.put(OKHTTP, "[BETA] HTTP client: OkHttp 5.4.0. JSON processing: Gson 2.10.1 (default), Jackson 2.22.1 (3.2.1 if `useJackson3=true`) or JSON-B, selected via '-DserializationLibrary'. Enable Parcelable models on Android using '-DparcelableModel=true'. Enable gzip request encoding using '-DuseGzipFeature=true'.");
        supportedLibraries.put(RETROFIT_2, "HTTP client: OkHttp 4.11.0. JSON processing: Gson 2.10.1 (Retrofit 2.5.0) or Jackson 2.18.9. Enable the RxJava adapter using '-DuseRxJava[2/3]=true'. (RxJava 1.x or 2.x or 3.x)");
        supportedLibraries.put(RESTTEMPLATE, "HTTP client: Spring RestTemplate 5.3.33 (6.2.x if `useJakartaEe=true`, 7.x.x if `useSpringBoot4=true`). JSON processing: Jackson 2.x (3.x if `useJackson3=true`)");
        supportedLibraries.put(WEBCLIENT, "HTTP client: Spring WebClient 5.1.18 (7.x.x if `useSpringBoot4=true`). JSON processing: Jackson 2.18.9 (3.x if `useJackson3=true`)");
        supportedLibraries.put(RESTCLIENT, "HTTP client: Spring RestClient 6.1.6 (7.x.x if `useSpringBoot4=true`). JSON processing: Jackson 2.18.9 (3.x if `useJackson3=true`)");
        supportedLibraries.put(RESTEASY, "HTTP client: Resteasy client 4.7.6. JSON processing: Jackson 2.18.9");
        supportedLibraries.put(VERTX, "HTTP client: VertX client 3.5.2. JSON processing: Jackson 2.18.9");
        supportedLibraries.put(GOOGLE_API_CLIENT, "HTTP client: Google API client 2.2.0. JSON processing: Jackson 2.18.9");
        supportedLibraries.put(REST_ASSURED, "HTTP client: rest-assured 5.3.2 (6.x if `useJackson3=true`). JSON processing: Gson 2.10.1 or Jackson 2.18.9 (3.x if `useJackson3=true`, requires Java 17+). Only for Java 8 (Java 17+ if `useJackson3=true`)");
        supportedLibraries.put(NATIVE, "HTTP client: Java native HttpClient. JSON processing: Jackson 2.18.9 (3.x if `useJackson3=true`). Only for Java11+");
        supportedLibraries.put(MICROPROFILE, "HTTP client: Microprofile client " + MICROPROFILE_REST_CLIENT_DEFAULT_VERSION + " (default, set desired version via `" + MICROPROFILE_REST_CLIENT_VERSION + "=x.x.x`). JSON processing: JSON-B 1.0.2 or Jackson 2.18.9 (3.x if `useJackson3=true`, requires `" + MICROPROFILE_REST_CLIENT_VERSION + "=3.0`)");
        supportedLibraries.put(APACHE, "HTTP client: Apache httpclient 5.2.1. JSON processing: Jackson 2.18.9 (3.x if `useJackson3=true`)");

        CliOption libraryOption = new CliOption(CodegenConstants.LIBRARY, "library template (sub-template) to use");
        libraryOption.setEnum(supportedLibraries);
        // set okhttp-gson as the default
        libraryOption.setDefault(OKHTTP_GSON);
        cliOptions.add(libraryOption);
        setLibrary(OKHTTP_GSON);

        CliOption serializationLibrary = new CliOption(CodegenConstants.SERIALIZATION_LIBRARY,
                "Serialization library, default depends on value of the option library");
        Map<String, String> serializationOptions = new HashMap<>();
        serializationOptions.put(SERIALIZATION_LIBRARY_GSON, "Use Gson as serialization library");
        serializationOptions.put(SERIALIZATION_LIBRARY_JACKSON, "Use Jackson as serialization library");
        serializationOptions.put(SERIALIZATION_LIBRARY_JSONB, "Use JSON-B as serialization library");
        serializationLibrary.setEnum(serializationOptions);
        cliOptions.add(serializationLibrary);
        cliOptions.add(CliOption.newBoolean(USE_SPRING_BOOT4, "Generate code and provide dependencies for use with Spring Boot 4.x.", useSpringBoot4));
        // Ensure the OAS 3.x discriminator mappings include any descendent schemas that allOf
        // inherit from self, any oneOf schemas, any anyOf schemas, any x-discriminator-values,
        // and the discriminator mapping schemas in the OAS document.
        this.setLegacyDiscriminatorBehavior(false);

        initMpRestClientVersionToRootPackage();
    }

    private void initMpRestClientVersionToRootPackage() {
        mpRestClientVersions.put("1.4.1", new MpRestClientVersion("javax", "pom.mustache"));
        mpRestClientVersions.put("2.0", new MpRestClientVersion("javax", "pom.mustache"));
        mpRestClientVersions.put("3.0", new MpRestClientVersion("jakarta", "pom_3.0.mustache"));
    }

    @Override
    public void setUseJspecify(boolean useJspecify) {
        // currently only available for a limited set of libraries
        if (useJspecify && !JSPECIFY_SUPPORTED_LIBRARIES.contains(library)) {
            throw new IllegalArgumentException("useJspecify is only suppored in these libraries: " + JSPECIFY_SUPPORTED_LIBRARIES);
        }
        super.setUseJspecify(useJspecify);
    }

    @Override
    public CodegenType getTag() {
        return CodegenType.CLIENT;
    }

    @Override
    public String getName() {
        return "java";
    }

    @Override
    public String getHelp() {
        return "Generates a Java client library (HTTP lib: Jersey (1.x, 2.x), Retrofit (2.x), OpenFeign (10.x) and more.";
    }

    @Override
    public void addOperationToGroup(String tag, String resourcePath, Operation operation, CodegenOperation co, Map<String, List<CodegenOperation>> operations) {
        super.addOperationToGroup(tag, resourcePath, operation, co, operations);
        if (isLibrary(MICROPROFILE)) {
            co.subresourceOperation = !co.path.isEmpty();
        }
    }

    @Override
    public void processOpts() {
        // this is before super.processOpts() because that method uses dateLibrary to select imports
        if (isLibrary(WEBCLIENT) || isLibrary(NATIVE) || isLibrary(RESTCLIENT)) {
            dateLibrary = "java8";
        } else if (isLibrary(MICROPROFILE)) {
            dateLibrary = "legacy";
        }

        super.processOpts();    // can actually change the library (possibly only in unit-tests but still...)

        if (additionalProperties.containsKey(TYPE_INFO_DEFAULT_IMPLS)) {
            typeInfoDefaultImpls.putAll(getPropertyAsStringMap(TYPE_INFO_DEFAULT_IMPLS));
        }

        // determine and cache client library type once
        final boolean libApache = isLibrary(APACHE);
        final boolean libFeign = isLibrary(FEIGN) || isLibrary(FEIGN_HC5);
        final boolean libGoogleApiClient = isLibrary(GOOGLE_API_CLIENT);
        final boolean libJersey2 = isLibrary(JERSEY2);
        final boolean libJersey3 = isLibrary(JERSEY3);
        final boolean libMicroprofile = isLibrary(MICROPROFILE);
        final boolean libNative = isLibrary(NATIVE);
        final boolean libOkHttp = isLibrary(OKHTTP);
        final boolean libOkHttpGson = isLibrary(OKHTTP_GSON) || StringUtils.isBlank(getLibrary());
        final boolean libRestAssured = isLibrary(REST_ASSURED);
        final boolean libRestClient = isLibrary(RESTCLIENT);
        final boolean libRestEasy = isLibrary(RESTEASY);
        final boolean libRestTemplate = isLibrary(RESTTEMPLATE);
        final boolean libRetrofit2 = isLibrary(RETROFIT_2);
        final boolean libVertx = isLibrary(VERTX);
        final boolean libWebClient = isLibrary(WEBCLIENT);

        // default jackson unless overridden by setSerializationLibrary
        this.jackson = !additionalProperties.containsKey(CodegenConstants.SERIALIZATION_LIBRARY) ||
                SERIALIZATION_LIBRARY_JACKSON.equals(additionalProperties.get(CodegenConstants.SERIALIZATION_LIBRARY));
        convertPropertyToBooleanAndWriteBack(CodegenConstants.USE_ONEOF_DISCRIMINATOR_LOOKUP, this::setUseOneOfDiscriminatorLookup);
        convertPropertyToBooleanAndWriteBack(USE_JACKSON_3, this::setUseJackson3);
        if (getTag() == CodegenType.CLIENT) {
            convertPropertyToBooleanAndWriteBack(USE_JACKSON_DESCRIPTIONS, this::setUseJacksonDescriptions);
        }
        convertPropertyToBooleanAndWriteBack(USE_SPRING_BOOT4, this::setUseSpringBoot4);
        if (useJackson3 && (libRestClient || libRestTemplate || libWebClient) && !useSpringBoot4) {
            throw new IllegalArgumentException("useJackson3 for the restclient, resttemplate, and webclient libraries requires useSpringBoot4=true");
        } else if (useJackson3 && !libNative && !libApache && !libJersey3 && !libOkHttp && !libMicroprofile && !libRestAssured && !libRestClient && !libRestTemplate && !libWebClient) {
            throw new IllegalArgumentException("useJackson3 is only supported for the 'native', 'apache-httpclient', 'jersey3', 'okhttp', 'microprofile', 'rest-assured', 'restclient', 'resttemplate', and 'webclient' libraries. " +
                    "The Spring libraries also require useSpringBoot4=true.");
        }

        if (this.useJackson3) {
            this.applyJackson3Package();
        } else {
            this.applyJackson2Package();
        }

        if(this.useSpringBoot4) {
            setUseJakartaEe(true);
            applyJakartaPackage();
        }

        // override parent one
        importMapping.put("JsonDeserialize", (useJackson3 ? JACKSON3_PACKAGE : JACKSON2_PACKAGE) + ".databind.annotation.JsonDeserialize");

        // RxJava
        if (additionalProperties.containsKey(USE_RX_JAVA2) && additionalProperties.containsKey(USE_RX_JAVA3)) {
            LOGGER.warn("You specified all RxJava versions 2 and 3 but they are mutually exclusive. Defaulting to v3.");
            convertPropertyToBooleanAndWriteBack(USE_RX_JAVA3, this::setUseRxJava3);
            writePropertyBack(USE_RX_JAVA2, false);
        } else {
            convertPropertyToBooleanAndWriteBack(USE_RX_JAVA3, this::setUseRxJava3);
            convertPropertyToBooleanAndWriteBack(USE_RX_JAVA2, this::setUseRxJava2);
        }
        convertPropertyToBooleanAndWriteBack(CodegenConstants.USE_VERTX_5, this::setUseVertx5);

        convertPropertyToStringAndWriteBack(CodegenConstants.USE_SINGLE_REQUEST_PARAMETER, this::setUseSingleRequestParameter);
        convertPropertyToBooleanAndWriteBack(USE_SEALED_ONE_OF_INTERFACES, this::setUseSealedOneOfInterfaces);
        convertPropertyToBooleanAndWriteBack(USE_UNARY_INTERCEPTOR, this::setUseUnaryInterceptor);
        writePropertyBack(SINGLE_REQUEST_PARAMETER, getSingleRequestParameter());
        writePropertyBack(STATIC_REQUEST, getStaticRequest());

        if (libWebClient && (useSealedOneOfInterfaces || useJakartaEe || useRecords)) {
            writePropertyBack(JAVA_17, true);
        }

        if (libRestTemplate && (useJakartaEe || useRecords)) {
            writePropertyBack(JAVA_17, true);
        }

        if (libMicroprofile && (useSealedOneOfInterfaces || useJackson3)) {
            writePropertyBack(JAVA_17, true);
        }

        if (!useRxJava && !useRxJava2 && !useRxJava3) {
            additionalProperties.put(DO_NOT_USE_RX, true);
        }

        // Java Play
        convertPropertyToBooleanAndWriteBack(USE_PLAY_WS, this::setUsePlayWS);

        // Microprofile framework
        if (additionalProperties.containsKey(MICROPROFILE_FRAMEWORK)) {
            if (!MICROPROFILE_KUMULUZEE.equals(microprofileFramework)) {
                throw new RuntimeException("Invalid microprofileFramework '" + microprofileFramework + "'. Must be 'kumuluzee' or none.");
            }
//            this.setMicroprofileFramework(additionalProperties.get(MICROPROFILE_FRAMEWORK).toString());
        }
        convertPropertyToStringAndWriteBack(MICROPROFILE_FRAMEWORK, this::setMicroprofileFramework);

        convertPropertyToBooleanAndWriteBack(MICROPROFILE_GLOBAL_EXCEPTION_MAPPER, this::setMicroProfileGlobalExceptionMapper);
        convertPropertyToBooleanAndWriteBack(MICROPROFILE_REGISTER_EXCEPTION_MAPPER, this::setMicroProfileRegisterExceptionMapper);

        additionalProperties.put(MICROPROFILE_REGISTER_EXCEPTION_MAPPER, microProfileRegisterExceptionMapper);
        additionalProperties.put(MICROPROFILE_GLOBAL_EXCEPTION_MAPPER, microProfileGlobalExceptionMapper);

        convertPropertyToBooleanAndWriteBack(MICROPROFILE_MUTINY, this::setMicroprofileMutiny);

        convertPropertyToStringAndWriteBack(MICROPROFILE_REST_CLIENT_VERSION, value -> microprofileRestClientVersion = value);
        if (!mpRestClientVersions.containsKey(microprofileRestClientVersion)) {
            throw new IllegalArgumentException(
                    String.format(Locale.ROOT,
                            "Version %s of MicroProfile Rest Client is not supported or incorrect. Supported versions are %s",
                            microprofileRestClientVersion,
                            String.join(", ", mpRestClientVersions.keySet())
                    )
            );
        }

        if (libMicroprofile && useJackson3) {
            // Jackson 3 requires Java 17, which only the jakarta (MicroProfile Rest Client 3.0) pom targets.
            if (!"jakarta".equals(mpRestClientVersions.get(microprofileRestClientVersion).rootPackage)) {
                throw new IllegalArgumentException("useJackson3 for the microprofile library requires " + MICROPROFILE_REST_CLIENT_VERSION + "=3.0");
            }
            if (!jackson) {
                throw new IllegalArgumentException("useJackson3 for the microprofile library requires " + CodegenConstants.SERIALIZATION_LIBRARY + "=" + SERIALIZATION_LIBRARY_JACKSON);
            }
        }

        if (!additionalProperties.containsKey("rootJavaEEPackage")) {
            String mpRestClientVersion = (String) additionalProperties.get(MICROPROFILE_REST_CLIENT_VERSION);
            if (mpRestClientVersions.containsKey(mpRestClientVersion)) {
                rootJavaEEPackage = mpRestClientVersions.get(mpRestClientVersion).rootPackage;
            }
            additionalProperties.put("rootJavaEEPackage", rootJavaEEPackage);
        }

        if (additionalProperties.containsKey(CONFIG_KEY)) {
            convertPropertyToStringAndWriteBack(CONFIG_KEY, this::setConfigKey);
        } else {
            convertPropertyToBooleanAndWriteBack(CONFIG_KEY_FROM_CLASS_NAME, this::setConfigKeyFromClassName);
        }

        convertPropertyToBooleanAndWriteBack(ASYNC_NATIVE, this::setAsyncNative);
        convertPropertyToBooleanAndWriteBack(PARCELABLE_MODEL, this::setParcelableModel);
        convertPropertyToBooleanAndWriteBack(PERFORM_BEANVALIDATION, this::setPerformBeanValidation);
        convertPropertyToBooleanAndWriteBack(USE_GZIP_FEATURE, this::setUseGzipFeature);
        convertPropertyToBooleanAndWriteBack(USE_RUNTIME_EXCEPTION, this::setUseRuntimeException);
        convertPropertyToBooleanAndWriteBack(USE_REFLECTION_EQUALS_HASHCODE, this::setUseReflectionEqualsHashCode);
        convertPropertyToBooleanAndWriteBack(CASE_INSENSITIVE_RESPONSE_HEADERS, this::setUseReflectionEqualsHashCode);
        convertPropertyToBooleanAndWriteBack(USE_ABSTRACTION_FOR_FILES, this::setUseAbstractionForFiles);
        convertPropertyToBooleanAndWriteBack(DYNAMIC_OPERATIONS, this::setDynamicOperations);
        convertPropertyToBooleanAndWriteBack(SUPPORT_STREAMING, this::setSupportStreaming);
        convertPropertyToBooleanAndWriteBack(CodegenConstants.WITH_AWSV4_SIGNATURE_COMMENT, this::setWithAWSV4Signature);
        convertPropertyToStringAndWriteBack(GRADLE_PROPERTIES, this::setGradleProperties);
        convertPropertyToStringAndWriteBack(ERROR_OBJECT_TYPE, this::setErrorObjectType);
        convertPropertyToBooleanAndWriteBack(WEBCLIENT_BLOCKING_OPERATIONS, op -> webclientBlockingOperations = op);
        convertPropertyToBooleanAndWriteBack(FAIL_ON_UNKNOWN_PROPERTIES, this::setFailOnUnknownProperties);
        convertPropertyToBooleanAndWriteBack(SUPPORT_VERTX_FUTURE, this::setSupportVertxFuture);

        // add URL query deepObject support to native, apache-httpclient by default
        if (!additionalProperties.containsKey(SUPPORT_URL_QUERY)) {
            if (libNative || libApache) {
                // default to true for native and apache-httpclient
                additionalProperties.put(SUPPORT_URL_QUERY, true);
            }
        } else {
            additionalProperties.put(SUPPORT_URL_QUERY, Boolean.parseBoolean(additionalProperties.get(SUPPORT_URL_QUERY).toString()));
        }

        if (!additionalProperties.containsKey(GENERATE_INSECURE_TLS_HOOK)) {
            additionalProperties.put(GENERATE_INSECURE_TLS_HOOK, true);
        } else {
            additionalProperties.put(GENERATE_INSECURE_TLS_HOOK,
                    Boolean.parseBoolean(additionalProperties.get(GENERATE_INSECURE_TLS_HOOK).toString()));
        }

        convertPropertyToBooleanAndWriteBack(GENERATE_CLIENT_AS_BEAN, this::setGenerateClientAsBean);
        convertPropertyToBooleanAndWriteBack(USE_ENUM_CASE_INSENSITIVE, this::setUseEnumCaseInsensitive);
        convertPropertyToTypeAndWriteBack(CodegenConstants.MAX_ATTEMPTS_FOR_RETRY, Integer::parseInt, this::setMaxAttemptsForRetry);
        convertPropertyToTypeAndWriteBack(CodegenConstants.WAIT_TIME_OF_THREAD, Long::parseLong, this::setWaitTimeMillis);

        final String invokerFolder = (sourceFolder + '/' + invokerPackage).replace(".", "/");
        final String apiFolder = (sourceFolder + '/' + apiPackage).replace(".", "/");
        final String modelsFolder = (sourceFolder + File.separator + modelPackage().replace('.', File.separatorChar)).replace('/', File.separatorChar);
        authFolder = (sourceFolder + '/' + invokerPackage + ".auth").replace(".", "/");

        //Common files
        supportingFiles.add(new SupportingFile("pom.mustache", "", "pom.xml").doNotOverwrite());
        supportingFiles.add(new SupportingFile("README.mustache", "", "README.md").doNotOverwrite());
        supportingFiles.add(new SupportingFile("build.gradle.mustache", "", "build.gradle").doNotOverwrite());
        supportingFiles.add(new SupportingFile("build.sbt.mustache", "", "build.sbt").doNotOverwrite());
        supportingFiles.add(new SupportingFile("settings.gradle.mustache", "", "settings.gradle").doNotOverwrite());
        supportingFiles.add(new SupportingFile("gradle.properties.mustache", "", "gradle.properties").doNotOverwrite());
        supportingFiles.add(new SupportingFile("manifest.mustache", projectFolder, "AndroidManifest.xml").doNotOverwrite());
        supportingFiles.add(new SupportingFile("travis.mustache", "", ".travis.yml"));
        supportingFiles.add(new SupportingFile("ApiClient.mustache", invokerFolder, "ApiClient.java"));
        supportingFiles.add(new SupportingFile("ServerConfiguration.mustache", invokerFolder, "ServerConfiguration.java"));
        supportingFiles.add(new SupportingFile("ServerVariable.mustache", invokerFolder, "ServerVariable.java"));
        supportingFiles.add(new SupportingFile("maven.yml.mustache", ".github/workflows", "maven.yml"));
        if (dynamicOperations) {
            supportingFiles.add(new SupportingFile("openapi.mustache", projectFolder + "/resources/openapi", "openapi.yaml"));
            supportingFiles.add(new SupportingFile("apiOperation.mustache", invokerFolder, "ApiOperation.java"));
        } else {
            supportingFiles.add(new SupportingFile("openapi.mustache", "api", "openapi.yaml"));
        }

        // helper for client library that allow to parse/format java.time.OffsetDateTime or org.threeten.bp.OffsetDateTime
        if (additionalProperties.containsKey("jsr310") && (libWebClient || libVertx || libRestTemplate || libRestEasy
                || libMicroprofile || libJersey2 || libJersey3 || libApache || libRestClient)) {
            supportingFiles.add(new SupportingFile("JavaTimeFormatter.mustache", invokerFolder, "JavaTimeFormatter.java"));
        }

        if (!(libRestTemplate || libRestAssured || libNative || libMicroprofile)) {
            supportingFiles.add(new SupportingFile("StringUtil.mustache", invokerFolder, "StringUtil.java"));
        }

        // google-api-client doesn't use the OpenAPI auth, because it uses Google Credential directly (HttpRequestInitializer)
        if (!(libGoogleApiClient || libRestAssured || libNative || libMicroprofile)) {
            supportingFiles.add(new SupportingFile("auth/HttpBasicAuth.mustache", authFolder, "HttpBasicAuth.java"));
            supportingFiles.add(new SupportingFile("auth/HttpBearerAuth.mustache", authFolder, "HttpBearerAuth.java"));
            supportingFiles.add(new SupportingFile("auth/ApiKeyAuth.mustache", authFolder, "ApiKeyAuth.java"));
            if ((libOkHttpGson || libOkHttp) && withAWSV4Signature) {
                supportingFiles.add(new SupportingFile("auth/AWS4Auth.mustache", authFolder, "AWS4Auth.java"));
            }
        }

        supportingFiles.add(new SupportingFile("gradlew.mustache", "", "gradlew"));
        supportingFiles.add(new SupportingFile("gradlew.bat.mustache", "", "gradlew.bat"));
        supportingFiles.add(new SupportingFile("gradle-wrapper.properties.mustache",
                gradleWrapperPackage.replace(".", File.separator), "gradle-wrapper.properties"));
        supportingFiles.add(new SupportingFile("gradle-wrapper.jar",
                gradleWrapperPackage.replace(".", File.separator), "gradle-wrapper.jar"));
        supportingFiles.add(new SupportingFile("git_push.sh.mustache", "", "git_push.sh"));
        supportingFiles.add(new SupportingFile("gitignore.mustache", "", ".gitignore"));

        if (performBeanValidation) {
            supportingFiles.add(new SupportingFile("BeanValidationException.mustache", invokerFolder,
                    "BeanValidationException.java"));
        }

        convertPropertyToStringAndWriteBack(CodegenConstants.SERIALIZATION_LIBRARY, this::setSerializationLibrary);
        validateUseRecords();

        //TODO: add auto-generated doc to feign
        if (libFeign) {
            modelDocTemplateFiles.remove("model_doc.mustache");
            apiDocTemplateFiles.remove("api_doc.mustache");
            //Templates to decode response headers
            supportingFiles.add(new SupportingFile("model/ApiResponse.mustache", modelsFolder, "ApiResponse.java"));

            // TODO remove "file" from reserved word list as feign client doesn't support using `baseName`
            // as the parameter name yet
            reservedWords.remove("file");
        }

        if (!(libFeign || libRestTemplate || libRetrofit2 || libGoogleApiClient || libRestAssured || libWebClient
                || libMicroprofile || libRestClient)) {
            supportingFiles.add(new SupportingFile("apiException.mustache", invokerFolder, "ApiException.java"));
            supportingFiles.add(new SupportingFile("Configuration.mustache", invokerFolder, "Configuration.java"));
            supportingFiles.add(new SupportingFile("Pair.mustache", invokerFolder, "Pair.java"));
        }

        if (!(libFeign || libRestTemplate || libRetrofit2 || libGoogleApiClient || libRestAssured || libNative || libMicroprofile)) {
            supportingFiles.add(new SupportingFile("auth/Authentication.mustache", authFolder, "Authentication.java"));
        }

        if (libApache || libRestTemplate) {
            supportingFiles.add(new SupportingFile("BaseApi.mustache", invokerFolder, "BaseApi.java"));
        }

        if (libFeign) {
            if (getSerializationLibrary() == null) {
                LOGGER.info("No serializationLibrary configured, using '{}' as fallback", SERIALIZATION_LIBRARY_JACKSON);
                setSerializationLibrary(SERIALIZATION_LIBRARY_JACKSON);
            }
            if (SERIALIZATION_LIBRARY_JACKSON.equals(getSerializationLibrary())) {
                supportingFiles.add(new SupportingFile("ApiResponseDecoder.mustache", invokerFolder, "ApiResponseDecoder.java"));
                supportingFiles.add(new SupportingFile("ParamExpander.mustache", invokerFolder, "ParamExpander.java"));
            }
            supportingFiles.add(new SupportingFile("EncodingUtils.mustache", invokerFolder, "EncodingUtils.java"));

            // Composed schemas can have the 'additionalProperties' keyword, as specified in JSON schema.
            // In principle, this should be enabled by default for all code generators. However due to limitations
            // in other code generators, support needs to be enabled on a case-by-case basis.
            // The flag below should be set for all Java libraries, but the templates need to be ported
            // one by one for each library.
            supportsAdditionalPropertiesWithComposedSchema = true;
        } else if (libOkHttpGson || libOkHttp) {
            // the "okhttp-gson" and "okhttp" library templates require "ApiCallback.mustache" for async call
            supportingFiles.add(new SupportingFile("ApiCallback.mustache", invokerFolder, "ApiCallback.java"));
            supportingFiles.add(new SupportingFile("ApiResponse.mustache", invokerFolder, "ApiResponse.java"));
            supportingFiles.add(new SupportingFile("JSON.mustache", invokerFolder, "JSON.java"));
            supportingFiles.add(new SupportingFile("ProgressRequestBody.mustache", invokerFolder, "ProgressRequestBody.java"));
            supportingFiles.add(new SupportingFile("ProgressResponseBody.mustache", invokerFolder, "ProgressResponseBody.java"));
            supportingFiles.add(new SupportingFile("GzipRequestInterceptor.mustache", invokerFolder, "GzipRequestInterceptor.java"));
            supportingFiles.add(new SupportingFile("AbstractOpenApiSchema.mustache", modelsFolder, "AbstractOpenApiSchema.java"));

            // NOTE: below moved to postProcessOperationsWithModels
            //supportingFiles.add(new SupportingFile("auth/OAuthOkHttpClient.mustache", authFolder, "OAuthOkHttpClient.java"));
            //supportingFiles.add(new SupportingFile("auth/RetryingOAuth.mustache", authFolder, "RetryingOAuth.java"));

            // "okhttp-gson" is Gson-only by definition; "okhttp" drives Gson, Jackson and JSON-B from
            // the same templates, so it must keep whatever serializationLibrary the user asked for.
            if (libOkHttpGson) {
                forceSerializationLibrary(SERIALIZATION_LIBRARY_GSON);
            }

            // Composed schemas can have the 'additionalProperties' keyword, as specified in JSON schema.
            // In principle, this should be enabled by default for all code generators. However due to limitations
            // in other code generators, support needs to be enabled on a case-by-case basis.
            // The flag below should be set for all Java libraries, but the templates need to be ported
            // one by one for each library.
            supportsAdditionalPropertiesWithComposedSchema = true;
        } else if (libRetrofit2) {
            supportingFiles.add(new SupportingFile("auth/OAuthOkHttpClient.mustache", authFolder, "OAuthOkHttpClient.java"));
            supportingFiles.add(new SupportingFile("CollectionFormats.mustache", invokerFolder, "CollectionFormats.java"));
            if (SERIALIZATION_LIBRARY_JACKSON.equals(getSerializationLibrary())) {
                supportingFiles.add(new SupportingFile("JSON_jackson.mustache", invokerFolder, "JSON.java"));
            } else if (!usePlayWS) {
                supportingFiles.add(new SupportingFile("JSON.mustache", invokerFolder, "JSON.java"));
            }
        } else if (libJersey2) {
            additionalProperties.put("jersey2", true);
            supportingFiles.add(new SupportingFile("JSON.mustache", invokerFolder, "JSON.java"));
            supportingFiles.add(new SupportingFile("ApiResponse.mustache", invokerFolder, "ApiResponse.java"));
            if (ProcessUtils.hasHttpSignatureMethods(openAPI)) {
                supportingFiles.add(new SupportingFile("auth/HttpSignatureAuth.mustache", authFolder, "HttpSignatureAuth.java"));
            }
            supportingFiles.add(new SupportingFile("AbstractOpenApiSchema.mustache", modelsFolder, "AbstractOpenApiSchema.java"));
            forceSerializationLibrary(SERIALIZATION_LIBRARY_JACKSON);

            // Composed schemas can have the 'additionalProperties' keyword, as specified in JSON schema.
            // In principle, this should be enabled by default for all code generators. However due to limitations
            // in other code generators, support needs to be enabled on a case-by-case basis.
            // The flag below should be set for all Java libraries, but the templates need to be ported
            // one by one for each library.
            supportsAdditionalPropertiesWithComposedSchema = true;
            if (useJakartaEe) {
                LOGGER.warn("Jersey 2 is not compatible with Jakarta EE. Please use Jersey 3 or set {} to false.", USE_JAKARTA_EE);
            }
        } else if (libJersey3) {
            additionalProperties.put("jersey3", true);
            supportingFiles.add(new SupportingFile("JSON.mustache", invokerFolder, "JSON.java"));
            supportingFiles.add(new SupportingFile("ApiResponse.mustache", invokerFolder, "ApiResponse.java"));
            if (ProcessUtils.hasHttpSignatureMethods(openAPI)) {
                supportingFiles.add(new SupportingFile("auth/HttpSignatureAuth.mustache", authFolder, "HttpSignatureAuth.java"));
            }
            supportingFiles.add(new SupportingFile("AbstractOpenApiSchema.mustache", modelsFolder, "AbstractOpenApiSchema.java"));
            forceSerializationLibrary(SERIALIZATION_LIBRARY_JACKSON);

            // Composed schemas can have the 'additionalProperties' keyword, as specified in JSON schema.
            // In principle, this should be enabled by default for all code generators. However due to limitations
            // in other code generators, support needs to be enabled on a case-by-case basis.
            // The flag below should be set for all Java libraries, but the templates need to be ported
            // one by one for each library.
            supportsAdditionalPropertiesWithComposedSchema = true;
            setUseJakartaEe(true);
            applyJakartaPackage();
        } else if (libNative) {
            supportingFiles.add(new SupportingFile("ApiResponse.mustache", invokerFolder, "ApiResponse.java"));
            supportingFiles.add(new SupportingFile("JSON.mustache", invokerFolder, "JSON.java"));
            supportingFiles.add(new SupportingFile("AbstractOpenApiSchema.mustache", modelsFolder, "AbstractOpenApiSchema.java"));
            forceSerializationLibrary(SERIALIZATION_LIBRARY_JACKSON);

            // Composed schemas can have the 'additionalProperties' keyword, as specified in JSON schema.
            // In principle, this should be enabled by default for all code generators. However due to limitations
            // in other code generators, support needs to be enabled on a case-by-case basis.
            // The flag below should be set for all Java libraries, but the templates need to be ported
            // one by one for each library.
            supportsAdditionalPropertiesWithComposedSchema = true;
        } else if (libRestEasy) {
            supportingFiles.add(new SupportingFile("JSON.mustache", invokerFolder, "JSON.java"));
            forceSerializationLibrary(SERIALIZATION_LIBRARY_JACKSON);
        } else if (libRestTemplate) {
            forceSerializationLibrary(SERIALIZATION_LIBRARY_JACKSON);
            supportingFiles.add(new SupportingFile("auth/Authentication.mustache", authFolder, "Authentication.java"));

            // Composed schemas can have the 'additionalProperties' keyword, as specified in JSON schema.
            // In principle, this should be enabled by default for all code generators. However due to limitations
            // in other code generators, support needs to be enabled on a case-by-case basis.
            // The flag below should be set for all Java libraries, but the templates need to be ported
            // one by one for each library.
            supportsAdditionalPropertiesWithComposedSchema = true;
        } else if (libWebClient) {
            supportingFiles.add(new SupportingFile("ExceptionProvider.mustache", invokerFolder, "ExceptionProvider.java"));
            forceSerializationLibrary(SERIALIZATION_LIBRARY_JACKSON);

            // Composed schemas can have the 'additionalProperties' keyword, as specified in JSON schema.
            // In principle, this should be enabled by default for all code generators. However due to limitations
            // in other code generators, support needs to be enabled on a case-by-case basis.
            // The flag below should be set for all Java libraries, but the templates need to be ported
            // one by one for each library.
            supportsAdditionalPropertiesWithComposedSchema = true;
        } else if (libRestClient) {
            supportingFiles.add(new SupportingFile("ExceptionProvider.mustache", invokerFolder, "ExceptionProvider.java"));
            forceSerializationLibrary(SERIALIZATION_LIBRARY_JACKSON);
            applyJakartaPackage();

            // Composed schemas can have the 'additionalProperties' keyword, as specified in JSON schema.
            // In principle, this should be enabled by default for all code generators. However due to limitations
            // in other code generators, support needs to be enabled on a case-by-case basis.
            // The flag below should be set for all Java libraries, but the templates need to be ported
            // one by one for each library.
            supportsAdditionalPropertiesWithComposedSchema = true;
        } else if (libVertx) {
            typeMapping.put("file", "AsyncFile");
            importMapping.put("AsyncFile", "io.vertx.core.file.AsyncFile");
            forceSerializationLibrary(SERIALIZATION_LIBRARY_JACKSON);
            apiTemplateFiles.put("apiImpl.mustache", "Impl.java");
            apiTemplateFiles.put("rxApiImpl.mustache", ".java");
            supportingFiles.remove(new SupportingFile("manifest.mustache", projectFolder, "AndroidManifest.xml"));
        } else if (libGoogleApiClient) {
            forceSerializationLibrary(SERIALIZATION_LIBRARY_JACKSON);
        } else if (libRestAssured) {
            if (getSerializationLibrary() == null) {
                LOGGER.info("No serializationLibrary configured, using '{}' as fallback", SERIALIZATION_LIBRARY_GSON);
                setSerializationLibrary(SERIALIZATION_LIBRARY_GSON);
            }
            if (SERIALIZATION_LIBRARY_JACKSON.equals(getSerializationLibrary())) {
                supportingFiles.add(new SupportingFile("JacksonObjectMapper.mustache", invokerFolder, "JacksonObjectMapper.java"));
            } else if (SERIALIZATION_LIBRARY_GSON.equals(getSerializationLibrary())) {
                supportingFiles.add(new SupportingFile("JSON.mustache", invokerFolder, "JSON.java"));
                supportingFiles.add(new SupportingFile("GsonObjectMapper.mustache", invokerFolder, "GsonObjectMapper.java"));
            }
            supportingFiles.add(new SupportingFile("Oper.mustache", apiFolder, "Oper.java"));
            additionalProperties.put("convert", new CaseFormatLambda(LOWER_CAMEL, UPPER_UNDERSCORE));
            apiTemplateFiles.put("api.mustache", ".java");
            supportingFiles.add(new SupportingFile("ResponseSpecBuilders.mustache", invokerFolder, "ResponseSpecBuilders.java"));
        } else if (libMicroprofile) {
            supportingFiles.clear(); // Don't need extra files provided by Java Codegen
            String apiExceptionFolder = (sourceFolder + File.separator + apiPackage().replace('.', File.separatorChar)).replace('/', File.separatorChar);
            String pomTemplate = mpRestClientVersions.get(microprofileRestClientVersion).pomTemplate;
            supportingFiles.add(new SupportingFile(pomTemplate, "", "pom.xml"));
            supportingFiles.add(new SupportingFile("README.mustache", "", "README.md"));
            supportingFiles.add(new SupportingFile("api_exception.mustache", apiExceptionFolder, "ApiException.java"));
            supportingFiles.add(new SupportingFile("api_exception_mapper.mustache", apiExceptionFolder, "ApiExceptionMapper.java"));
            if (getSerializationLibrary() == null) {
                LOGGER.info("No serializationLibrary configured, using '{}' as fallback", SERIALIZATION_LIBRARY_JSONB);
                setSerializationLibrary(SERIALIZATION_LIBRARY_JSONB);
            } else if (getSerializationLibrary().equals(SERIALIZATION_LIBRARY_GSON)) {
                forceSerializationLibrary(SERIALIZATION_LIBRARY_JSONB);
            }

            // currently not supported for Microprofile (neither for Jackson nor JSON-B)
            openApiNullable = false;
            additionalProperties.put(OPENAPI_NULLABLE, false);

            if (microprofileFramework.equals(MICROPROFILE_KUMULUZEE)) {
                supportingFiles.add(new SupportingFile("kumuluzee.pom.mustache", "", "pom.xml"));
                supportingFiles.add(new SupportingFile("kumuluzee.config.yaml.mustache", "src/main/resources", "config.yaml"));
                supportingFiles.add(new SupportingFile("kumuluzee.beans.xml.mustache", "src/main/resources/META-INF", "beans.xml"));
            }

            if ("3.0".equals(microprofileRestClientVersion)) {
                additionalProperties.put("microprofile3", true);
                if (getSerializationLibrary().equals(SERIALIZATION_LIBRARY_JSONB)) {
                    additionalProperties.put("jsonbPolymorphism", true);
                }
            }

            if (getSerializationLibrary().equals(SERIALIZATION_LIBRARY_JACKSON)) {
                // Composed schemas can have the 'additionalProperties' keyword, as specified in JSON schema.
                // In principle, this should be enabled by default for all code generators. However due to limitations
                // in other code generators, support needs to be enabled on a case-by-case basis.
                // The flag below should be set for all Java libraries, but the templates need to be ported
                // one by one for each library.
                supportsAdditionalPropertiesWithComposedSchema = true;
            }
        } else if (libApache) {
            forceSerializationLibrary(SERIALIZATION_LIBRARY_JACKSON);
        } else {
            LOGGER.error("Unknown library option (-l/--library): {}", getLibrary());
        }
        if (useJspecify) {
            applyJspecify();
        }

        if (usePlayWS) {
            // remove unsupported auth
            Iterator<SupportingFile> iter = supportingFiles.iterator();
            while (iter.hasNext()) {
                SupportingFile sf = iter.next();
                if (sf.getTemplateFile().startsWith("auth/")) {
                    iter.remove();
                }
            }

            apiTemplateFiles.remove("api.mustache");
            apiTemplateFiles.put("play26/api.mustache", ".java");

            supportingFiles.add(new SupportingFile("play26/ApiClient.mustache", invokerFolder, "ApiClient.java"));
            supportingFiles.add(new SupportingFile("play26/Play26CallFactory.mustache", invokerFolder, "Play26CallFactory.java"));
            supportingFiles.add(new SupportingFile("play26/Play26CallAdapterFactory.mustache", invokerFolder,
                    "Play26CallAdapterFactory.java"));

            supportingFiles.add(new SupportingFile("play-common/auth/ApiKeyAuth.mustache", authFolder, "ApiKeyAuth.java"));
            supportingFiles.add(new SupportingFile("auth/Authentication.mustache", authFolder, "Authentication.java"));
            supportingFiles.add(new SupportingFile("Pair.mustache", invokerFolder, "Pair.java"));

            forceSerializationLibrary(SERIALIZATION_LIBRARY_JACKSON);
        }

        if (getSerializationLibrary() == null) {
            LOGGER.info("No serializationLibrary configured, using '{}' as fallback", SERIALIZATION_LIBRARY_GSON);
            setSerializationLibrary(SERIALIZATION_LIBRARY_GSON);
        }
        switch (getSerializationLibrary()) {
            case SERIALIZATION_LIBRARY_JACKSON:
                additionalProperties.put(SERIALIZATION_LIBRARY_JACKSON, "true");
                additionalProperties.remove(SERIALIZATION_LIBRARY_GSON);
                additionalProperties.remove(SERIALIZATION_LIBRARY_JSONB);
                supportingFiles.add(new SupportingFile("RFC3339DateFormat.mustache", invokerFolder, "RFC3339DateFormat.java"));
                if (!useJackson3 || libNative || libApache || libJersey3 || libOkHttp || libMicroprofile || libRestTemplate || libWebClient) {
                    supportingFiles.add(new SupportingFile("RFC3339InstantDeserializer.mustache", invokerFolder, "RFC3339InstantDeserializer.java"));
                    supportingFiles.add(new SupportingFile("RFC3339JavaTimeModule.mustache", invokerFolder, "RFC3339JavaTimeModule.java"));
                }
                break;
            case SERIALIZATION_LIBRARY_GSON:
                additionalProperties.put(SERIALIZATION_LIBRARY_GSON, "true");
                additionalProperties.remove(SERIALIZATION_LIBRARY_JACKSON);
                additionalProperties.remove(SERIALIZATION_LIBRARY_JSONB);
                break;
            case SERIALIZATION_LIBRARY_JSONB:
                additionalProperties.put(SERIALIZATION_LIBRARY_JSONB, "true");
                additionalProperties.remove(SERIALIZATION_LIBRARY_JACKSON);
                additionalProperties.remove(SERIALIZATION_LIBRARY_GSON);
                break;
            default:
                additionalProperties.remove(SERIALIZATION_LIBRARY_JACKSON);
                additionalProperties.remove(SERIALIZATION_LIBRARY_GSON);
                additionalProperties.remove(SERIALIZATION_LIBRARY_JSONB);
                break;
        }

        if (libOkHttp) {
            // `defaultToEmptyContainer` is a RULE STRING, not a boolean, but nothing validates it:
            // DefaultCodegen parses the value and merely LOGs unrecognised tokens, then sets the
            // defaultToEmptyContainer flag to true unconditionally. So `defaultToEmptyContainer=true`
            // - the spelling every other boolean option in the generator uses - matches no rule, and
            // the result is silently the OPPOSITE of the option's documented effect: containers end
            // up defaulting to null. Fail fast instead of generating misleading code. Validating it
            // for every generator belongs upstream in DefaultCodegen; this is gated to okhttp.
            Object emptyContainerRule = additionalProperties.get(CodegenConstants.DEFAULT_TO_EMPTY_CONTAINER);
            if (emptyContainerRule instanceof String && !StringUtils.isBlank((String) emptyContainerRule)) {
                for (String rule : ((String) emptyContainerRule).split("\\|")) {
                    String containerType = rule.replaceAll("^\\?|\\?$", "");
                    if (!"array".equalsIgnoreCase(containerType) && !"map".equalsIgnoreCase(containerType)) {
                        throw new IllegalArgumentException(String.format(Locale.ROOT,
                                "Invalid %s value '%s': '%s' is not a container type. This option takes "
                                        + "'|'-separated rules over 'array' and 'map', each optionally "
                                        + "prefixed with '?' (nullable) and/or suffixed with '?' (optional), "
                                        + "e.g. 'array|map' or '?array?|map'. It is not a boolean - passing "
                                        + "'true' silently makes containers default to null instead.",
                                CodegenConstants.DEFAULT_TO_EMPTY_CONTAINER, emptyContainerRule, rule));
                    }
                }
            }
            // The okhttp templates emit Gson, Jackson or JSON-B from one source, so they need the
            // resolved serialization library as three mutually exclusive mustache flags. This must run
            // after the switch above, which is where getSerializationLibrary() becomes authoritative.
            additionalProperties.put("isGson", SERIALIZATION_LIBRARY_GSON.equals(getSerializationLibrary()));
            additionalProperties.put("isJackson", SERIALIZATION_LIBRARY_JACKSON.equals(getSerializationLibrary()));
            additionalProperties.put("isJsonb", SERIALIZATION_LIBRARY_JSONB.equals(getSerializationLibrary()));
            // The okhttp templates never wrap fields in JsonNullable, so openApiNullable would only
            // emit dead equalsNullable/hashCodeNullable helpers, unused imports and (for JSON-B) an
            // unresolvable jackson-databind-nullable reference. Force it off for every serialization
            // library rather than pretending the absent-vs-explicit-null distinction is supported.
            openApiNullable = false;
            additionalProperties.put(OPENAPI_NULLABLE, false);
        }

        if (isLibrary(FEIGN)) {
            additionalProperties.put("feign-okhttp", "true");
        } else if (isLibrary(FEIGN_HC5)) {
            additionalProperties.put("feign-hc5", "true");
            // Only fall back to the built-in "feign" template directory when the user has not
            // provided a custom template directory.  super.processOpts() already wrote any
            // user-supplied templateDir back into additionalProperties, so checking for the
            // key's presence reliably distinguishes "user provided" from "not provided".
            if (!additionalProperties.containsKey(CodegenConstants.TEMPLATE_DIR)) {
                setTemplateDir(FEIGN);
            }
            setLibrary(FEIGN);
        }

        // authentication related files
        // has OAuth defined
        if (ProcessUtils.hasOAuthMethods(openAPI)) {
            // for okhttp-gson (default), check to see if OAuth is defined and included OAuth-related files accordingly
            if (libOkHttpGson) {
                supportingFiles.add(new SupportingFile("auth/OAuthOkHttpClient.mustache", authFolder, "OAuthOkHttpClient.java"));
                supportingFiles.add(new SupportingFile("auth/RetryingOAuth.mustache", authFolder, "RetryingOAuth.java"));
            } else if (libOkHttp) {
                // okhttp's RetryingOAuth is self-contained (it embeds TokenRequestBuilder and talks to
                // OkHttp directly), so it needs neither OAuthOkHttpClient nor the Apache Oltu dependency.
                supportingFiles.add(new SupportingFile("auth/RetryingOAuth.mustache", authFolder, "RetryingOAuth.java"));
            }

            // google-api-client doesn't use the OpenAPI auth, because it uses Google Credential directly (HttpRequestInitializer)
            if (!(libGoogleApiClient || libRestAssured || usePlayWS || libNative || libMicroprofile)) {
                supportingFiles.add(new SupportingFile("auth/OAuth.mustache", authFolder, "OAuth.java"));
                supportingFiles.add(new SupportingFile("auth/OAuthFlow.mustache", authFolder, "OAuthFlow.java"));
            }

            // Add OauthPasswordGrant.java and OauthClientCredentialsGrant.java for feign library
            if (libFeign) {
                supportingFiles.add(new SupportingFile("auth/DefaultApi20Impl.mustache", authFolder, "DefaultApi20Impl.java"));
                supportingFiles.add(new SupportingFile("auth/OauthPasswordGrant.mustache", authFolder, "OauthPasswordGrant.java"));
                supportingFiles.add(new SupportingFile("auth/OauthClientCredentialsGrant.mustache", authFolder, "OauthClientCredentialsGrant.java"));
                supportingFiles.add(new SupportingFile("auth/ApiErrorDecoder.mustache", authFolder, "ApiErrorDecoder.java"));
            }
        }
    }

    @Override
    protected boolean isRecordsSupported() {
        return isLibrary(RESTCLIENT) || isLibrary(WEBCLIENT) || isLibrary(RESTTEMPLATE)
                || isLibrary(NATIVE) || isLibrary(JERSEY2) || isLibrary(JERSEY3) || isLibrary(APACHE);
    }

    private void validateUseRecords() {
        if (!useRecords) {
            return;
        }
        String unsupportedReason = unsupportedRecordsReason();
        if (unsupportedReason != null) {
            LOGGER.warn("{} with library '{}'. Ignoring {} (supported libraries: {}).",
                    unsupportedReason, getLibrary(), USE_RECORDS, RESTCLIENT + ", " + WEBCLIENT + ", " + RESTTEMPLATE + ", " + NATIVE + ", " + JERSEY2 + ", " + JERSEY3 + ", " + APACHE);
            setUseRecords(false);
            writePropertyBack(USE_RECORDS, false);
            return;
        }
        if (withXml) {
            throw new IllegalArgumentException(USE_RECORDS + " cannot be combined with " + WITH_XML);
        }
        if (additionalModelTypeAnnotations.stream().anyMatch(a -> a.trim().startsWith("@lombok."))) {
            throw new IllegalArgumentException(USE_RECORDS + " cannot be combined with Lombok annotations in "
                    + ADDITIONAL_MODEL_TYPE_ANNOTATIONS);
        }
        if (useReflectionEqualsHashCode) {
            throw new IllegalArgumentException(USE_RECORDS + " cannot be combined with " + USE_REFLECTION_EQUALS_HASHCODE);
        }
        if (parcelableModel) {
            throw new IllegalArgumentException(USE_RECORDS + " cannot be combined with " + PARCELABLE_MODEL);
        }
        if (!supportsRecordUrlQuery() && Boolean.TRUE.equals(additionalProperties.get(SUPPORT_URL_QUERY))) {
            throw new IllegalArgumentException(USE_RECORDS + " cannot be combined with " + SUPPORT_URL_QUERY
                    + " outside the " + NATIVE + " and " + APACHE + " libraries");
        }
        if (generateBuilders) {
            throw new IllegalArgumentException(USE_RECORDS + " cannot be combined with " + GENERATE_BUILDERS);
        }
        if (serializationLibrary != null && !SERIALIZATION_LIBRARY_JACKSON.equals(serializationLibrary)) {
            throw new IllegalArgumentException(USE_RECORDS + " requires " + SERIALIZATION_LIBRARY + "=jackson");
        }
    }

    @Override
    protected String reasonForRecordModel(CodegenModel cm) {
        if (taggedOneOfVariants.contains(cm.classname)) {
            return "it is a variant of a tagged oneOf interface";
        }
        return null;
    }

    @Override
    protected String reasonForRecordParent(CodegenModel cm) {
        if (isLibrary(APACHE) && cm.parentSchema == null && cm.parentModel == null
                && !cm.isArray && StringUtils.isNotEmpty(cm.additionalPropertiesType)) {
            // Apache HttpClient classes use a map superclass for additional properties. Records use a component.
            return null;
        }
        return super.reasonForRecordParent(cm);
    }

    @Override
    protected String reasonForRecordFamilyMember(CodegenModel cm) {
        return "the " + getLibrary() + " library generates inheritance families as classes";
    }

    @Override
    protected String reasonForAdditionalProperties(CodegenModel cm) {
        return null; // the supported libraries ship Jackson 2.18 or later
    }

    @Override
    protected Set<String> annotationsWrittenOnComponent(CodegenModel cm, CodegenProperty cp) {
        Set<String> written = super.annotationsWrittenOnComponent(cm, cp);
        written.add("JsonInclude");
        if (cp.vendorExtensions.containsKey("jacksonPropertyDescription")) {
            written.add("JsonPropertyDescription");
        }
        if (!cp.required || cp.isNullable) {
            written.add("Nullable");
        } else if (!useJspecify) {
            written.add("Nonnull");
        }
        if (getAnnotationLibrary() == AnnotationLibrary.SWAGGER2) {
            written.add("Schema");
        }
        return written;
    }

    /**
     * Class names of the non-nullable oneOf and anyOf models, filled before the record decision. The wrapper's
     * Jackson {@code getNullValue} throws for these only, so a record component of such a type cannot be absent.
     */
    private final Set<String> nullRejectingWrapperNames = new HashSet<>();

    /** True when the library's oneOf/anyOf wrapper throws from getNullValue when not nullable (native, jersey2 and jersey3: libraries/native/, libraries/jersey2/ and libraries/jersey3/ oneof_model.mustache, anyof_model.mustache). */
    private boolean wrapperRejectsNull() {
        return isLibrary(NATIVE) || isLibrary(JERSEY2) || isLibrary(JERSEY3);
    }

    private boolean supportsRecordUrlQuery() {
        return isLibrary(NATIVE) || isLibrary(APACHE);
    }

    @Override
    protected String reasonForRecordComponent(CodegenModel cm, CodegenProperty cp) {
        if (wrapperRejectsNull() && !cp.isContainer && cp.complexType != null && nullRejectingWrapperNames.contains(cp.complexType)) {
            // the native wrapper's deserializer throws from getNullValue, and a record constructor gets null for an absent component
            return "its component " + cp.name + " is a non-nullable oneOf/anyOf model, whose deserializer rejects null";
        }
        if (supportsRecordUrlQuery() && Boolean.TRUE.equals(additionalProperties.get(SUPPORT_URL_QUERY))
                && "toUrlQueryString".equals(cp.name)) {
            return "its component accessor clashes with toUrlQueryString()";
        }
        return null;
    }

    @Override
    protected void decorateRecord(CodegenModel cm) {
        if (isLibrary(APACHE)) {
            cm.parent = null;
        }
        if (supportsRecordUrlQuery()) {
            // A native or Apache HttpClient record has no inherited properties. Render its query string from the decorated components.
            cm.allVars = cm.vars;
            for (CodegenProperty cp : cm.vars) {
                cp.vendorExtensions.put("x-is-record-component", true);
            }
        }
    }

    @Override
    protected String recordInitialValue(CodegenProperty cp) {
        if (Boolean.TRUE.equals(cp.vendorExtensions.get(X_IS_JACKSON_OPTIONAL_NULLABLE))) {
            String initializer = (!cp.isContainer || isLibrary(JERSEY3)) && StringUtils.isNotEmpty(cp.defaultValue)
                    ? "of(" + cp.defaultValue + ")" : "undefined()";
            return "JsonNullable.<" + cp.datatypeWithEnum + ">" + initializer;
        }
        return StringUtils.defaultIfEmpty(cp.defaultValue, null);
    }

    @Override
    public OperationsMap postProcessOperationsWithModels(OperationsMap objs, List<ModelMap> allModels) {
        super.postProcessOperationsWithModels(objs, allModels);

        if (isLibrary(FEIGN) && jackson && objs.getOperations() != null) {
            for (CodegenOperation operation : objs.getOperations().getOperation()) {
                if (operation.allParams.stream().anyMatch(p -> p.isHeaderParam && p.headerIsJsonMimeType)) {
                    additionalProperties.put("hasFeignJsonHeader", true);
                    if (operation.allParams.stream().anyMatch(p -> p.isHeaderParam && p.headerIsJsonMimeType && p.isArray)) {
                        additionalProperties.put("hasFeignJsonHeaderArrays", true);
                    }
                }
            }
        }

        if (useRecords && objs.getOperations() != null) {
            Map<String, CodegenModel> models = ModelMap.toCodegenModelMap(allModels);
            for (CodegenOperation op : objs.getOperations().getOperation()) {
                for (CodegenParameter param : op.queryParams) {
                    if (param.isExplode && param.getHasVars()) {
                        CodegenModel model = models.get(param.dataType);
                        if (model != null && Boolean.TRUE.equals(model.vendorExtensions.get("x-is-record"))) {
                            // Use the record's component names and JsonNullable decisions for the query values.
                            param.vendorExtensions.put("x-is-record", true);
                            param.vars = model.vars;
                        }
                    }
                }
            }
        }

        if (this.getSingleRequestParameter() && (isLibrary(JERSEY2) || isLibrary(JERSEY3) || isLibrary(OKHTTP_GSON) || isLibrary(OKHTTP) || isLibrary(NATIVE))) {
            // loop through operations to set x-group-parameters extension to true if useSingleRequestParameter option is enabled
            OperationMap operations = objs.getOperations();
            if (operations != null) {
                List<CodegenOperation> ops = operations.getOperation();
                for (CodegenOperation operation : ops) {
                    if (!operation.vendorExtensions.containsKey("x-group-parameters")) {
                        operation.vendorExtensions.put("x-group-parameters", true);
                    }
                }
            }
        }

        if (isLibrary(RETROFIT_2)) {
            OperationMap operations = objs.getOperations();
            if (operations != null) {
                List<CodegenOperation> ops = operations.getOperation();
                for (CodegenOperation operation : ops) {
                    if (operation.hasConsumes == Boolean.TRUE) {
                        if (isMultipartType(operation.consumes)) {
                            operation.isMultipart = Boolean.TRUE;
                        } else {
                            operation.prioritizedContentTypes = prioritizeContentTypes(operation.consumes);
                        }
                    }

                    if (StringUtils.isNotEmpty(operation.path) && operation.path.startsWith("/")) {
                        operation.path = operation.path.substring(1);
                    }

                    // sorting operation parameters to make sure path params are parsed before query params
                    if (operation.allParams != null) {
                        sort(operation.allParams, new Comparator<CodegenParameter>() {
                            @Override
                            public int compare(CodegenParameter one, CodegenParameter another) {
                                if (one.isPathParam && another.isQueryParam) {
                                    return -1;
                                }
                                if (one.isQueryParam && another.isPathParam) {
                                    return 1;
                                }
                                return 0;
                            }
                        });

                        // Retrofit2 has no annotation for cookie parameters, so they cannot be
                        // expressed in the interface method signature. Drop them so the generated
                        // interface (and its Javadoc) only references parameters that are actually
                        // rendered; otherwise the parameter separator logic would emit a dangling
                        // comma for the omitted parameter.
                        operation.allParams.removeIf(param -> param.isCookieParam);
                    }
                }
            }
        }

        // camelize path variables for Feign client
        if (isLibrary(FEIGN) || isLibrary(FEIGN_HC5)) {
            OperationMap operations = objs.getOperations();
            List<CodegenOperation> operationList = operations.getOperation();
            Pattern methodPattern = Pattern.compile("^(.*):([^:]*)$");
            for (CodegenOperation op : operationList) {
                String path = op.path;
                String method = "";

                // if a custom method is found at the end of the path, cut it off for later
                Matcher m = methodPattern.matcher(path);
                if (m.find()) {
                    path = m.group(1);
                    method = m.group(2);
                }

                String[] items = path.split("/", -1);

                for (int i = 0; i < items.length; ++i) {
                    if (items[i].matches("^\\{(.*)\\}$")) { // wrap in {}
                        // camelize path variable
                        items[i] = "{" + camelize(items[i].substring(1, items[i].length() - 1), LOWERCASE_FIRST_LETTER) + "}";
                    }
                }
                op.path = StringUtils.join(items, "/");
                // Replace the custom method on the path if one was found earlier
                if (!method.isEmpty()) {
                    op.path += ":" + method;
                }
            }
        }

        if (isLibrary(NATIVE) || isLibrary(APACHE)) {
            OperationMap operations = objs.getOperations();
            List<CodegenOperation> operationList = operations.getOperation();
            for (CodegenOperation op : operationList) {
                // add extension to indicate content type is `text/plain` and the response type is `String`
                if ("String".equals(op.returnType) && op.producesTextPlain()) {
                    op.vendorExtensions.put("x-java-text-plain-string", true);
                }
            }
        }

        if (isLibrary(MICROPROFILE)) {
            objs = AbstractJavaJAXRSServerCodegen.jaxrsPostProcessOperations(objs);
            if (configKeyFromClassName) {
                Map<String, Object> operations = (Map<String, Object>) objs.get("operations");
                String configKeyFromClassName = operations.get("classname")
                        .toString()
                        .replaceFirst("Api", "")
                        .toLowerCase(Locale.ROOT).concat("-api");
                operations.put("configKey", configKeyFromClassName);
            }
        }

        if (isLibrary(WEBCLIENT)) {
            OperationMap operations = objs.getOperations();
            if (operations != null) {
                List<CodegenOperation> ops = operations.getOperation();
                for (CodegenOperation operation : ops) {
                    if (!operation.vendorExtensions.containsKey(VendorExtension.X_WEBCLIENT_BLOCKING.getName()) && webclientBlockingOperations) {
                        operation.vendorExtensions.put(VendorExtension.X_WEBCLIENT_BLOCKING.getName(), true);
                    }

                    if (operation.isArray && !"string".equalsIgnoreCase(operation.returnBaseType)) {
                        operation.vendorExtensions.put(VendorExtension.X_WEBCLIENT_RETURN_EXCEPT_LIST_OF_STRING.getName(), true);
                    }
                }
            }
        }

        if (isLibrary(NATIVE)) {
            // Preserve resolved imports inside operation-level documentation sections.
            objs.put("nativeDocImports", objs.getImports());
        }
        return objs;
    }

    @Override
    public CodegenOperation fromOperation(String path, String httpMethod, Operation operation, List<Server> servers) {
        CodegenOperation op = super.fromOperation(path, httpMethod, operation, servers);
        if (useJspecify) {
            addNullableImportForOperation(op);
        }
        return op;
    }

    @Override
    public String apiFilename(String templateName, String tag) {
        if (isLibrary(VERTX)) {
            String suffix = apiTemplateFiles().get(templateName);
            String subFolder = "";
            if (templateName.startsWith("rx")) {
                subFolder = "/rxjava";
            }
            return apiFileFolder() + subFolder + '/' + toApiFilename(tag) + suffix;
        } else {
            return super.apiFilename(templateName, tag);
        }
    }

    /**
     * Prioritizes consumes mime-type list by moving json-vendor and json mime-types up front, but
     * otherwise preserves original consumes definition order.
     * [application/vnd...+json,... application/json, ..as is..]
     *
     * @param consumes consumes mime-type list
     * @return
     */
    static List<Map<String, String>> prioritizeContentTypes(List<Map<String, String>> consumes) {
        if (consumes.size() <= 1)
            return consumes;

        List<Map<String, String>> prioritizedContentTypes = new ArrayList<>(consumes.size());

        List<Map<String, String>> jsonVendorMimeTypes = new ArrayList<>(consumes.size());
        List<Map<String, String>> jsonMimeTypes = new ArrayList<>(consumes.size());

        for (Map<String, String> consume : consumes) {
            if (isJsonVendorMimeType(consume.get(MEDIA_TYPE))) {
                jsonVendorMimeTypes.add(consume);
            } else if (isJsonMimeType(consume.get(MEDIA_TYPE))) {
                jsonMimeTypes.add(consume);
            } else
                prioritizedContentTypes.add(consume);
        }

        prioritizedContentTypes.addAll(0, jsonMimeTypes);
        prioritizedContentTypes.addAll(0, jsonVendorMimeTypes);
        return prioritizedContentTypes;
    }

    private static boolean isMultipartType(List<Map<String, String>> consumes) {
        Map<String, String> firstType = consumes.get(0);
        if (firstType != null) {
            if ("multipart/form-data".equals(firstType.get(MEDIA_TYPE))) {
                return true;
            }
        }
        return false;
    }

    @Override
    public void processOpenAPI(OpenAPI openAPI) {
        super.processOpenAPI(openAPI);
        additionalProperties.remove("hasFeignJsonHeader");
        additionalProperties.remove("hasFeignJsonHeaderArrays");
    }

    @Override
    public void postProcessModelProperty(CodegenModel model, CodegenProperty property) {
        super.postProcessModelProperty(model, property);

        if ((OKHTTP_GSON.equals(getLibrary()) || OKHTTP.equals(getLibrary()))
                && property.getComposedSchemas() != null
                && property.getComposedSchemas().getNot() != null) {
            CodegenProperty notProperty = property.getComposedSchemas().getNot();
            if (((notProperty.isEnum && notProperty.isString) || notProperty.isEnumRef)
                    && notProperty.allowableValues != null
                    && notProperty.allowableValues.get("values") != null) {
                property.vendorExtensions.put(
                        "x-java-not-string-enum-values",
                        notProperty.allowableValues.get("values"));
            }
        }

        if (!model.isEnum) {
            //Needed imports for Jackson based libraries
            if (additionalProperties.containsKey(SERIALIZATION_LIBRARY_JACKSON)) {
                model.imports.add("JsonProperty");
                model.imports.add("JsonValue");
                model.imports.add("JsonInclude");
                // The okhttp pojo template emits @JsonTypeName for Jackson 3 too, so it needs the
                // import on every model. Routing it through model.imports (a Set) rather than
                // hardcoding it in the template keeps it from being emitted twice on the models
                // that AbstractJavaCodegen already imports it for.
                if (!useJackson3 || isLibrary(OKHTTP)) {
                    model.imports.add("JsonTypeName");
                }
            }
            if (additionalProperties.containsKey(SERIALIZATION_LIBRARY_GSON)) {
                model.imports.add("SerializedName");
                model.imports.add("TypeAdapter");
                model.imports.add("JsonAdapter");
                model.imports.add("JsonReader");
                model.imports.add("JsonWriter");
                model.imports.add("IOException");
            }
        } else { // enum class
            //Needed imports for Jackson's JsonCreator
            if (additionalProperties.containsKey(SERIALIZATION_LIBRARY_JACKSON)) {
                model.imports.add("JsonValue");
                model.imports.add("JsonCreator");
            }
        }

        if (isLibrary(MICROPROFILE)) {
            model.imports.remove("ApiModelProperty");
            model.imports.remove("ApiModel");
        }

        if (!model.isEnum) {
            // needed by all pojos, but not enums
            if (AnnotationLibrary.SWAGGER2.equals(getAnnotationLibrary())) {
                model.imports.add("Schema");
            }
        }

        if ("set".equals(property.containerType) && !JACKSON.equals(serializationLibrary)) {
            // clean-up
            model.imports.remove("JsonDeserialize");
            property.vendorExtensions.remove("x-setter-extra-annotation");
        }
    }

    @Override
    public CodegenModel fromModel(String name, Schema model) {
        CodegenModel codegenModel = super.fromModel(name, model);
        if (isLibrary(MICROPROFILE)) {
            if (codegenModel.imports.contains("ApiModel")) {
                // Remove io.swagger.annotations.ApiModel import
                codegenModel.imports.remove("ApiModel");
            }
        }

        // TODO: inverse logic. Do not add the imports unconditionally in the first place.
        if (!AnnotationLibrary.SWAGGER1.equals(getAnnotationLibrary())) {
            // Remove io.swagger.annotations.* imports
            codegenModel.imports.remove("ApiModel");
            codegenModel.imports.remove("ApiModelProperty");
        }

        if (codegenModel.description != null) {
            if (AnnotationLibrary.SWAGGER2.equals(getAnnotationLibrary())) {
                codegenModel.imports.add("Schema");
            }
        }

        if (!AnnotationLibrary.SWAGGER2.equals(getAnnotationLibrary())) {
            codegenModel.imports.remove("Schema");
        }
        if (useJspecify) {
            codegenModel.imports.add("Nullable");
        }

        if (isLibrary(OKHTTP) && !codegenModel.isEnum
                && !Boolean.TRUE.equals(codegenModel.vendorExtensions.get("x-is-one-of-interface"))) {
            // The okhttp library drives Gson, Jackson and JSON-B from one template set, so its model
            // templates used to hardcode every symbol the generated class needs. Codegen already
            // contributes several of the same symbols through model.imports - Arrays/HashMap/ArrayList for
            // container properties, the Gson annotation set from postProcessModelProperty - and
            // model.mustache renders that list too, so each of them was emitted twice. Contributing them
            // here instead collapses the two sources: model.imports is a Set, and it becomes the single
            // place the import can come from.
            //
            // The branch below mirrors the dispatch in model.mustache, so a model is only handed the
            // symbols the partial that renders it actually emits. That is what makes this different from
            // the blanket `model.imports.add("Arrays")` AbstractJavaCodegen does for jersey2/jersey3/
            // native/okhttp-gson, which leaves those libraries with an unused Arrays import on every
            // composed and enum model. Symbols the templates still hardcode - HashSet, Collections,
            // StringJoiner, Logger, Level, java.lang.reflect.Type - have no Java importMapping entry, so
            // they cannot be routed this way; none of them is duplicated.
            final boolean gson = additionalProperties.containsKey(SERIALIZATION_LIBRARY_GSON);
            if (rendersAsPojo(codegenModel)) {
                // Jackson models render neither openapiFields nor the Gson/JSON-B Map.Entry loops, so
                // they only need Arrays for byte[] equals/hashCode and the JsonNullable hash helper,
                // and Map only for the additionalProperties holder.
                final boolean jackson = additionalProperties.containsKey(SERIALIZATION_LIBRARY_JACKSON);
                if (!jackson || codegenModel.vars.stream().anyMatch(v -> v.isByteArray)
                        || codegenModel.vendorExtensions.containsKey("x-jackson-optional-nullable-helpers")) {
                    codegenModel.imports.add("Arrays"); // openapiFields/openapiRequiredFields, byte[] equals/hashCode
                }
                if (!jackson || codegenModel.isAdditionalPropertiesTrue) {
                    codegenModel.imports.add("Map"); // additionalProperties holder, Map.Entry iteration
                }
                if (codegenModel.isAdditionalPropertiesTrue) {
                    // The only other `new HashMap<>()` in pojo.mustache is the default of a map property,
                    // and AbstractJavaCodegen.postProcessModelProperty already imports HashMap for those.
                    codegenModel.imports.add("HashMap"); // additionalProperties holder
                }
                if (gson) {
                    codegenModel.imports.add("List");        // List.class in the additionalProperties adapter
                    codegenModel.imports.add("Set");         // Set<Map.Entry<..>> in validateJsonElement
                    codegenModel.imports.add("IOException"); // validateJsonElement, TypeAdapter read/write
                    codegenModel.imports.add("SerializedName");
                    codegenModel.imports.add("TypeAdapter");
                    codegenModel.imports.add("JsonAdapter");
                    codegenModel.imports.add("JsonReader");
                    codegenModel.imports.add("JsonWriter");
                }
            } else { // oneof_model.mustache / anyof_model.mustache
                codegenModel.imports.add("ArrayList");   // the schema registry built in the static block
                codegenModel.imports.add("HashMap");
                codegenModel.imports.add("List");
                codegenModel.imports.add("Map");
                if (gson || (additionalProperties.containsKey(SERIALIZATION_LIBRARY_JACKSON) && !useJackson3)) {
                    // the Gson adapter and the Jackson 2 (de)serializer signatures; Jackson 3 and
                    // JSON-B declare unchecked exceptions only
                    codegenModel.imports.add("IOException");
                }
                if (gson) {
                    codegenModel.imports.add("SerializedName");
                    codegenModel.imports.add("TypeAdapter");
                    codegenModel.imports.add("JsonAdapter");
                    codegenModel.imports.add("JsonReader");
                    codegenModel.imports.add("JsonWriter");
                }
            }
        }

        return codegenModel;
    }

    /**
     * Whether {@code model.mustache} renders this model through {@code pojo.mustache} rather than through
     * {@code modelEnum.mustache}, {@code oneof_interface.mustache}, {@code oneof_model.mustache} or
     * {@code anyof_model.mustache}. Mirrors the dispatch expression in model.mustache.
     *
     * @param model the model about to be rendered
     * @return true when pojo.mustache is the partial that will render it
     */
    private static boolean rendersAsPojo(CodegenModel model) {
        return !model.isEnum
                && !Boolean.TRUE.equals(model.vendorExtensions.get("x-is-one-of-interface"))
                && (model.oneOf == null || model.oneOf.isEmpty())
                && (model.anyOf == null || model.anyOf.isEmpty());
    }

    // Match the resolved Java type. A string schema mapped to UUID or a date must
    // still be passed directly to Jackson, without the String token check.
    private static String jacksonScalarTokenCheck(String type) {
        switch (StringUtils.removeStart(type, "java.lang.")) {
            case "Integer":
            case "Long":
                return "token == JsonToken.VALUE_NUMBER_INT";
            case "Float":
            case "Double":
                return "token == JsonToken.VALUE_NUMBER_FLOAT";
            case "Boolean":
                return "token == JsonToken.VALUE_FALSE || token == JsonToken.VALUE_TRUE";
            case "String":
                return "token == JsonToken.VALUE_STRING";
            default:
                return null;
        }
    }

    private void configureJacksonOneOfGuards(CodegenModel model, List<CodegenProperty> variants) {
        boolean nativeClient = isLibrary(NATIVE);
        boolean needsToken = false;
        boolean needsCoercion = false;
        for (CodegenProperty variant : variants) {
            String type = nativeClient ? variant.dataType : variant.baseType;
            String guard = variant.isContainer || type == null ? null : jacksonScalarTokenCheck(type);
            if (guard != null) {
                // Jackson 3 no longer exposes ALLOW_COERCION_OF_SCALARS.
                if (!useJackson3) {
                    needsCoercion = true;
                    guard = "typeCoercion || " + guard;
                }
                if (variant.isNullable) {
                    guard += " || token == JsonToken.VALUE_NULL";
                }
            } else if (nativeClient && variant.isArray) {
                guard = "token == JsonToken.START_ARRAY";
            }
            variant.vendorExtensions.put("x-jackson-oneof-guard", guard != null ? guard : false);
            needsToken |= guard != null;
        }
        model.vendorExtensions.put("x-jackson-oneof-token", needsToken);
        model.vendorExtensions.put("x-jackson-oneof-coercion", needsCoercion);
    }

    @Override
    public Map<String, ModelsMap> postProcessAllModels(Map<String, ModelsMap> objs) {
        objs = super.postProcessAllModels(objs);
        taggedOneOfVariants.clear();
        if ((isLibrary(FEIGN) || isLibrary(RESTTEMPLATE)) && jackson && !useOneOfInterfaces) {
            configureJacksonTaggedOneOf(objs);
        }
        if ((isLibrary(NATIVE) || isLibrary(OKHTTP)) && SERIALIZATION_LIBRARY_JACKSON.equals(getSerializationLibrary())) {
            for (CodegenModel model : getAllModels(objs).values()) {
                if (model.getComposedSchemas() == null || model.getComposedSchemas().getOneOf() == null) {
                    continue;
                }
                List<CodegenProperty> variants = model.getComposedSchemas().getOneOf();
                configureJacksonOneOfGuards(model, variants);
                if (variants.size() <= JACKSON_ONEOF_VARIANTS_PER_METHOD) {
                    continue;
                }
                // Bound generated decoder methods to stay below the JVM bytecode-size limit.
                List<Map<String, Object>> batches = new ArrayList<>();
                for (int i = 0; i < variants.size(); i += JACKSON_ONEOF_VARIANTS_PER_METHOD) {
                    Map<String, Object> batch = new HashMap<>();
                    batch.put("index", batches.size());
                    batch.put("variants", new ArrayList<>(variants.subList(i,
                            Math.min(i + JACKSON_ONEOF_VARIANTS_PER_METHOD, variants.size()))));
                    batches.add(batch);
                }
                model.vendorExtensions.put("x-jackson-oneof-batches", batches);
            }
        }
        if (isLibrary(OKHTTP_GSON) || isLibrary(OKHTTP)) {
            // gson refuses a class whose hierarchy declares two fields bound to one JSON name, so
            // the okhttp-gson and okhttp additionalProperties bag is declared once, on the topmost ancestor
            // that has one; every descendant inherits it instead of declaring its own copy.
            // An okhttp-gson oneOf/anyOf wrapper extends AbstractOpenApiSchema, not its own parent,
            // and has no bag, so nothing is inherited through it. The okhttp wrapper does declare the
            // bag (it records the properties the matched schema did not consume), so there the walk
            // continues through it like through any other ancestor
            final boolean composedParentHasNoBag = isLibrary(OKHTTP_GSON);
            for (CodegenModel cm : getAllModels(objs).values()) {
                if (cm.getComposedSchemas() != null && cm.getComposedSchemas().getOneOf() != null
                        && cm.getComposedSchemas().getOneOf().size() > GSON_ONEOF_FIELD_THRESHOLD) {
                    cm.vendorExtensions.put("x-gson-large-oneof", true);
                    for (CodegenProperty variant : cm.getComposedSchemas().getOneOf()) {
                        variant.vendorExtensions.put("x-gson-large-oneof", true);
                    }
                }
                if (!composedParentHasNoBag && !rendersAsPojo(cm)) {
                    // an okhttp wrapper extends AbstractOpenApiSchema, so it cannot inherit a bag from
                    // its allOf parent; it keeps declaring its own
                    continue;
                }
                for (CodegenModel ancestor = cm.getParentModel(); ancestor != null; ancestor = ancestor.getParentModel()) {
                    if (composedParentHasNoBag && (!ancestor.oneOf.isEmpty() || !ancestor.anyOf.isEmpty())) {
                        break;
                    }
                    if (ancestor.isAdditionalPropertiesTrue) {
                        cm.vendorExtensions.put("x-inherits-additional-properties", true);
                        break;
                    }
                }
            }
        }
        if (isLibrary(OKHTTP)) {
            pruneUnusedOkHttpModelImports(objs);
        }
        if (useJacksonDescriptions && SERIALIZATION_LIBRARY_JACKSON.equals(getSerializationLibrary())) {
            // Resolve oneOf interfaces and their implementors before adding model-specific imports.
            for (ModelsMap models : objs.values()) {
                for (ModelMap model : models.getModels()) {
                    addJacksonDescriptions(model.getModel(), models.getImports());
                }
            }
        }
        if (useRecords) {
            Map<String, CodegenModel> allModels = getAllModels(objs);
            nullRejectingWrapperNames.clear();
            for (CodegenModel model : allModels.values()) {
                if (!model.isNullable && ((model.oneOf != null && !model.oneOf.isEmpty()) || (model.anyOf != null && !model.anyOf.isEmpty()))) {
                    nullRejectingWrapperNames.add(model.classname);
                }
            }
            markRecordModels(allModels);
        }
        return objs;
    }

    private void addJacksonDescriptions(CodegenModel model, List<Map<String, String>> imports) {
        // Escape the original text as a Java literal. Javadoc escaping changes line breaks and comment delimiters.
        if (StringUtils.isNotBlank(model.unescapedDescription)) {
            model.vendorExtensions.put("jacksonClassDescription", StringEscapeUtils.escapeJava(model.unescapedDescription));
            addImports(imports, model, Map.of("JsonClassDescription", "com.fasterxml.jackson.annotation.JsonClassDescription"));
        }
        // Interfaces and oneOf/anyOf wrappers do not render property accessors.
        boolean usesWrappers = isLibrary(NATIVE) || isLibrary(JERSEY2) || isLibrary(JERSEY3) || isLibrary(OKHTTP);
        if (Boolean.TRUE.equals(model.vendorExtensions.get(X_IS_ONE_OF_INTERFACE)) || (usesWrappers && !rendersAsPojo(model))) {
            return;
        }
        boolean hasPropertyDescriptions = false;
        for (CodegenProperty property : model.vars) {
            if (StringUtils.isNotBlank(property.unescapedDescription)) {
                property.vendorExtensions.put("jacksonPropertyDescription", StringEscapeUtils.escapeJava(property.unescapedDescription));
                hasPropertyDescriptions = true;
            }
        }
        if (hasPropertyDescriptions) {
            addImports(imports, model, Map.of("JsonPropertyDescription", "com.fasterxml.jackson.annotation.JsonPropertyDescription"));
        }
    }

    /**
     * Drops the serializer annotation imports that {@link #postProcessModelProperty} and
     * {@link AbstractJavaCodegen} add to every model but that the okhttp templates only reference
     * from an enum: {@code @JsonAdapter} (Gson) and {@code @JsonValue}/{@code @JsonCreator}
     * (Jackson) are emitted by modelEnum/modelInnerEnum, and {@code @JsonCreator} additionally by
     * the constructor that populates read-only properties. A oneOf/anyOf wrapper has no annotated
     * fields, so it needs neither {@code @JsonAdapter} nor {@code @SerializedName}.
     * <p>
     * The collection imports follow the same idea: {@code Arrays}, {@code List} and {@code Map}
     * are added for every container property or by the blanket rules in {@link #fromModel}, but
     * the pojo template only names them for a byte array, a declared property of that type, or the
     * additionalProperties holder. Imports of sibling models are dropped as well, since every
     * model lives in the model package.
     *
     * @param objs all models, as handed to {@link #postProcessAllModels}
     */
    private void pruneUnusedOkHttpModelImports(Map<String, ModelsMap> objs) {
        for (ModelsMap modelsMap : objs.values()) {
            final Set<String> unused = new HashSet<>();
            for (ModelMap modelMap : modelsMap.getModels()) {
                final CodegenModel cm = modelMap.getModel();
                if (cm.isEnum) {
                    continue;
                }
                final boolean pojo = rendersAsPojo(cm);
                if (!cm.hasEnums || !pojo) {
                    unused.add(importMapping.get("JsonAdapter"));
                    unused.add(importMapping.get("JsonValue"));
                    if (!pojo || !cm.vendorExtensions.containsKey("x-has-readonly-properties")) {
                        unused.add(importMapping.get("JsonCreator"));
                    }
                }
                if (!pojo) {
                    unused.add(importMapping.get("SerializedName"));
                    continue;
                }
                final boolean gson = additionalProperties.containsKey(SERIALIZATION_LIBRARY_GSON);
                final boolean jackson = additionalProperties.containsKey(SERIALIZATION_LIBRARY_JACKSON);
                if (jackson && cm.vars.stream().noneMatch(v -> v.isByteArray || (v.defaultValue != null && v.defaultValue.contains("Arrays.")))
                        && !cm.vendorExtensions.containsKey("x-jackson-optional-nullable-helpers")) {
                    // not a byte[] property and not an array default built with Arrays.asList; Gson and
                    // JSON-B models always need it for their field lists
                    unused.add("java.util.Arrays");
                }
                if (!cm.isAdditionalPropertiesTrue) {
                    if (gson && !declaresPropertyOfType(cm, "List")) {
                        unused.add("java.util.List");
                    }
                    if (!gson && !declaresPropertyOfType(cm, "Map")) {
                        unused.add("java.util.Map");
                    }
                }
            }
            if (modelsMap.getImports() != null) {
                // a sibling model needs no import: models share one package
                final String siblingPrefix = modelPackage() + ".";
                modelsMap.getImports().removeIf(item -> {
                    final String imported = item.get("import");
                    return imported != null && imported.startsWith(siblingPrefix)
                            && imported.indexOf('.', siblingPrefix.length()) < 0;
                });
            }
            if (!unused.isEmpty() && modelsMap.getImports() != null) {
                modelsMap.getImports().removeIf(item -> unused.contains(item.get("import")));
            }
        }
    }

    /**
     * Whether a declared or inherited property of the model names the given collection type, as
     * the property itself or nested in its generic arguments.
     *
     * @param cm the model
     * @param simpleName the simple name of the collection type, e.g. {@code List}
     * @return true when the rendered model source refers to the type through one of its properties
     */
    private static boolean declaresPropertyOfType(CodegenModel cm, String simpleName) {
        final java.util.regex.Pattern type = java.util.regex.Pattern.compile("(^|[^A-Za-z0-9_.])" + simpleName + "\\b");
        return java.util.stream.Stream.concat(cm.vars.stream(), cm.allVars.stream())
                .anyMatch(v -> (v.dataType != null && type.matcher(v.dataType).find())
                        || (v.datatypeWithEnum != null && type.matcher(v.datatypeWithEnum).find()));
    }

    /** Preserve object oneOf variants that share a required single-value string tag. */
    private void configureJacksonTaggedOneOf(Map<String, ModelsMap> models) {
        Map<String, CodegenModel> allModels = getAllModels(models);
        for (CodegenModel union : allModels.values()) {
            if (union.oneOf.size() < 2 || union.discriminator != null || union.isEnum
                    || openAPI == null || openAPI.getComponents() == null
                    || openAPI.getComponents().getSchemas() == null) {
                continue;
            }
            Schema schema = openAPI.getComponents().getSchemas().get(union.schemaName);
            if (schema == null || schema.getProperties() != null && !schema.getProperties().isEmpty()
                    || schema.getAllOf() != null && !schema.getAllOf().isEmpty()) {
                continue;
            }
            List<CodegenModel> variants = new ArrayList<>();
            for (String name : union.oneOf) {
                CodegenModel variant = allModels.get(name);
                if (variant == null || variant.isEnum || !variant.oneOf.isEmpty() || !variant.anyOf.isEmpty()) {
                    break;
                }
                variants.add(variant);
            }
            if (variants.size() != union.oneOf.size()) {
                continue;
            }
            Map<String, Map<String, String>> candidates = new LinkedHashMap<>();
            Map<String, String> fallbackModels = new HashMap<>();
            for (CodegenProperty first : variants.get(0).allVars) {
                if (!first.required || (!first.isString && !first.getIsEnumOrRef())) continue;
                Map<String, String> valuesByModel = new LinkedHashMap<>();
                Set<String> excluded = null;
                String fallback = null;
                boolean valid = true;
                for (CodegenModel variant : variants) {
                    CodegenProperty property = variant.allVars.stream()
                            .filter(p -> first.baseName.equals(p.baseName)).findFirst().orElse(null);
                    if (property == null || !property.required || (!property.isString && !property.getIsEnumOrRef())) {
                        valid = false;
                        break;
                    }
                    Object values = property.getIsEnumOrRef() && property.allowableValues != null
                            ? property.allowableValues.get("values") : null;
                    if (values instanceof List && ((List<?>) values).size() == 1
                            && ((List<?>) values).get(0) instanceof String) {
                        String value = (String) ((List<?>) values).get(0);
                        if (valuesByModel.containsValue(value)) { valid = false; break; }
                        valuesByModel.put(variant.classname, value);
                    } else {
                        CodegenProperty not = property.getComposedSchemas() == null
                                ? null : property.getComposedSchemas().getNot();
                        Object notValues = not == null || not.allowableValues == null
                                ? null : not.allowableValues.get("values");
                        if (fallback != null || !(notValues instanceof List)
                                || ((List<?>) notValues).stream().anyMatch(v -> !(v instanceof String))) {
                            valid = false;
                            break;
                        }
                        fallback = variant.classname;
                        excluded = new HashSet<>();
                        for (Object value : (List<?>) notValues) excluded.add((String) value);
                    }
                }
                if (valid && !valuesByModel.isEmpty()
                        && (fallback == null || excluded.equals(new HashSet<>(valuesByModel.values())))) {
                    candidates.put(first.baseName, valuesByModel);
                    if (fallback != null) fallbackModels.put(first.baseName, fallback);
                }
            }
            if (candidates.isEmpty()) {
                continue;
            }
            String tagName = candidates.containsKey(".tag") ? ".tag" : candidates.keySet().iterator().next();
            List<Map<String, String>> mappings = new ArrayList<>();
            for (CodegenModel variant : variants) {
                String value = candidates.get(tagName).get(variant.classname);
                if (value != null) {
                    Map<String, String> mapping = new HashMap<>();
                    mapping.put("model", variant.classname);
                    mapping.put("value", escapeText(value));
                    mappings.add(mapping);
                }
                Object existing = variant.vendorExtensions.get(X_IMPLEMENTS);
                List<String> interfaces = new ArrayList<>();
                if (existing instanceof Collection) {
                    for (Object item : (Collection<?>) existing) interfaces.add(String.valueOf(item));
                } else if (existing instanceof String) {
                    interfaces.add((String) existing);
                }
                if (!interfaces.contains(union.classname)) interfaces.add(union.classname);
                variant.vendorExtensions.put(X_IMPLEMENTS, interfaces);
                taggedOneOfVariants.add(variant.classname);
            }
            if (fallbackModels.containsKey(tagName)) {
                union.vendorExtensions.put("x-feign-tag-default", fallbackModels.get(tagName));
            }
            union.vendorExtensions.put(X_IS_ONE_OF_INTERFACE, true);
            union.vendorExtensions.put("x-feign-tagged-oneof", true);
            union.vendorExtensions.put("x-feign-tag-name", escapeText(tagName));
            union.vendorExtensions.put("x-feign-tag-mappings", mappings);
        }
    }

    @Override
    public ModelsMap postProcessModelsEnum(ModelsMap objs) {
        objs = super.postProcessModelsEnum(objs);
        //Needed import for Gson based libraries
        if (additionalProperties.containsKey(SERIALIZATION_LIBRARY_GSON)) {
            List<Map<String, String>> imports = objs.getImports();
            for (ModelMap mo : objs.getModels()) {
                CodegenModel cm = mo.getModel();
                // for enum model
                if (Boolean.TRUE.equals(cm.isEnum) && cm.allowableValues != null) {
                    cm.imports.add(importMapping.get("SerializedName"));
                    Map<String, String> item = new HashMap<String, String>();
                    item.put("import", importMapping.get("SerializedName"));
                    imports.add(item);
                }
            }
        }
        return objs;
    }

    @SuppressWarnings("unchecked")
    @Override
    public ModelsMap postProcessModels(ModelsMap objs) {
        objs = super.postProcessModels(objs);
        List<ModelMap> models = objs.getModels();

        // The x-enum-as-string rewrite below is not a Jackson nicety: a child schema that narrows an
        // inherited discriminator to a single-value enum otherwise generates a getter that cannot
        // override the parent's String getter. The okhttp library drives Gson, Jackson and JSON-B from
        // one set of templates, so it needs the rewrite for every serialization library.
        if (additionalProperties.containsKey(SERIALIZATION_LIBRARY_JACKSON) || isLibrary(OKHTTP)) {
            List<Map<String, String>> imports = objs.getImports();
            for (ModelMap mo : models) {
                CodegenModel cm = mo.getModel();
                boolean addNullableImports = false;

                for (CodegenProperty var : cm.vars) {
                    addNullableImports = isAddNullableImports(cm, addNullableImports, var);

                    if (Boolean.TRUE.equals(var.getVendorExtensions().get(X_ENUM_AS_STRING))) {
                        handleEnumAsString(var, cm, imports);
                    }

                }

                // JsonNullable and JsonIgnore are Jackson types; do not pull them into Gson or JSON-B output.
                if (addNullableImports && additionalProperties.containsKey(SERIALIZATION_LIBRARY_JACKSON)) {
                    Map<String, String> imports2Classnames = new HashMap<>();
                    imports2Classnames.put("JsonNullable", "org.openapitools.jackson.nullable.JsonNullable");
                    imports2Classnames.put("NoSuchElementException", "java.util.NoSuchElementException");
                    imports2Classnames.put("JsonIgnore", "com.fasterxml.jackson.annotation.JsonIgnore");
                    addImports(imports, cm, imports2Classnames);
                }
            }
        }

        // add implements for serializable/parcelable to all models
        for (ModelMap mo : models) {
            CodegenModel cm = mo.getModel();

            cm.getVendorExtensions().putIfAbsent(X_IMPLEMENTS, new ArrayList<String>());
            if (isLibrary(JERSEY2) || isLibrary(JERSEY3) || isLibrary(NATIVE) || isLibrary(OKHTTP_GSON) || isLibrary(OKHTTP)) {
                if (hasOneOf(cm) && cm.oneOf.contains("ModelNull")) {
                    // if oneOf contains "null" type
                    cm.isNullable = true;
                    cm.oneOf.remove("ModelNull");
                }

                if (hasAnyOf(cm) && cm.anyOf.contains("ModelNull")) {
                    // if anyOf contains "null" type
                    cm.isNullable = true;
                    cm.anyOf.remove("ModelNull");
                }
            }
            if (this.parcelableModel && !cm.isEnum) {
                ((ArrayList<String>) cm.getVendorExtensions().get(X_IMPLEMENTS)).add("Parcelable");
            }
        }

        return objs;
    }

    @Override
    protected boolean isConstructorWithAllArgsAllowed(CodegenModel codegenModel) {
        // implementation detail: allVars is not reliable if openapiNormalizer.REFACTOR_ALLOF_WITH_PROPERTIES_ONLY is disabled
        if (codegenModel.readOnlyVars.size() != codegenModel.vars.size() + codegenModel.parentVars.size()) {
            return super.isConstructorWithAllArgsAllowed(codegenModel);
        }
        return false;
    }

    public boolean getUseOneOfDiscriminatorLookup() {
        return this.useOneOfDiscriminatorLookup;
    }

    public boolean getSingleRequestParameter() {
        return "true".equals(getUseSingleRequestParameter()) || "static".equals(getUseSingleRequestParameter());
    }

    public boolean getStaticRequest() {
        return "static".equals(this.getUseSingleRequestParameter());
    }

    private String getUseSingleRequestParameter() {
        return useSingleRequestParameter;
    }

    public void setUseRxJava(boolean useRxJava) {
        this.useRxJava = useRxJava;
        doNotUseRx = false;
    }

    public void setUseRxJava2(boolean useRxJava2) {
        this.useRxJava2 = useRxJava2;
        doNotUseRx = false;
    }

    public void setUseRxJava3(boolean useRxJava3) {
        this.useRxJava3 = useRxJava3;
        doNotUseRx = false;
    }

    public void setCaseInsensitiveResponseHeaders(final Boolean caseInsensitiveResponseHeaders) {
        this.caseInsensitiveResponseHeaders = caseInsensitiveResponseHeaders;
    }

    protected void applyJackson2Package() {
        writePropertyBack(JACKSON_PACKAGE, JACKSON2_PACKAGE);
    }

    protected void applyJackson3Package() {
        writePropertyBack(JACKSON_PACKAGE, JACKSON3_PACKAGE);
    }

    public void setSerializationLibrary(String serializationLibrary) {
        if (SERIALIZATION_LIBRARY_JACKSON.equalsIgnoreCase(serializationLibrary)) {
            this.serializationLibrary = SERIALIZATION_LIBRARY_JACKSON;
            this.jackson = true;
        } else if (SERIALIZATION_LIBRARY_GSON.equalsIgnoreCase(serializationLibrary)) {
            this.serializationLibrary = SERIALIZATION_LIBRARY_GSON;
            this.jackson = false;
        } else if (SERIALIZATION_LIBRARY_JSONB.equalsIgnoreCase(serializationLibrary)) {
            this.serializationLibrary = SERIALIZATION_LIBRARY_JSONB;
            this.jackson = false;
        } else {
            throw new IllegalArgumentException("Unexpected serializationLibrary value: " + serializationLibrary);
        }
    }

    public void forceSerializationLibrary(String serializationLibrary) {
        if (this.serializationLibrary != null && !this.serializationLibrary.equalsIgnoreCase(serializationLibrary)) {
            LOGGER.warn("The configured serializationLibrary '{}', is not supported by the library: '{}', switching back to: {}",
                    this.serializationLibrary, getLibrary(), serializationLibrary);
        }
        setSerializationLibrary(serializationLibrary);
    }

    @Override
    public Map<String, Object> postProcessSupportingFileData(Map<String, Object> objs) {
        generateYAMLSpecFile(objs);
        if (isLibrary(OKHTTP_GSON)) {
            // Match the models registered by JSON.mustache, preserving their generation order.
            @SuppressWarnings("unchecked")
            List<ModelMap> models = (List<ModelMap>) objs.get("models");
            List<CodegenModel> adapters = new ArrayList<>();
            if (models != null) {
                for (ModelMap model : models) {
                    CodegenModel m = model.getModel();
                    if (m != null && !m.isEnum && !m.hasChildren) {
                        adapters.add(m);
                    }
                }
            }
            // Large initializers can exceed the JVM method-size limit; register in bounded batches.
            if (adapters.size() > GSON_ADAPTERS_PER_BATCH) {
                List<Map<String, Object>> batches = new ArrayList<>();
                for (int i = 0; i < adapters.size(); i += GSON_ADAPTERS_PER_BATCH) {
                    Map<String, Object> batch = new HashMap<>();
                    batch.put("index", batches.size());
                    batch.put("models", adapters.subList(i, Math.min(i + GSON_ADAPTERS_PER_BATCH, adapters.size())));
                    batches.add(batch);
                }
                objs.put("gsonAdapterBatches", batches);
            }
        }
        return super.postProcessSupportingFileData(objs);
    }

    @Override
    public String toParamName(String name) {
        String paramName = super.toParamName(name);
        // the okhttp-gson and okhttp call methods declare or read these names next to their parameters
        if ((isLibrary(OKHTTP_GSON) || isLibrary(OKHTTP)) && OKHTTP_GSON_CALL_LOCALS.contains(paramName)) {
            return "param" + StringUtils.capitalize(paramName);
        }
        return paramName;
    }

    @Override
    public String toApiVarName(String name) {
        String apiVarName = super.toApiVarName(name);
        if (reservedWords.contains(apiVarName)) {
            apiVarName = escapeReservedWord(apiVarName);
        }
        return apiVarName;
    }

    @Override
    public void addImportsToOneOfInterface(List<Map<String, String>> imports) {
        if (additionalProperties.containsKey(SERIALIZATION_LIBRARY_JACKSON)) {
            for (String i : Arrays.asList("JsonSubTypes", "JsonTypeInfo", "JsonIgnoreProperties")) {
                Map<String, String> oneImport = new HashMap<>();
                oneImport.put("import", importMapping.get(i));
                if (!imports.contains(oneImport)) {
                    imports.add(oneImport);
                }
            }
        }
    }

    @Override
    public List<VendorExtension> getSupportedVendorExtensions() {
        List<VendorExtension> extensions = super.getSupportedVendorExtensions();
        extensions.add(VendorExtension.X_WEBCLIENT_BLOCKING);
        extensions.add(VendorExtension.X_JACKSON_DEFAULT_IMPL);
        return extensions;
    }

    @Override
    protected void applyJspecify() {
        super.applyJspecify();
        if (Boolean.TRUE.equals(additionalProperties.get(CodegenConstants.GENERATE_APIS))) {
            supportingFiles.add(new SupportingFile("invokerPackageInfo.mustache",
                    (sourceFolder + File.separator + invokerPackage).replace(".", java.io.File.separator),
                    "package-info.java"));
        }
        String nullableAnnotation = "@" + additionalProperties.get(JAVAX_PACKAGE) + ".annotation.Nullable";
        //  nullable_var_annotations.mustache generates nullable annotations as @{{javaxPackage}}.annotation.Nullable
        // override the default pattern for the "find and replace"
        jSpecifyNullableLambda.setNullableAnnotation(nullableAnnotation);
    }
}
