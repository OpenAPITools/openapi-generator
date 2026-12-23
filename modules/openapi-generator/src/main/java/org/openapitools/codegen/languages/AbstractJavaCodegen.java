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

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.node.ArrayNode;
import com.google.common.base.Strings;
import com.google.common.collect.ImmutableMap;
import com.google.common.collect.Sets;
import com.samskivert.mustache.Mustache;
import com.samskivert.mustache.Template;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.PathItem;
import io.swagger.v3.oas.models.examples.Example;
import io.swagger.v3.oas.models.media.MediaType;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.media.StringSchema;
import io.swagger.v3.oas.models.parameters.Parameter;
import io.swagger.v3.oas.models.parameters.RequestBody;
import io.swagger.v3.oas.models.servers.Server;
import io.swagger.v3.parser.util.SchemaTypeUtil;
import lombok.Getter;
import lombok.Setter;
import org.apache.commons.io.FilenameUtils;
import org.apache.commons.lang3.BooleanUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.text.StringEscapeUtils;
import org.openapitools.codegen.*;
import org.openapitools.codegen.languages.features.BeanValidationFeatures;
import org.openapitools.codegen.languages.features.DocumentationProviderFeatures;
import org.openapitools.codegen.meta.features.*;
import org.openapitools.codegen.model.EnumVarMap;
import org.openapitools.codegen.model.ModelMap;
import org.openapitools.codegen.model.ModelsMap;
import org.openapitools.codegen.model.OperationMap;
import org.openapitools.codegen.model.OperationsMap;
import org.openapitools.codegen.templating.mustache.EscapeJavaDocLambda;
import org.openapitools.codegen.templating.mustache.OrganizeImportsLambda;
import org.openapitools.codegen.utils.CamelizeOption;
import org.openapitools.codegen.utils.EnumUtils;
import org.openapitools.codegen.utils.ModelUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import javax.lang.model.SourceVersion;
import java.io.File;
import java.io.IOException;
import java.io.Writer;
import java.math.BigDecimal;
import java.time.LocalDate;
import java.time.ZoneId;
import java.time.ZonedDateTime;
import java.time.format.DateTimeFormatter;
import java.util.*;
import java.util.concurrent.ConcurrentSkipListSet;
import java.util.function.Predicate;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import java.util.stream.StreamSupport;

import static org.openapitools.codegen.CodegenConstants.*;
import static org.openapitools.codegen.utils.CamelizeOption.*;
import static org.openapitools.codegen.utils.EnumUtils.getEnumValues;
import static org.openapitools.codegen.utils.ModelUtils.getSchemaItems;
import static org.openapitools.codegen.utils.OnceLogger.once;
import static org.openapitools.codegen.utils.StringUtils.*;

public abstract class AbstractJavaCodegen extends DefaultCodegen implements CodegenConfig,
        DocumentationProviderFeatures {

    private final Logger LOGGER = LoggerFactory.getLogger(AbstractJavaCodegen.class);
    private static final String ARTIFACT_VERSION_DEFAULT_VALUE = "1.0.0";
    private static final ZoneId UTC = ZoneId.of("UTC");

    // set on properties/models whose integer schema is widened to BigInteger (see getWidenedIntegerType)
    private static final String X_IS_BIG_INTEGER = "x-is-big-integer";
    private static final BigDecimal INTEGER_MIN_VALUE = BigDecimal.valueOf(Integer.MIN_VALUE);
    private static final BigDecimal INTEGER_MAX_VALUE = BigDecimal.valueOf(Integer.MAX_VALUE);
    private static final BigDecimal LONG_MIN_VALUE = BigDecimal.valueOf(Long.MIN_VALUE);
    private static final BigDecimal LONG_MAX_VALUE = BigDecimal.valueOf(Long.MAX_VALUE);

    public static final String DEFAULT_LIBRARY = "<default>";
    public static final String DATE_LIBRARY = "dateLibrary";
    public static final String SUPPORT_ASYNC = "supportAsync";
    public static final String WITH_XML = "withXml";
    public static final String DISABLE_HTML_ESCAPING = "disableHtmlEscaping";
    public static final String BOOLEAN_GETTER_PREFIX = "booleanGetterPrefix";
    public static final String IGNORE_ANYOF_IN_ENUM = "ignoreAnyOfInEnum";
    public static final String ADDITIONAL_MODEL_TYPE_ANNOTATIONS = "additionalModelTypeAnnotations";
    public static final String ADDITIONAL_ITEMS_ANNOTATIONS = "additionalItemsAnnotations";
    public static final String X_IMPLEMENTS_SKIP = "xImplementsSkip";
    public static final String SCHEMA_IMPLEMENTS = "schemaImplements";
    public static final String ADDITIONAL_ONE_OF_TYPE_ANNOTATIONS = "additionalOneOfTypeAnnotations";
    public static final String ADDITIONAL_ENUM_TYPE_ANNOTATIONS = "additionalEnumTypeAnnotations";
    public static final String DISCRIMINATOR_CASE_SENSITIVE = "discriminatorCaseSensitive";
    public static final String OPENAPI_NULLABLE = CodegenConstants.OPENAPI_NULLABLE;
    public static final String JACKSON = "jackson";
    public static final String TEST_OUTPUT = "testOutput";
    public static final String IMPLICIT_HEADERS = "implicitHeaders";
    public static final String IMPLICIT_HEADERS_REGEX = "implicitHeadersRegex";
    public static final String JAVAX_PACKAGE = "javaxPackage";
    public static final String USE_JAKARTA_EE = "useJakartaEe";
    public static final String USE_JSPECIFY = "useJspecify";
    public static final String CONTAINER_DEFAULT_TO_NULL = "containerDefaultToNull";
    /**
     * Vendor extension set on array, set and map properties: the class their {@code add<Name>Item} and
     * {@code put<Name>Item} helpers instantiate when the container is still {@code null}. It is the configured
     * {@code instantiationTypes} entry for the property's container type, {@code ArrayList}, {@code LinkedHashSet}
     * or {@code HashMap} unless overridden.
     */
    public static final String X_JAVA_CONTAINER_INSTANTIATION_TYPE = "x-java-container-instantiation-type";
    public static final String DISABLE_DISCRIMINATOR_JSON_IGNORE_PROPERTIES = "disableDiscriminatorJsonIgnoreProperties";

    public static final String CAMEL_CASE_DOLLAR_SIGN = "camelCaseDollarSign";
    public static final String USE_ONE_OF_INTERFACES = "useOneOfInterfaces";
    public static final String LOMBOK = "lombok";
    public static final String DEFAULT_TEST_FOLDER = "${project.build.directory}/generated-test-sources/openapi";
    public static final String GENERATE_CONSTRUCTOR_WITH_ALL_ARGS = "generateConstructorWithAllArgs";
    public static final String GENERATE_BUILDERS = "generateBuilders";
    public static final String USE_RECORDS = "useRecords";

    @Getter @Setter
    protected String dateLibrary = "java8";
    @Setter protected boolean supportAsync = false;
    @Setter protected boolean withXml = false;
    @Getter @Setter
    protected String invokerPackage = "org.openapitools";
    @Getter @Setter
    protected String groupId = "org.openapitools";
    @Getter @Setter
    protected String artifactId = "openapi-java";
    @Getter @Setter
    protected String artifactVersion = null;
    @Getter @Setter
    protected String artifactUrl = "https://github.com/openapitools/openapi-generator";
    @Getter @Setter
    protected String artifactDescription = "OpenAPI Java";
    @Getter @Setter
    protected String developerName = "OpenAPI-Generator Contributors";
    @Getter @Setter
    protected String developerEmail = "team@openapitools.org";
    @Getter @Setter
    protected String developerOrganization = "OpenAPITools.org";
    @Getter @Setter
    protected String developerOrganizationUrl = "http://openapitools.org";
    @Getter @Setter
    protected String scmConnection = "scm:git:git@github.com:openapitools/openapi-generator.git";
    @Getter @Setter
    protected String scmDeveloperConnection = "scm:git:git@github.com:openapitools/openapi-generator.git";
    @Getter @Setter
    protected String scmUrl = "https://github.com/openapitools/openapi-generator";
    @Getter @Setter
    protected String licenseName = "Unlicense";
    @Getter @Setter
    protected String licenseUrl = "http://unlicense.org";
    protected String projectFolder = "src/main";
    protected String projectTestFolder = "src/test";
    // this must not be OS-specific
    @Getter @Setter
    protected String sourceFolder = projectFolder + "/java";
    @Getter @Setter
    protected String testFolder = projectTestFolder + "/java";

    protected enum ENUM_PROPERTY_NAMING_TYPE {MACRO_CASE, legacy, original}

    protected static final String ENUM_PROPERTY_NAMING_DESC = "Naming convention for enum properties: 'MACRO_CASE', 'legacy' and 'original'";
    @Getter protected ENUM_PROPERTY_NAMING_TYPE enumPropertyNaming = ENUM_PROPERTY_NAMING_TYPE.MACRO_CASE;

    /**
     * -- SETTER --
     * Set whether discriminator value lookup is case-sensitive or not.
     *
     */
    @Setter protected boolean discriminatorCaseSensitive = true;
    @Getter @Setter
    protected Boolean serializableModel = false;
    @Setter protected boolean serializeBigDecimalAsString = false;
    protected String apiDocPath = "docs/";
    protected String modelDocPath = "docs/";
    @Setter protected boolean disableHtmlEscaping = false;
    @Getter @Setter
    protected String booleanGetterPrefix = "get";
    @Setter protected boolean ignoreAnyOfInEnum = false;
    @Setter protected String parentGroupId = "";
    @Setter protected String parentArtifactId = "";
    @Setter protected String parentVersion = "";
    @Setter protected boolean parentOverridden = false;
    @Getter @Setter
    protected List<String> additionalModelTypeAnnotations = new LinkedList<>();
    @Getter
    @Setter
    protected List<String> xImplementsSkip = new ArrayList<>();
    @Getter
    @Setter
    protected Map<String, List<String>> schemaImplements = new HashMap<>();
    protected Map<String, Boolean> lombokAnnotations = null;
    @Getter @Setter
    protected List<String> additionalOneOfTypeAnnotations = new LinkedList<>();
    @Setter protected List<String> additionalEnumTypeAnnotations = new LinkedList<>();
    @Setter protected List<String> additionalItemsAnnotations = new LinkedList<>();
    @Setter protected boolean itemsNotNullByDefault;
    @Getter @Setter
    protected boolean openApiNullable = true;
    @Setter protected String outputTestFolder = "";
    protected DocumentationProvider documentationProvider;
    protected AnnotationLibrary annotationLibrary;
    @Setter protected boolean implicitHeaders = false;
    @Setter protected String implicitHeadersRegex = null;
    private Pattern implicitHeadersPattern = null;
    @Setter protected boolean camelCaseDollarSign = false;
    @Setter protected boolean useJakartaEe = false;
    @Setter protected boolean containerDefaultToNull = false;
    @Getter @Setter
    protected boolean generateConstructorWithAllArgs = false;
    @Getter @Setter
    protected boolean jackson = false;
    @Getter @Setter
    protected boolean generateBuilders;
    @Setter protected boolean useRecords = false;
    // only a generator that offers the option reads it; elsewhere useRecords stays ignored, as before records moved here
    private boolean useRecordsOptionOffered = false;
    private final Map<String, Integer> recordComponentCounts = new HashMap<>();
    @Getter @Setter
    protected boolean disableDiscriminatorJsonIgnoreProperties = false;
    /**
     * useBeanValidation has been moved from child generators to AbstractJavaCodegen.
     * The reason is that getBeanValidation needs it
     */
    @Getter @Setter
    protected boolean useBeanValidation = false;
    @Getter
    @Setter
    protected boolean useJspecify;
    protected JSpecifyNullableLambda jSpecifyNullableLambda;
    protected RemoveAnnotationLambda removeAnnotationLambda;

    @Getter @Setter
    protected boolean useDeductionForOneOfInterfaces = false;

    protected Map<String, String> typeInfoDefaultImpls = new HashMap<>();

    private Map<String, String> schemaKeyToModelNameCache = new HashMap<>();

    public AbstractJavaCodegen() {
        super();

        modifyFeatureSet(features -> features
                .includeDocumentationFeatures(DocumentationFeature.Readme)
                .wireFormatFeatures(EnumSet.of(WireFormatFeature.JSON, WireFormatFeature.XML))
                .securityFeatures(EnumSet.of(
                        SecurityFeature.ApiKey,
                        SecurityFeature.BasicAuth,
                        SecurityFeature.BearerToken,
                        SecurityFeature.OAuth2_Implicit
                ))
                .excludeGlobalFeatures(
                        GlobalFeature.XMLStructureDefinitions,
                        GlobalFeature.Callbacks,
                        GlobalFeature.LinkObjects,
                        GlobalFeature.ParameterStyling
                )
                .excludeSchemaSupportFeatures(
                        SchemaSupportFeature.Polymorphism
                )
                .includeClientModificationFeatures(
                        ClientModificationFeature.BasePath
                )
        );

        supportsInheritance = true;
        modelTemplateFiles.put("model.mustache", ".java");
        apiTemplateFiles.put("api.mustache", ".java");
        apiTestTemplateFiles.put("api_test.mustache", ".java");
        modelDocTemplateFiles.put("model_doc.mustache", ".md");
        apiDocTemplateFiles.put("api_doc.mustache", ".md");

        hideGenerationTimestamp = false;

        setReservedWordsLowerCase(
                Arrays.asList(
                        // special words
                        "object", "list", "file",
                        // used as internal variables, can collide with parameter names
                        "localVarPath", "localVarQueryParams", "localVarCollectionQueryParams",
                        "localVarHeaderParams", "localVarCookieParams", "localVarFormParams", "localVarPostBody",
                        "localVarAccepts", "localVarAccept", "localVarContentTypes",
                        "localVarContentType", "localVarAuthNames", "localReturnType",
                        "ApiClient", "ApiException", "ApiResponse", "Configuration", "StringUtil",

                        // language reserved words
                        "_", "abstract", "continue", "for", "new", "switch", "assert",
                        "default", "if", "package", "synchronized", "boolean", "do", "goto", "private",
                        "this", "break", "double", "implements", "protected", "throw", "byte", "else",
                        "import", "public", "throws", "case", "enum", "instanceof", "return", "transient",
                        "catch", "extends", "int", "short", "try", "char", "final", "interface", "static",
                        "void", "class", "finally", "long", "strictfp", "volatile", "const", "float",
                        "native", "super", "while", "null", "offsetdatetime", "localdate", "localtime")
        );

        languageSpecificPrimitives = Sets.newHashSet("String",
                "boolean",
                "Boolean",
                "Double",
                "Integer",
                "Long",
                "Float",
                "Object",
                "byte[]"
        );
        instantiationTypes.put("array", "ArrayList");
        instantiationTypes.put("set", "LinkedHashSet");
        instantiationTypes.put("map", "HashMap");
        typeMapping.put("date", "Date");
        typeMapping.put("file", "File");
        typeMapping.put("AnyType", "Object");
        typeMapping.put("BigInteger", "BigInteger");
        typeMapping.put("null", "Object");
        typeMapping.put("enum", "Enum");

        importMapping.put("BigDecimal", "java.math.BigDecimal");
        importMapping.put("BigInteger", "java.math.BigInteger");
        importMapping.put("UUID", "java.util.UUID");
        importMapping.put("URI", "java.net.URI");
        importMapping.put("File", "java.io.File");
        importMapping.put("Date", "java.util.Date");
        importMapping.put("Timestamp", "java.sql.Timestamp");
        importMapping.put("Map", "java.util.Map");
        importMapping.put("HashMap", "java.util.HashMap");
        importMapping.put("Array", "java.util.List");
        importMapping.put("ArrayList", "java.util.ArrayList");
        importMapping.put("List", "java.util.*");
        importMapping.put("Set", "java.util.*");
        importMapping.put("LinkedHashSet", "java.util.LinkedHashSet");
        importMapping.put("DateTime", "org.joda.time.*");
        importMapping.put("LocalDateTime", "org.joda.time.*");
        importMapping.put("LocalDate", "org.joda.time.*");
        importMapping.put("LocalTime", "org.joda.time.*");

        cliOptions.add(new CliOption(CodegenConstants.MODEL_PACKAGE, CodegenConstants.MODEL_PACKAGE_DESC));
        cliOptions.add(new CliOption(CodegenConstants.API_PACKAGE, CodegenConstants.API_PACKAGE_DESC));
        cliOptions.add(new CliOption(CodegenConstants.INVOKER_PACKAGE, CodegenConstants.INVOKER_PACKAGE_DESC).defaultValue(this.getInvokerPackage()));
        cliOptions.add(new CliOption(CodegenConstants.GROUP_ID, CodegenConstants.GROUP_ID_DESC).defaultValue(this.getGroupId()));
        cliOptions.add(new CliOption(CodegenConstants.ARTIFACT_ID, CodegenConstants.ARTIFACT_ID_DESC).defaultValue(this.getArtifactId()));
        cliOptions.add(new CliOption(CodegenConstants.ARTIFACT_VERSION, CodegenConstants.ARTIFACT_VERSION_DESC).defaultValue(ARTIFACT_VERSION_DEFAULT_VALUE));
        cliOptions.add(new CliOption(CodegenConstants.ARTIFACT_URL, CodegenConstants.ARTIFACT_URL_DESC).defaultValue(this.getArtifactUrl()));
        cliOptions.add(new CliOption(CodegenConstants.ARTIFACT_DESCRIPTION, CodegenConstants.ARTIFACT_DESCRIPTION_DESC).defaultValue(this.getArtifactDescription()));
        cliOptions.add(new CliOption(CodegenConstants.SCM_CONNECTION, CodegenConstants.SCM_CONNECTION_DESC).defaultValue(this.getScmConnection()));
        cliOptions.add(new CliOption(CodegenConstants.SCM_DEVELOPER_CONNECTION, CodegenConstants.SCM_DEVELOPER_CONNECTION_DESC).defaultValue(this.getScmDeveloperConnection()));
        cliOptions.add(new CliOption(CodegenConstants.SCM_URL, CodegenConstants.SCM_URL_DESC).defaultValue(this.getScmUrl()));
        cliOptions.add(new CliOption(CodegenConstants.DEVELOPER_NAME, CodegenConstants.DEVELOPER_NAME_DESC).defaultValue(this.getDeveloperName()));
        cliOptions.add(new CliOption(CodegenConstants.DEVELOPER_EMAIL, CodegenConstants.DEVELOPER_EMAIL_DESC).defaultValue(this.getDeveloperEmail()));
        cliOptions.add(new CliOption(CodegenConstants.DEVELOPER_ORGANIZATION, CodegenConstants.DEVELOPER_ORGANIZATION_DESC).defaultValue(this.getDeveloperOrganization()));
        cliOptions.add(new CliOption(CodegenConstants.DEVELOPER_ORGANIZATION_URL, CodegenConstants.DEVELOPER_ORGANIZATION_URL_DESC).defaultValue(this.getDeveloperOrganizationUrl()));
        cliOptions.add(new CliOption(CodegenConstants.LICENSE_NAME, CodegenConstants.LICENSE_NAME_DESC).defaultValue(this.getLicenseName()));
        cliOptions.add(new CliOption(CodegenConstants.LICENSE_URL, CodegenConstants.LICENSE_URL_DESC).defaultValue(this.getLicenseUrl()));
        cliOptions.add(new CliOption(CodegenConstants.SOURCE_FOLDER, CodegenConstants.SOURCE_FOLDER_DESC).defaultValue(this.getSourceFolder()));
        cliOptions.add(CliOption.newBoolean(CodegenConstants.SERIALIZABLE_MODEL, CodegenConstants.SERIALIZABLE_MODEL_DESC, this.getSerializableModel()));
        cliOptions.add(CliOption.newBoolean(CodegenConstants.SERIALIZE_BIG_DECIMAL_AS_STRING, CodegenConstants.SERIALIZE_BIG_DECIMAL_AS_STRING_DESC, serializeBigDecimalAsString));
        cliOptions.add(CliOption.newBoolean(DISCRIMINATOR_CASE_SENSITIVE, "Whether the discriminator value lookup should be case-sensitive or not. This option only works for Java API client", discriminatorCaseSensitive));
        cliOptions.add(CliOption.newBoolean(CodegenConstants.HIDE_GENERATION_TIMESTAMP, CodegenConstants.HIDE_GENERATION_TIMESTAMP_DESC, this.isHideGenerationTimestamp()));
        cliOptions.add(CliOption.newBoolean(WITH_XML, "whether to include support for application/xml content type and include XML annotations in the model (works with libraries that provide support for JSON and XML)"));
        cliOptions.add(CliOption.newBoolean(USE_ONE_OF_INTERFACES, "whether to use a java interface to describe a set of oneOf options, where each option is a class that implements the interface"));

        CliOption dateLibrary = new CliOption(DATE_LIBRARY, "Option. Date library to use").defaultValue(this.getDateLibrary());
        Map<String, String> dateOptions = new HashMap<>();
        dateOptions.put("java8", "Java 8 native JSR310 (preferred for jdk 1.8+)");
        dateOptions.put("java8-localdatetime", "Java 8 using LocalDateTime (for legacy app only)");
        dateOptions.put("joda", "Joda (for legacy app only)");
        dateOptions.put("legacy", "Legacy java.util.Date");
        dateLibrary.setEnum(dateOptions);
        cliOptions.add(dateLibrary);

        cliOptions.add(CliOption.newBoolean(DISABLE_HTML_ESCAPING, "Disable HTML escaping of JSON strings when using gson (needed to avoid problems with byte[] fields)", disableHtmlEscaping));
        cliOptions.add(CliOption.newString(BOOLEAN_GETTER_PREFIX, "Set booleanGetterPrefix").defaultValue(this.getBooleanGetterPrefix()));
        cliOptions.add(CliOption.newBoolean(IGNORE_ANYOF_IN_ENUM, "Ignore anyOf keyword in enum", ignoreAnyOfInEnum));
        cliOptions.add(CliOption.newString(ADDITIONAL_ENUM_TYPE_ANNOTATIONS, "Additional annotations for enum type(class level annotations)"));
        cliOptions.add(CliOption.newString(ADDITIONAL_MODEL_TYPE_ANNOTATIONS, "Additional annotations for model type(class level annotations). List separated by semicolon(;) or new line (Linux or Windows)"));
        cliOptions.add(CliOption.newString(ADDITIONAL_ITEMS_ANNOTATIONS, "Additional annotations for list items. List separated by semicolon(;) or new line (Linux or Windows)"));
        cliOptions.add(CliOption.newString(ADDITIONAL_ONE_OF_TYPE_ANNOTATIONS, "Additional annotations for oneOf interfaces(class level annotations). List separated by semicolon(;) or new line (Linux or Windows)"));
        cliOptions.add(CliOption.newBoolean(OPENAPI_NULLABLE, "Enable OpenAPI Jackson Nullable library. Not supported by `microprofile` library.", this.openApiNullable));
        cliOptions.add(CliOption.newBoolean(IMPLICIT_HEADERS, "Skip header parameters in the generated API methods using @ApiImplicitParams annotation.", implicitHeaders));
        cliOptions.add(CliOption.newString(IMPLICIT_HEADERS_REGEX, "Skip header parameters that matches given regex in the generated API methods using @ApiImplicitParams annotation. The match is case insensitive, like HTTP header names. Note: this parameter is ignored when implicitHeaders=true"));
        cliOptions.add(CliOption.newBoolean(CAMEL_CASE_DOLLAR_SIGN, "Fix camelCase when starting with $ sign. when true : $Value when false : $value"));
        cliOptions.add(CliOption.newBoolean(USE_JAKARTA_EE, "whether to use Jakarta EE namespace instead of javax"));
        cliOptions.add(CliOption.newBoolean(CONTAINER_DEFAULT_TO_NULL, "Set containers (array, set, map) default to null"));
        cliOptions.add(CliOption.newBoolean(GENERATE_CONSTRUCTOR_WITH_ALL_ARGS, "whether to generate a constructor for all arguments").defaultValue(Boolean.FALSE.toString()));
        cliOptions.add(CliOption.newBoolean(GENERATE_BUILDERS, "Whether to generate builders for models").defaultValue(Boolean.FALSE.toString()));
        cliOptions.add(CliOption.newBoolean(DISABLE_DISCRIMINATOR_JSON_IGNORE_PROPERTIES, "Ignore discriminator field type for Jackson serialization", disableDiscriminatorJsonIgnoreProperties));

        cliOptions.add(CliOption.newString(CodegenConstants.PARENT_GROUP_ID, CodegenConstants.PARENT_GROUP_ID_DESC));
        cliOptions.add(CliOption.newString(CodegenConstants.PARENT_ARTIFACT_ID, CodegenConstants.PARENT_ARTIFACT_ID_DESC));
        cliOptions.add(CliOption.newString(CodegenConstants.PARENT_VERSION, CodegenConstants.PARENT_VERSION_DESC));
        CliOption snapShotVersion = CliOption.newString(CodegenConstants.SNAPSHOT_VERSION, CodegenConstants.SNAPSHOT_VERSION_DESC);
        Map<String, String> snapShotVersionOptions = new HashMap<>();
        snapShotVersionOptions.put("true", "Use a SnapShot Version");
        snapShotVersionOptions.put("false", "Use a Release Version");
        snapShotVersion.setEnum(snapShotVersionOptions);
        cliOptions.add(snapShotVersion);
        cliOptions.add(CliOption.newString(TEST_OUTPUT, "Set output folder for models and APIs tests").defaultValue(DEFAULT_TEST_FOLDER));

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

        CliOption enumPropertyNamingOpt = new CliOption(CodegenConstants.ENUM_PROPERTY_NAMING, ENUM_PROPERTY_NAMING_DESC);
        cliOptions.add(enumPropertyNamingOpt.defaultValue(enumPropertyNaming.name()));

        cliOptions.add(CliOption.newString(CodegenConstants.DEFAULT_TO_EMPTY_CONTAINER, CodegenConstants.DEFAULT_TO_EMPTY_CONTAINER_DESC));
    }

    /**
     * Offers the record option. The generator must check {@link #unsupportedRecordsReason()} during option validation.
     */
    protected void addUseRecordsOption(String description) {
        addSwitch(USE_RECORDS, description, useRecords);
        useRecordsOptionOffered = true;
    }

    protected void removeUseRecordsOption() {
        removeOption(USE_RECORDS);
        useRecordsOptionOffered = false;
    }

    protected boolean isRecordsSupported() {
        return false;
    }

    protected String unsupportedRecordsReason() {
        return useRecords && !isRecordsSupported()
                ? USE_RECORDS + " is not supported by the " + getName() + " generator"
                : null;
    }

    @Override
    public void processOpts() {
        useCodegenAsMustacheParentContext();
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

        convertPropertyToBooleanAndWriteBack(GENERATE_CONSTRUCTOR_WITH_ALL_ARGS, this::setGenerateConstructorWithAllArgs);
        convertPropertyToBooleanAndWriteBack(GENERATE_BUILDERS, this::setGenerateBuilders);
        if (useRecordsOptionOffered) {
            convertPropertyToBooleanAndWriteBack(USE_RECORDS, this::setUseRecords);
        }
        convertPropertyToBooleanAndWriteBack(DISABLE_DISCRIMINATOR_JSON_IGNORE_PROPERTIES, this::setDisableDiscriminatorJsonIgnoreProperties);
        if (StringUtils.isEmpty(System.getenv("JAVA_POST_PROCESS_FILE"))) {
            LOGGER.info("Environment variable JAVA_POST_PROCESS_FILE not defined so the Java code may not be properly formatted. To define it, try 'export JAVA_POST_PROCESS_FILE=\"/usr/local/bin/clang-format -i\"' (Linux/Mac)");
            LOGGER.info("NOTE: To enable file post-processing, 'enablePostProcessFile' must be set to `true` (--enable-post-process-file for CLI).");
        } else if (!this.isEnablePostProcessFile()) {
            LOGGER.info("Warning: Environment variable 'JAVA_POST_PROCESS_FILE' is set but file post-processing is not enabled. To enable file post-processing, 'enablePostProcessFile' must be set to `true` (--enable-post-process-file for CLI).");
        }

        convertPropertyToBooleanAndWriteBack(BeanValidationFeatures.USE_BEANVALIDATION, this::setUseBeanValidation);
        convertPropertyToBooleanAndWriteBack(DISABLE_HTML_ESCAPING, this::setDisableHtmlEscaping);
        convertPropertyToStringAndWriteBack(BOOLEAN_GETTER_PREFIX, this::setBooleanGetterPrefix);
        convertPropertyToBooleanAndWriteBack(IGNORE_ANYOF_IN_ENUM, this::setIgnoreAnyOfInEnum);
        convertPropertyToTypeAndWriteBack(ADDITIONAL_MODEL_TYPE_ANNOTATIONS, AbstractJavaCodegen::multiLineSplit, this::setAdditionalModelTypeAnnotations);
        convertPropertyToTypeAndWriteBack(ADDITIONAL_ONE_OF_TYPE_ANNOTATIONS, AbstractJavaCodegen::multiLineSplit, this::setAdditionalOneOfTypeAnnotations);
        convertPropertyToTypeAndWriteBack(ADDITIONAL_ENUM_TYPE_ANNOTATIONS,
                annotations -> Arrays.asList(annotations.split(";")),
                this::setAdditionalEnumTypeAnnotations);
        convertPropertyToTypeAndWriteBack(ADDITIONAL_ITEMS_ANNOTATIONS, AbstractJavaCodegen::multiLineSplit, this::setAdditionalItemsAnnotations);
        if (additionalProperties.containsKey(X_IMPLEMENTS_SKIP)) {
            this.setXImplementsSkip(getPropertyAsStringList(X_IMPLEMENTS_SKIP));
        }
        if (additionalProperties.containsKey(SCHEMA_IMPLEMENTS)) {
            this.setSchemaImplements(getPropertyAsStringListMap(SCHEMA_IMPLEMENTS));
        }

        if (additionalProperties.containsKey(CodegenConstants.INVOKER_PACKAGE)) {
            this.setInvokerPackage((String) additionalProperties.get(CodegenConstants.INVOKER_PACKAGE));
        } else if (additionalProperties.containsKey(CodegenConstants.API_PACKAGE)) {
            // guess from api package
            String derivedInvokerPackage = deriveInvokerPackageName((String) additionalProperties.get(CodegenConstants.API_PACKAGE));
            this.setInvokerPackage(derivedInvokerPackage);
            LOGGER.info("Invoker Package Name, originally not set, is now derived from api package name: {}", derivedInvokerPackage);
        } else if (additionalProperties.containsKey(CodegenConstants.MODEL_PACKAGE)) {
            // guess from model package
            String derivedInvokerPackage = deriveInvokerPackageName((String) additionalProperties.get(CodegenConstants.MODEL_PACKAGE));
            this.setInvokerPackage(derivedInvokerPackage);
            LOGGER.info("Invoker Package Name, originally not set, is now derived from model package name: {}",
                    derivedInvokerPackage);
        } else {
            //not set, use default to be passed to template
            additionalProperties.put(CodegenConstants.INVOKER_PACKAGE, invokerPackage);
        }

        if (!additionalProperties.containsKey(CodegenConstants.MODEL_PACKAGE)) {
            additionalProperties.put(CodegenConstants.MODEL_PACKAGE, modelPackage);
        }

        if (!additionalProperties.containsKey(CodegenConstants.API_PACKAGE)) {
            additionalProperties.put(CodegenConstants.API_PACKAGE, apiPackage);
        }

        if (additionalProperties.containsKey(CodegenConstants.GROUP_ID)) {
            this.setGroupId((String) additionalProperties.get(CodegenConstants.GROUP_ID));
        } else {
            //not set, use to be passed to template
            additionalProperties.put(CodegenConstants.GROUP_ID, groupId);
        }

        if (additionalProperties.containsKey(CodegenConstants.ARTIFACT_ID)) {
            this.setArtifactId((String) additionalProperties.get(CodegenConstants.ARTIFACT_ID));
        } else {
            //not set, use to be passed to template
            additionalProperties.put(CodegenConstants.ARTIFACT_ID, artifactId);
        }

        if (additionalProperties.containsKey(CodegenConstants.ARTIFACT_URL)) {
            this.setArtifactUrl((String) additionalProperties.get(CodegenConstants.ARTIFACT_URL));
        } else {
            additionalProperties.put(CodegenConstants.ARTIFACT_URL, artifactUrl);
        }

        if (additionalProperties.containsKey(CodegenConstants.ARTIFACT_DESCRIPTION)) {
            this.setArtifactDescription((String) additionalProperties.get(CodegenConstants.ARTIFACT_DESCRIPTION));
        } else {
            additionalProperties.put(CodegenConstants.ARTIFACT_DESCRIPTION, artifactDescription);
        }

        if (additionalProperties.containsKey(CodegenConstants.SCM_CONNECTION)) {
            this.setScmConnection((String) additionalProperties.get(CodegenConstants.SCM_CONNECTION));
        } else {
            additionalProperties.put(CodegenConstants.SCM_CONNECTION, scmConnection);
        }

        if (additionalProperties.containsKey(CodegenConstants.SCM_DEVELOPER_CONNECTION)) {
            this.setScmDeveloperConnection((String) additionalProperties.get(CodegenConstants.SCM_DEVELOPER_CONNECTION));
        } else {
            additionalProperties.put(CodegenConstants.SCM_DEVELOPER_CONNECTION, scmDeveloperConnection);
        }

        if (additionalProperties.containsKey(CodegenConstants.SCM_URL)) {
            this.setScmUrl((String) additionalProperties.get(CodegenConstants.SCM_URL));
        } else {
            additionalProperties.put(CodegenConstants.SCM_URL, scmUrl);
        }

        if (additionalProperties.containsKey(CodegenConstants.DEVELOPER_NAME)) {
            this.setDeveloperName((String) additionalProperties.get(CodegenConstants.DEVELOPER_NAME));
        } else {
            additionalProperties.put(CodegenConstants.DEVELOPER_NAME, developerName);
        }

        if (additionalProperties.containsKey(CodegenConstants.DEVELOPER_EMAIL)) {
            this.setDeveloperEmail((String) additionalProperties.get(CodegenConstants.DEVELOPER_EMAIL));
        } else {
            additionalProperties.put(CodegenConstants.DEVELOPER_EMAIL, developerEmail);
        }

        if (additionalProperties.containsKey(CodegenConstants.DEVELOPER_ORGANIZATION)) {
            this.setDeveloperOrganization((String) additionalProperties.get(CodegenConstants.DEVELOPER_ORGANIZATION));
        } else {
            additionalProperties.put(CodegenConstants.DEVELOPER_ORGANIZATION, developerOrganization);
        }

        if (additionalProperties.containsKey(CodegenConstants.DEVELOPER_ORGANIZATION_URL)) {
            this.setDeveloperOrganizationUrl((String) additionalProperties.get(CodegenConstants.DEVELOPER_ORGANIZATION_URL));
        } else {
            additionalProperties.put(CodegenConstants.DEVELOPER_ORGANIZATION_URL, developerOrganizationUrl);
        }

        convertPropertyToStringAndWriteBack(CodegenConstants.MODEL_PACKAGE, this::setModelPackage);
        convertPropertyToStringAndWriteBack(CodegenConstants.API_PACKAGE, this::setApiPackage);
        convertPropertyToStringAndWriteBack(CodegenConstants.GROUP_ID, this::setGroupId);
        convertPropertyToStringAndWriteBack(CodegenConstants.ARTIFACT_ID, this::setArtifactId);
        convertPropertyToStringAndWriteBack(CodegenConstants.ARTIFACT_URL, this::setArtifactUrl);
        convertPropertyToStringAndWriteBack(CodegenConstants.ARTIFACT_DESCRIPTION, this::setArtifactDescription);
        convertPropertyToStringAndWriteBack(CodegenConstants.SCM_CONNECTION, this::setScmConnection);
        convertPropertyToStringAndWriteBack(CodegenConstants.SCM_DEVELOPER_CONNECTION, this::setScmDeveloperConnection);
        convertPropertyToStringAndWriteBack(CodegenConstants.SCM_URL, this::setScmUrl);
        convertPropertyToStringAndWriteBack(CodegenConstants.DEVELOPER_NAME, this::setDeveloperName);
        convertPropertyToStringAndWriteBack(CodegenConstants.DEVELOPER_EMAIL, this::setDeveloperEmail);
        convertPropertyToStringAndWriteBack(CodegenConstants.DEVELOPER_ORGANIZATION, this::setDeveloperOrganization);
        convertPropertyToStringAndWriteBack(CodegenConstants.DEVELOPER_ORGANIZATION_URL, this::setDeveloperOrganizationUrl);
        convertPropertyToStringAndWriteBack(CodegenConstants.LICENSE_NAME, this::setLicenseName);
        convertPropertyToStringAndWriteBack(CodegenConstants.LICENSE_URL, this::setLicenseUrl);
        convertPropertyToStringAndWriteBack(CodegenConstants.SOURCE_FOLDER, this::setSourceFolder);
        convertPropertyToBooleanAndWriteBack(CodegenConstants.SERIALIZABLE_MODEL, this::setSerializableModel);
        convertPropertyToStringAndWriteBack(CodegenConstants.LIBRARY, this::setLibrary);
        convertPropertyToBooleanAndWriteBack(CodegenConstants.SERIALIZE_BIG_DECIMAL_AS_STRING, this::setSerializeBigDecimalAsString);
        // need to put back serializableModel (boolean) into additionalProperties as value in additionalProperties is string
        // additionalProperties.put(CodegenConstants.SERIALIZABLE_MODEL, serializableModel);

        // By default, the discriminator lookup should be case sensitive. There is nothing in the OpenAPI specification
        // that indicates the lookup should be case insensitive. However, some implementations perform
        // a case-insensitive lookup.
        convertPropertyToBooleanAndWriteBack(DISCRIMINATOR_CASE_SENSITIVE, this::setDiscriminatorCaseSensitive);
        convertPropertyToBooleanAndWriteBack(WITH_XML, this::setWithXml);
        convertPropertyToBooleanAndWriteBack(OPENAPI_NULLABLE, this::setOpenApiNullable);
        convertPropertyToStringAndWriteBack(CodegenConstants.PARENT_GROUP_ID, this::setParentGroupId);
        convertPropertyToStringAndWriteBack(CodegenConstants.PARENT_ARTIFACT_ID, this::setParentArtifactId);
        convertPropertyToStringAndWriteBack(CodegenConstants.PARENT_VERSION, this::setParentVersion);
        convertPropertyToBooleanAndWriteBack(IMPLICIT_HEADERS, this::setImplicitHeaders);
        convertPropertyToStringAndWriteBack(IMPLICIT_HEADERS_REGEX, this::setImplicitHeadersRegex);
        convertPropertyToBooleanAndWriteBack(CAMEL_CASE_DOLLAR_SIGN, this::setCamelCaseDollarSign);
        convertPropertyToBooleanAndWriteBack(USE_ONE_OF_INTERFACES, this::setUseOneOfInterfaces);
        convertPropertyToStringAndWriteBack(CodegenConstants.ENUM_PROPERTY_NAMING, this::setEnumPropertyNaming);
        convertPropertyToBooleanAndWriteBack(USE_JSPECIFY, this::setUseJspecify);
        convertPropertyToBooleanAndWriteBack(USE_DEDUCTION_FOR_ONE_OF_INTERFACES, this::setUseDeductionForOneOfInterfaces);

        if (!StringUtils.isEmpty(parentGroupId) && !StringUtils.isEmpty(parentArtifactId) && !StringUtils.isEmpty(parentVersion)) {
            additionalProperties.put("parentOverridden", true);
        }

        // make api and model doc path available in mustache template
        additionalProperties.put("apiDocPath", apiDocPath);
        additionalProperties.put("modelDocPath", modelDocPath);

        importMapping.put("List", "java.util.List");
        importMapping.put("Set", "java.util.Set");

        this.sanitizeConfig();

        // optional jackson mappings for BigDecimal support
        if (serializeBigDecimalAsString) {
            importMapping.put("JsonFormat", "com.fasterxml.jackson.annotation.JsonFormat");
        }

        // imports for pojos
        importMapping.put("ApiModelProperty", "io.swagger.annotations.ApiModelProperty");
        importMapping.put("ApiModel", "io.swagger.annotations.ApiModel");
        importMapping.put("Schema", "io.swagger.v3.oas.annotations.media.Schema");
        importMapping.put("BigDecimal", "java.math.BigDecimal");
        importMapping.put("JsonDeserialize", "com.fasterxml.jackson.databind.annotation.JsonDeserialize");
        importMapping.put("JsonProperty", "com.fasterxml.jackson.annotation.JsonProperty");
        importMapping.put("JsonSubTypes", "com.fasterxml.jackson.annotation.JsonSubTypes");
        importMapping.put("JsonTypeInfo", "com.fasterxml.jackson.annotation.JsonTypeInfo");
        importMapping.put("JsonTypeName", "com.fasterxml.jackson.annotation.JsonTypeName");
        importMapping.put("JsonCreator", "com.fasterxml.jackson.annotation.JsonCreator");
        importMapping.put("JsonValue", "com.fasterxml.jackson.annotation.JsonValue");
        importMapping.put("JsonIgnore", "com.fasterxml.jackson.annotation.JsonIgnore");
        importMapping.put("JsonIgnoreProperties", "com.fasterxml.jackson.annotation.JsonIgnoreProperties");
        importMapping.put("JsonInclude", "com.fasterxml.jackson.annotation.JsonInclude");
        if (openApiNullable) {
            importMapping.put("JsonNullable", "org.openapitools.jackson.nullable.JsonNullable");
        }
        importMapping.put("SerializedName", "com.google.gson.annotations.SerializedName");
        importMapping.put("TypeAdapter", "com.google.gson.TypeAdapter");
        importMapping.put("JsonAdapter", "com.google.gson.annotations.JsonAdapter");
        importMapping.put("JsonReader", "com.google.gson.stream.JsonReader");
        importMapping.put("JsonWriter", "com.google.gson.stream.JsonWriter");
        importMapping.put("IOException", "java.io.IOException");
        importMapping.put("Arrays", "java.util.Arrays");
        importMapping.put("Objects", "java.util.Objects");
        importMapping.put("StringUtil", invokerPackage + ".StringUtil");
        // import JsonCreator if JsonProperty is imported
        // used later in recursive import in postProcessingModels
        importMapping.put("com.fasterxml.jackson.annotation.JsonProperty", "com.fasterxml.jackson.annotation.JsonCreator");

        convertPropertyToBooleanAndWriteBack(SUPPORT_ASYNC, this::setSupportAsync);
        convertPropertyToStringAndWriteBack(DATE_LIBRARY, this::setDateLibrary);

        if ("joda".equals(dateLibrary)) {
            additionalProperties.put("joda", "true");
            typeMapping.put("date", "LocalDate");
            typeMapping.put("DateTime", "DateTime");
            importMapping.put("LocalDate", "org.joda.time.LocalDate");
            importMapping.put("DateTime", "org.joda.time.DateTime");
        } else if (dateLibrary.startsWith("java8")) {
            additionalProperties.put("java8", "true");
            additionalProperties.put("jsr310", "true");
            typeMapping.put("date", "LocalDate");
            importMapping.put("LocalDate", "java.time.LocalDate");
            typeMapping.put("time-local","LocalTime");
            importMapping.put("LocalTime", "java.time.LocalTime");
            typeMapping.put("date-time-local", "LocalDateTime");
            importMapping.put("LocalDateTime", "java.time.LocalDateTime");
            if ("java8-localdatetime".equals(dateLibrary)) {
                typeMapping.put("DateTime", "LocalDateTime");
            } else {
                typeMapping.put("DateTime", "OffsetDateTime");
                importMapping.put("OffsetDateTime", "java.time.OffsetDateTime");
            }
        } else if (dateLibrary.equals("legacy")) {
            additionalProperties.put("legacyDates", "true");
        }

        convertPropertyToStringAndWriteBack(TEST_OUTPUT, this::setOutputTestFolder);
        convertPropertyToBooleanAndWriteBack(USE_JAKARTA_EE, this::setUseJakartaEe);
        if (useJakartaEe) {
            applyJakartaPackage();
        } else {
            applyJavaxPackage();
        }
        if (!additionalItemsAnnotations.isEmpty()) {
            // detect if @NotNull is present in the additionalItemsAnnotations
            setItemsNotNullByDefault(additionalItemsAnnotations.contains("@NotNull") ||
                    additionalItemsAnnotations.contains("@" + additionalProperties.get(JAVAX_PACKAGE)+".validation.constraints.NotNull"));
        }

        convertPropertyToBooleanAndWriteBack(CONTAINER_DEFAULT_TO_NULL, this::setContainerDefaultToNull);

        additionalProperties.put("sanitizeGeneric", (Mustache.Lambda) (fragment, writer) -> {
            String content = removeAnnotations(fragment.execute());
            for (final String s : List.of("<", ">", ",", " ")) {
                content = content.replace(s, "");
            }
            writer.write(content);
        });
        this.removeAnnotationLambda = new RemoveAnnotationLambda();
        additionalProperties.put("removeAnnotations", removeAnnotationLambda);
        additionalProperties.put("sanitizeDataType", (Mustache.Lambda) (fragment, writer) -> {
            writer.write(sanitizeDataType(fragment.execute()));
        });
    }

    private static List<String> multiLineSplit(String value) {
        return Arrays.asList(value.trim().split("\\s*(;|\\r?\\n)\\s*"));
    }

    /**
     * Analyse and post process all Models.
     *
     * @param objs the models map.
     * @return the processed models map.
     **/
    @Override
    public Map<String, ModelsMap> postProcessAllModels(Map<String, ModelsMap> objs) {
        objs = super.postProcessAllModels(objs);
        objs = super.updateAllModels(objs);

        Map<String, CodegenModel> allModels = getAllModels(objs);

        if (!additionalModelTypeAnnotations.isEmpty()) {
            for (String modelName : objs.keySet()) {
                Map<String, Object> models = objs.get(modelName);
                models.put(ADDITIONAL_MODEL_TYPE_ANNOTATIONS, additionalModelTypeAnnotations);
            }
        }

        if (!additionalOneOfTypeAnnotations.isEmpty()) {
            for (String modelName : objs.keySet()) {
                Map<String, Object> models = objs.get(modelName);
                models.put(ADDITIONAL_ONE_OF_TYPE_ANNOTATIONS, additionalOneOfTypeAnnotations);
            }
        }

        if (!additionalEnumTypeAnnotations.isEmpty()) {
            for (String modelName : objs.keySet()) {
                Map<String, Object> models = objs.get(modelName);
                models.put(ADDITIONAL_ENUM_TYPE_ANNOTATIONS, additionalEnumTypeAnnotations);
            }
        }

        // Resolve x-jackson-default-impl and typeInfoDefaultImpls into x-jackson-resolved-default-impl
        // on each model. This drives defaultImpl = ... in @JsonTypeInfo for both deduction-based
        // and discriminator-based oneOf interfaces.
        if (!typeInfoDefaultImpls.isEmpty() || allModels.values().stream()
                .anyMatch(cm -> cm.vendorExtensions.containsKey(VendorExtension.X_JACKSON_DEFAULT_IMPL.getName()))) {
            for (CodegenModel cm : allModels.values()) {
                String resolved = JacksonDefaultImplResolver.resolve(
                        typeInfoDefaultImpls, cm, this::toModelName, allModels.keySet(), LOGGER::warn);
                if (resolved != null && !resolved.isBlank()) {
                    cm.vendorExtensions.put(JacksonDefaultImplResolver.RESOLVED_DEFAULT_IMPL, resolved);
                    // When a discriminator is present, the typeInfoAnnotation partial is rendered
                    // inside {{#discriminator}}, so the template engine resolves 'vendorExtensions'
                    // against CodegenDiscriminator (not CodegenModel). Store there too.
                    if (cm.discriminator != null) {
                        cm.discriminator.getVendorExtensions().put(JacksonDefaultImplResolver.RESOLVED_DEFAULT_IMPL, resolved);
                    }
                }
            }
        }

        /*
         Add parentVars and parentRequiredVars to every Model which has a parent.
         Add isInherited to every model which has children.
         This allows
            the generation of fluent setter methods for inherited properties
            the generation of all arg constructors
         ps: This code was specific to SpringCodeGen and now is available to all java generators.
        */
        for (ModelsMap modelsAttrs : objs.values()) {
            for (ModelMap mo : modelsAttrs.getModels()) {
                CodegenModel codegenModel = mo.getModel();
                Set<String> inheritedImports = new HashSet<>();
                Map<String, CodegenProperty> propertyHash = new HashMap<>(codegenModel.vars.size());
                for (final CodegenProperty property : codegenModel.vars) {
                    propertyHash.put(property.name, property);
                }
                List<CodegenModel> parentModelList = getParentModelList(codegenModel);
                if (generateBuilders && codegenModel.additionalPropertiesType == null) {
                    // a builder reaches the map of the nearest ancestor that declares one
                    parentModelList.stream()
                            .map(parentCodegenModel -> parentCodegenModel.additionalPropertiesType)
                            .filter(Objects::nonNull)
                            .findFirst()
                            .ifPresent(type -> {
                                codegenModel.vendorExtensions.put("x-inherited-additional-properties-type", type);
                                // the builder setter takes a Map
                                if (codegenModel.getImports().add("Map")) {
                                    inheritedImports.add("Map");
                                }
                            });
                }
                for (CodegenModel parentCodegenModel : parentModelList) {
                    for (final CodegenProperty property : parentCodegenModel.vars) {
                        // helper list of parentVars simplifies templating
                        if (!propertyHash.containsKey(property.name)) {
                            propertyHash.put(property.name, property);
                            final CodegenProperty parentVar = property.clone();
                            parentVar.isInherited = true;
                            LOGGER.debug("adding parent variable {} to {}", property.name, codegenModel.name);
                            codegenModel.parentVars.add(parentVar);
                            Set<String> imports = parentVar.getImports(true, this.importBaseType, generatorMetadata.getFeatureSet()).stream().filter(Objects::nonNull).collect(Collectors.toSet());
                            for (String imp : imports) {
                                // Avoid dupes
                                if (!codegenModel.getImports().contains(imp)) {
                                    inheritedImports.add(imp);
                                    codegenModel.getImports().add(imp);
                                }
                            }
                        }
                    }
                }
                if (codegenModel.getParentModel() != null) {
                    codegenModel.parentRequiredVars = new ArrayList<>(codegenModel.getParentModel().requiredVars);
                }
                // There must be a better way ...
                for (String imp : inheritedImports) {
                    String qimp = importMapping().get(imp);
                    if (qimp != null) {
                        Map<String, String> toAdd = new HashMap<>();
                        toAdd.put("import", qimp);
                        modelsAttrs.getImports().add(toAdd);
                    }
                }
            }
        }

        if (isGenerateConstructorWithAllArgs()) {
            // conditionally force the generation of all args constructor.
            for (CodegenModel cm : allModels.values()) {
                if (isConstructorWithAllArgsAllowed(cm)) {
                    cm.vendorExtensions.put("x-java-all-args-constructor", true);
                    List<Object> constructorArgs = new ArrayList<>();
                    // vendorExtensions.x-java-all-args-constructor-vars should be equivalent to allVars
                    // but it is not reliable when openapiNormalizer.REFACTOR_ALLOF_WITH_PROPERTIES_ONLY is disabled
                    cm.vendorExtensions.put("x-java-all-args-constructor-vars", constructorArgs);
                    if (cm.vars.size() + cm.parentVars.size() != cm.allVars.size()) {
                        once(LOGGER).warn("Unexpected allVars for {} expecting:{} vars. actual:{} vars", cm.name, cm.vars.size() + cm.parentVars.size(), cm.allVars.size());
                    }
                    constructorArgs.addAll(cm.vars);
                    constructorArgs.addAll(cm.parentVars);
                }
            }
        }

        return objs;
    }

    /**
     * Largest number of components of a generated record. Measured: javac accepts 254 constructor parameters, but
     * Jackson's method-handle path on Spring Boot 4 fails for 254 ("bad parameter count 256") and works for 253;
     * the rest is margin.
     */
    private static final int RECORD_MAX_COMPONENTS = 250;

    /** Component names whose accessor would clash with the static {@code builder()} and {@code toBuilder()} of a record. */
    private static final Set<String> RECORD_BUILDER_CLASHING_COMPONENT_NAMES = new HashSet<>(Arrays.asList(
            "builder", "toBuilder"));

    /** Names that a record component cannot have (JLS 8.10.1). */
    private static final Set<String> RECORD_FORBIDDEN_COMPONENT_NAMES = new HashSet<>(Arrays.asList(
            "clone", "finalize", "getClass", "hashCode", "notify", "notifyAll", "toString", "wait"));

    /** The extensions of a property that carry annotation texts, in the order of the targets of a class: field, getter, setter. */
    private static final List<String> RECORD_EXTRA_ANNOTATION_EXTENSIONS = Collections.unmodifiableList(Arrays.asList(
            "x-field-extra-annotation", "x-extra-annotation", "x-setter-extra-annotation"));

    /** A constructor call in a default value, as {@code toDefaultValue} writes it: {@code new Sub()}, {@code new Sub().x("a")}. */
    private static final Pattern RECORD_DEFAULT_CONSTRUCTOR_CALL = Pattern.compile("(?<![\\w.])new (\\w+)\\(");

    /** An annotation in an extension text: {@code @Name} or {@code @pkg.Name}, group 1 is the dotted name, the simple name is its last segment; a match inside an argument or a string only keeps a model a class. */
    private static final Pattern RECORD_ANNOTATION_NAME = Pattern.compile("@([\\p{L}\\p{N}_$.]+)");

    /** Returns an extra reason to keep the model a class, or null. */
    protected String reasonForRecordModel(CodegenModel cm) {
        return null;
    }

    protected String reasonForRecordParent(CodegenModel cm) {
        return cm.parent != null ? "it has a parent (" + cm.parent + ")" : null;
    }

    /** A family reason may name the affected member. */
    protected String reasonForRecordFamilyMember(CodegenModel cm) {
        return null;
    }

    protected String reasonForRecordComponent(CodegenModel cm, CodegenProperty cp) {
        return null;
    }

    protected void adjustRecordReasons(List<CodegenModel> candidates, Map<String, String> reasons) {
    }

    protected void decorateRecord(CodegenModel cm) {
    }

    protected String reasonForAdditionalProperties(CodegenModel cm) {
        return "it has additionalProperties, which a record receives only through Jackson 2.18 or later";
    }

    /**
     * Decides for every model whether it is generated as a record and stores the decision in the vendor
     * extension {@code x-is-record}. A model that stays a class is logged with the reason. A generator that offers
     * the option calls it from its {@code postProcessAllModels} when {@code useRecords} is set.
     */
    protected void markRecordModels(Map<String, CodegenModel> allModels) {
        Map<String, List<CodegenModel>> oneOfInterfacesOfMember = new HashMap<>();
        for (CodegenModel cm : allModels.values()) {
            if (Boolean.TRUE.equals(cm.vendorExtensions.get(X_IS_ONE_OF_INTERFACE)) && cm.oneOf != null) {
                for (String member : cm.oneOf) {
                    oneOfInterfacesOfMember.computeIfAbsent(member, k -> new ArrayList<>()).add(cm);
                }
            }
        }

        Map<String, String> constructedByDefault = modelsConstructedByDefault(allModels);

        // an allOf family (a parent with a discriminator of its own and the models that extend it) is decided as a whole
        Map<String, List<CodegenModel>> familyOfParent = allOfFamilies(allModels);
        Map<String, String> parentOfMember = new HashMap<>();
        familyOfParent.forEach((parent, members) -> members.forEach(member -> parentOfMember.putIfAbsent(member.classname, parent)));

        List<CodegenModel> candidates = new ArrayList<>();
        Map<String, String> reasons = new HashMap<>();
        Map<String, List<Map<String, String>>> accessorsOfModel = new HashMap<>();
        for (CodegenModel cm : allModels.values()) {
            // enums and oneOf interfaces are untouched; aliases (a schema that is only a $ref or a primitive) are
            // never written as a model file (DefaultGenerator skips CodegenModel.isAlias), so they get no decision
            if (cm.isEnum || cm.isAlias || Boolean.TRUE.equals(cm.vendorExtensions.get(X_IS_ONE_OF_INTERFACE))) {
                continue;
            }
            candidates.add(cm);
            if (familyOfParent.containsKey(cm.classname) || parentOfMember.containsKey(cm.classname)) {
                continue;
            }
            List<Map<String, String>> discriminatorAccessors = new ArrayList<>();
            String reason = reasonForClass(cm, constructedByDefault);
            if (reason == null) {
                reason = oneOfDiscriminatorAccessors(cm, cm.vars, oneOfInterfacesWithEnclosing(cm.classname, oneOfInterfacesOfMember),
                        discriminatorAccessors);
            }
            if (reason != null) {
                reasons.put(cm.classname, reason);
            }
            accessorsOfModel.put(cm.classname, discriminatorAccessors);
        }
        Map<String, String> familyCauses = new HashMap<>();
        for (Map.Entry<String, List<CodegenModel>> family : familyOfParent.entrySet()) {
            String cause = reasonForFamily(allModels.get(family.getKey()), family.getValue(),
                    constructedByDefault, oneOfInterfacesOfMember, accessorsOfModel);
            if (cause != null) {
                keepFamilyAsClasses(family.getKey(), family.getValue(), cause, reasons);
                familyCauses.put(family.getKey(), cause);
            }
        }
        // a family whose member stays a class for a reason found below (a parameter object) stays classes as a whole,
        // and what that puts below a parameter object is decided again
        int decided;
        do {
            decided = reasons.size();
            adjustRecordReasons(candidates, reasons);
            for (Map.Entry<String, List<CodegenModel>> family : familyOfParent.entrySet()) {
                if (familyCauses.containsKey(family.getKey())) {
                    continue;
                }
                List<CodegenModel> everyone = new ArrayList<>(family.getValue());
                everyone.add(allModels.get(family.getKey()));
                for (CodegenModel member : everyone) {
                    String reason = reasons.get(member.classname);
                    if (reason != null) {
                        String cause = "model '" + member.classname + "' is generated as a class: " + reason;
                        keepFamilyAsClasses(family.getKey(), family.getValue(), cause, reasons);
                        familyCauses.put(family.getKey(), cause);
                        break;
                    }
                }
            }
            keepParentsOfClassesAsClasses(candidates, allModels, familyOfParent, reasons);
        } while (reasons.size() != decided);

        Logger logger = LoggerFactory.getLogger(getClass());
        for (CodegenModel cm : candidates) {
            String reason = reasons.get(cm.classname);
            if (reason != null) {
                logger.info("{}: model '{}' is generated as a class: {}", USE_RECORDS, cm.classname, reason);
                continue;
            }
            if (familyOfParent.containsKey(cm.classname)) {
                // the parent of a family becomes an interface with one accessor for each property
                cm.vendorExtensions.put("x-is-record-interface", true);
                cm.vars = accessorsOfInterface(cm);
                continue;
            }
            cm.vendorExtensions.put("x-is-record", true);
            String parentName = parentOfMember.get(cm.classname);
            if (parentName != null) {
                // a child is a flat record of all properties, the parent's first, and implements the parent
                List<CodegenProperty> inherited = new ArrayList<>();
                cm.vars = recordComponentsOfChild(cm, inherited);
                inherited.forEach(cp -> cp.vendorExtensions.put("x-record-inherited", true));
                cm.hasVars = !cm.vars.isEmpty();
                List<String> implemented = new ArrayList<>();
                implemented.add(parentName);
                implemented.addAll(getObjectAsStringList(cm.vendorExtensions.get(CodegenConstants.X_IMPLEMENTS)));
                cm.vendorExtensions.put(CodegenConstants.X_IMPLEMENTS, implemented);
            }
            decorateRecord(cm);
            recordComponentCounts.put(cm.classname, recordComponentCount(cm, cm.vars));
            boolean hasInitialValue = false;
            for (CodegenProperty cp : cm.vars) {
                String initialValue = recordInitialValue(cp);
                if (initialValue != null) {
                    cp.vendorExtensions.put("x-record-initial-value", initialValue);
                    hasInitialValue = true;
                }
            }
            // the compact constructor also gives the additionalProperties component its empty map
            cm.vendorExtensions.put("x-record-has-initial-values", hasInitialValue || StringUtils.isNotEmpty(cm.additionalPropertiesType));
            cm.vendorExtensions.put("x-record-discriminator-accessors", accessorsOfModel.get(cm.classname));
            cm.vendorExtensions.put("x-record-masks-password", cm.vars.stream().anyMatch(cp -> cp.isPassword));
        }
    }

    /**
     * The allOf families: a model without a parent that has children, keyed by its class name, with every model
     * that extends it directly or through another (the children the codegen collects). Only a model that is not an
     * enum, alias or oneOf interface heads a family; the children of any other model keep their own reason.
     */
    private Map<String, List<CodegenModel>> allOfFamilies(Map<String, CodegenModel> allModels) {
        Map<String, List<CodegenModel>> families = new TreeMap<>();
        for (CodegenModel cm : allModels.values()) {
            if (cm.isEnum || cm.isAlias || Boolean.TRUE.equals(cm.vendorExtensions.get(X_IS_ONE_OF_INTERFACE))
                    || cm.parent != null || cm.children == null || cm.children.isEmpty()) {
                continue;
            }
            List<CodegenModel> members = new ArrayList<>(cm.children);
            members.sort(Comparator.comparing(m -> m.classname));
            families.put(cm.classname, members);
        }
        return families;
    }

    /**
     * Defence in depth: a class cannot extend a record or an interface that is generated for its parent, so a model
     * that stays a class keeps its parent (and the parent's family) a class too.
     */
    private void keepParentsOfClassesAsClasses(List<CodegenModel> candidates, Map<String, CodegenModel> allModels,
                                               Map<String, List<CodegenModel>> familyOfParent, Map<String, String> reasons) {
        for (CodegenModel cm : candidates) {
            if (cm.parent == null || !reasons.containsKey(cm.classname) || reasons.containsKey(cm.parent)) {
                continue;
            }
            String cause = "its child '" + cm.classname + "' is generated as a class";
            List<CodegenModel> members = familyOfParent.get(cm.parent);
            if (members != null) {
                keepFamilyAsClasses(cm.parent, members, cause, reasons);
            } else {
                reasons.put(cm.parent, cause);
            }
        }
    }

    private void keepFamilyAsClasses(String parent, List<CodegenModel> members, String cause, Map<String, String> reasons) {
        reasons.putIfAbsent(parent, "it is the parent of a family that cannot be records: " + cause);
        String reason = "its family, with the parent '" + parent + "', cannot be records: " + cause;
        members.forEach(member -> reasons.putIfAbsent(member.classname, reason));
    }

    /**
     * Whether the family of {@code parent} can be records, decided for all its members together. The parent becomes
     * an interface and each child a record of all properties, so it must have a discriminator of its own, children
     * that extend it directly and do not redeclare one of its properties, by schema name or by Java name (the child's
     * definition would win in the record, but the interface and the class would disagree), no additionalProperties
     * and no oneOf or anyOf, must not be a oneOf member itself, its mapping must not name the parent (an interface
     * cannot be read under its own name) and the parent must not be its own Jackson default implementation.
     * Then every member must pass the checks of a single model, also for the properties it inherits.
     * Returns the cause that keeps the whole family as classes, or null when it qualifies.
     */
    private String reasonForFamily(CodegenModel parent, List<CodegenModel> members,
                                   Map<String, String> constructedByDefault,
                                   Map<String, List<CodegenModel>> oneOfInterfacesOfMember,
                                   Map<String, List<Map<String, String>>> accessorsOfModel) {
        if (parent.discriminator == null) {
            return "the parent has no discriminator of its own";
        }
        for (CodegenModel member : members) {
            if (!parent.classname.equals(member.parent)) {
                return "the hierarchy is deeper than one level ('" + member.classname + "' extends '" + member.parent + "')";
            }
            if (member.isEnum || member.isAlias || Boolean.TRUE.equals(member.vendorExtensions.get(X_IS_ONE_OF_INTERFACE))) {
                return "'" + member.classname + "' is not a model with properties";
            }
            if (member.hasChildren || (member.children != null && !member.children.isEmpty())) {
                return "'" + member.classname + "' has child models of its own";
            }
            // a child inherits the parent's discriminator into its model, so only the schema tells one of its own
            Schema memberSchema = ModelUtils.getSchema(openAPI, member.schemaName);
            if (memberSchema != null && memberSchema.getDiscriminator() != null) {
                return "'" + member.classname + "' has a discriminator of its own";
            }
        }
        if (StringUtils.isNotEmpty(parent.additionalPropertiesType)) {
            return "the parent has additionalProperties";
        }
        if ((parent.oneOf != null && !parent.oneOf.isEmpty()) || (parent.anyOf != null && !parent.anyOf.isEmpty())) {
            return "the parent is a oneOf or anyOf composition";
        }
        List<CodegenModel> parentInterfaces = oneOfInterfacesOfMember.get(parent.classname);
        if (parentInterfaces != null && !parentInterfaces.isEmpty()) {
            return "the parent is a member of the oneOf interface " + parentInterfaces.get(0).classname;
        }
        for (CodegenDiscriminator.MappedModel mapped : parent.discriminator.getMappedModels()) {
            if (parent.classname.equals(mapped.getModelName())) {
                return "the discriminator mapping names the parent itself ('" + mapped.getMappingName() + "')";
            }
        }
        // the default implementation is resolved by the superclass before the records are decided, as a generated model
        // name (prefix and suffix applied) or as an external class, so the parent's own class name is the form to compare
        if (parent.classname.equals(parent.vendorExtensions.get(JacksonDefaultImplResolver.RESOLVED_DEFAULT_IMPL))) {
            return "the parent is the Jackson default implementation of its own discriminator (defaultImpl would name an interface)";
        }
        // a child's record has one component per Java name, so a child property is a redeclaration when it has the
        // name in the schema or the Java name of a parent property ('my_color' and 'myColor' are both 'myColor')
        Map<String, CodegenProperty> parentByBaseName = new HashMap<>();
        Map<String, CodegenProperty> parentByJavaName = new HashMap<>();
        parent.vars.forEach(cp -> {
            parentByBaseName.put(cp.baseName, cp);
            parentByJavaName.put(cp.name, cp);
        });
        for (CodegenModel member : members) {
            for (CodegenProperty cp : member.vars) {
                if (parentByBaseName.containsKey(cp.baseName)) {
                    return "'" + member.classname + "' redeclares the property '" + cp.baseName + "' of the parent";
                }
                CodegenProperty sameName = parentByJavaName.get(cp.name);
                if (sameName != null) {
                    return "'" + member.classname + "' has the property '" + cp.baseName + "' with the Java name '" + cp.name
                            + "' of the parent's property '" + sameName.baseName + "'";
                }
            }
        }
        List<CodegenModel> everyone = new ArrayList<>();
        everyone.add(parent);
        everyone.addAll(members);
        for (CodegenModel member : everyone) {
            String reason = reasonForRecordFamilyMember(member);
            if (reason != null) {
                return reason;
            }
        }
        String reason = reasonForComponents(parent, parent.vars, constructedByDefault);
        if (reason != null) {
            return "model '" + parent.classname + "': " + reason;
        }
        accessorsOfModel.put(parent.classname, new ArrayList<>());
        for (CodegenModel member : members) {
            List<CodegenProperty> components = recordComponentsOfChild(member, new ArrayList<>());
            reason = reasonForComponents(member, components, constructedByDefault);
            List<Map<String, String>> discriminatorAccessors = new ArrayList<>();
            if (reason == null) {
                reason = oneOfDiscriminatorAccessors(member, components,
                        oneOfInterfacesWithEnclosing(member.classname, oneOfInterfacesOfMember), discriminatorAccessors);
            }
            if (reason != null) {
                return "model '" + member.classname + "': " + reason;
            }
            accessorsOfModel.put(member.classname, discriminatorAccessors);
        }
        return null;
    }

    /**
     * The properties of a family's parent as the accessors of its interface. Hibernate Validator rejects a cascade
     * marker ({@code @Valid}) on a method return value that is also marked in an implementing class (HV000131), and
     * each child record has the marker on its component, so the accessors of the interface carry none, neither on the
     * method nor on the type argument of a container ({@code List<@Valid Pet>}). Every other annotation stays, as
     * springdoc reads the schema of the parent from them. The accessors are copies of the properties, flagged with
     * {@code x-record-no-cascade}, so that nothing else that holds the properties of the model sees the change.
     */
    private List<CodegenProperty> accessorsOfInterface(CodegenModel parent) {
        List<CodegenProperty> accessors = new ArrayList<>();
        for (CodegenProperty cp : parent.vars) {
            CodegenProperty accessor = cp.clone();
            accessor.vendorExtensions.put("x-record-no-cascade", true);
            if (accessor.datatypeWithEnum != null) {
                accessor.datatypeWithEnum = accessor.datatypeWithEnum.replace("@Valid ", "");
            }
            accessors.add(accessor);
        }
        return accessors;
    }

    /**
     * All properties of a child in the class's order, the parent's first. The properties of the parent are added to
     * {@code inherited}; the caller marks them {@code x-record-inherited} once the family qualified, so that the
     * child's record does not declare an inline enum of its own for them: the enum is a member of the parent's
     * interface and the record inherits it. A rejected family's properties stay untouched.
     */
    private List<CodegenProperty> recordComponentsOfChild(CodegenModel child, List<CodegenProperty> inherited) {
        Set<String> own = new HashSet<>();
        child.vars.forEach(cp -> own.add(cp.baseName));
        List<CodegenProperty> components = new ArrayList<>();
        for (CodegenProperty cp : child.allVars) {
            if (!own.contains(cp.baseName)) {
                inherited.add(cp);
            }
            components.add(cp);
        }
        return components;
    }

    /**
     * Classnames of the models that the default value of a model-typed property constructs, each with the first
     * property that does it. A record has only its canonical constructor, so {@code new Sub()} and the fluent
     * {@code new Sub().x("a")} that {@code toDefaultValue} writes do not compile for a record; such a model stays a class.
     * Only the default of a property whose type, or whose innermost items type, is a model is read, never the text
     * of a string default. A model without properties is left out: its record has a no-argument constructor, and so
     * is a model that gets no file.
     */
    private Map<String, String> modelsConstructedByDefault(Map<String, CodegenModel> allModels) {
        Set<String> modelNames = new HashSet<>();
        Set<String> modelsWithProperties = new HashSet<>();
        for (CodegenModel cm : allModels.values()) {
            modelNames.add(cm.classname);
            if (!cm.vars.isEmpty() && !hasNoModelFile(cm)) {
                modelsWithProperties.add(cm.classname);
            }
        }
        Map<String, String> constructed = new HashMap<>();
        for (CodegenModel cm : new TreeMap<>(allModels).values()) {
            for (CodegenProperty cp : cm.vars) {
                CodegenProperty inner = cp.mostInnerItems != null ? cp.mostInnerItems : cp;
                // complexType is null when the model is named like a Java type, as a model named Integer is
                String type = inner.complexType != null ? inner.complexType : inner.isModel ? inner.dataType : null;
                // the initial value that the templates print, which is not the default for a nullable property
                String initialValue = recordInitialValue(cp);
                if (type == null || !modelNames.contains(type) || initialValue == null) {
                    continue;
                }
                Matcher matcher = RECORD_DEFAULT_CONSTRUCTOR_CALL.matcher(initialValue);
                while (matcher.find()) {
                    if (modelsWithProperties.contains(matcher.group(1))) {
                        constructed.putIfAbsent(matcher.group(1), "property '" + cp.name + "' in model '" + cm.classname + "'");
                    }
                }
            }
        }
        return constructed;
    }

    /**
     * Whether {@code DefaultGenerator} writes no file for this model: its name is type-mapped to a type that has an
     * import mapping, as {@code URI} and {@code UUID} are (the property then has the JDK class as its type).
     */
    private boolean hasNoModelFile(CodegenModel cm) {
        String mappedType = typeMapping.get(cm.schemaName);
        return mappedType != null && importMapping.containsKey(mappedType);
    }

    /**
     * The interface of a oneOf with a discriminator declares {@code getX()} for it, and a record has only {@code x()}.
     * The interfaces include those the member's interfaces extend, because an interface that is itself a member of
     * another oneOf extends that one.
     * Collects one accessor for each distinct getter name of the interfaces this member implements: the getter name
     * is the interface's own, it returns the component whose JSON name is the discriminator's property, and carries
     * {@code @JsonProperty} with that JSON name like the class's getter (Jackson would otherwise derive another
     * name from the method for names such as {@code TYPE}). Returns the reason to keep the model a class when a
     * discriminator has no such property or a nullable one under openApiNullable (the class does not compile
     * either), or when one getter name would have to return two components, otherwise null. A component whose
     * Java name starts with {@code get} never gets here: {@code reasonForClass} keeps the model a class.
     */
    private String oneOfDiscriminatorAccessors(CodegenModel cm, List<CodegenProperty> vars, List<CodegenModel> interfaces,
                                               List<Map<String, String>> accessors) {
        if (interfaces == null) {
            return null;
        }
        Map<String, CodegenProperty> componentOfGetter = new HashMap<>();
        Map<String, String> interfaceOfGetter = new HashMap<>();
        for (CodegenModel oneOfInterface : interfaces) {
            CodegenDiscriminator discriminator = oneOfInterface.discriminator;
            if (discriminator == null) {
                continue;
            }
            CodegenProperty component = null;
            for (CodegenProperty cp : vars) {
                if (cp.baseName.equals(discriminator.getPropertyBaseName())) {
                    component = cp;
                    break;
                }
            }
            if (component == null) {
                return "it has no property '" + discriminator.getPropertyBaseName()
                        + "', the discriminator of the oneOf interface " + oneOfInterface.classname;
            }
            if (openApiNullable && component.isNullable) {
                // the component is a JsonNullable<T> while the interface declares T getX(): the class's getter
                // returns a JsonNullable too and does not implement the interface either
                return "its discriminator property '" + component.baseName + "' for the oneOf interface "
                        + oneOfInterface.classname + " is nullable";
            }
            CodegenProperty previous = componentOfGetter.putIfAbsent(discriminator.getPropertyGetter(), component);
            if (previous != null) {
                if (previous != component) {
                    return "the oneOf interfaces " + interfaceOfGetter.get(discriminator.getPropertyGetter()) + " and "
                            + oneOfInterface.classname + " both declare " + discriminator.getPropertyGetter()
                            + "() for different properties";
                }
                continue;
            }
            interfaceOfGetter.put(discriminator.getPropertyGetter(), oneOfInterface.classname);
            Map<String, String> accessor = new HashMap<>();
            accessor.put("getter", discriminator.getPropertyGetter());
            accessor.put("component", component.name);
            accessor.put("baseName", component.baseName);
            accessor.put("type", component.datatypeWithEnum);
            accessors.add(accessor);
        }
        return null;
    }

    /**
     * The oneOf interfaces a member has to satisfy: those listing it in {@code oneOf}, then the interfaces each of
     * them is itself a member of, and so on (an interface that is a oneOf member extends the interface above it).
     * The direct interfaces come first in their order, then the enclosing ones depth-first, each interface once.
     */
    private static List<CodegenModel> oneOfInterfacesWithEnclosing(String member,
                                                                   Map<String, List<CodegenModel>> interfacesOfMember) {
        List<CodegenModel> result = new ArrayList<>();
        collectOneOfInterfaces(member, interfacesOfMember, result, new HashSet<>());
        return result;
    }

    private static void collectOneOfInterfaces(String member, Map<String, List<CodegenModel>> interfacesOfMember,
                                               List<CodegenModel> result, Set<String> visited) {
        List<CodegenModel> added = new ArrayList<>();
        for (CodegenModel oneOfInterface : interfacesOfMember.getOrDefault(member, Collections.emptyList())) {
            if (visited.add(oneOfInterface.classname)) {
                result.add(oneOfInterface);
                added.add(oneOfInterface);
            }
        }
        for (CodegenModel oneOfInterface : added) {
            collectOneOfInterfaces(oneOfInterface.classname, interfacesOfMember, result, visited);
        }
    }

    private String reasonForClass(CodegenModel cm, Map<String, String> constructedByDefault) {
        String parentReason = reasonForRecordParent(cm);
        if (parentReason != null) {
            return parentReason;
        }
        if (cm.hasChildren || (cm.children != null && !cm.children.isEmpty())) {
            return "it has child models";
        }
        if (cm.discriminator != null) {
            return "it is a discriminator base";
        }
        return reasonForComponents(cm, cm.vars, constructedByDefault);
    }

    /**
     * The reasons that do not depend on inheritance: what the model's own shape and its properties, given as
     * {@code vars}, cannot be as a record. For a member of an allOf family these are all properties, the parent's
     * included.
     */
    private String reasonForComponents(CodegenModel cm, List<CodegenProperty> vars,
                                       Map<String, String> constructedByDefault) {
        if (StringUtils.isNotEmpty(cm.additionalPropertiesType)) {
            String reason = reasonForAdditionalProperties(cm);
            if (reason != null) {
                return reason;
            }
            for (CodegenProperty cp : cm.vars) {
                if ("additionalProperties".equals(cp.name)) {
                    return "property '" + cp.name + "' clashes with the additionalProperties component";
                }
            }
        }
        if ((cm.oneOf != null && !cm.oneOf.isEmpty()) || (cm.anyOf != null && !cm.anyOf.isEmpty())) {
            return "it is a oneOf or anyOf composition";
        }
        if (recordComponentCount(cm, vars) > RECORD_MAX_COMPONENTS) {
            return "it has more than " + RECORD_MAX_COMPONENTS + " properties";
        }
        String modelReason = reasonForRecordModel(cm);
        if (modelReason != null) {
            return modelReason;
        }
        for (CodegenProperty cp : vars) {
            if (cp.isByteArray) {
                return "property '" + cp.name + "' is a byte[]";
            }
            if (RECORD_FORBIDDEN_COMPONENT_NAMES.contains(cp.name)) {
                return "property '" + cp.name + "' cannot be a record component name";
            }
            if (cp.name.startsWith("get")) {
                // the record's accessor getName() looks like a bean getter, so the bean validator checks the
                // constraints a second time under a phantom path (measured: every name from "get" on)
                return "property '" + cp.name + "' has a Java name that starts with 'get'";
            }
            if (generateBuilders && RECORD_BUILDER_CLASHING_COMPONENT_NAMES.contains(cp.name)) {
                return "property '" + cp.name + "' clashes with a method of the record's builder";
            }
            if (Boolean.TRUE.equals(cp.vendorExtensions.get("x-has-json-setter-nulls-fail"))) {
                return "property '" + cp.name + "' uses the FAIL null policy";
            }
            String annotationClash = reasonForAnnotationClash(cm, cp);
            if (annotationClash != null) {
                return annotationClash;
            }
            String componentReason = reasonForRecordComponent(cm, cp);
            if (componentReason != null) {
                return componentReason;
            }
        }
        if (constructedByDefault.containsKey(cm.classname)) {
            return "the default of " + constructedByDefault.get(cm.classname) + " constructs it with new " + cm.classname + "()";
        }
        return null;
    }

    private static int recordComponentCount(CodegenModel cm, List<CodegenProperty> vars) {
        return vars.size() + (StringUtils.isNotEmpty(cm.additionalPropertiesType) ? 1 : 0);
    }

    /**
     * A class spreads the annotation texts of {@code x-field-extra-annotation}, {@code x-extra-annotation} and
     * {@code x-setter-extra-annotation} over a field, a getter and a setter; {@code record.mustache} puts all of them,
     * and the annotations the templates write, on one component, where an annotation type that is not repeatable
     * cannot appear twice. Returns the reason when a simple name occurs twice, or null.
     */
    private String reasonForAnnotationClash(CodegenModel cm, CodegenProperty cp) {
        Set<String> onTheComponent = annotationsWrittenOnComponent(cm, cp);
        for (String extension : RECORD_EXTRA_ANNOTATION_EXTENSIONS) {
            Set<String> names = new LinkedHashSet<>();
            Matcher annotation = RECORD_ANNOTATION_NAME.matcher(String.valueOf(cp.vendorExtensions.get(extension)));
            while (annotation.find()) {
                String name = annotation.group(1);
                name = name.substring(name.lastIndexOf('.') + 1);
                if (!name.isEmpty()) {
                    names.add(name);
                }
            }
            for (String name : names) {
                if (onTheComponent.contains(name)) {
                    return "property '" + cp.name + "': " + extension + " repeats @" + name + " on one record component";
                }
            }
            onTheComponent.addAll(names);
        }
        return null;
    }

    /**
     * The simple names of the annotation types that {@code record.mustache} writes on the component of this property,
     * apart from the three extensions: those of the options that are on, and of the property features that turn an
     * annotation on where the template condition is a single flag. Only the annotations that are not {@code @Repeatable}
     * matter: a second {@code @NotNull}, {@code @Size}, {@code @Pattern}, {@code @Email}, {@code @Min}, {@code @Max},
     * {@code @DecimalMin} or {@code @DecimalMax} compiles, {@code @Valid} does not. A repeatable annotation, or two types of
     * one simple name, may still send a model back to a class, which is safe. The set is new on every call; the caller may add to it.
     */
    protected Set<String> annotationsWrittenOnComponent(CodegenModel cm, CodegenProperty cp) {
        Set<String> written = new HashSet<>();
        if (!cp.required || (useJspecify && cp.isNullable)) { // nullableAnnotation.mustache
            written.add("Nullable");
        }
        if (jackson) {
            written.add("JsonProperty");
            if (StringUtils.isNotEmpty(String.valueOf(cp.vendorExtensions.getOrDefault("x-jackson-json-include-policy", "")))) {
                written.add("JsonInclude");
            }
            if (Boolean.TRUE.equals(cp.vendorExtensions.get("x-has-json-setter-nulls-skip"))) {
                written.add("JsonSetter");
            }
        }
        if (cp.deprecated) {
            written.add("Deprecated");
        }
        if (useBeanValidation) {
            written.add("Valid"); // the constraints of beanValidation.mustache are @Repeatable, @Valid is not
        }
        return written;
    }

    /**
     * The expression the class gives the field of this property in {@code pojo.mustache}, or null when the
     * field has no initialiser (the record then keeps whatever it is given). Mirrors the field declaration there.
     */
    protected String recordInitialValue(CodegenProperty cp) {
        if (openApiNullable && cp.isNullable) {
            return "JsonNullable.<" + cp.datatypeWithEnum + ">undefined()";
        }
        if (!openApiNullable && !cp.isContainer && cp.isNullable) {
            return null;
        }
        return StringUtils.isNotEmpty(cp.defaultValue) ? cp.defaultValue : null;
    }

    private List<CodegenModel> getParentModelList(CodegenModel codegenModel) {
        CodegenModel parentCodegenModel = codegenModel.parentModel;
        List<CodegenModel> parentModelList = new ArrayList<>();
        while (parentCodegenModel != null) {
            parentModelList.add(parentCodegenModel);
            parentCodegenModel = parentCodegenModel.parentModel;
        }
        return parentModelList;
    }

    /**
     * trigger the generation of all arguments constructor or not.
     * It avoids generating the same constructor twice.
     *
     * @return true if an allArgConstructor must be generated
     */
    protected boolean isConstructorWithAllArgsAllowed(CodegenModel codegenModel) {
        // implementation detail: allVars is not reliable if openapiNormalizer.REFACTOR_ALLOF_WITH_PROPERTIES_ONLY is disabled
        return (this.generateConstructorWithAllArgs &&
                (!codegenModel.vars.isEmpty() || codegenModel.parentVars.isEmpty()));
    }

    private void sanitizeConfig() {
        // Sanitize any config options here. We also have to update the additionalProperties because
        // the whole additionalProperties object is injected into the main object passed to the mustache layer

        this.setApiPackage(sanitizePackageName(apiPackage));
        additionalProperties.remove(CodegenConstants.API_PACKAGE);
        this.setModelPackage(sanitizePackageName(modelPackage));
        additionalProperties.remove(CodegenConstants.MODEL_PACKAGE);
        this.setInvokerPackage(sanitizePackageName(invokerPackage));
        additionalProperties.remove(CodegenConstants.INVOKER_PACKAGE);
    }

    protected void applyJavaxPackage() {
        writePropertyBack(JAVAX_PACKAGE, "javax");
    }

    protected void applyJakartaPackage() {
        writePropertyBack(JAVAX_PACKAGE, "jakarta");
    }

    /**
     * Configure the generator for jspecify.
     *
     * override Nullable import to use the jspecify version.
     * add package-info.java to the model and api packages.
     */
    protected void applyJspecify() {
        importMapping.put("Nullable", "org.jspecify.annotations.Nullable");
        if (Boolean.TRUE.equals(additionalProperties.get(CodegenConstants.GENERATE_MODELS))) {
            supportingFiles.add(new SupportingFile("modelPackageInfo.mustache",
                    (sourceFolder + File.separator + modelPackage).replace(".", java.io.File.separator),
                    "package-info.java"));
        }
        if (Boolean.TRUE.equals(additionalProperties.get(CodegenConstants.GENERATE_APIS))) {
            supportingFiles.add(new SupportingFile("apiPackageInfo.mustache",
                    (sourceFolder + File.separator + apiPackage).replace(".", java.io.File.separator),
                    "package-info.java"));
        }
        // simplify mustache template for jspecify. @Nullable is kept
        this.removeAnnotationLambda.keepAnnotation("@Nullable");
    }

    @Override
    public String escapeReservedWord(String name) {
        if (this.reservedWordsMappings().containsKey(name)) {
            return this.reservedWordsMappings().get(name);
        }
        return "_" + name;
    }

    @Override
    public String apiFileFolder() {
        return (outputFolder + File.separator + sourceFolder + File.separator + apiPackage().replace('.', File.separatorChar)).replace('/', File.separatorChar);
    }

    @Override
    public String apiTestFileFolder() {
        return (outputTestFolder + File.separator + testFolder + File.separator + apiPackage().replace('.', File.separatorChar)).replace('/', File.separatorChar);
    }

    @Override
    public String modelTestFileFolder() {
        return (outputTestFolder + File.separator + testFolder + File.separator + modelPackage().replace('.', File.separatorChar)).replace('/', File.separatorChar);
    }

    @Override
    public String modelFileFolder() {
        return (outputFolder + File.separator + sourceFolder + File.separator + modelPackage().replace('.', File.separatorChar)).replace('/', File.separatorChar);
    }

    @Override
    public String apiDocFileFolder() {
        return (outputFolder + File.separator + apiDocPath).replace('/', File.separatorChar);
    }

    @Override
    public String modelDocFileFolder() {
        return (outputFolder + File.separator + modelDocPath).replace('/', File.separatorChar);
    }

    @Override
    public String toModelDocFilename(String name) {
        return toModelName(name);
    }

    @Override
    public String toApiTestFilename(String name) {
        return toApiName(name) + "Test";
    }

    @Override
    public String toModelTestFilename(String name) {
        return toModelName(name) + "Test";
    }

    @Override
    public String toApiFilename(String name) {
        return toApiName(name);
    }

    @Override
    public String toVarName(String name) {
        // obtain the name from nameMapping directly if provided
        if (nameMapping.containsKey(name)) {
            return nameMapping.get(name);
        }

        // sanitize name
        name = sanitizeName(name, "\\W-[\\$]"); // FIXME: a parameter should not be assigned. Also declare the methods parameters as 'final'.

        if (name.toLowerCase(Locale.ROOT).matches("^_*class$")) {
            return "propertyClass";
        }

        if ("_".equals(name)) {
            name = "_u";
        }

        // numbers are not allowed at the beginning
        if (name.matches("^\\d.*")) {
            name = "_" + name;
        }

        // if it's all upper case, do nothing
        if (name.matches("^[A-Z0-9_]*$")) {
            return name;
        }

        if (startsWithTwoUppercaseLetters(name)) {
            name = name.substring(0, 2).toLowerCase(Locale.ROOT) + name.substring(2);
        }

        // If name contains special chars -> replace them.
        if ((((CharSequence) name).chars().anyMatch(character -> specialCharReplacements.containsKey(String.valueOf((char) character))))) {
            List<String> allowedCharacters = new ArrayList<>();
            allowedCharacters.add("_");
            allowedCharacters.add("$");
            name = escape(name, specialCharReplacements, allowedCharacters, "_");
        }

        // camelize (lower first character) the variable name
        // pet_id => petId
        if (camelCaseDollarSign) {
            name = camelize(name, LOWERCASE_FIRST_CHAR);
        } else {
            name = camelize(name, LOWERCASE_FIRST_LETTER);
        }

        // for reserved word or word starting with number, append _
        if (isReservedWord(name) || name.matches("^\\d.*")) {
            name = escapeReservedWord(name);
        }

        return name;
    }

    private boolean startsWithTwoUppercaseLetters(String name) {
        boolean startsWithTwoUppercaseLetters = false;
        if (name.length() > 1) {
            startsWithTwoUppercaseLetters = name.substring(0, 2).equals(name.substring(0, 2).toUpperCase(Locale.ROOT));
        }
        return startsWithTwoUppercaseLetters;
    }

    @Override
    public String toParamName(String name) {
        // obtain the name from parameterNameMapping  directly if provided
        if (parameterNameMapping.containsKey(name)) {
            return parameterNameMapping.get(name);
        }

        // to avoid conflicts with 'callback' parameter for async call
        if ("callback".equals(name)) {
            return "paramCallback";
        }

        // should be the same as variable name
        return toVarName(name);
    }

    @Override
    public String toModelName(final String name) {
        // obtain the name from modelNameMapping directly if provided
        if (modelNameMapping.containsKey(name)) {
            return modelNameMapping.get(name);
        }

        // We need to check if schema-mapping has a different model for this class, so we use it
        // instead of the auto-generated one.
        if (schemaMapping.containsKey(name)) {
            return schemaMapping.get(name);
        }

        // memoization
        String origName = name;
        if (schemaKeyToModelNameCache.containsKey(origName)) {
            return schemaKeyToModelNameCache.get(origName);
        }

        final String sanitizedName = sanitizeName(name);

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
        final String camelizedName = camelize(nameWithPrefixSuffix);

        // model name cannot use reserved keyword, e.g. return
        if (isReservedWord(camelizedName)) {
            final String modelName = "Model" + camelizedName;
            schemaKeyToModelNameCache.put(origName, modelName);
            LOGGER.warn("{} (reserved word) cannot be used as model name. Renamed to {}", camelizedName, modelName);
            return modelName;
        }

        // model name starts with number
        if (camelizedName.matches("^\\d.*")) {
            final String modelName = "Model" + camelizedName; // e.g. 200Response => Model200Response (after camelize)
            schemaKeyToModelNameCache.put(origName, modelName);
            LOGGER.warn("{} (model name starts with number) cannot be used as model name. Renamed to {}", name,
                    modelName);
            return modelName;
        }

        schemaKeyToModelNameCache.put(origName, camelizedName);

        return camelizedName;
    }

    @Override
    public String toModelFilename(String name) {
        // should be the same as the model name
        return toModelName(name);
    }

    /**
     * Set while a type is declared for the additional properties of a model: the declaration keeps
     * the generic arguments but adds no validation annotation to its type arguments.
     */
    private boolean omitTypeArgumentValidation = false;

    private String getTypeDeclarationWithoutValidation(Schema<?> schema) {
        boolean previous = omitTypeArgumentValidation;
        omitTypeArgumentValidation = true;
        try {
            return getTypeDeclaration(schema);
        } finally {
            omitTypeArgumentValidation = previous;
        }
    }

    @Override
    public String getTypeDeclaration(Schema p) {
        Schema<?> schema = unaliasSchema(p);
        Schema<?> target = ModelUtils.isGenerateAliasAsModel() ? p : schema;
        if (ModelUtils.isArraySchema(target)) {
            Schema<?> items = getSchemaItems(schema);
            String typeDeclaration = getTypeDeclarationWithBeanValidation(items);
            // add custom annotations on List<>
            String extraAnnotation = omitTypeArgumentValidation ? "" : getExtraListAnnotation(items);
            String annotations = typeDeclaration;
            if (!extraAnnotation.isEmpty()) {
                annotations = extraAnnotation + " " + typeDeclaration;
            }
            return getSchemaType(target) + "<" + annotations + ">";
        } else if (ModelUtils.isMapSchema(target)) {
            // Note: ModelUtils.isMapSchema(p) returns true when p is a composed schema that also defines
            // additionalproperties: true
            Schema<?> inner = ModelUtils.getAdditionalProperties(target);
            if (inner == null) {
                LOGGER.error("`{}` (map property) does not have a proper inner type defined. Default to type:string", p.getName());
                inner = new StringSchema().description("TODO default missing map inner type to string");
                p.setAdditionalProperties(inner);
            }
            // Unlike arrays/sets, map values never received a type-argument bean
            // validation before, so this is gated: only generators that have dropped the
            // deprecated container-level @Valid (HV000271) opt in, to avoid silently adding
            // new validation to generators that still cascade via the container.
            String valueDeclaration = useBeanValidationOnMapValueType()
                    ? getTypeDeclarationWithBeanValidation(inner)
                    : getTypeDeclaration(inner);
            return getSchemaType(target) + "<String, " + valueDeclaration + ">";
        }
        return super.getTypeDeclaration(target);
    }

    /**
     * Whether bean validation of map values is expressed on the value type argument
     * ({@code Map<String, @Valid V>}) instead of on the map itself. Generators that have migrated
     * off the deprecated container-level {@code @Valid} (Hibernate Validator HV000271)
     * override this to return {@code true}. Arrays/sets always place bean validation on the
     * type argument, so they are not gated by this method.
     *
     * @return {@code true} to emit map-value bean validation on the type argument;
     *         {@code false} by default
     */
    protected boolean useBeanValidationOnMapValueType() {
        return false;
    }

    /**
     * Renders the type declaration of a container element (array/set item or map value) with its
     * bean validation applied to the type argument, e.g. {@code @Valid Pet} or
     * {@code @Size(max = 3) String}. Hibernate Validator 9.1+ expects cascade/constraints on the
     * type argument; a container-level {@code @Valid} is deprecated and logs HV000271, so the
     * annotation is placed here instead of on the container.
     *
     * @param items the array/set item or map value schema
     * @return the element type declaration prefixed with its bean validation (no prefix if none)
     */
    protected String getTypeDeclarationWithBeanValidation(Schema<?> items) {
        String typeDeclaration = getTypeDeclaration(items);
        if (omitTypeArgumentValidation) {
            return typeDeclaration;
        }

        String beanValidation = getBeanValidation(items);
        if (StringUtils.isEmpty(beanValidation)) {
            return typeDeclaration;
        }
        return applyBeanValidation(typeDeclaration, beanValidation);
    }

    protected String applyBeanValidation(String typeDeclaration, String beanValidation) {
        int idxLt = typeDeclaration.indexOf('<');
        int idx = idxLt < 0 ?
                typeDeclaration.lastIndexOf('.') :
                // last dot before the generic like in List<com.mycompany.Container<java.lang.Object>
                typeDeclaration.substring(0, idxLt).lastIndexOf('.');
        if (idx > 0) {
            // fix full qualified name, we need List<java.lang.@Valid String>
            // or List<com.mycompany.@Valid Container<java.lang.Object>
            return typeDeclaration.substring(0, idx + 1) + beanValidation
                    + typeDeclaration.substring(idx + 1);
        } else {
            return beanValidation + typeDeclaration;
        }
    }

    /**
     * get the annotations for list items.
     *
     * @param items the Schema of the array items.
     * @return a String with the concatened annotations, or empty if none
     */
    protected String getExtraListAnnotation(Schema<?> items) {
        List<String> customAnnotations = getObjectAsStringList(VendorExtension.X_FIELD_EXTRA_ANNOTATION.getValue(items.getExtensions()));
        if (!additionalItemsAnnotations.isEmpty() || !customAnnotations.isEmpty()) {
            Set<String> annotations = new LinkedHashSet<>(additionalItemsAnnotations);
            if (items.getNullable() != null) {
                if (items.getNullable() && itemsNotNullByDefault) {
                    // remove the global @NotNull annotation if nullable: true
                    // Caveat: does not work for space separated annotations. Use a list instead.
                    annotations.remove("@NotNull");
                    annotations.remove("@" + additionalProperties.get(JAVAX_PACKAGE)+".validation.constraints.NotNull");
                }
            }
            annotations.addAll(customAnnotations);
            return String.join(" ", annotations);
        }
        return "";
    }

    /**
     * This method stand for resolve bean validation for a container element
     * (array/set item or map value).
     * Return empty if there's no bean validation for requested type or prop useBeanValidation false or missed.
     *
     * @param items type
     * @return BeanValidation for declared element type of a container (array, set, map value)
     */
    protected String getBeanValidation(Schema<?> items) {
        if (!isUseBeanValidation()) {
            return "";
        }

        if (ModelUtils.isTypeObjectSchema(items)) {
            // prevents generation '@Valid' for Object
            return "";
        }

        String itemsRef = items.get$ref();
        if (itemsRef == null && items.getAllOf() != null && items.getAllOf().size() == 1) {
            // $ref with siblings is wrapped by the normalizer into allOf: [$ref]
            // -> ensure that @Valid is used below
            itemsRef = items.getAllOf().get(0).get$ref();
        }
        if (itemsRef != null) {
            Map<String, Schema> schemas = this.openAPI.getComponents().getSchemas();
            String ref = ModelUtils.getSimpleRef(itemsRef);
            if (ref != null) {
                Schema<?> schema = schemas.get(ref);
                // objects and oneOf/anyOf/allOf models cascade validation into their elements;
                // a oneOf of constants generates an enum, which is not cascadable.
                boolean composedModel = ModelUtils.isComposedSchema(schema)
                        && !ModelUtils.isOneOfOfConsts(schema);
                if (schema == null || ModelUtils.isObjectSchema(schema) || composedModel) {
                    return "@Valid ";
                }
                items = schema;
            }
        }

        if (ModelUtils.isStringSchema(items)) {
            return getStringBeanValidation(items);
        }

        if (ModelUtils.isNumberSchema(items)) {
            return getNumberBeanValidation(items);
        }

        if (ModelUtils.isLongSchema(items)) {
            return getLongBeanValidation(items);
        }

        if (ModelUtils.isIntegerSchema(items)) {
            return getIntegerBeanValidation(items);
        }

        return "";
    }

    private String getIntegerBeanValidation(Schema<?> items) {
        if (items.getMinimum() != null && items.getMaximum() != null) {
            return String.format(Locale.ROOT, "@Min(%s) @Max(%s)", items.getMinimum(), items.getMaximum());
        }

        if (items.getMinimum() != null) {
            return String.format(Locale.ROOT, "@Min(%s)", items.getMinimum());
        }

        if (items.getMaximum() != null) {
            return String.format(Locale.ROOT, "@Max(%s)", items.getMaximum());
        }
        return "";
    }

    private String getLongBeanValidation(Schema<?> items) {
        if (items.getMinimum() != null && items.getMaximum() != null) {
            return String.format(Locale.ROOT, "@Min(%sL) @Max(%sL)", items.getMinimum(), items.getMaximum());
        }

        if (items.getMinimum() != null) {
            return String.format(Locale.ROOT, "@Min(%sL)", items.getMinimum());
        }

        if (items.getMaximum() != null) {
            return String.format(Locale.ROOT, "@Max(%sL)", items.getMaximum());
        }
        return "";
    }

    private String getNumberBeanValidation(Schema<?> items) {
        if (items.getMinimum() != null && items.getMaximum() != null) {
            return String.format(Locale.ROOT, "@DecimalMin(value = \"%s\", inclusive = %s) @DecimalMax(value = \"%s\", inclusive = %s)",
                    items.getMinimum(),
                    !Optional.ofNullable(items.getExclusiveMinimum()).orElse(Boolean.FALSE),
                    items.getMaximum(),
                    !Optional.ofNullable(items.getExclusiveMaximum()).orElse(Boolean.FALSE));
        }

        if (items.getMinimum() != null) {
            return String.format(Locale.ROOT, "@DecimalMin( value = \"%s\", inclusive = %s)",
                    items.getMinimum(),
                    !Optional.ofNullable(items.getExclusiveMinimum()).orElse(Boolean.FALSE));
        }

        if (items.getMaximum() != null) {
            return String.format(Locale.ROOT, "@DecimalMax( value = \"%s\", inclusive = %s)",
                    items.getMaximum(),
                    !Optional.ofNullable(items.getExclusiveMaximum()).orElse(Boolean.FALSE));
        }

        return "";
    }

    private String getStringBeanValidation(Schema<?> items) {
        String validations = "";
        if (ModelUtils.shouldIgnoreBeanValidation(items)) {
            return validations;
        }

        if (StringUtils.isNotEmpty(items.getPattern())) {
            final String pattern = escapeUnsafeCharacters(
                    StringEscapeUtils.unescapeJava(
                                    StringEscapeUtils.escapeJava(items.getPattern())
                                            .replace("\\/", "/"))
                            .replaceAll("[\\t\\n\\r]", " ")
                            .replace("\\", "\\\\")
                            .replace("\"", "\\\""));

            String patternMessage = (items.getExtensions() != null)
                    ? (String) items.getExtensions().get("x-pattern-message")
                    : null;
            validations = String.format(Locale.ROOT, "@Pattern(regexp = \"%s\"%s)",
                    pattern,
                    (patternMessage != null ? ", message=\"" + patternMessage + "\"" : ""));
        }

        if (ModelUtils.isEmailSchema(items)) {
            return String.join("", "@Email ");
        }

        if (ModelUtils.isDecimalSchema(items)) {
            return String.join("", validations, getNumberBeanValidation(items));
        }

        if (items.getMinLength() != null && items.getMaxLength() != null) {
            return String.join("",
                    validations,
                    String.format(Locale.ROOT, "@Size(min = %d, max = %d)", items.getMinLength(), items.getMaxLength()));
        }

        if (items.getMinLength() != null) {
            return String.join("",
                    validations,
                    String.format(Locale.ROOT, "@Size(min = %d)", items.getMinLength()));
        }

        if (items.getMaxLength() != null) {
            return String.join("",
                    validations,
                    String.format(Locale.ROOT, "@Size(max = %d)", items.getMaxLength()));
        }

        return validations;
    }

    /**
     * Return the default value of array property
     * <p>
     * Return null if there's no default value.
     * Any non-null value will cause {{#defaultValue} check to pass.
     *
     * @param cp     Codegen property
     * @param schema Property schema
     * @return string presentation of the default value of the property
     */
    public String toArrayDefaultValue(CodegenProperty cp, Schema schema) {
        if (schema.getDefault() != null) { // has default value
            if (cp.isArray) {
                List<String> _values = new ArrayList<>();

                if (schema.getDefault() instanceof ArrayNode) { // array of default values
                    ArrayNode _default = (ArrayNode) schema.getDefault();
                    if (_default.isEmpty()) { // e.g. default: []
                        return getDefaultCollectionType(schema, "");
                    }

                    List<String> final_values = _values;
                    _default.elements().forEachRemaining((element) -> {
                        final_values.add(element.asText());
                    });
                } else if (schema.getDefault() instanceof Collection) {
                    var _default = (Collection<Object>) schema.getDefault();
                    List<String> final_values = _values;
                    _default.forEach((element) -> {
                        final_values.add(String.valueOf(element));
                    });

                    if (_default != null && _default.isEmpty() && defaultToEmptyContainer) {
                        // e.g. [] with the option defaultToEmptyContainer enabled
                        return getDefaultCollectionType(schema, "");
                    }
                } else { // single value
                    _values = java.util.Collections.singletonList(String.valueOf(schema.getDefault()));
                }

                String defaultValue = "";

                if (cp.items.getIsEnumOrRef()) { // inline or ref enum
                    List<String> defaultValues = new ArrayList<>();
                    for (String _value : _values) {
                        defaultValues.add(cp.items.datatypeWithEnum + "." + toEnumVarName(_value, cp.items.dataType));
                    }
                    defaultValue = StringUtils.join(defaultValues, ", ");
                } else if (_values.size() > 0) {
                    if (cp.items.isString) { // array item is string
                        defaultValue = String.format(Locale.ROOT, "\"%s\"", StringUtils.join(_values, "\", \""));
                    } else if (cp.items.isNumeric) {
                        defaultValue = _values.stream()
                                .map(v -> {
                                    if ("BigInteger".equals(cp.items.dataType)) {
                                        return "new BigInteger(\"" + v + "\")";
                                    } else if ("BigDecimal".equals(cp.items.dataType)) {
                                        return "new BigDecimal(\"" + v + "\")";
                                    } else if (cp.items.isFloat) {
                                        return v + "f";
                                    } else {
                                        return v;
                                    }
                                })
                                .collect(Collectors.joining(", "));
                    } else if (cp.items.isContainer) {
                        // TODO nested array/set/map is not supported at the moment so defaulting to null
                        defaultValue = null;
                    } else { // array item is non-string, e.g. integer
                        defaultValue = StringUtils.join(_values, ", ");
                    }
                } else {
                    return getDefaultCollectionType(schema);
                }

                return getDefaultCollectionType(schema, defaultValue);
            }
            if (cp.isMap) { // map
                // TODO
                return null;
            } else {
                throw new RuntimeException("Error. Codegen Property must be array/set/map: " + cp);
            }
        } else {
            return null;
        }
    }

    @Override
    public CodegenProperty fromProperty(String name, Schema p, boolean required, boolean schemaIsFromAdditionalProperties) {
        CodegenProperty property = super.fromProperty(name, p, required, schemaIsFromAdditionalProperties);
        if (property != null) {
            String instantiationType = containerInstantiationType(property.containerType);
            if (instantiationType != null) {
                property.vendorExtensions.put(X_JAVA_CONTAINER_INSTANTIATION_TYPE, instantiationType);
            }
        }
        return property;
    }

    /**
     * Import the class the {@code add<Name>Item}/{@code put<Name>Item} helpers instantiate. A fully qualified name
     * needs no import; a simple name is imported through {@code importMapping}, which gets a {@code java.util} entry
     * when the name is a {@code java.util} collection or map that isn't mapped yet.
     */
    private void addContainerInstantiationTypeImport(CodegenModel model, CodegenProperty property) {
        Object type = property.vendorExtensions.get(X_JAVA_CONTAINER_INSTANTIATION_TYPE);
        if (!(type instanceof String) || ((String) type).contains(".")) {
            return;
        }
        String simpleName = (String) type;
        if (!importMapping.containsKey(simpleName) && isJavaUtilContainer(simpleName)) {
            importMapping.put(simpleName, "java.util." + simpleName);
        }
        if (importMapping.containsKey(simpleName)) {
            model.imports.add(simpleName);
        }
    }

    private static boolean isJavaUtilContainer(String simpleName) {
        try {
            Class<?> type = Class.forName("java.util." + simpleName);
            return Collection.class.isAssignableFrom(type) || Map.class.isAssignableFrom(type);
        } catch (ClassNotFoundException | LinkageError e) {
            return false;
        }
    }

    private String containerInstantiationType(String containerType) {
        if ("array".equals(containerType)) {
            return instantiationTypes().getOrDefault("array", "ArrayList");
        }
        if ("set".equals(containerType)) {
            return instantiationTypes().getOrDefault("set", "LinkedHashSet");
        }
        if ("map".equals(containerType)) {
            return instantiationTypes().getOrDefault("map", "HashMap");
        }
        return null;
    }

    @Override
    public String toDefaultValue(CodegenProperty cp, Schema schema) {
        Schema originalSchema = schema;
        Schema resolvedSchema = ModelUtils.getReferencedSchema(this.openAPI, schema);
        if (hasOptionalNullableExplicitNullDefault(cp, originalSchema, resolvedSchema)) {
            return null;
        }
        String complexDefault = renderComplexDefaultValue(cp, originalSchema, resolvedSchema);
        if (complexDefault != null) {
            return complexDefault;
        }

        schema = resolvedSchema;
        if (ModelUtils.isArraySchema(schema)) {
            if (defaultToEmptyContainer) {
                // if default to empty container option is set, respect the default values provided in the spec
                return toArrayDefaultValue(cp, schema);
            } else if (schema.getDefault() == null) {
                // nullable or containerDefaultToNull set to true
                if (cp.isNullable || containerDefaultToNull) {
                    return null;
                }
                return getDefaultCollectionType(schema);
            }
            return toArrayDefaultValue(cp, schema);
        } else if (ModelUtils.isMapSchema(schema) && !(ModelUtils.isComposedSchema(schema))) {
            if (ModelUtils.hasProperties(schema)) {
                // object is complex object with free-form additional properties
                if (schema.getDefault() != null) {
                    return super.toDefaultValue(schema);
                }
                return null;
            }

            if (defaultToEmptyContainer) {
                // respect the default values provided in the spec when the option is enabled
                if (schema.getDefault() != null) {
                    return String.format(Locale.ROOT, "new %s<>()",
                            instantiationTypes().getOrDefault("map", "HashMap"));
                } else {
                    return null;
                }
            }

            // nullable or containerDefaultToNull set to true
            if (cp.isNullable || containerDefaultToNull) {
                return null;
            }

            if (ModelUtils.getAdditionalProperties(schema) == null) {
                return null;
            }

            return String.format(Locale.ROOT, "new %s<>()",
                    instantiationTypes().getOrDefault("map", "HashMap"));
        } else if (ModelUtils.isIntegerSchema(schema) || cp.isInteger || cp.isLong) {
            if (schema.getDefault() != null) {
                if ("BigInteger".equals(cp.dataType)) {
                    return "new BigInteger(\"" + schema.getDefault().toString() + "\")";
                } else if (SchemaTypeUtil.INTEGER64_FORMAT.equals(schema.getFormat()) || cp.isLong) {
                    return schema.getDefault().toString() + "l";
                } else {
                    return schema.getDefault().toString();
                }
            }
            return null;
        } else if (ModelUtils.isNumberSchema(schema) || cp.isFloat || cp.isDouble) {
            if (schema.getDefault() != null) {
                if (SchemaTypeUtil.FLOAT_FORMAT.equals(schema.getFormat()) || cp.isFloat) {
                    return schema.getDefault().toString() + "f";
                } else if (SchemaTypeUtil.DOUBLE_FORMAT.equals(schema.getFormat()) || cp.isDouble) {
                    return schema.getDefault().toString() + "d";
                } else {
                    return "new BigDecimal(\"" + schema.getDefault().toString() + "\")";
                }
            }
            return null;
        } else if (ModelUtils.isBooleanSchema(schema)) {
            if (schema.getDefault() != null) {
                return schema.getDefault().toString();
            }
            return null;
        } else if (ModelUtils.isURISchema(schema)) {
            if (schema.getDefault() != null) {
                return "URI.create(\"" + escapeText(String.valueOf(schema.getDefault())) + "\")";
            }
            return null;
        } else if (ModelUtils.isTimeLocalSchema(schema)) {
            if (schema.getDefault() != null) {
                if ("java8".equals(getDateLibrary())) {
                    return String.format(Locale.ROOT, "LocalTime.parse(\"%s\")", schema.getDefault());
                }
            }
            return null;
        } else if (ModelUtils.isDateTimeLocalSchema(schema)) {
            if (schema.getDefault() != null) {
                if ("java8".equals(getDateLibrary())) {
                    return String.format(Locale.ROOT, "LocalDateTime.parse(\"%s\")", String.valueOf(schema.getDefault()));
                }
            }
            return null;
        } else if (ModelUtils.isStringSchema(schema)) {
            if (schema.getDefault() != null) {
                String _default;
                if (schema.getDefault() instanceof Date) {
                    if ("java8".equals(getDateLibrary())) {
                        Date date = (Date) schema.getDefault();
                        LocalDate localDate = date.toInstant().atZone(ZoneId.systemDefault()).toLocalDate();
                        return String.format(Locale.ROOT, "LocalDate.parse(\"%s\")", localDate.toString());
                    } else {
                        return null;
                    }
                } else if (schema.getDefault() instanceof java.time.OffsetDateTime) {
                    if ("java8".equals(getDateLibrary())) {
                        return String.format(Locale.ROOT, "OffsetDateTime.parse(\"%s\", %s)",
                                ((java.time.OffsetDateTime) schema.getDefault()).atZoneSameInstant(ZoneId.systemDefault()),
                                "java.time.format.DateTimeFormatter.ISO_ZONED_DATE_TIME.withZone(java.time.ZoneId.systemDefault())");
                    } else {
                        return null;
                    }
                } else if (schema.getDefault() instanceof UUID) {
                    return "UUID.fromString(\"" + String.valueOf(schema.getDefault()) + "\")";
                } else {
                    _default = String.valueOf(schema.getDefault());
                }

                if (schema.getEnum() == null) {
                    return "\"" + escapeText(_default) + "\"";
                } else {
                    // convert to enum var name later in postProcessModels
                    return _default;
                }
            }
            return null;
        } else if (ModelUtils.isObjectSchema(schema)) {
            if (schema.getDefault() != null) {
                return renderComplexDefaultValue(cp, schema, schema);
            }
            return null;
        } else if (ModelUtils.isComposedSchema(schema)) {
            if (schema.getDefault() != null) {
                // A `$ref` to an object schema combined with a sibling `default` (or an explicit `allOf`)
                // is parsed as a composed schema, so the object's properties live in the `allOf` members
                // rather than directly on the schema. Resolve them and render the default the same way as a
                // plain object schema. Falling through to `super.toDefaultValue(...)` here would emit the raw
                // default (e.g. `{"one":"one"}`) as Java, which does not compile (see #23795).
                Map<String, Schema> propertySchemas = getComposedSchemaProperties(schema);
                if (!propertySchemas.isEmpty()) {
                    return renderComplexDefaultValue(cp, schema, schema);
                }
                // No object properties resolved: the composition wraps a non-object, e.g. an `allOf`
                // to an enum or scalar (`allOf: [{$ref: '#/.../CurrencyCode'}]` + sibling `default`).
                // There is nothing to build via the complex default renderer, so defer to the base behavior,
                // which emits the raw default for later enum var-name / scalar conversion. Returning
                // null here dropped the default and regressed enum defaults (see #24384).
                return super.toDefaultValue(schema);
            }
            return null;
        }

        return super.toDefaultValue(schema);
    }

    private String renderComplexDefaultValue(CodegenProperty property, Schema schema, Schema resolvedSchema) {
        JavaDefaultValueRenderer.Context context = new JavaDefaultValueRenderer.Context(
                openAPI,
                dateLibrary,
                useOneOfInterfaces,
                this::escapeText,
                this::toVarName,
                this::toEnumVarName,
                this::fromProperty,
                this::getDefaultCollectionType,
                this::getComposedSchemaProperties);
        return new JavaDefaultValueRenderer(context).render(property, schema, resolvedSchema);
    }

    private boolean hasOptionalNullableExplicitNullDefault(CodegenProperty property, Schema originalSchema,
                                                            Schema resolvedSchema) {
        return openApiNullable && property != null && !property.required && property.isNullable
                && isExplicitNullDefault(originalSchema, resolvedSchema);
    }

    private boolean isExplicitNullDefault(Schema originalSchema, Schema resolvedSchema) {
        return isNullNode(originalSchema == null ? null : originalSchema.getDefault())
                || isNullNode(resolvedSchema == null ? null : resolvedSchema.getDefault());
    }

    private boolean isNullNode(Object defaultValue) {
        return defaultValue instanceof JsonNode && ((JsonNode) defaultValue).isNull();
    }

    /**
     * Collects the property schemas of a composed schema by merging the schema's own properties with the
     * properties of every {@code allOf} member (dereferencing {@code $ref}s as needed). This is used to
     * render object defaults declared via a `$ref` + sibling `default` or an explicit `allOf`.
     *
     * @param schema the composed schema
     * @return the merged property schemas (never {@code null}; empty when none can be resolved)
     */
    private Map<String, Schema> getComposedSchemaProperties(Schema schema) {
        Map<String, Schema> propertySchemas = new LinkedHashMap<>();
        if (schema.getProperties() != null) {
            propertySchemas.putAll(schema.getProperties());
        }
        Set<Schema> visitedSchemas = Collections.newSetFromMap(new IdentityHashMap<>());
        visitedSchemas.add(schema);
        addComposedSchemaProperties(propertySchemas, schema.getAllOf(), visitedSchemas);
        addComposedSchemaProperties(propertySchemas, schema.getOneOf(), visitedSchemas);
        addComposedSchemaProperties(propertySchemas, schema.getAnyOf(), visitedSchemas);
        return propertySchemas;
    }

    private void addComposedSchemaProperties(Map<String, Schema> propertySchemas, List<Schema> members,
                                             Set<Schema> visitedSchemas) {
        if (members == null) {
            return;
        }
        for (Schema member : members) {
            Schema resolved = ModelUtils.getReferencedSchema(this.openAPI, member);
            if (resolved == null || !visitedSchemas.add(resolved)) {
                continue;
            }
            if (resolved.getProperties() != null) {
                propertySchemas.putAll(resolved.getProperties());
            }
            addComposedSchemaProperties(propertySchemas, resolved.getAllOf(), visitedSchemas);
            addComposedSchemaProperties(propertySchemas, resolved.getOneOf(), visitedSchemas);
            addComposedSchemaProperties(propertySchemas, resolved.getAnyOf(), visitedSchemas);
        }
    }

    private String getDefaultCollectionType(Schema schema) {
        return getDefaultCollectionType(schema, null);
    }

    private String getDefaultCollectionType(Schema schema, String defaultValues) {
        String arrayFormat = "new %s<>(Arrays.asList(%s))";

        if (defaultToEmptyContainer) {
            // respect the default value in the spec
            if (defaultValues == null) { // default value not provided
                return null;
            } else if (defaultValues.isEmpty()) { // e.g. [] to indicates empty container
                arrayFormat = "new %s<>()";
                return getDefaultCollectionType(arrayFormat, defaultValues, ModelUtils.isSet(schema));
            } else { // default value not empty
                return getDefaultCollectionType(arrayFormat, defaultValues, ModelUtils.isSet(schema));
            }
        }

        if (defaultValues == null || defaultValues.isEmpty()) {
            // default to empty container even though default value is null
            // to respect default values provided in the spec, set the option `defaultToEmptyContainer` properly
            defaultValues = "";
            arrayFormat = "new %s<>()";
        }

        return getDefaultCollectionType(arrayFormat, defaultValues, ModelUtils.isSet(schema));
    }

    private String getDefaultCollectionType(String arrayFormat, String defaultValues, boolean isSet) {
        if (isSet) {
            return String.format(Locale.ROOT, arrayFormat,
                    instantiationTypes().getOrDefault("set", "LinkedHashSet"), defaultValues);
        }
        return String.format(Locale.ROOT, arrayFormat, instantiationTypes().getOrDefault("array", "ArrayList"), defaultValues);
    }

    @Override
    public String toDefaultParameterValue(final Schema<?> schema) {
        Object defaultValue = schema.get$ref() != null ? ModelUtils.getReferencedSchema(openAPI, schema).getDefault() : schema.getDefault();
        if (defaultValue == null) {
            return null;
        }
        if (defaultValue instanceof Date) {
            Date date = (Date) schema.getDefault();
            LocalDate localDate = date.toInstant().atZone(ZoneId.systemDefault()).toLocalDate();
            return localDate.toString();
        }
        if (ModelUtils.isArraySchema(schema)) {
            // swagger-parser parses the default value differently depending on whether it's in a referenced file or not.
            // cf. https://github.com/swagger-api/swagger-parser/issues/1958
            // ArrayList if in the referenced file, ArrayNode if not.
            if (defaultValue instanceof ArrayNode) {
                ArrayNode array = (ArrayNode) defaultValue;
                return StreamSupport.stream(array.spliterator(), false)
                        .map(JsonNode::toString)
                        // remove wrapper quotes
                        .map(item -> StringUtils.removeStart(item, "\""))
                        .map(item -> StringUtils.removeEnd(item, "\""))
                        .collect(Collectors.joining(","));
            } else if (defaultValue instanceof ArrayList) {
                ArrayList<?> array = (ArrayList<?>) defaultValue;
                return array.stream()
                        .map(Object::toString)
                        .collect(Collectors.joining(","));
            }
        }
        // escape quotes
        return defaultValue.toString().replace("\"", "\\\"");
    }

    /**
     * Return the example value of the parameter. Overrides the
     * setParameterExampleValue(CodegenParameter, Parameter) method in
     * DefaultCodegen to always call setParameterExampleValue(CodegenParameter)
     * in this class, which adds single quotes around strings from the
     * x-example property.
     *
     * @param codegenParameter Codegen parameter
     * @param parameter        Parameter
     */
    @Override
    public void setParameterExampleValue(CodegenParameter codegenParameter, Parameter parameter) {
        if (parameter.getExample() != null) {
            codegenParameter.example = parameter.getExample().toString();
        }

        if (parameter.getExamples() != null && !parameter.getExamples().isEmpty()) {
            Example example = parameter.getExamples().values().iterator().next();
            if (example.getValue() != null) {
                codegenParameter.example = example.getValue().toString();
            }
        }

        Schema schema = parameter.getSchema();
        if (schema != null && schema.getExample() != null) {
            codegenParameter.example = schema.getExample().toString();
        }

        setParameterExampleValue(codegenParameter);
    }

    /**
     * Return the example value of the parameter. Overrides the parent method in DefaultCodegen
     * to not set examples on complex models, as they don't compile properly.
     *
     * @param codegenParameter Codegen parameter
     * @param requestBody      Request body
     */
    @Override
    public void setParameterExampleValue(CodegenParameter codegenParameter, RequestBody requestBody) {
        boolean isModel = (codegenParameter.isModel || (codegenParameter.isContainer && codegenParameter.getItems().isModel));

        MediaType mediaType = requestBody.getContent().values().iterator().next();
        boolean hasExample = mediaType.getExample() != null || (mediaType.getExamples() != null && !mediaType.getExamples().isEmpty());
        if (isModel) {
            if (hasExample) {
                once(LOGGER).warn("Ignoring complex example on request body");
            }
            setParameterExampleValue(codegenParameter);
        } else {
            super.setParameterExampleValue(codegenParameter, requestBody);
        }
    }

    @Override
    public void setParameterExampleValue(CodegenParameter p) {
        String example;

        boolean hasAllowableValues = p.allowableValues != null && !p.allowableValues.isEmpty();
        if (hasAllowableValues) {
            //support examples for inline enums
            final List<Object> values = getEnumValues(p.allowableValues);
            example = String.valueOf(values.get(0));
        } else if (p.defaultValue == null) {
            example = p.example;
        } else {
            example = p.defaultValue;
        }

        String type = p.baseType;
        if (type == null) {
            type = p.dataType;
        }

        Integer componentCount = p.isModel && !p.isContainer ? recordComponentCounts.get(type) : null;
        if (componentCount != null) {
            example = modelConstructorExample(type, componentCount);
        } else if ("String".equals(type)) {
            if (example == null) {
                example = p.paramName + "_example";
            }
            example = "\"" + escapeStringLiteral(example) + "\"";
        } else if ("Integer".equals(type) || "Short".equals(type)) {
            if (example == null) {
                example = "56";
            }
        } else if ("Long".equals(type)) {
            if (example == null) {
                example = "56";
            }
            example = StringUtils.appendIfMissingIgnoreCase(example, "L");
        } else if ("Float".equals(type)) {
            if (example == null) {
                example = "3.4";
            }
            example = StringUtils.appendIfMissingIgnoreCase(example, "F");
        } else if ("Double".equals(type)) {
            if (example == null) {
                example = "3.4";
            }
            example = StringUtils.appendIfMissingIgnoreCase(example, "D");
        } else if ("Boolean".equals(type)) {
            if (example == null) {
                example = "true";
            }
        } else if ("File".equals(type)) {
            if (example == null) {
                example = "/path/to/file";
            }
            example = "new File(\"" + escapeText(example) + "\")";
        } else if ("Date".equals(type)) {
            example = "new Date()";
        } else if ("LocalDate".equals(type)) {
            if (example == null) {
                example = "LocalDate.now()";
            } else {
                example = "LocalDate.parse(\"" + example + "\")";
            }
        } else if ("OffsetDateTime".equals(type)) {
            if (example == null) {
                example = "OffsetDateTime.now()";
            } else {
                example = "OffsetDateTime.parse(\"" + example + "\")";
            }
        } else if ("BigDecimal".equals(type)) {
            if (example == null) {
                example = "new BigDecimal(78)";
            } else {
                example = "new BigDecimal(\"" + example + "\")";
            }
        } else if ("UUID".equals(type)) {
            if (example == null) {
                example = "UUID.randomUUID()";
            } else {
                example = "UUID.fromString(\"" + example + "\")";
            }
        } else if (hasAllowableValues) {
            //parameter is enum defined as a schema component
            example = type + ".fromValue(\"" + example + "\")";
        } else if (!languageSpecificPrimitives.contains(type)) {
            // type is a model class, e.g. User
            example = "new " + type + "()";
        }

        if (example == null) {
            example = "null";
        } else if (Boolean.TRUE.equals(p.isArray)) {
            if (p.items != null && p.items.defaultValue != null) {
                String innerExample;
                if ("String".equals(p.items.dataType)) {
                    innerExample = "\"" + p.items.defaultValue + "\"";
                } else {
                    innerExample = p.items.defaultValue;
                    Integer itemComponentCount = recordComponentCounts.get(p.items.dataType);
                    if (itemComponentCount != null && innerExample.equals(modelConstructorExample(p.items.dataType, 0))) {
                        innerExample = modelConstructorExample(p.items.dataType, itemComponentCount);
                    }
                }
                example = "Arrays.asList(" + innerExample + ")";
                if (p.uniqueItems) {
                    example = "new LinkedHashSet<>(" + example + ")";
                }
            } else {
                if (p.uniqueItems) {
                    example = "new LinkedHashSet<>()";
                }
                else {
                    example = "Arrays.asList()";
                }
            }
        } else if (Boolean.TRUE.equals(p.isMap)) {
            example = "new HashMap()";
        }

        p.example = example;
    }

    private static String modelConstructorExample(String type, int componentCount) {
        return "new " + type + "(" + String.join(", ", Collections.nCopies(componentCount, "null")) + ")";
    }

    private String escapeStringLiteral(String input) {
        if (input == null) {
            return null;
        }

        // Escapes text for use inside a double-quoted Java string literal.
        // Unlike escapeText(), this deliberately keeps "*/" and "/*" intact
        // because they are harmless within a string literal (e.g. "*/*" media types).
        return StringEscapeUtils.unescapeJava(
                        StringEscapeUtils.escapeJava(input)
                                .replace("\\/", "/"))
                .replaceAll("[\\t\\n\\r]", " ")
                .replace("\\", "\\\\")
                .replace("\"", "\\\"");
    }

    @Override
    public String toExampleValue(Schema p) {
        if (p.getExample() != null) {
            if (p.getExample() instanceof Date) {
                Date date = (Date) p.getExample();
                return DateTimeFormatter.ISO_LOCAL_DATE.format(ZonedDateTime.ofInstant(date.toInstant(), UTC));
            }
            return escapeText(p.getExample().toString());
        } else {
            return null;
        }
    }

    @Override
    public String getSchemaType(Schema p) {
        String widenedIntegerType = getWidenedIntegerType(p);
        if (widenedIntegerType != null) {
            return typeMapping.get(widenedIntegerType);
        }

        String openAPIType = super.getSchemaType(p);

        // don't apply renaming on types from the typeMapping
        if (typeMapping.containsKey(openAPIType)) {
            return typeMapping.get(openAPIType);
        }

        if (null == openAPIType) {
            LOGGER.error("No Type defined for Schema {}", p);
        }
        return toModelName(openAPIType);
    }

    /**
     * Widen integer schemas Java's int cannot hold: legacy, non-standard `uint32` (long) and `uint64` (BigInteger)
     * formats, or a format-less minimum/maximum range outside int.
     *
     * @return the typeMapping key (long or BigInteger), or null when the default handling applies
     */
    private String getWidenedIntegerType(Schema p) {
        if (!ModelUtils.isIntegerSchema(p)) {
            return null;
        }
        if ("uint32".equals(p.getFormat())) {
            return "long";
        }
        if ("uint64".equals(p.getFormat())) {
            return "BigInteger";
        }
        if (p.getFormat() != null || (p.getMinimum() == null && p.getMaximum() == null)) {
            return null;
        }
        String inferred = bestFittingIntegerType(
                p.getMinimum(), Boolean.TRUE.equals(p.getExclusiveMinimum()),
                p.getMaximum(), Boolean.TRUE.equals(p.getExclusiveMaximum()));
        return "integer".equals(inferred) ? null : inferred;
    }

    /**
     * Determine the smallest Java integer type (integer, long or BigInteger typeMapping key) that can represent
     * every value in the given [minimum, maximum] range. Missing bounds are treated as unbounded on that side.
     */
    private String bestFittingIntegerType(BigDecimal minimum, boolean exclusiveMinimum,
                                          BigDecimal maximum, boolean exclusiveMaximum) {
        if (exclusiveMinimum && minimum != null) {
            minimum = minimum.add(BigDecimal.ONE);
        }
        if (exclusiveMaximum && maximum != null) {
            maximum = maximum.subtract(BigDecimal.ONE);
        }

        if (Optional.ofNullable(minimum).map(this::fitsInInt).orElse(true)
                && Optional.ofNullable(maximum).map(this::fitsInInt).orElse(true)) {
            return "integer";
        } else if (Optional.ofNullable(minimum).map(this::fitsInLong).orElse(true)
                && Optional.ofNullable(maximum).map(this::fitsInLong).orElse(true)) {
            return "long";
        }
        return "BigInteger";
    }

    private Boolean fitsInInt(BigDecimal value) {
        return value.compareTo(INTEGER_MIN_VALUE) >= 0 && value.compareTo(INTEGER_MAX_VALUE) <= 0;
    }

    private Boolean fitsInLong(BigDecimal value) {
        return value.compareTo(LONG_MIN_VALUE) >= 0 && value.compareTo(LONG_MAX_VALUE) <= 0;
    }

    @Override
    protected void updatePropertyForInteger(CodegenProperty property, Schema p) {
        // keep the flags in sync with the widened type (see getWidenedIntegerType)
        String widenedIntegerType = getWidenedIntegerType(p);
        if (widenedIntegerType == null) {
            super.updatePropertyForInteger(property, p);
            return;
        }
        property.isNumeric = Boolean.TRUE;
        property.isLong = "long".equals(widenedIntegerType);
        if ("BigInteger".equals(widenedIntegerType)) {
            property.vendorExtensions.put(X_IS_BIG_INTEGER, true);
        }
    }

    @Override
    protected void updateModelForInteger(CodegenModel model, Schema schema) {
        // keep the flags in sync with the widened type (see getWidenedIntegerType)
        String widenedIntegerType = getWidenedIntegerType(schema);
        if (widenedIntegerType == null) {
            super.updateModelForInteger(model, schema);
            return;
        }
        model.isNumeric = Boolean.TRUE;
        model.isLong = "long".equals(widenedIntegerType);
        if ("BigInteger".equals(widenedIntegerType)) {
            model.vendorExtensions.put(X_IS_BIG_INTEGER, true);
        }
    }

    @Override
    public void postProcessParameter(CodegenParameter parameter) {
        // keep isLong/isInteger in sync with the widened dataType from uint32/uint64 formats and
        // range-inferred Long/BigInteger types (see getSchemaType/updatePropertyForInteger above)
        if (typeMapping.get("long").equals(parameter.dataType)) {
            parameter.isInteger = false;
            parameter.isLong = true;
        } else if (typeMapping.get("BigInteger").equals(parameter.dataType)) {
            parameter.isInteger = false;
            parameter.isLong = false;
        }
    }

    @Override
    public String toOperationId(String operationId) {
        // throw exception if method name is empty
        if (StringUtils.isEmpty(operationId)) {
            throw new RuntimeException("Empty method/operation name (operationId) not allowed");
        }

        operationId = camelize(sanitizeName(operationId), LOWERCASE_FIRST_LETTER);

        // method name cannot use reserved keyword, e.g. return
        if (isReservedWord(operationId)) {
            String newOperationId = camelize("call_" + operationId, LOWERCASE_FIRST_LETTER);
            LOGGER.warn("{} (reserved word) cannot be used as method name. Renamed to {}", operationId, newOperationId);
            return newOperationId;
        }

        // operationId starts with a number
        if (operationId.matches("^\\d.*")) {
            LOGGER.warn(operationId + " (starting with a number) cannot be used as method name. Renamed to " + camelize("call_" + operationId), true);
            operationId = camelize("call_" + operationId, LOWERCASE_FIRST_LETTER);
        }

        return operationId;
    }

    @Override
    public CodegenModel fromModel(String name, Schema model) {
        Map<String, Schema> allDefinitions = ModelUtils.getSchemas(this.openAPI);
        CodegenModel codegenModel = super.fromModel(name, model);
        if (codegenModel.description != null) {
            if (!AnnotationLibrary.SWAGGER2.equals(getAnnotationLibrary())) {
                // TODO: should only be for SWAGGER1, but some NONE/MICROPROFILE templates still use it
                codegenModel.imports.add("ApiModel");
            }
        }
        if (codegenModel.discriminator != null && jackson) {
            codegenModel.imports.add("JsonSubTypes");
            codegenModel.imports.add("JsonTypeInfo");
            codegenModel.imports.add("JsonIgnoreProperties");
        }
        if (codegenModel.getIsClassnameSanitized() && jackson && !codegenModel.isEnum) {
            codegenModel.imports.add("JsonTypeName");
        }
        if (allDefinitions != null && codegenModel.parentSchema != null && codegenModel.hasEnums) {
            final Schema parentModel = allDefinitions.get(codegenModel.parentSchema);
            final CodegenModel parentCodegenModel = super.fromModel(codegenModel.parent, parentModel);
            codegenModel = reconcileInlineEnums(codegenModel, parentCodegenModel);
        }
        if ("BigDecimal".equals(codegenModel.dataType)) {
            codegenModel.imports.add("BigDecimal");
        }
        if ("BigInteger".equals(codegenModel.dataType)) {
            codegenModel.imports.add("BigInteger");
        }

        // additional import for different cases
        addAdditionalImports(codegenModel, codegenModel.getComposedSchemas());
        setEnumDiscriminatorDefaultValue(codegenModel);
        return codegenModel;
    }

    private void addAdditionalImports(CodegenModel model, CodegenComposedSchemas composedSchemas) {
        if (composedSchemas == null) {
            return;
        }

        final List<List<CodegenProperty>> propertyLists = Arrays.asList(
                composedSchemas.getAnyOf(),
                composedSchemas.getOneOf(),
                composedSchemas.getAllOf());
        for (final List<CodegenProperty> propertyList : propertyLists) {
            if (propertyList == null) {
                continue;
            }
            for (CodegenProperty cp : propertyList) {
                final String dataType = cp.baseType;
                if (null != importMapping().get(dataType)) {
                    model.imports.add(dataType);
                }
            }
        }
    }

    @Override
    public void postProcessModelProperty(CodegenModel model, CodegenProperty property) {
        if (serializeBigDecimalAsString && jackson) {
            if ("decimal".equals(property.baseType) || "bigdecimal".equalsIgnoreCase(property.baseType)) {
                // we serialize BigDecimal as `string` to avoid precision loss
                property.vendorExtensions.put("x-extra-annotation", "@JsonFormat(shape = JsonFormat.Shape.STRING)");

                // this requires some more imports to be added for this model...
                model.imports.add("JsonFormat");
            }
        }

        // hard-coded Arrays import in Java client as it has been removed from the templates
        if (this instanceof JavaClientCodegen &&
                ("jersey2".equals(library) ||
                        "jersey3".equals(library) ||
                        "native".equals(library) ||
                        "okhttp-gson".equals(library))) {
            model.imports.add("Arrays");
        }

        if ("array".equals(property.containerType)) {
            model.imports.add("ArrayList");
            model.imports.add("Arrays");
        } else if ("set".equals(property.containerType)) {
            model.imports.add("LinkedHashSet");
            model.imports.add("Arrays");
            if ((!openApiNullable || !property.isNullable) && jackson) { // cannot be wrapped to nullable
                model.imports.add("JsonDeserialize");
                property.vendorExtensions.put("x-setter-extra-annotation", "@JsonDeserialize(as = LinkedHashSet.class)");
            }
        } else if ("map".equals(property.containerType)) {
            model.imports.add("HashMap");
        }
        addContainerInstantiationTypeImport(model, property);

        if (!BooleanUtils.toBoolean(model.isEnum)) {
            // needed by all pojos, but not enums
            if (!AnnotationLibrary.SWAGGER2.equals(getAnnotationLibrary())) {
                // TODO: should only be for SWAGGER1, but some NONE/MICROPROFILE templates still use it
                model.imports.add("ApiModelProperty");
                model.imports.add("ApiModel");
            }
        }

        if (openApiNullable) {
            if (Boolean.FALSE.equals(property.required) && Boolean.TRUE.equals(property.isNullable)) {
                model.imports.add("JsonNullable");
                model.getVendorExtensions().put("x-jackson-optional-nullable-helpers", true);
            }
        }

        if (property.isReadOnly) {
            model.getVendorExtensions().put("x-has-readonly-properties", true);
        }

        // if data type happens to be the same as the property name and both are upper case
        if (property.dataType != null && property.dataType.equals(property.name) && property.dataType.toUpperCase(Locale.ROOT).equals(property.name)) {
            property.name = property.name.toLowerCase(Locale.ROOT);
        }
    }

    @Override
    public void postProcessResponseWithProperty(CodegenResponse response, CodegenProperty property) {
        if (response == null || property == null || response.dataType == null || property.dataType == null) {
            return;
        }

        // the response data types should not contain bean validation annotations.
        property.dataType = removeAnnotations(property.dataType);
        response.dataType = removeAnnotations(response.dataType);

        if (typeMapping.get("long").equals(response.dataType)) {
            response.isInteger = false;
            response.isLong = true;
        } else if (typeMapping.get("BigInteger").equals(response.dataType)) {
            response.isInteger = false;
            response.isLong = false;
        }
    }

    /**
     * Remove annotations from the given data type string.
     * <p>
     * For example:
     * <ul>
     *     <li>{@code @jakarta.annotation.Nullable String} -> {@code String}</li>
     *     <li>{@code @Min(0) @Max(10)Integer} -> {@code Integer}</li>
     *     <li>{@code @Pattern(regexp = "^[a-z]$")String>} -> {@code String}</li>
     *     <li>{@code List<@Pattern(regexp = "^[a-z]$")String>}" -> "{@code List<String>}"</li>
     *     <li>{@code List<@Valid Pet>}" -> "{@code List<Pet>}"</li>
     * </ul>
     *
     * @param dataType the data type string
     * @return the data type string without annotations
     */
    public String removeAnnotations(String dataType) {
        if (dataType != null && dataType.contains("@")) {
            return dataType.replaceAll("(?:(?i)@[a-z0-9\\.]*+([(].*[)]|\\s*))*+", "");
        }
        return dataType;
    }

    /**
     * Remove annotations from the given data type string except annotationToKeep.
     * <p>
     * For example:
     * <ul>
     *     <li>{@code @Nullable @Min(0) @Max(10)Integer} -> {@code @Nullable Integer}</li>
     *     <li>{@code @Nullable List<@Valid Pet>}" -> "{@code @Nullable List<Pet>}"</li>
     * </ul>
     *
     * @param dataType the data type string
     * @param annotationToKeep annotation to keep. For example @Nullable
     * @return the data type string without annotations.
     */
    public String removeAnnotationsWithExclusion(String dataType, String annotationToKeep) {
        if (dataType != null && dataType.contains("@")) {
            if (annotationToKeep == null) {
                return dataType.replaceAll("(?:(?i)@[a-z0-9\\.]*+([(].*[)]|\\s*))*+", "");
            }
            annotationToKeep += " ";
            boolean annotationPresent = dataType.indexOf(annotationToKeep) >=0;
            if (annotationPresent) {
                dataType = dataType.replace( annotationToKeep, "%%");
            }
            dataType = dataType.replaceAll("(?:(?i)@[a-z0-9\\.]*+([(].*[)]|\\s*))*+", "");
            if (annotationPresent) {
                dataType = dataType.replace("%%", annotationToKeep);
            }
        }
        return dataType;
    }

    /**
     * Sanitize the datatype.
     * This will remove all characters except alphanumeric ones.
     * It will also first use {{@link #removeAnnotations(String)}} to remove the annotations added to the datatype
     * @param dataType the data type string
     * @return the data type string without annotations and any characters except alphanumeric ones
     */
    public String sanitizeDataType(String dataType) {
        String content = removeAnnotations(dataType);
        if (content != null && content.matches(".*\\P{Alnum}.*")) {
            content = content.replaceAll("\\P{Alnum}", "");
        }
        return content;
    }


    @Override
    public ModelsMap postProcessModels(ModelsMap objs) {
        // recursively add import for mapping one type to multiple imports
        List<Map<String, String>> recursiveImports = objs.getImports();
        if (recursiveImports == null)
            return objs;

        ListIterator<Map<String, String>> listIterator = recursiveImports.listIterator();
        while (listIterator.hasNext()) {
            String _import = listIterator.next().get("import");
            // if the import package happens to be found in the importMapping (key)
            // add the corresponding import package to the list
            if (importMapping.containsKey(_import)) {
                Map<String, String> newImportMap = new HashMap<>();
                newImportMap.put("import", importMapping.get(_import));
                listIterator.add(newImportMap);
            }
        }
        // make sure the x-implements is always a List and always at least empty
        for (ModelMap mo : objs.getModels()) {
            normalizeVendorExtensionWithStringList(mo.getModel().getVendorExtensions(), X_IMPLEMENTS);
        }

        // make sure the x-class-extra-annotation is always a List and always at least empty
        for (ModelMap mo : objs.getModels()) {
            CodegenModel model = mo.getModel();
            normalizeVendorExtensionWithStringList(model.getVendorExtensions(), VendorExtension.X_CLASS_EXTRA_ANNOTATION.getName());
            normalizeModelPropertyVendorExtensions(model, VendorExtension.X_FIELD_EXTRA_ANNOTATION.getName());
        }

        // skip interfaces predefined in open api spec in x-implements via additional property xImplementsSkip
        if (!this.xImplementsSkip.isEmpty()) {
            for (ModelMap mo : objs.getModels()) {
                CodegenModel cm = mo.getModel();
                if (!getObjectAsStringList(cm.getVendorExtensions().get(X_IMPLEMENTS)).isEmpty()) {
                    List<String> xImplementsInModelOriginal = getObjectAsStringList(cm.getVendorExtensions().get(X_IMPLEMENTS));
                    List<String> xImplementsInModelSkipped = xImplementsInModelOriginal
                            .stream()
                            .filter(o -> this.xImplementsSkip.contains(o))
                            .collect(Collectors.toList());
                    if (!xImplementsInModelSkipped.isEmpty()) {
                        LOGGER.info("Following interfaces configured via config option '{}' will be skipped for model {}: {}", X_IMPLEMENTS_SKIP, cm.classname, xImplementsInModelSkipped);
                    }
                    List<String> xImplementsInModelProcessed = xImplementsInModelOriginal.stream()
                            .filter(Predicate.not(xImplementsInModelSkipped::contains))
                            .collect(Collectors.toList());
                    // implement only the non-skipped interfaces
                    cm.getVendorExtensions().replace(X_IMPLEMENTS, xImplementsInModelProcessed);
                }
            }
        }
        // add interfaces defined outside of open api spec
        if (!this.schemaImplements.isEmpty()) {
            for (ModelMap mo : objs.getModels()) {
                CodegenModel cm = mo.getModel();
                if (this.schemaImplements.containsKey(cm.getSchemaName())) {
                    LOGGER.info("Adding interface(s) {} configured via config option '{}' to model {}", this.schemaImplements.get(cm.getSchemaName()), SCHEMA_IMPLEMENTS, cm.classname);
                    List<String> xImplementsInModel = getObjectAsStringList(cm.getVendorExtensions().get(X_IMPLEMENTS));
                    List<String> schemaImplements = this.schemaImplements.get(cm.getSchemaName());
                    List<String> combinedSchemaImplements = Stream.concat(xImplementsInModel.stream(), schemaImplements.stream())
                            .collect(Collectors.toList());
                    // Add all the interfaces combined
                    cm.getVendorExtensions().replace(X_IMPLEMENTS, combinedSchemaImplements);
                }
            }
        }

        // add Serializable to x-implements to all models if configured
        if (this.serializableModel) {
            for (ModelMap mo : objs.getModels()) {
                CodegenModel cm = mo.getModel();
                addInterfaceToVendorExtensions(cm.getVendorExtensions(), "Serializable");
                forEachModelPropertyRecursively(cm, property -> {
                    if (property.isEnum) {
                        addInterfaceToVendorExtensions(property.getVendorExtensions(), "Serializable");
                    }
                });
            }
        }

        // parse lombok additional model type annotations
        Map<String, Boolean> lombokOptions = new HashMap<>();
        String regexp = "@lombok.(\\w+\\.)*(?<ClassName>\\w+)(\\(.*?\\))?";
        Pattern pattern = Pattern.compile(regexp);
        for (String annotation : additionalModelTypeAnnotations) {
            Matcher matcher = pattern.matcher(annotation);
            if (matcher.find()) {
                String className = matcher.group("ClassName");
                lombokOptions.put(className, true);
                if ("Data".equals(className)) {
                    lombokOptions.put("Getter", true);
                    lombokOptions.put("Setter", true);
                    lombokOptions.put("ToString", true);
                    lombokOptions.put("EqualsAndHashCode", true);
                    lombokOptions.put("RequiredArgsConstructor", true);
                }
            }
        }
        if (!lombokOptions.isEmpty()) {
            lombokAnnotations = lombokOptions;
            writePropertyBack(LOMBOK, lombokOptions);
        }

        return postProcessModelsEnum(objs);
    }

    @Override
    public OperationsMap postProcessOperationsWithModels(OperationsMap objs, List<ModelMap> allModels) {
        // Remove imports of List, ArrayList, Map and HashMap as they are
        // imported in the template already.
        List<Map<String, String>> imports = objs.getImports();
        Pattern pattern = Pattern.compile("java\\.util\\.(List|ArrayList|Map|HashMap)");
        for (Iterator<Map<String, String>> itr = imports.iterator(); itr.hasNext(); ) {
            String itrImport = itr.next().get("import");
            if (pattern.matcher(itrImport).matches()) {
                itr.remove();
            }
        }

        OperationMap operations = objs.getOperations();
        List<CodegenOperation> operationList = operations.getOperation();
        for (CodegenOperation op : operationList) {
            // check if the operation has form parameters
            if (op.getHasFormParams()) {
                additionalProperties.put("hasFormParamsInSpec", true);
            }
            Collection<String> operationImports = new ConcurrentSkipListSet<>();
            for (CodegenParameter p : op.allParams) {
                if (importMapping.containsKey(p.dataType)) {
                    operationImports.add(importMapping.get(p.dataType));
                }
            }
            op.vendorExtensions.put("x-java-import", operationImports);

            handleImplicitHeaders(op);
            handleConstantParams(op);
            normalizeOperationParameterVendorExtensions(op, VendorExtension.X_FIELD_EXTRA_ANNOTATION.getName());
        }

        return objs;
    }

    /**
     * Applies string-based enum rendering adjustments to a property that has already
     * been marked with {@code x-enum-as-string} by upstream processing.
     * <p>
     * This method updates Java generation details by switching
     * {@code datatypeWithEnum} to the plain data type, converting enum constant
     * defaults to their string literal values, and adding {@code Set}/{@code HashSet}
     * imports used by string-value validation logic in Java templates.
     * <p>
     * It does not set the {@code x-enum-as-string} vendor extension itself.
     */
    protected void handleEnumAsString(CodegenProperty var, CodegenModel cm, List<Map<String, String>> imports) {
        // treat enum string as just string
        var.datatypeWithEnum = var.dataType;

        if (StringUtils.isNotEmpty(var.defaultValue)) { // has default value
            String defaultValue = var.defaultValue.substring(var.defaultValue.lastIndexOf('.') + 1);
            for (EnumVarMap enumVars : EnumUtils.getEnumVars(var.allowableValues)) {
                if (defaultValue.equals(enumVars.getEnumName())) {
                    // update default to use the string directly instead of enum string
                    var.defaultValue = (String) enumVars.getEnumValue();
                }
            }
        }

        // add import for Set, HashSet
        cm.imports.add("Set");
        Map<String, String> importsSet = new HashMap<>();
        importsSet.put("import", "java.util.Set");
        imports.add(importsSet);
        Map<String, String> importsHashSet = new HashMap<>();
        importsHashSet.put("import", "java.util.HashSet");
        imports.add(importsHashSet);
    }

    /**
     * Normalizes a model property vendor extension across all property collections.
     * In this context, normalization means converting a missing value, a single string, or a list value
     * into a predictable mutable {@code List<String>} on each property. The same property can appear in
     * several model collections, so the collections are de-duplicated before updating the extension map.
     *
     * @param model model whose properties should be updated
     * @param name  vendor extension name
     */
    private void normalizeModelPropertyVendorExtensions(CodegenModel model, String name) {
        Set<CodegenProperty> properties = Collections.newSetFromMap(new IdentityHashMap<>());
        properties.addAll(model.vars);
        properties.addAll(model.allVars);
        properties.addAll(model.requiredVars);
        properties.addAll(model.optionalVars);
        properties.addAll(model.readOnlyVars);
        properties.addAll(model.readWriteVars);
        properties.addAll(model.parentVars);
        properties.addAll(model.parentRequiredVars);
        properties.addAll(model.nonNullableVars);

        for (CodegenProperty property : properties) {
            normalizeVendorExtensionWithStringList(property.vendorExtensions, name);
        }
    }

    /**
     * Adds an interface to the {@code x-implements} vendor extension if it is not already present.
     * The existing extension value is normalized to a mutable list of strings before it is updated.
     *
     * @param vendorExtensions vendor extension map to update
     * @param interfaceName    interface name to add
     */
    private void addInterfaceToVendorExtensions(Map<String, Object> vendorExtensions, String interfaceName) {
        List<String> interfaces = new ArrayList<>(getObjectAsStringList(vendorExtensions.get(X_IMPLEMENTS)));
        if (!interfaces.contains(interfaceName)) {
            interfaces.add(interfaceName);
        }
        vendorExtensions.put(X_IMPLEMENTS, interfaces);
    }

    /**
     * Normalizes an operation parameter vendor extension across all parameter collections.
     * In this context, normalization means converting a missing value, a single string, or a list value
     * into a predictable mutable {@code List<String>} on each parameter. The same parameter can appear in
     * several operation collections, so the collections are de-duplicated before updating the extension map.
     *
     * @param operation operation whose parameters should be updated
     * @param name      vendor extension name
     */
    protected void normalizeOperationParameterVendorExtensions(CodegenOperation operation, String name) {
        Set<CodegenParameter> parameters = Collections.newSetFromMap(new IdentityHashMap<>());
        parameters.addAll(operation.allParams);
        parameters.addAll(operation.bodyParams);
        parameters.addAll(operation.pathParams);
        parameters.addAll(operation.queryParams);
        parameters.addAll(operation.headerParams);
        parameters.addAll(operation.implicitHeadersParams);
        parameters.addAll(operation.constantParams);
        parameters.addAll(operation.formParams);
        parameters.addAll(operation.cookieParams);
        parameters.addAll(operation.requiredParams);
        parameters.addAll(operation.optionalParams);
        parameters.addAll(operation.requiredAndNotNullableParams);
        parameters.addAll(operation.notNullableParams);

        for (CodegenParameter parameter : parameters) {
            normalizeVendorExtensionWithStringList(parameter.vendorExtensions, name);
        }
    }

    @Override
    public void preprocessOpenAPI(OpenAPI openAPI) {
        recordComponentCounts.clear();
        super.preprocessOpenAPI(openAPI);
        if (openAPI == null) {
            return;
        }
        if (openAPI.getPaths() != null) {
            for (Map.Entry<String, PathItem> openAPIGetPathsEntry : openAPI.getPaths().entrySet()) {
                String pathname = openAPIGetPathsEntry.getKey();
                PathItem path = openAPIGetPathsEntry.getValue();
                if (path.readOperations() == null) {
                    continue;
                }
                for (Operation operation : path.readOperations()) {
                    LOGGER.info("Processing operation {}", operation.getOperationId());
                    addContentTypeExtensions(openAPI, operation);
                }
            }
        }

        // TODO: Setting additionalProperties is not the responsibility of this method. These side-effects should be moved elsewhere to prevent unexpected behaviors.
        if (artifactVersion == null) {
            // If no artifactVersion is provided in additional properties, version from API specification is used.
            // If none of them is provided then fallbacks to default version
            if (additionalProperties.containsKey(CodegenConstants.ARTIFACT_VERSION) && additionalProperties.get(CodegenConstants.ARTIFACT_VERSION) != null) {
                this.setArtifactVersion((String) additionalProperties.get(CodegenConstants.ARTIFACT_VERSION));
            } else if (openAPI.getInfo() != null && !StringUtils.isBlank(openAPI.getInfo().getVersion())) {
                this.setArtifactVersion(openAPI.getInfo().getVersion());
            } else {
                this.setArtifactVersion(ARTIFACT_VERSION_DEFAULT_VALUE);
            }
        }
        additionalProperties.put(CodegenConstants.ARTIFACT_VERSION, artifactVersion);

        if (additionalProperties.containsKey(CodegenConstants.SNAPSHOT_VERSION)) {
            if (convertPropertyToBooleanAndWriteBack(CodegenConstants.SNAPSHOT_VERSION)) {
                this.setArtifactVersion(this.buildSnapshotVersion(this.getArtifactVersion()));
            }
        }
        additionalProperties.put(CodegenConstants.ARTIFACT_VERSION, artifactVersion);

        if (ignoreAnyOfInEnum) {
            // Alter OpenAPI schemas ignore anyOf keyword if it consist of an enum. Example:
            //     anyOf:
            //     - type: string
            //       enum:
            //       - ENUM_A
            //       - ENUM_B
            Stream.concat(
                            Stream.of(openAPI.getComponents().getSchemas()),
                            openAPI.getComponents().getSchemas().values().stream()
                                    .filter(schema -> schema.getProperties() != null)
                                    .map(Schema::getProperties))
                    .forEach(schemas -> schemas.replaceAll(
                            (name, s) -> Stream.of(s)
                                    .filter(schema -> ModelUtils.isComposedSchema((Schema) schema))
                                    //.map(schema -> (ComposedSchema) schema)
                                    .filter(schema -> Objects.nonNull(((Schema) schema).getAnyOf()))
                                    .flatMap(schema -> ((Schema) schema).getAnyOf().stream())
                                    .filter(schema -> Objects.nonNull(((Schema) schema).getEnum()))
                                    .findFirst()
                                    .orElse((Schema) s)));
        }
    }

    private static String[] getAccepts(OpenAPI openAPIArg, Operation operation) {
        final Set<String> producesInfo = getProducesInfo(openAPIArg, operation);
        if (producesInfo != null && !producesInfo.isEmpty()) {
            return producesInfo.toArray(new String[]{});
        }
        return new String[]{"application/json"}; // default media type
    }

    @Override
    protected boolean needToImport(String type) {
        return super.needToImport(type) && !type.contains(".");
    }

    @Override
    public String toEnumName(CodegenProperty property) {
        return sanitizeName(camelize(property.name)) + "Enum";
    }

    private boolean isValidVariableNameInVersion(CharSequence name, SourceVersion version) {
        return SourceVersion.isIdentifier(name) && !SourceVersion.isKeyword(name, version);
    }

    @Override
    public String toEnumVarName(String value, String datatype) {
        if (enumNameMapping.containsKey(value)) {
            return enumNameMapping.get(value);
        }

        if (value.length() == 0) {
            return "EMPTY";
        }

        // for symbol, e.g. $, #
        if (getSymbolName(value) != null) {
            return getSymbolName(value).toUpperCase(Locale.ROOT);
        }

        if (" ".equals(value)) {
            return "SPACE";
        }

        // number
        if ("Integer".equals(datatype) || "Long".equals(datatype) || "BigInteger".equals(datatype) ||
                "Float".equals(datatype) || "Double".equals(datatype) || "BigDecimal".equals(datatype)) {
            String varName = "NUMBER_" + value;
            varName = varName.replaceAll("-", "MINUS_");
            varName = varName.replaceAll("\\+", "PLUS_");
            varName = varName.replaceAll("\\.", "_DOT_");
            return varName;
        }

        // string
        String var;
        switch (getEnumPropertyNaming()) {
            case legacy:
                // legacy ,e.g. WITHNUMBER1
                var = value.replaceAll("\\W+", "_").toUpperCase(Locale.ROOT);
                break;
            case original:
                // keep value as it is, if meets language naming convention
                if (isValidVariableNameInVersion(value, SourceVersion.RELEASE_11)) {
                    return value;
                } else {
                    LOGGER.warn("Enum value '{}' is not a valid variable name in Java 11. Enum value will be renamed.", value);
                    var = value;
                }
                break;
            default:
                // default to MACRO_CASE, e.g. WITH_NUMBER1
                var = underscore(value.replaceAll("\\W+", "_")).toUpperCase(Locale.ROOT);
                break;
        }
        if (var.matches("\\d.*")) {
            var = "_" + var;
        }
        return this.toVarName(var);
    }

    @Override
    public String toEnumValue(String value, String datatype) {
        if ("Integer".equals(datatype) || "Double".equals(datatype)) {
            return value;
        } else if ("Long".equals(datatype)) {
            // add l to number, e.g. 2048 => 2048l
            return value + "l";
        } else if ("Float".equals(datatype)) {
            // add f to number, e.g. 3.14 => 3.14f
            return value + "f";
        } else if ("BigDecimal".equals(datatype)) {
            // use BigDecimal String constructor
            return "new BigDecimal(\"" + value + "\")";
        } else if ("BigInteger".equals(datatype)) {
            // use BigInteger String constructor, the value may exceed the range of long
            return "new BigInteger(\"" + value + "\")";
        } else if ("URI".equals(datatype)) {
            return "URI.create(\"" + escapeText(value) + "\")";
        } else if ("UUID".equals(datatype)) {
            return "UUID.fromString(\"" + escapeText(value) + "\")";
        } else {
            return "\"" + escapeText(value) + "\"";
        }
    }

    /**
     * Records on the operation the Content-Type ({@code x-content-type}) and Accept ({@code x-accepts}) the
     * generated client sends for it, which the templates read.
     */
    private void addContentTypeExtensions(OpenAPI openAPI, Operation operation) {
        if (hasBodyParameter(operation) || hasFormParameter(operation)) {
            String defaultContentType = hasFormParameter(operation) ? "application/x-www-form-urlencoded" : "application/json";
            List<String> consumes = new ArrayList<>(getConsumesInfo(openAPI, operation));
            String contentType = consumes.isEmpty() ? defaultContentType : consumes.get(0);
            operation.addExtension(VendorExtension.X_CONTENT_TYPE.getName(), contentType);
        }
        String[] accepts = getAccepts(openAPI, operation);
        operation.addExtension(VendorExtension.X_ACCEPTS.getName(), accepts);
    }

    /**
     * A content-type variant is split off after {@link #preprocessOpenAPI} stamped the operation it comes
     * from, so it carries that operation's Content-Type and Accept, for every media-type it declares: the
     * variants are stamped again here, each with the single media-type it was narrowed to on each axis.
     */
    @Override
    public List<Operation> divideOperationsByContentType(OpenAPI openAPI, String path, String httpMethod, Operation operation) {
        List<Operation> variants = super.divideOperationsByContentType(openAPI, path, httpMethod, operation);
        if (variants.size() > 1) {
            variants.forEach(variant -> addContentTypeExtensions(openAPI, variant));
        }
        return variants;
    }

    @Override
    public CodegenOperation fromOperation(String path, String httpMethod, Operation operation, List<Server> servers) {
        CodegenOperation op = super.fromOperation(path, httpMethod, operation, servers);
        op.path = sanitizePath(op.path);
        return op;
    }

    private static String sanitizePackageName(String packageName) {
        packageName = packageName.trim(); // FIXME: a parameter should not be assigned. Also declare the methods parameters as 'final'.
        packageName = packageName.replaceAll("[^a-zA-Z0-9_\\.]", "_");
        if (Strings.isNullOrEmpty(packageName)) {
            return "invalidPackageName";
        }
        return packageName;
    }

    private String sanitizePath(String p) {
        //prefer replace a ", instead of a fuLL URL encode for readability
        return p.replaceAll("\"", "%22");
    }

    @Override
    public void setOutputDir(String dir) {
        super.setOutputDir(dir);
        if (this.outputTestFolder.isEmpty()) {
            setOutputTestFolder(dir);
        }
    }

    public String getOutputTestFolder() {
        if (outputTestFolder.isEmpty()) {
            return DEFAULT_TEST_FOLDER;
        }
        return outputTestFolder;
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
    public String escapeQuotationMark(String input) {
        // remove " to avoid code injection
        return input.replace("\"", "");
    }

    @Override
    public String escapeUnsafeCharacters(String input) {
        return input.replace("*/", "*_/").replace("/*", "/_*");
    }

    /*
     * Derive invoker package name based on the input
     * e.g. foo.bar.model => foo.bar
     *
     * @param input API package/model name
     * @return Derived invoker package name based on API package/model name
     */
    private String deriveInvokerPackageName(String input) {
        String[] parts = input.split(Pattern.quote(".")); // Split on period.

        StringBuilder sb = new StringBuilder();
        String delim = "";
        for (String p : Arrays.copyOf(parts, parts.length - 1)) {
            sb.append(delim).append(p);
            delim = ".";
        }
        return sb.toString();
    }

    /**
     * Builds a SNAPSHOT version from a given version.
     *
     * @param version
     * @return SNAPSHOT version
     */
    private String buildSnapshotVersion(String version) {
        if (version.endsWith("-SNAPSHOT")) {
            return version;
        }
        return version + "-SNAPSHOT";
    }

    @Override
    public String toRegularExpression(String pattern) {
        return escapeText(pattern);
    }

    /**
     * Output the Getter name for boolean property, e.g. isActive
     *
     * @param name the name of the property
     * @return getter name based on naming convention
     */
    @Override
    public String toBooleanGetter(String name) {
        return booleanGetterPrefix + getterAndSetterCapitalize(name);
    }

    @Override
    public String sanitizeTag(String tag) {
        tag = camelize(underscore(sanitizeName(tag)));

        // tag starts with numbers
        if (tag.matches("^\\d.*")) {
            tag = "Class" + tag;
        }
        return tag;
    }

    /**
     * Camelize the method name of the getter and setter
     *
     * @param name string to be camelized
     * @return Camelized string
     */
    @Override
    public String getterAndSetterCapitalize(String name) {
        CamelizeOption camelizeOption = UPPERCASE_FIRST_CHAR;
        if (name == null || name.length() == 0) {
            return name;
        }
        name = toVarName(name);
        //
        // Let the property name capitalized
        // except when the first letter of the property name is lowercase and the second letter is uppercase
        // Refer to section 8.8: Capitalization of inferred names of the JavaBeans API specification
        // http://download.oracle.com/otn-pub/jcp/7224-javabeans-1.01-fr-spec-oth-JSpec/beans.101.pdf)
        //
        if (name.length() > 1 && Character.isLowerCase(name.charAt(0)) && Character.isUpperCase(name.charAt(1))) {
            camelizeOption = LOWERCASE_FIRST_LETTER;
        }
        return camelize(name, camelizeOption);
    }

    @Override
    public void postProcessFile(File file, String fileType) {
        super.postProcessFile(file, fileType);
        if (file == null) {
            return;
        }

        String javaPostProcessFile = System.getenv("JAVA_POST_PROCESS_FILE");
        if (StringUtils.isEmpty(javaPostProcessFile)) {
            return; // skip if JAVA_POST_PROCESS_FILE env variable is not defined
        }

        // only process files with java extension
        if ("java".equals(FilenameUtils.getExtension(file.toString()))) {
            this.executePostProcessor(new String[]{javaPostProcessFile, file.toString()});
        }
    }

    @Override
    protected void addAdditionPropertiesToCodeGenModel(CodegenModel codegenModel, Schema schema) {
        if (!supportsAdditionalPropertiesWithComposedSchema) {
            // The additional (undeclared) properties are modeled in Java as a HashMap.
            //
            // 1. supportsAdditionalPropertiesWithComposedSchema is set to false:
            //    The generated model class extends from the HashMap. That does not work
            //    with composed schemas that also use a discriminator because the model class
            //    is supposed to extend from the generated parent model class.
            // 2. supportsAdditionalPropertiesWithComposedSchema is set to true:
            //    The HashMap is a field.
            super.addAdditionPropertiesToCodeGenModel(codegenModel, schema);
        }

        // See https://github.com/OpenAPITools/openapi-generator/pull/1729#issuecomment-449937728
        Schema s = ModelUtils.getAdditionalProperties(schema);
        // 's' may be null if 'additionalProperties: false' in the OpenAPI schema.
        if (s != null) {
            // the full type declaration, so that the generic arguments of a container value
            // (e.g. List<Integer>) are kept, as they are for the properties of a model
            codegenModel.additionalPropertiesType = getTypeDeclarationWithoutValidation(s);
            // import the container and every inner type that the declaration names;
            // a declaration such as List<Integer> is not a type that can be imported
            addImportsForPropertyType(codegenModel, fromProperty("additionalProperties", s, false));
        }
    }

    /**
     * Keeps the generic arguments of the map value (or of the array item) in the instantiation
     * type, e.g. {@code HashMap<String, List<Integer>>} or {@code ArrayList<List<Integer>>},
     * which is used as the parent of map and array alias models.
     */
    @Override
    public String toInstantiationType(Schema schema) {
        if (ModelUtils.isMapSchema(schema)) {
            Schema<?> additionalProperties = ModelUtils.getAdditionalProperties(schema);
            if (additionalProperties == null) {
                return super.toInstantiationType(schema);
            }
            String inner = getTypeDeclarationWithoutValidation(additionalProperties);
            String mapInstantiation = instantiationTypes.get("map");
            return mapInstantiation == null ? inner : mapInstantiation + "<String, " + inner + ">";
        } else if (ModelUtils.isArraySchema(schema)) {
            String inner = getTypeDeclarationWithoutValidation(ModelUtils.getSchemaItems(schema));
            String parentType = ModelUtils.isSet(schema) ? "set" : "array";
            return instantiationTypes.get(parentType) + "<" + inner + ">";
        }
        return super.toInstantiationType(schema);
    }

    @Override
    protected void addParentFromContainer(CodegenModel model, Schema schema) {
        super.addParentFromContainer(model, schema);
        // the parent names the item/value type with its generic arguments: import all of them
        Schema<?> inner = null;
        if (ModelUtils.isMapSchema(schema)) {
            inner = ModelUtils.getAdditionalProperties(schema);
        } else if (ModelUtils.isArraySchema(schema)) {
            inner = ModelUtils.getSchemaItems(schema);
        }
        if (inner != null) {
            addImportsForPropertyType(model, fromProperty("item", inner, false));
        }
    }

    /**
     * Search for property by {@link CodegenProperty#name}
     *
     * @param name       name to search for
     * @param properties list of properties
     * @return either found property or {@link Optional#empty()} if nothing has been found
     */
    protected Optional<CodegenProperty> findByName(String name, List<CodegenProperty> properties) {
        if (properties == null || properties.isEmpty()) {
            return Optional.empty();
        }

        return properties.stream()
                .filter(p -> p.name.equals(name))
                .findFirst();
    }

    /**
     * This method removes all implicit header parameters from the list of parameters
     *
     * @param operation - operation to be processed
     */
    protected void handleImplicitHeaders(CodegenOperation operation) {
        if (operation.allParams.isEmpty()) {
            return;
        }
        final ArrayList<CodegenParameter> copy = new ArrayList<>(operation.allParams);
        operation.allParams.clear();

        for (CodegenParameter p : copy) {
            if (p.isHeaderParam && (implicitHeaders || shouldBeImplicitHeader(p))) {
                operation.implicitHeadersParams.add(p);
                operation.headerParams.removeIf(header -> header.baseName.equals(p.baseName));
                LOGGER.info("Update operation [{}]. Remove header [{}] because it's marked to be implicit", operation.operationId, p.baseName);
            } else {
                operation.allParams.add(p);
            }
        }
    }

    private boolean shouldBeImplicitHeader(CodegenParameter parameter) {
        if (StringUtils.isBlank(implicitHeadersRegex)) {
            return false;
        }
        // Compiled once and kept in step with the field. HTTP header names are case insensitive, so the regex is too
        if (implicitHeadersPattern == null || !implicitHeadersPattern.pattern().equals(implicitHeadersRegex)) {
            implicitHeadersPattern = Pattern.compile(implicitHeadersRegex, Pattern.CASE_INSENSITIVE);
        }
        return implicitHeadersPattern.matcher(parameter.baseName).matches();
    }

    @Override
    public void addImportsToOneOfInterface(List<Map<String, String>> imports) {
        if (jackson) {
            for (String i : Arrays.asList("JsonSubTypes", "JsonTypeInfo")) {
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
        extensions.add(VendorExtension.X_DISCRIMINATOR_VALUE);
        extensions.add(VendorExtension.X_IMPLEMENTS);
        extensions.add(VendorExtension.X_SETTER_EXTRA_ANNOTATION);
        extensions.add(VendorExtension.X_TAGS);
        extensions.add(VendorExtension.X_ACCEPTS);
        extensions.add(VendorExtension.X_CONTENT_TYPE);
        extensions.add(VendorExtension.X_CLASS_EXTRA_ANNOTATION);
        extensions.add(VendorExtension.X_FIELD_EXTRA_ANNOTATION);
        return extensions;
    }

    public boolean isAddNullableImports(CodegenModel cm, boolean addImports, CodegenProperty var) {
        if (this.openApiNullable) {
            boolean isOptionalNullable = Boolean.FALSE.equals(var.required) && Boolean.TRUE.equals(var.isNullable);
            // only add JsonNullable and related imports to optional and nullable values
            addImports |= isOptionalNullable;
            var.getVendorExtensions().put(X_IS_JACKSON_OPTIONAL_NULLABLE, isOptionalNullable);
            findByName(var.name, cm.readOnlyVars)
                    .ifPresent(p -> p.getVendorExtensions().put(X_IS_JACKSON_OPTIONAL_NULLABLE, isOptionalNullable));
        }
        return addImports;
    }

    public static void addImports(List<Map<String, String>> imports, CodegenModel cm, Map<String, String> imports2Classnames) {
        for (Map.Entry<String, String> entry : imports2Classnames.entrySet()) {
            cm.imports.add(entry.getKey());
            Map<String, String> importsItem = new HashMap<>();
            importsItem.put("import", entry.getValue());
            imports.add(importsItem);
        }
    }

    @Override
    public boolean isTypeErasedGenerics() {
        return true;
    }

    /**
     * Sets the naming convention for Java enum properties
     *
     * @param enumPropertyNamingType The string representation of the naming convention, as defined by {@link ENUM_PROPERTY_NAMING_TYPE}
     */
    public void setEnumPropertyNaming(final String enumPropertyNamingType) {
        try {
            this.enumPropertyNaming = ENUM_PROPERTY_NAMING_TYPE.valueOf(enumPropertyNamingType);
        } catch (IllegalArgumentException ex) {
            StringBuilder sb = new StringBuilder(enumPropertyNamingType + " is an invalid enum property naming option. Please choose from:");
            for (ENUM_PROPERTY_NAMING_TYPE t : ENUM_PROPERTY_NAMING_TYPE.values()) {
                sb.append("\n  ").append(t.name());
            }
            throw new RuntimeException(sb.toString());
        }
    }

    @Override
    protected ImmutableMap.Builder<String, Mustache.Lambda> addMustacheLambdas() {
        this.jSpecifyNullableLambda = new JSpecifyNullableLambda();
        // Add jSpecify nullable annotation in the correct location before or inside a declaration
        // use cases:
        //
        // private {{#lambda.jSpecifyDatatype}}{{{dataType}}}{{/lambda.jSpecifyDatatype}} {{param}}
        // ->
        // private @Nullable Time param
        // private java.time.@Nullable Time
        // private Time param
        //
        // {{#lambda.jSpecifyDatatype}}{{{dataType}}}{{/lambda.jSpecifyDatatype}} {{param}}
        // ->
        // @Nullable Time param
        // java.time.@Nullable Time
        // Time param
        //
        // {{#lambda.jSpecifyNullable}}@Nullable {{/lambda.jSpecifyNullable}}{{#lambda.jSpecifyDatatype}}{{{dataType}}}{{/lambda.jSpecifyDatatype}}
        // ->
        // @Nullable Time
        // @java.time.@Nullable Time
        // Time

        Mustache.Lambda jSpecifyDatatypeLambda = (fragment, writer) -> {
            String dataType = fragment.execute();
            if (jSpecifyNullableLambda.isSetAndClear()) {
                int idx = getLastIndex(dataType);
                if (idx > 0) {
                    // generate declaration like java.time.@Nullable Timestamp
                    writer.write(dataType.substring(0, idx + 1));
                    writer.write("@Nullable ");
                    writer.write(dataType.substring(idx + 1));
                } else {
                    writer.write("@Nullable ");
                    writer.write(dataType);
                }
            } else {
                writer.write(dataType);
            }
        };
        Mustache.Lambda javaStringLiteralLambda = (fragment, writer) ->
                writer.write(toEnumValue(fragment.execute(), "String"));
        return super.addMustacheLambdas()
                .put("javaStringLiteral", javaStringLiteralLambda)
                .put("jSpecifyDatatype", jSpecifyDatatypeLambda)
                .put("jSpecifyNullable", jSpecifyNullableLambda)
                .put("escapeJavaDoc", new EscapeJavaDocLambda())
                .put("organizeImports", new OrganizeImportsLambda());

    }

    private int getLastIndex(String dataType) {
        int index = dataType.indexOf('<');
        if (index >= 0) {
            dataType = dataType.substring(0, index);
        }
        return dataType.lastIndexOf('.');
    }

    /**
     * for Jspecify, remove @Nullable before the datatype and set keptNullable to true if done.
     */
    protected class JSpecifyNullableLambda implements Mustache.Lambda {
        private String nullableAnnotation = "@Nullable";
        // remember @Nullable annotation value when jspecify is used.
        private String keptNullable = null;

        /**
         * Override default nullable annotation, for example with a full qualified className
         *
         * @param nullableAnnotation annotation used by the generator, for example @jakarta.annotation.Nullable
         */
        public void setNullableAnnotation(String nullableAnnotation) {
            this.nullableAnnotation = nullableAnnotation;
        }

        @Override
        public void execute(Template.Fragment fragment, Writer writer) throws IOException {
            keptNullable = null;
            String value = fragment.execute();
            if (useJspecify) {
                // extract @Nullable annotation (starting with @ and ending with space)
                String patternToFind = nullableAnnotation + " ";
                if (value.startsWith(patternToFind)) {
                    keptNullable = value;
                    int idx = patternToFind.length();
                    // trim left
                    while (idx < value.length() && value.charAt(idx) == ' ') {
                        idx ++;
                    }
                    value = value.substring(idx);
                }
            }
            writer.write(value);
        }

        public boolean isSetAndClear() {
            boolean isSet = keptNullable != null;
            keptNullable = null;
            return isSet;
        }
    }

    /**
     * Adds Nullable import if any parameter is nullable or optional.
     */
    protected void addNullableImportForOperation(CodegenOperation codegenOperation) {
        codegenOperation.allParams.stream()
                .filter(CodegenParameter::notRequiredOrIsNullable)
                .findAny()
                .ifPresent(param -> codegenOperation.imports.add("Nullable"));
    }

    /**
     * Simplify the removeAnnotations lambda for custom removal.
     */
    protected class RemoveAnnotationLambda implements Mustache.Lambda {

        private String keep;

        @Override
        public void execute(Template.Fragment fragment, Writer writer) throws IOException {
            writer.write(removeAnnotationsWithExclusion(fragment.execute(), keep));
        }

        public void keepAnnotation(String keep) {
            this.keep = keep;
        }
    }
}
