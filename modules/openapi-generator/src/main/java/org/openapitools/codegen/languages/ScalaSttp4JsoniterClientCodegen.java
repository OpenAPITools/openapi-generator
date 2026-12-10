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

import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.PathItem;
import io.swagger.v3.oas.models.SpecVersion;
import io.swagger.v3.oas.models.media.BinarySchema;
import io.swagger.v3.oas.models.media.Content;
import io.swagger.v3.oas.models.media.Encoding;
import io.swagger.v3.oas.models.media.MediaType;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.media.StringSchema;
import io.swagger.v3.oas.models.parameters.Parameter;
import io.swagger.v3.oas.models.parameters.RequestBody;
import io.swagger.v3.oas.models.responses.ApiResponse;
import io.swagger.v3.oas.models.security.SecurityScheme;
import io.swagger.v3.oas.models.servers.Server;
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
import org.openapitools.codegen.utils.ModelUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import static org.openapitools.codegen.languages.AbstractJavaCodegen.DATE_LIBRARY;
import static org.openapitools.codegen.utils.StringUtils.camelize;

import java.io.File;
import java.util.*;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * <p>Mustache templates are located in {@code src/main/resources/scala-sttp4-jsoniter/}.
 */
public class ScalaSttp4JsoniterClientCodegen extends AbstractScalaCodegen implements CodegenConfig {
    private static final StringProperty STTP_CLIENT_VERSION = new StringProperty("sttpClientVersion",
            "The version of " +
                    "sttp client",
            "4.0.27");
    private static final BooleanProperty USE_SEPARATE_ERROR_CHANNEL = new BooleanProperty("separateErrorChannel",
            "Whether to return response as " +
                    "F[Either[ResponseError[ErrorType], ReturnType]]] or to flatten " +
                    "response's error raising them through enclosing monad (F[ReturnType]).",
            true);
    private static final StringProperty JSONITER_VERSION = new StringProperty("jsoniterVersion",
            "The version of jsoniter-scala " +
                    "library",
            "2.45.0");

    public static final String DEFAULT_PACKAGE_NAME = "org.openapitools.client";
    private static final PackageProperty PACKAGE_PROPERTY = new PackageProperty();

    private static final List<Property<?>> properties = Arrays.asList(
            STTP_CLIENT_VERSION, USE_SEPARATE_ERROR_CHANNEL, JSONITER_VERSION, PACKAGE_PROPERTY);

    private static final String jsonClassBaseName = "Json";
    private static final String jsonValueClass = "io.circe.Json";
    private static final String jsonAstCodecImport = "com.github.plokhotnyuk.jsoniter_scala.circe.JsoniterScalaCodec.*";

    private static final Set<String> NO_JSON_CODEC_TYPES = new HashSet<>(Arrays.asList(
            "UUID", "URI", "URL", "File", "Path", jsonClassBaseName, jsonValueClass, "BigDecimal"
    ));

    private final Logger LOGGER = LoggerFactory.getLogger(ScalaSttp4JsoniterClientCodegen.class);

    protected String groupId = "org.openapitools";
    protected String artifactId = "openapi-client";
    protected String artifactVersion = "1.0.0";
    protected boolean renderJavadoc = true;
    protected boolean removeOAuthSecurities = true;

    protected Map<String, String> jsonCodecNeedingTypes = new HashMap<>();

    Map<String, ModelsMap> enumRefs = new HashMap<>();

    private final Map<String, String> apiNameMappings = new HashMap<>();
    private final Set<String> uniqueApiNames = new HashSet<>();

    public ScalaSttp4JsoniterClientCodegen() {
        super();
        generatorMetadata = GeneratorMetadata.newBuilder(generatorMetadata)
                .stability(Stability.BETA)
                .build();

        modifyFeatureSet(features -> features
                .includeDocumentationFeatures(DocumentationFeature.Readme)
                .wireFormatFeatures(EnumSet.of(WireFormatFeature.JSON, WireFormatFeature.XML, WireFormatFeature.Custom))
                .securityFeatures(EnumSet.of(
                        SecurityFeature.BasicAuth,
                        SecurityFeature.ApiKey,
                        SecurityFeature.BearerToken))
                .excludeGlobalFeatures(
                        GlobalFeature.XMLStructureDefinitions,
                        GlobalFeature.Callbacks,
                        GlobalFeature.LinkObjects)
                .excludeSchemaSupportFeatures(
                        SchemaSupportFeature.Polymorphism)
                .includeClientModificationFeatures(
                        ClientModificationFeature.BasePath,
                        ClientModificationFeature.UserAgent));

        outputFolder = "generated-code/scala-sttp4-jsoniter";
        modelTemplateFiles.put("model.mustache", ".scala");
        apiTemplateFiles.put("api.mustache", ".scala");
        embeddedTemplateDir = templateDir = "scala-sttp4-jsoniter";

        // Scala 3 reserved words
        reservedWords.addAll(Arrays.asList("enum", "export", "given", "then", "using", "Request", "Method", "Either"));

        importMapping.put(jsonValueClass, jsonAstCodecImport);
        importMapping.put("BigDecimal", "scala.math.BigDecimal");

        additionalProperties.put(CodegenConstants.GROUP_ID, groupId);
        additionalProperties.put(CodegenConstants.ARTIFACT_ID, artifactId);
        additionalProperties.put(CodegenConstants.ARTIFACT_VERSION, artifactVersion);
        additionalProperties.put("jsonCodecNeedingTypes", jsonCodecNeedingTypes.entrySet());
        additionalProperties.put("unionCodecs", unionCodecs.entrySet());
        additionalProperties.put("unionImports", jsonSupportImports);
        if (renderJavadoc) {
            additionalProperties.put("javadocRenderer", new JavadocLambda());
        }
        additionalProperties.put("fnCapitalize", new CapitalizeLambda());
        additionalProperties.put("fnCamelize", new CamelizeLambda(false));
        additionalProperties.put("fnEnumEntry", new EnumEntryLambda());
        additionalProperties.put("fnStringLiteral", new StringLiteralLambda());
        additionalProperties.put("fnCodecName", new CodecNameLambda());
        additionalProperties.put("fnHandleDownload", new HandleDownloadLambda());
        additionalProperties.put("fnEnumLeaf", new EnumLeafLambda());
        additionalProperties.put("fnJsonRead", new JsonReadLambda());

        // TODO: there is no specific sttp mapping. All Scala Type mappings should be in
        // AbstractScala
        typeMapping = new HashMap<>();
        typeMapping.put("array", "Seq");
        typeMapping.put("set", "Set");
        typeMapping.put("boolean", "Boolean");
        typeMapping.put("string", "String");
        typeMapping.put("int", "Int");
        typeMapping.put("integer", "Int");
        typeMapping.put("long", "Long");
        typeMapping.put("float", "Float");
        typeMapping.put("byte", "Byte");
        typeMapping.put("short", "Short");
        typeMapping.put("char", "Char");
        typeMapping.put("double", "Double");
        typeMapping.put("file", "File");
        typeMapping.put("binary", "File");
        typeMapping.put("number", "Double");
        typeMapping.put("decimal", "BigDecimal");
        typeMapping.put("ByteArray", "Array[Byte]");
        // a Scala type, never a model to import (reached directly for contentEncoding: base64)
        languageSpecificPrimitives.add("Array[Byte]");

        // actually, these two *are* jsoniter+circe AST specific
        typeMapping.put("object", jsonValueClass);
        typeMapping.put("AnyType", jsonValueClass);
        // OAS 3.1 `type: "null"` on its own: a value that can only be null holds nothing to type
        typeMapping.put("null", jsonValueClass);

        instantiationTypes.put("array", "ListBuffer");
        instantiationTypes.put("map", "Map");

        // remove DATE_LIBRARY option, we don't need it
        cliOptions.removeIf(option -> option.getOpt().equals(DATE_LIBRARY));

        properties.stream()
                .map(Property::toCliOptions)
                .flatMap(Collection::stream)
                .forEach(option -> cliOptions.add(option));
    }

    @Override
    public void processOpts() {
        super.processOpts();
        properties.forEach(p -> p.updateAdditionalProperties(additionalProperties));
        invokerPackage = PACKAGE_PROPERTY.getInvokerPackage(additionalProperties);
        apiPackage = PACKAGE_PROPERTY.getApiPackage(additionalProperties);
        modelPackage = PACKAGE_PROPERTY.getModelPackage(additionalProperties);

        supportingFiles.add(new SupportingFile("README.mustache", "", "README.md"));
        supportingFiles.add(new SupportingFile("build.sbt.mustache", "", "build.sbt"));
        final String invokerFolder = (sourceFolder + File.separator + invokerPackage).replace(".", File.separator);
        supportingFiles.add(new SupportingFile("jsonSupport.mustache", invokerFolder, "JsonSupport.scala"));
        supportingFiles.add(new SupportingFile("additionalTypeSerializers.mustache", invokerFolder,
                "AdditionalTypeSerializers.scala"));
        supportingFiles.add(new SupportingFile("helpers.mustache", invokerFolder,
                "Helpers.scala"));
        supportingFiles.add(new SupportingFile("paramValue.mustache", invokerFolder, "ParamValue.scala"));
        supportingFiles.add(new SupportingFile("paramEncoding.mustache", invokerFolder, "ParamEncoding.scala"));
        supportingFiles.add(new SupportingFile("enumCodec.mustache", invokerFolder, "EnumCodec.scala"));
        supportingFiles.add(new SupportingFile("project/build.properties.mustache", "project", "build.properties"));
        supportingFiles.add(new SupportingFile("project/plugins.mustache", "project", "plugins.sbt"));
        supportingFiles.add(new SupportingFile("scalafmt.mustache", "", ".scalafmt.conf"));
    }

    @Override
    public String getName() {
        return "scala-sttp4-jsoniter";
    }

    @Override
    public String getHelp() {
        return "Generates a Scala client library (beta) based on Sttp4 and Jsoniter-Scala.";
    }

    @Override
    public void preprocessOpenAPI(OpenAPI openAPI) {
        super.preprocessOpenAPI(openAPI);
        dropWebhooks(openAPI);
        // after the inline model resolver has run: an inline schema in a shared path item stays
        // inline, as DefaultCodegen also handles
        resolvePathItemRefs(openAPI);
        fillSchemalessContent(openAPI);
        typePrimitiveUnions(openAPI);
    }

    /**
     * Webhooks are requests the API sends to its users: a client has nothing to call. Their
     * operations would otherwise be rendered by the api template into the file of the same tag,
     * replacing the client's own operations.
     */
    private void dropWebhooks(OpenAPI openAPI) {
        if (openAPI.getWebhooks() != null && !openAPI.getWebhooks().isEmpty()) {
            LOGGER.info("Skipping webhooks {}: a client does not call them", openAPI.getWebhooks().keySet());
            openAPI.setWebhooks(null);
        }
    }

    private static final String PATH_ITEM_REF = "#/components/pathItems/";

    /**
     * A path whose item is a {@code $ref} to {@code components/pathItems} (OAS 3.1): the parser
     * leaves the reference, and without its operations the path generates nothing.
     */
    private void resolvePathItemRefs(OpenAPI openAPI) {
        if (openAPI.getPaths() == null) {
            return;
        }
        Map<String, PathItem> shared = openAPI.getComponents() == null ? null : openAPI.getComponents().getPathItems();
        for (Map.Entry<String, PathItem> entry : openAPI.getPaths().entrySet()) {
            String ref = entry.getValue() == null ? null : entry.getValue().get$ref();
            if (ref == null) {
                continue;
            }
            PathItem target = ref.startsWith(PATH_ITEM_REF) && shared != null
                    ? shared.get(ref.substring(PATH_ITEM_REF.length())) : null;
            if (target == null) {
                LOGGER.warn("Path {}: {} is not in components/pathItems, so its operations are not generated",
                        entry.getKey(), ref);
                continue;
            }
            entry.setValue(target);
        }
    }

    /**
     * A media type with no schema (e.g. {@code application/octet-stream: {}}, the OAS 3.1 way to
     * declare raw bytes): DefaultCodegen drops such a body and reads such a response as nothing.
     * Text is a string and any other non-JSON, non-form type is binary; JSON without a schema
     * is left alone.
     */
    private void fillSchemalessContent(OpenAPI openAPI) {
        if (openAPI.getPaths() != null) {
            for (PathItem item : openAPI.getPaths().values()) {
                if (item == null) {
                    continue;
                }
                for (Operation op : item.readOperations()) {
                    if (op.getRequestBody() != null) {
                        fillSchemaless(op.getRequestBody().getContent());
                    }
                    if (op.getResponses() != null) {
                        op.getResponses().values().forEach(r -> fillSchemaless(r.getContent()));
                    }
                }
            }
        }
        if (openAPI.getComponents() != null) {
            if (openAPI.getComponents().getRequestBodies() != null) {
                openAPI.getComponents().getRequestBodies().values().forEach(b -> fillSchemaless(b.getContent()));
            }
            if (openAPI.getComponents().getResponses() != null) {
                openAPI.getComponents().getResponses().values().forEach(r -> fillSchemaless(r.getContent()));
            }
        }
    }

    private void fillSchemaless(Content content) {
        if (content == null) {
            return;
        }
        for (Map.Entry<String, MediaType> entry : content.entrySet()) {
            if (entry.getValue() != null && entry.getValue().getSchema() != null) {
                continue;
            }
            String type = entry.getKey().toLowerCase(Locale.ROOT);
            Schema<?> schema;
            if (type.startsWith("text/")) {
                schema = new StringSchema();
            } else if (isJsonMimeType(type) || isJsonVendorMimeType(type) || type.startsWith("multipart/")
                    || type.startsWith("application/x-www-form-urlencoded")) {
                continue;
            } else {
                schema = new BinarySchema();
            }
            if (entry.getValue() == null) {
                entry.setValue(new MediaType());
            }
            entry.getValue().setSchema(schema);
        }
    }

    /** The vendor extension of a union schema: the Scala union type it is written as. */
    static final String UNION_TYPE = "x-sttp-union-type";

    /**
     * One branch of a union: its Scala type, the PrimitiveUnionCodec branch that reads and
     * writes it, what a file using it imports (or null), and its place when a value is decoded.
     */
    private static final class UnionBranch {
        final String type;
        /** A lowerCamel name of the type (uuid, offsetDateTime, status), for the codec's name. */
        final String id;
        final String codec;
        final String importPath;
        final int rank;

        UnionBranch(String type, String id, String codec, String importPath, int rank) {
            this.type = type;
            this.id = id;
            this.codec = codec;
            this.importPath = importPath;
            this.rank = rank;
        }
    }

    // The order a JSON value is tried in, the same in every union: the branches that accept
    // few values first, the ones that accept any string or number last. So "2024-01-02" is a
    // LocalDate in LocalDate | String, 3 an Int in Double | Int, 1.5 a BigDecimal (exact) in
    // Double | BigDecimal. Enums are ordered by name.
    private static final int RANK_UUID = 0, RANK_DATE_TIME = 1, RANK_DATE = 2, RANK_ENUM = 3, RANK_INT = 4,
            RANK_LONG = 5, RANK_DECIMAL = 6, RANK_DOUBLE = 7, RANK_FLOAT = 8, RANK_BOOLEAN = 9, RANK_URI = 10,
            RANK_STRING = 11;

    /**
     * A model that is only a oneOf/anyOf of primitive types, such as the OAS 3.1
     * {@code type: [string, integer]} (which the normalizer turns into an anyOf). It becomes a
     * Scala union ({@code String | Int}) of the branches' types: plain strings, booleans and
     * numbers, the string formats with a Scala type (date-time, date, uuid, uri), and references
     * to enums and to other primitive schemas. Branches of one Scala type make that type
     * (a string or an email is a String). A primitive the JSON cannot tell from another (bytes
     * as base64, an inline enum) makes it any JSON value. A union with an object or an array
     * among its branches is left to be a model.
     */
    private void typePrimitiveUnions(OpenAPI openAPI) {
        if (openAPI.getComponents() == null || openAPI.getComponents().getSchemas() == null) {
            return;
        }
        for (Map.Entry<String, Schema> entry : openAPI.getComponents().getSchemas().entrySet()) {
            Schema<?> schema = entry.getValue();
            List<Schema> branches = schema.getOneOf() != null ? schema.getOneOf() : schema.getAnyOf();
            if (branches == null || branches.isEmpty() || schema.getAllOf() != null
                    || schema.getProperties() != null || schema.getDiscriminator() != null) {
                continue;
            }
            if (!branches.stream().allMatch(b -> isPrimitiveBranch(openAPI, b, 0))) {
                // an object or an array among them: a model, as any oneOf
                continue;
            }
            List<UnionBranch> types = new ArrayList<>();
            List<Schema<?>> schemas = new ArrayList<>();
            if (!collectUnionBranches(openAPI, branches, 0, types, schemas)) {
                types = null;
            }
            Schema<?> first = schemas.isEmpty() ? null : schemas.get(0);
            if (types == null) {
                // not all primitives: any JSON value
                Schema<?> any = new Schema<>();
                ModelUtils.copyMetadata(schema, any);
                entry.setValue(any);
            } else if (types.size() == 1) {
                // one Scala type (a string or an email): that type, as the branch is
                Schema<?> one = first.get$ref() != null ? new Schema<>().$ref(first.get$ref())
                        : new Schema<>().type(ModelUtils.getType(first)).format(first.getFormat());
                ModelUtils.copyMetadata(schema, one);
                entry.setValue(one);
            } else {
                String union = types.stream().map(t -> t.type).collect(java.util.stream.Collectors.joining(" | "));
                // written in the spec's order where it is used
                schema.addExtension(UNION_TYPE, union);
                unionByModel.put(toModelName(entry.getKey()), union);
                // String | Int and Int | String are one Scala type: one codec, in one order
                // (the order a value is tried in), whatever order each schema lists them in:
                // two givens would be ambiguous
                List<UnionBranch> canonical = new ArrayList<>(types);
                canonical.sort(Comparator.<UnionBranch>comparingInt(t -> t.rank).thenComparing(t -> t.type));
                warnOfOverlappingBranches(entry.getKey(), union, canonical);
                String codec = canonical.get(0).id + canonical.stream().skip(1)
                        .map(t -> "Or" + StringUtils.capitalize(t.id)).collect(java.util.stream.Collectors.joining()) + "Codec";
                unionCodecs.put(codec, Map.of(
                        "type", canonical.stream().map(t -> t.type).collect(java.util.stream.Collectors.joining(" | ")),
                        "branches", canonical.stream().map(t -> t.codec).collect(java.util.stream.Collectors.joining(", "))));
                Set<String> imports = new TreeSet<>();
                types.stream().map(t -> t.importPath).filter(Objects::nonNull).forEach(imports::add);
                unionImports.put(union, imports);
                imports.stream().filter(i -> i.startsWith("java.util.") || i.startsWith("java.net."))
                        .forEach(jsonSupportImports::add);
            }
        }
    }

    private static final Set<String> PRIMITIVE_TYPES = Set.of("string", "integer", "number", "boolean");

    /** A JSON primitive, directly or through references, or a union of them. */
    private static boolean isPrimitiveBranch(OpenAPI openAPI, Schema<?> branch, int depth) {
        Schema<?> target = branch.get$ref() != null ? ModelUtils.getReferencedSchema(openAPI, branch) : branch;
        if (target == null || depth > 8 || target.getProperties() != null || target.getAllOf() != null) {
            return false;
        }
        List<Schema> nested = target.getOneOf() != null ? target.getOneOf() : target.getAnyOf();
        if (nested != null) {
            return nested.stream().allMatch(b -> isPrimitiveBranch(openAPI, b, depth + 1));
        }
        return PRIMITIVE_TYPES.contains(ModelUtils.getType(target));
    }

    /**
     * Adds the distinct Scala types of the branches, and the schema of each, flattening a
     * reference to another union (a Scala union of unions is one union). False when a branch is
     * none the union codec can read.
     */
    private boolean collectUnionBranches(OpenAPI openAPI, List<Schema> branches, int depth,
            List<UnionBranch> types, List<Schema<?>> schemas) {
        for (Schema<?> branch : branches) {
            Schema<?> target = branch.get$ref() != null ? ModelUtils.getReferencedSchema(openAPI, branch) : null;
            List<Schema> nested = target == null ? null : target.getOneOf() != null ? target.getOneOf() : target.getAnyOf();
            if (nested != null) {
                if (depth > 8 || target.getProperties() != null || target.getAllOf() != null
                        || target.getDiscriminator() != null
                        || !collectUnionBranches(openAPI, nested, depth + 1, types, schemas)) {
                    return false;
                }
                continue;
            }
            UnionBranch type = unionBranch(openAPI, branch, depth);
            if (type == null) {
                return false;
            }
            if (types.stream().noneMatch(t -> t.type.equals(type.type))) {
                types.add(type);
                schemas.add(branch);
            }
        }
        return true;
    }

    /**
     * The number types that read every JSON number a later one would: in a union with both, the
     * later is never read (Double | Float is a Double, whatever the number).
     */
    private static final Map<String, Set<String>> READS_EVERY_NUMBER_OF = Map.of(
            "BigDecimal", Set.of("Double", "Float"),
            "Double", Set.of("Float"));

    private final List<String> unionWarnings = new ArrayList<>();

    /** What the generator warned of about union schemas, in order. */
    public List<String> getUnionWarnings() {
        return Collections.unmodifiableList(unionWarnings);
    }

    /**
     * Warns of branches the JSON cannot tell apart, in the order values are tried in: one never
     * read, as an earlier one reads all its values; or a URI and a string, where the text alone
     * decides (a valid URI is a URI, any other string a String).
     */
    private void warnOfOverlappingBranches(String schemaName, String union, List<UnionBranch> tryOrder) {
        List<String> types = tryOrder.stream().map(t -> t.type).collect(java.util.stream.Collectors.toList());
        // each branch never read once, with the first branch that reads its numbers
        for (int j = 1; j < types.size(); j++) {
            String later = types.get(j);
            types.subList(0, j).stream()
                    .filter(earlier -> READS_EVERY_NUMBER_OF.getOrDefault(earlier, Set.of()).contains(later))
                    .findFirst()
                    .ifPresent(earlier -> warnOfUnion(String.format(Locale.ROOT,
                            "Schema %s (%s): %s is never read, as %s reads every JSON number first. "
                                    + "List one number format, or give the branches different types.",
                            schemaName, union, later, earlier)));
        }
        if (types.contains("URI") && types.contains("String")) {
            warnOfUnion(String.format(Locale.ROOT,
                    "Schema %s (%s): JSON cannot tell a URI from a string: a string that is a valid URI "
                            + "(\"abc\" is one) is read as a URI, and only the others as a String.",
                    schemaName, union));
        }
    }

    private void warnOfUnion(String message) {
        unionWarnings.add(message);
        LOGGER.warn(message);
    }

    /** A branch the union codec can read, or null for any other. */
    private UnionBranch unionBranch(OpenAPI openAPI, Schema<?> branch, int depth) {
        if (branch.get$ref() != null) {
            Schema<?> target = ModelUtils.getReferencedSchema(openAPI, branch);
            if (target == null || depth > 8 || target.getProperties() != null || target.getOneOf() != null
                    || target.getAnyOf() != null || target.getAllOf() != null) {
                return null;
            }
            if (target.getEnum() == null || target.getEnum().isEmpty()) {
                // another name for a primitive (an Email that is a string): that primitive
                return unionBranch(openAPI, target, depth + 1);
            }
            String type = ModelUtils.getType(target);
            String tokens = "string".equals(type) ? "PrimitiveUnionCodec.stringToken"
                    : "integer".equals(type) || "number".equals(type) ? "PrimitiveUnionCodec.numberToken" : null;
            if (tokens == null) {
                return null;
            }
            // an enum model: read and written by its own codec
            String name = toModelName(ModelUtils.getSimpleRef(branch.get$ref()));
            return new UnionBranch(name, StringUtils.uncapitalize(name), "PrimitiveUnionCodec.enumOf[" + name + "](\"" + name + "\", " + tokens + ")",
                    modelPackage() + "." + name, RANK_ENUM);
        }
        if (branch.getEnum() != null || branch.getContentEncoding() != null || branch.getContentMediaType() != null
                || branch.getProperties() != null) {
            return null;
        }
        String format = branch.getFormat();
        String type = ModelUtils.getType(branch);
        if (type == null) {
            return null;
        }
        switch (type) {
            case "string":
                if (format == null) {
                    return builtIn("String", "string", RANK_STRING, null);
                }
                switch (format) {
                    case "date-time":
                        return builtIn("OffsetDateTime", "offsetDateTime", RANK_DATE_TIME, "java.time.OffsetDateTime");
                    case "date":
                        return builtIn("LocalDate", "localDate", RANK_DATE, "java.time.LocalDate");
                    case "uuid":
                        return builtIn("UUID", "uuid", RANK_UUID, "java.util.UUID");
                    case "uri":
                        return builtIn("URI", "uri", RANK_URI, "java.net.URI");
                    case "byte":
                    case "binary":
                        // base64 text and a string look the same: JSON cannot tell them apart
                        return null;
                    default:
                        // a format with no Scala type of its own (email, hostname, ...)
                        return builtIn("String", "string", RANK_STRING, null);
                }
            case "boolean":
                return builtIn("Boolean", "boolean", RANK_BOOLEAN, null);
            case "integer":
                if (format == null || "int32".equals(format)) {
                    return builtIn("Int", "int", RANK_INT, null);
                }
                return "int64".equals(format) ? builtIn("Long", "long", RANK_LONG, null) : null;
            case "number":
                if (format == null || "double".equals(format)) {
                    return builtIn("Double", "double", RANK_DOUBLE, null);
                }
                if ("float".equals(format)) {
                    return builtIn("Float", "float", RANK_FLOAT, null);
                }
                return "decimal".equals(format) ? builtIn("BigDecimal", "bigDecimal", RANK_DECIMAL, null) : null;
            default:
                return null;
        }
    }

    private static UnionBranch builtIn(String type, String codec, int rank, String importPath) {
        return new UnionBranch(type, codec, "PrimitiveUnionCodec." + codec, importPath, rank);
    }

    /** What a file that writes each union type imports for its branches, by union type. */
    private final Map<String, Set<String>> unionImports = new HashMap<>();

    /** The imports JsonSupport needs for its union codecs beyond java.time.* and the models. */
    private final Set<String> jsonSupportImports = new TreeSet<>();

    /**
     * Each union type, by its codec's name, with its branches in decoding order: JsonSupport
     * gives one codec per union type, however many schemas have it.
     */
    private final Map<String, Map<String, String>> unionCodecs = new TreeMap<>();

    /**
     * The Scala union type of each union model, by model name: the model has no file, and the
     * union is written wherever the base codegen would write the model's name.
     */
    private final Map<String, String> unionByModel = new HashMap<>();

    /** A parameter whose schema refers to a union model: the union, as for a field. */
    @Override
    protected String getParameterDataType(Parameter parameter, Schema schema) {
        String type = super.getParameterDataType(parameter, schema);
        return type == null ? null : unionByModel.getOrDefault(type, type);
    }

    /** A body (and any type the base codegen names by its model) that is a union model: the union. */
    @Override
    public String getTypeDeclaration(String name) {
        return unionByModel.getOrDefault(name, super.getTypeDeclaration(name));
    }

    /** OAS 3.1 {@code contentEncoding: base64} is the {@code format: byte} of 3.0: bytes, sent as base64. */
    @Override
    public String getSchemaType(Schema p) {
        // a union is written as itself, String | Int, wherever it is used (through a
        // reference or not): it has no model of its own
        Schema<?> target = p != null && p.get$ref() != null && openAPI != null ? ModelUtils.getReferencedSchema(openAPI, p) : p;
        if (target != null && target.getExtensions() != null && target.getExtensions().get(UNION_TYPE) != null) {
            return target.getExtensions().get(UNION_TYPE).toString();
        }
        if (p != null && p.get$ref() == null && p.getFormat() == null && "base64".equalsIgnoreCase(p.getContentEncoding())
                && "string".equals(ModelUtils.getType(p))) {
            return typeMapping.get("ByteArray");
        }
        return super.getSchemaType(p);
    }

    /** A union of Scala types ({@code String | Int}) is not a model to import. */
    @Override
    protected boolean needToImport(String type) {
        return !type.contains(" | ") && super.needToImport(type);
    }

    /**
     * In a multipart body, a string with a {@code contentMediaType} and no
     * {@code contentEncoding} is the part's raw content (OAS 3.1): a file. The normalizer only
     * marks {@code application/octet-stream} as binary; text types stay strings.
     */
    @Override
    public List<CodegenParameter> fromRequestBodyToFormParameters(RequestBody body, Set<String> imports) {
        String contentType = getContentType(body);
        if (contentType == null || !contentType.toLowerCase(Locale.ROOT).startsWith("multipart/")) {
            return super.fromRequestBodyToFormParameters(body, imports);
        }
        Schema<?> schema = ModelUtils.getReferencedSchema(openAPI, ModelUtils.getSchemaFromRequestBody(body));
        List<Schema<?>> files = new ArrayList<>();
        if (schema != null && schema.getProperties() != null) {
            for (Schema<?> property : schema.getProperties().values()) {
                Schema<?> value = ModelUtils.isArraySchema(property) ? property.getItems() : property;
                if (value != null && isRawContent(value)) {
                    files.add(value);
                }
            }
        }
        // binary only while the form parameters are made: the schema may be used elsewhere
        files.forEach(f -> f.setFormat("binary"));
        try {
            return super.fromRequestBodyToFormParameters(body, imports);
        } finally {
            files.forEach(f -> f.setFormat(null));
        }
    }

    private static boolean isRawContent(Schema<?> schema) {
        String mediaType = schema.getContentMediaType();
        return schema.get$ref() == null && mediaType != null && schema.getContentEncoding() == null
                && schema.getFormat() == null && "string".equals(ModelUtils.getType(schema))
                && !mediaType.toLowerCase(Locale.ROOT).startsWith("text/");
    }

    @Override
    public String encodePath(String input) {
        String path = super.encodePath(input);
        // The parameter names in the URI must be converted to the same case as
        // the method parameter.
        StringBuffer buf = new StringBuffer(path.length());
        Matcher matcher = Pattern.compile("[{](.*?)[}]").matcher(path);
        while (matcher.find()) {
            matcher.appendReplacement(buf, "\\${" + toParamName(matcher.group(0)).replace("`", "") + "PathParam}");
        }
        matcher.appendTail(buf);
        return buf.toString();
    }

    @Override
    public CodegenOperation fromOperation(String path,
            String httpMethod,
            Operation operation,
            List<Server> servers) {
        CodegenOperation op = super.fromOperation(path, httpMethod, operation, servers);
        op.path = encodePath(path);
        dropReservedHeaderParams(op);
        op.vendorExtensions.put("x-sttp-path-segments", pathSegments(path));
        return op;
    }

    /** Header names whose parameter definitions the spec says SHALL be ignored (OAS 3.0 to 3.2). */
    private static final Set<String> RESERVED_HEADER_NAMES = Set.of("accept", "content-type", "authorization");

    /**
     * Drops header parameters named Accept, Content-Type or Authorization: the spec says their
     * definitions SHALL be ignored, as the request's media types and security schemes set these.
     */
    private void dropReservedHeaderParams(CodegenOperation op) {
        java.util.function.Predicate<CodegenParameter> reserved =
                p -> p.isHeaderParam && RESERVED_HEADER_NAMES.contains(p.baseName.toLowerCase(Locale.ROOT));
        if (op.headerParams.stream().noneMatch(reserved)) {
            return;
        }
        LOGGER.warn("Ignoring header parameter(s) {} of {}: the spec reserves these names",
                op.headerParams.stream().filter(reserved).map(p -> p.baseName).collect(java.util.stream.Collectors.toList()), op.operationId);
        for (List<CodegenParameter> params : Arrays.asList(op.allParams, op.headerParams, op.implicitHeadersParams,
                op.requiredParams, op.optionalParams, op.requiredAndNotNullableParams, op.notNullableParams)) {
            params.removeIf(reserved);
        }
    }

    private static final Pattern PATH_PARAM = Pattern.compile("\\{([^}]+)}");

    /**
     * The path as Scala expressions, one per segment, each already percent-encoded: literal text
     * is encoded here, a parameter is the value {@code ParamEncoding.path} encoded.
     */
    private List<String> pathSegments(String path) {
        String trimmed = path.startsWith("/") ? path.substring(1) : path;
        List<String> segments = new ArrayList<>();
        for (String part : trimmed.split("/", -1)) {
            Matcher m = PATH_PARAM.matcher(part);
            if (m.matches()) {
                segments.add(pathParamVar(m.group(1)));
                continue;
            }
            StringBuilder sb = new StringBuilder();
            int last = 0;
            boolean hasParam = false;
            m.reset();
            while (m.find()) {
                hasParam = true;
                sb.append(encodePathLiteral(part.substring(last, m.start())).replace("$", "$$"));
                sb.append("${").append(pathParamVar(m.group(1))).append("}");
                last = m.end();
            }
            String tail = encodePathLiteral(part.substring(last));
            segments.add(hasParam ? "s\"" + sb + tail.replace("$", "$$") + "\"" : "\"" + tail + "\"");
        }
        return segments;
    }

    private String pathParamVar(String name) {
        return toParamName(name).replace("`", "") + "PathParam";
    }

    /** RFC 3986 pchar: unreserved, sub-delims, ':' and '@' stay; existing %XX escapes are kept. */
    private static String encodePathLiteral(String s) {
        StringBuilder sb = new StringBuilder();
        byte[] bytes = s.getBytes(java.nio.charset.StandardCharsets.UTF_8);
        for (int i = 0; i < bytes.length; i++) {
            int b = bytes[i] & 0xff;
            char c = (char) b;
            boolean escape = c == '%' && i + 2 < bytes.length
                    && Character.digit(bytes[i + 1], 16) >= 0 && Character.digit(bytes[i + 2], 16) >= 0;
            if ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
                    || "-._~!$&'()*+,;=:@".indexOf(c) >= 0 || escape) {
                sb.append(c);
            } else {
                sb.append(String.format(Locale.ROOT, "%%%02X", b));
            }
        }
        return sb.toString();
    }

    @Override
    public CodegenType getTag() {
        return CodegenType.CLIENT;
    }

    @Override
    public String escapeReservedWord(String name) {
        if (this.reservedWordsMappings().containsKey(name)) {
            return this.reservedWordsMappings().get(name);
        }
        return "`" + name + "`";
    }

    @Override
    public String toApiName(String name) {
        // first come, first served
        // if a tag name is already mapped, use that mapping
        if (apiNameMappings.containsKey(name)) {
            return apiNameMappings.get(name);
        }

        String generatedApiName = super.toApiName(name);
        String lowerCasedApiName = generatedApiName.toLowerCase(Locale.ROOT);

        // check if the name is unique (case-insensitive)
        // if it's unique, add it to the mappings and return the generated name
        if (!uniqueApiNames.contains(lowerCasedApiName)) {
            uniqueApiNames.add(lowerCasedApiName);
            apiNameMappings.put(name, generatedApiName);

            return generatedApiName;
        } else {
            // if the name is not unique, generate a new name with a unique suffix
            int i = 0;
            while (true) {
                String nextGeneratedApiName = super.toApiName(name + i);
                String lowerCasedNextGeneratedApiName = nextGeneratedApiName.toLowerCase(Locale.ROOT);
                if (!uniqueApiNames.contains(lowerCasedNextGeneratedApiName)) {
                    uniqueApiNames.add(lowerCasedNextGeneratedApiName);
                    apiNameMappings.put(name, nextGeneratedApiName);

                    return nextGeneratedApiName;
                }
                i++;
            }
        }
    }

    @Override
    public ModelsMap postProcessModels(ModelsMap objs) {
        for (ModelMap modelMap : objs.getModels()) {
            CodegenModel model = modelMap.getModel();
            Object union = model.vendorExtensions.get(UNION_TYPE);
            // a nullable enum lists null among its values; null is not a case, the field that
            // uses the enum is generated as Option instead
            if (model.isEnum && model.allowableValues != null
                    && model.allowableValues.get("values") instanceof List) {
                List<Object> values = new ArrayList<>((List<?>) model.allowableValues.get("values"));
                values.removeIf(Objects::isNull);
                model.allowableValues.put("values", values);
            }
            for (CodegenProperty property : model.vars) {
                if (isStringEncodedNumber(property)) {
                    property.vendorExtensions.put("x-sttp-stringified", true);
                    // on the model too, so its file imports the annotation only when it is used
                    model.vendorExtensions.put("x-sttp-stringified", true);
                }
            }
            // the branches of a union field (an enum branch is in this package already)
            Set<String> branchImports = new TreeSet<>();
            model.vars.forEach(v -> addUnionImports(v.dataType, branchImports));
            branchImports.removeIf(i -> i.startsWith(modelPackage() + "."));
            addImports(objs, branchImports);
        }
        // fills allowableValues.enumVars (name via toEnumVarName, Scala literal via toEnumValue),
        // which the numeric enum template renders
        return postProcessModelsEnum(objs);
    }

    /**
     * Enum case names are the backticked values, e.g. {@code `5`} or {@code `available`}, as the
     * {@code fnEnumEntry} lambda renders them for string enums.
     */
    @Override
    public String toEnumVarName(String value, String datatype) {
        if (value.isBlank()) {
            return "NotPresent";
        }
        return "`" + value + "`";
    }

    /**
     * Names given by {@code x-enum-varnames} go through {@link #toEnumVarName} too, so a name such as
     * {@code type} is backticked instead of producing {@code case type}.
     */
    @Override
    protected void updateEnumVarsWithExtensions(List<EnumVarMap> enumVars, Map<String, Object> vendorExtensions,
            String extensionKey, String key, String dataType) {
        if (EnumVarMap.ENUM_NAME.equals(key)) {
            updateEnumVarsWithExtensions(enumVars, vendorExtensions, extensionKey, key, dataType, this::toEnumVarName);
        } else {
            super.updateEnumVarsWithExtensions(enumVars, vendorExtensions, extensionKey, key, dataType);
        }
    }

    /**
     * The value as a Scala literal of the enum's type, e.g. {@code 3000000000L} for a Long enum.
     */
    @Override
    public String toEnumValue(String value, String datatype) {
        switch (datatype) {
            case "Int":
            case "Double":
            case "Boolean":
                return value;
            case "Long":
                return value + "L";
            case "Float":
                return value + "f";
            case "BigDecimal":
                return "BigDecimal(\"" + value + "\")";
            default:
                return "\"" + escapeText(value) + "\"";
        }
    }

    /**
     * A number sent as a JSON string ({@code type: string} with {@code format: decimal} or
     * {@code number}), alone or as the items of an array or map. Its Scala type is a number, so
     * jsoniter must be told to read and write it as a string.
     */
    private static boolean isStringEncodedNumber(CodegenProperty property) {
        CodegenProperty value = (property.isArray || property.isMap) && property.items != null ? property.items : property;
        return "string".equals(value.openApiType) && "BigDecimal".equals(value.dataType);
    }

    /**
     * Invoked by {@link DefaultGenerator} after all models have been
     * post-processed,
     * allowing for a last pass of codegen-specific model cleanup.
     *
     * @param objs Current state of codegen object model.
     * @return An in-place modified state of the codegen object model.
     */
    @Override
    public Map<String, ModelsMap> postProcessAllModels(Map<String, ModelsMap> objs) {
        final Map<String, ModelsMap> processed = super.postProcessAllModels(objs);
        // a union is written as its Scala union type where it is used: no file of its own
        processed.entrySet().removeIf(e -> e.getValue().getModels().stream()
                .anyMatch(m -> m.getModel().vendorExtensions.containsKey(UNION_TYPE)));
        postProcessUpdateImports(processed);
        return processed;
    }

    /**
     * Update/clean up model imports
     * <p>
     * append '._" if the import is a Enum class, otherwise
     * remove model imports to avoid warnings for importing class in the same
     * package in Scala
     *
     * @param models processed models to be further processed
     */
    @SuppressWarnings("unchecked")
    private void postProcessUpdateImports(final Map<String, ModelsMap> models) {
        final String prefix = modelPackage() + ".";

        enumRefs = getEnumRefs(models);

        for (String openAPIName : models.keySet()) {
            CodegenModel model = ModelUtils.getModelByName(openAPIName, models);
            if (model == null) {
                LOGGER.warn(
                        "Expected to retrieve model {} by name, but no model was found. Check your -Dmodels inclusions.",
                        openAPIName);
                continue;
            }

            ModelsMap objs = models.get(openAPIName);
            List<Map<String, String>> imports = objs.getImports();
            if (imports == null || imports.isEmpty()) {
                continue;
            }
            List<Map<String, String>> newImports = new ArrayList<>();

            boolean foundJsonImport = false;

            for (Map<String, String> anImport : imports) {
                String importPath = anImport.get("import");

                Map<String, String> item = new HashMap<>();

                // remove any imports for io.circe.Json, it's a FQCN
                // but on the first encounter, add the import for the
                // jsoniter-scala circe AST codec as it will be necessary
                // for all places where io.circe.Json is used as request body
                // or response body
                if (importPath.contains(jsonValueClass)) {
                    if (!foundJsonImport) {
                        foundJsonImport = true;
                        item.put("import", jsonAstCodecImport);
                        newImports.add(item);
                    }

                    continue;
                }

                if (importPath.startsWith(prefix)) {
                    if (isEnumClass(importPath, enumRefs)) {
                        item.put("import", importPath.concat(".*"));
                        newImports.add(item);
                    }
                } else {
                    item.put("import", importPath);
                    newImports.add(item);
                }
            }
            // reset imports
            objs.setImports(newImports);
        }
    }

    private Map<String, ModelsMap> getEnumRefs(final Map<String, ModelsMap> models) {
        Map<String, ModelsMap> enums = new HashMap<>();
        for (String key : models.keySet()) {
            CodegenModel model = ModelUtils.getModelByName(key, models);
            if (model != null && model.isEnum) {
                ModelsMap objs = models.get(key);
                enums.put(key, objs);
            }
        }
        return enums;
    }

    private boolean isEnumClass(final String importPath, final Map<String, ModelsMap> enumModels) {
        if (enumModels == null || enumModels.isEmpty()) {
            return false;
        }
        for (ModelsMap objs : enumModels.values()) {
            List<ModelMap> models = objs.getModels();
            if (models == null || models.isEmpty()) {
                continue;
            }
            for (final Map<String, Object> model : models) {
                String enumImportPath = (String) model.get("importPath");
                if (enumImportPath != null && enumImportPath.equals(importPath)) {
                    return true;
                }
            }
        }
        return false;
    }

    /**
     * A request body that is a $ref to an enum model is typed String by DefaultCodegen; give
     * it the model's type, as a response or a parameter of that schema already gets.
     */
    @Override
    public CodegenParameter fromRequestBody(RequestBody body, Set<String> imports, String bodyParameterName) {
        CodegenParameter p = super.fromRequestBody(body, imports, bodyParameterName);
        Schema<?> schema = ModelUtils.getSchemaFromRequestBody(body);
        if (p != null && schema != null && schema.get$ref() != null && "String".equals(p.dataType)) {
            Schema<?> target = ModelUtils.getReferencedSchema(openAPI, schema);
            if (target != null && target.getEnum() != null && !target.getEnum().isEmpty()) {
                String model = toModelName(ModelUtils.getSimpleRef(schema.get$ref()));
                p.dataType = model;
                p.baseType = model;
                p.isEnumRef = true;
                imports.add(model);
            }
        }
        return p;
    }

    /**
     * Marks a parameter defined with {@code content: application/json} (or a {@code +json} type),
     * in any location, so the template sends it as JSON instead of by style: DefaultCodegen only
     * sets queryIsJsonMimeType and headerIsJsonMimeType, and not for a {@code +json} type in a query.
     * Also marks a query parameter with {@code allowReserved: true}, whose reserved characters are
     * then sent unencoded.
     */
    @Override
    public CodegenParameter fromParameter(Parameter parameter, Set<String> imports) {
        CodegenParameter p = super.fromParameter(parameter, imports);
        if (parameter.getContent() != null
                && (isJsonMimeType(p.contentType) || isJsonVendorMimeType(p.contentType))) {
            p.vendorExtensions.put("x-sttp-json-content", true);
        }
        // reserved expansion (RFC 6570): only the query styles percent-encode values in the URL
        if (p.isQueryParam && Boolean.TRUE.equals(parameter.getAllowReserved())) {
            p.vendorExtensions.put("x-sttp-allow-reserved", true);
        }
        return p;
    }

    private static final Pattern STRING_TYPE = Pattern.compile("\\bString\\b");

    /**
     * A parameter whose schema is an inline string enum (or an array of one) gets its own
     * Scala enum, {@code <Operation>Enums.<Param>}, emitted next to the API with the codec
     * that carries the wire values; enums from components already have a model of their own.
     */
    private void extractInlineParamEnums(CodegenOperation operation) {
        String holder = StringUtils.capitalize(operation.operationId) + "Enums";
        List<Map<String, Object>> enums = new ArrayList<>();
        Map<String, String> typeByParam = new HashMap<>();
        for (CodegenParameter p : operation.allParams) {
            List<String> values = null;
            if (p.isEnum && !p.isArray && p.isString && p._enum != null) {
                values = p._enum;
            } else if (p.isArray && p.items != null && p.items.isEnum && !p.items.isEnumRef
                    && p.items.isString && p.items._enum != null) {
                values = p.items._enum;
            }
            if (values == null) {
                continue;
            }
            String name = StringUtils.capitalize(camelize(p.baseName.replaceAll("[^A-Za-z0-9_]", "_")));
            String type = holder + "." + name;
            Map<String, Object> e = new HashMap<>();
            e.put("datatypeWithEnum", name);
            e.put("_enum", values);
            // a parameter is only sent, never read: no fallback case for unknown values (this
            // shadows the global enumUnknownDefaultCase inside enumStringCodec)
            e.put("enumUnknownDefaultCase", false);
            enums.add(e);
            typeByParam.put(p.paramName, STRING_TYPE.matcher(p.dataType).replaceFirst(Matcher.quoteReplacement(type)));
        }
        if (enums.isEmpty()) {
            return;
        }
        for (List<CodegenParameter> params : Arrays.asList(operation.allParams, operation.queryParams,
                operation.pathParams, operation.headerParams, operation.cookieParams, operation.formParams)) {
            for (CodegenParameter p : params) {
                String type = typeByParam.get(p.paramName);
                if (type != null) {
                    p.dataType = type;
                }
            }
        }
        // one extension: the holder object's name and the enums it declares
        Map<String, Object> paramEnums = new LinkedHashMap<>();
        paramEnums.put("holder", holder);
        paramEnums.put("enums", enums);
        operation.vendorExtensions.put("x-sttp-param-enums", paramEnums);
    }

    /**
     * Also marks the form fields whose Encoding Object sets style, explode or allowReserved: in
     * a multipart body these replace the part's contentType (OAS 3.1; 3.0 ignores them there).
     * A lone {@code style: form} is not seen: the parser reports it for every Encoding Object.
     */
    @Override
    public void setParameterEncodingValues(CodegenParameter codegenParameter, MediaType mediaType) {
        super.setParameterEncodingValues(codegenParameter, mediaType);
        Encoding encoding = mediaType == null || mediaType.getEncoding() == null ? null
                : mediaType.getEncoding().get(codegenParameter.baseName);
        if (encoding == null) {
            return;
        }
        // DefaultCodegen only sets explode for arrays and maps, but it applies to any object
        if (codegenParameter.isModel) {
            codegenParameter.isExplode = encoding.getExplode() != null ? encoding.getExplode() : codegenParameter.isFormStyle;
        }
        boolean styled = !codegenParameter.isFormStyle || encoding.getExplode() != null || encoding.getAllowReserved() != null;
        if (styled && openAPI.getSpecVersion() != SpecVersion.V30) {
            codegenParameter.vendorExtensions.put("x-sttp-styled-part", true);
        }
    }

    @Override
    public OperationsMap postProcessOperationsWithModels(OperationsMap objs, List<ModelMap> allModels) {
        OperationMap ops = objs.getOperations();

        // enum models carry their own codec in their companion, which writes the bare value;
        // deriving one here would shadow it with an object-shaped ADT codec
        Set<String> enumModels = new HashSet<>();
        for (ModelMap m : allModels) {
            if (m.getModel() != null && m.getModel().isEnum) {
                enumModels.add(m.getModel().classname);
            }
        }

        for (CodegenOperation operation : ops.getOperation()) {
            extractInlineParamEnums(operation);

            // A form field without an Encoding entry has the Encoding Object's defaults,
            // style=form and explode=true (an array repeats its name); DefaultCodegen only
            // applies them when the entry exists, and leaves style unset otherwise.
            for (CodegenParameter p : operation.formParams) {
                if (p.style == null) {
                    p.isExplode = true;
                }
                // a union of primitives is a single value, not the object its model would be
                if (unionByModel.containsValue(p.dataType)) {
                    p.isModel = false;
                }
                if (p.isArray && hasJsonItems(p, enumModels)) {
                    p.vendorExtensions.put("x-sttp-json-items", true);
                }
                // a style lays out an array or an object: a single value is the same part in any,
                // and an array of objects has no layout in any, so it stays JSON
                if (!(p.isContainer || p.isModel) || p.vendorExtensions.containsKey("x-sttp-json-items")
                        || jsonValueClass.equals(p.dataType)) {
                    p.vendorExtensions.remove("x-sttp-styled-part");
                }
            }

            // a String that is served as text/plain is the body itself, not a JSON string
            if ("String".equals(operation.returnType) && operation.produces != null && !operation.produces.isEmpty()
                    && operation.produces.stream().allMatch(p -> String.valueOf(p.get("mediaType")).startsWith("text/"))) {
                operation.vendorExtensions.put("x-sttp-text-response", true);
            }

            if (operation.bodyParam != null) {
                CodegenParameter body = operation.bodyParam;
                // a file, or a String sent as text, is the body itself; anything else is JSON
                String sentAs = operation.consumes == null || operation.consumes.isEmpty() ? null
                        : String.valueOf(operation.consumes.get(0).get("mediaType"));
                if (body.isFile || ("String".equals(body.dataType) && sentAs != null && sentAs.startsWith("text/"))) {
                    body.vendorExtensions.put("x-sttp-raw-body", true);
                }
                // an optional body is an Option: None sends no body. An array or a map too, unlike an
                // optional parameter: an empty one is a body, [] or {}
                if (!body.required) {
                    body.vendorExtensions.put("x-sttp-optional-body", true);
                    operation.vendorExtensions.put("x-sttp-optional-body", true);
                }
            }

            String successCodes = successCodesOfReturnType(operation);
            if (successCodes != null) {
                operation.vendorExtensions.put("x-sttp-success-codes", successCodes);
            }

            if (operation.returnType != null && !NO_JSON_CODEC_TYPES.contains(operation.returnType)
                    && !enumModels.contains(operation.returnType) && !operation.returnType.contains(" | ")) {
                String identifier = codecName(operation.returnType);
                String type = operation.returnType;
                jsonCodecNeedingTypes.put(identifier, type);
            }

            if (operation.bodyParam != null && !NO_JSON_CODEC_TYPES.contains(operation.bodyParam.dataType)
                    && !enumModels.contains(operation.bodyParam.dataType) && !operation.bodyParam.dataType.contains(" | ")) {
                String identifier = codecName(operation.bodyParam.dataType);
                String type = operation.bodyParam.dataType;

                jsonCodecNeedingTypes.put(identifier, type);
            }
        }

        // update imports for enum class
        List<Map<String, String>> newImports = new ArrayList<>();
        List<Map<String, String>> imports = objs.getImports();
        if (imports != null && !imports.isEmpty()) {
            for (Map<String, String> anImport : imports) {
                String importPath = anImport.get("import");
                // a union model has no file: it is written as its union type
                if (unionByModel.containsKey(importPath.substring(importPath.lastIndexOf('.') + 1))) {
                    continue;
                }
                Map<String, String> item = new HashMap<>();
                if (isEnumClass(importPath, enumRefs)) {
                    item.put("import", importPath.concat(".*"));
                    Map<String, String> enumClassImport = new HashMap<>();
                    enumClassImport.put("import", importPath);
                    newImports.add(item);
                    newImports.add(enumClassImport);
                } else {
                    item.put("import", importPath);
                    newImports.add(item);
                }
            }
        }

        // the branches of the union parameters, bodies and responses
        Set<String> branchImports = new TreeSet<>();
        for (CodegenOperation operation : objs.getOperations().getOperation()) {
            operation.allParams.forEach(p -> addUnionImports(p.dataType, branchImports));
            addUnionImports(operation.returnType, branchImports);
        }
        for (String path : branchImports) {
            if (newImports.stream().noneMatch(i -> path.equals(i.get("import")))) {
                newImports.add(new HashMap<>(Map.of("import", path)));
            }
        }

        objs.setImports(newImports);

        return super.postProcessOperationsWithModels(objs, allModels);
    }

    /**
     * An array whose items are objects, maps, arrays or any JSON value. In a multipart body each
     * item is a part of its own, with the content type of the items' type: JSON for these, where
     * an item that is a single value (an enum and a union of primitives too) is a text part.
     */
    private static boolean hasJsonItems(CodegenParameter array, Set<String> enumModels) {
        CodegenProperty items = array.items;
        if (items == null || items.dataType == null || items.isEnum || items.isEnumRef
                || enumModels.contains(items.dataType) || items.dataType.contains(" | ")) {
            return false;
        }
        return items.isModel || items.isContainer || jsonValueClass.equals(items.dataType);
    }

    /** Adds what the union types in a type (String | UUID, Seq[LocalDate | Int]) import. */
    private void addUnionImports(String type, Set<String> into) {
        if (type == null || !type.contains(" | ")) {
            return;
        }
        for (Map.Entry<String, Set<String>> union : unionImports.entrySet()) {
            if (type.contains(union.getKey())) {
                into.addAll(union.getValue());
            }
        }
    }

    private static void addImports(ModelsMap objs, Set<String> paths) {
        if (paths.isEmpty()) {
            return;
        }
        List<Map<String, String>> imports = objs.getImports() == null ? new ArrayList<>() : new ArrayList<>(objs.getImports());
        for (String path : paths) {
            if (imports.stream().noneMatch(i -> path.equals(i.get("import")))) {
                imports.add(new HashMap<>(Map.of("import", path)));
            }
        }
        objs.setImports(imports);
    }

    /**
     * When the success responses do not all have the method's return type (e.g. 200 a Pet,
     * 201 an Order), a Scala predicate on the status code that holds for the responses that
     * do: the others cannot be read as that type. Null when every success response can.
     */
    private static String successCodesOfReturnType(CodegenOperation operation) {
        if (operation.returnType == null || operation.responses == null) {
            return null;
        }
        List<String> matching = new ArrayList<>();
        boolean mismatch = false;
        for (CodegenResponse response : operation.responses) {
            if (!response.is2xx) {
                continue;
            }
            if (Objects.equals(response.dataType, operation.returnType)) {
                matching.add("2XX".equalsIgnoreCase(response.code) ? "code / 100 == 2" : "code == " + response.code);
            } else {
                mismatch = true;
            }
        }
        // no 2xx response has the type when it comes from the default response: left as it is
        if (!mismatch || matching.isEmpty()) {
            return null;
        }
        return "code => " + String.join(" || ", matching);
    }

    @Override
    public List<CodegenSecurity> fromSecurity(Map<String, SecurityScheme> schemes) {
        final List<CodegenSecurity> codegenSecurities = super.fromSecurity(schemes);
        if (!removeOAuthSecurities) {
            return codegenSecurities;
        }

        // Remove OAuth securities
        codegenSecurities.removeIf(security -> security.isOAuth);
        if (codegenSecurities.isEmpty()) {
            return null;
        }
        return codegenSecurities;
    }

    @Override
    public String toParamName(String name) {
        // obtain the name from parameterNameMapping directly if provided
        if (parameterNameMapping.containsKey(name)) {
            return parameterNameMapping.get(name);
        }

        return formatIdentifier(name, false);
    }

    @Override
    public String toEnumName(CodegenProperty property) {
        String identifier = formatIdentifier(property.baseName, true);

        if (identifier.startsWith("`") && identifier.endsWith("`")) {
            // is it numeric?
            String unescaped = identifier.substring(1, identifier.length() - 1);
            if (StringUtils.isNumeric(unescaped)) {
                return identifier; // keep backticks
            }

            // remove backticks because there are no capitalized reserved words in Scala
            return identifier.substring(1, identifier.length() - 1);
        } else {
            return identifier;
        }
    }

    @Override
    public String toDefaultValue(Schema p) {
        if (p.getRequired() != null && p.getRequired().contains(p.getName())) {
            return "None";
        }

        if (ModelUtils.isBooleanSchema(p)) {
            return null;
        } else if (ModelUtils.isDateSchema(p)) {
            return null;
        } else if (ModelUtils.isDateTimeSchema(p)) {
            return null;
        } else if (ModelUtils.isNumberSchema(p)) {
            return null;
        } else if (ModelUtils.isIntegerSchema(p)) {
            return null;
        } else if (ModelUtils.isMapSchema(p)) {
            String inner = getSchemaType(ModelUtils.getAdditionalProperties(p));
            return "Map[String, " + inner + "].empty ";
        } else if (ModelUtils.isArraySchema(p)) {
            String inner = getSchemaType(ModelUtils.getSchemaItems(p));
            if (ModelUtils.isSet(p)) {
                return "Set[" + inner + "].empty ";
            }
            return "Seq[" + inner + "].empty ";
        } else if (ModelUtils.isStringSchema(p)) {
            return null;
        } else {
            return null;
        }
    }

    /**
     * Update datatypeWithEnum for array container
     *
     * @param property Codegen property
     */
    @Override
    protected void updateDataTypeWithEnumForArray(CodegenProperty property) {
        CodegenProperty baseItem = property.items;
        while (baseItem != null && (Boolean.TRUE.equals(baseItem.isMap)
                || Boolean.TRUE.equals(baseItem.isArray))) {
            baseItem = baseItem.items;
        }
        if (baseItem != null) {
            // set datetypeWithEnum as only the inner type is enum
            property.datatypeWithEnum = toEnumName(baseItem);
            // naming the enum with respect to the language enum naming convention
            // e.g. remove [], {} from array/map of enum
            property.enumName = toEnumName(property);
            property._enum = baseItem._enum;

            updateCodegenPropertyEnum(property);
        }
    }

    public static abstract class Property<T> {
        final String name;
        final String description;
        final T defaultValue;

        public Property(String name, String description, T defaultValue) {
            this.name = name;
            this.description = description;
            this.defaultValue = defaultValue;
        }

        public abstract List<CliOption> toCliOptions();

        public abstract void updateAdditionalProperties(Map<String, Object> additionalProperties);

        public abstract T getValue(Map<String, Object> additionalProperties);

        public void setValue(Map<String, Object> additionalProperties, T value) {
            additionalProperties.put(name, value);
        }
    }

    public static class StringProperty extends Property<String> {
        public StringProperty(String name, String description, String defaultValue) {
            super(name, description, defaultValue);
        }

        @Override
        public List<CliOption> toCliOptions() {
            return Collections.singletonList(CliOption.newString(name, description).defaultValue(defaultValue));
        }

        @Override
        public void updateAdditionalProperties(Map<String, Object> additionalProperties) {
            if (!additionalProperties.containsKey(name)) {
                additionalProperties.put(name, defaultValue);
            }
        }

        @Override
        public String getValue(Map<String, Object> additionalProperties) {
            return additionalProperties.getOrDefault(name, defaultValue).toString();
        }
    }

    public static class BooleanProperty extends Property<Boolean> {
        public BooleanProperty(String name, String description, Boolean defaultValue) {
            super(name, description, defaultValue);
        }

        @Override
        public List<CliOption> toCliOptions() {
            return Collections.singletonList(CliOption.newBoolean(name, description, defaultValue));
        }

        @Override
        public void updateAdditionalProperties(Map<String, Object> additionalProperties) {
            Boolean value = getValue(additionalProperties);
            additionalProperties.put(name, value);
        }

        @Override
        public Boolean getValue(Map<String, Object> additionalProperties) {
            return Boolean.valueOf(additionalProperties.getOrDefault(name, defaultValue.toString()).toString());
        }
    }

    public static class PackageProperty extends StringProperty {

        public PackageProperty() {
            super("mainPackage", "Top-level package name, which defines 'apiPackage', 'modelPackage', " +
                    "'invokerPackage'", DEFAULT_PACKAGE_NAME);
        }

        @Override
        public void updateAdditionalProperties(Map<String, Object> additionalProperties) {
            String mainPackage = getValue(additionalProperties);
            if (!additionalProperties.containsKey(CodegenConstants.API_PACKAGE)) {
                String apiPackage = mainPackage + ".api";
                additionalProperties.put(CodegenConstants.API_PACKAGE, apiPackage);
            }
            if (!additionalProperties.containsKey(CodegenConstants.MODEL_PACKAGE)) {
                String modelPackage = mainPackage + ".model";
                additionalProperties.put(CodegenConstants.MODEL_PACKAGE, modelPackage);
            }
            if (!additionalProperties.containsKey(CodegenConstants.INVOKER_PACKAGE)) {
                String invokerPackage = mainPackage + ".core";
                additionalProperties.put(CodegenConstants.INVOKER_PACKAGE, invokerPackage);
            }
        }

        public String getApiPackage(Map<String, Object> additionalProperties) {
            return additionalProperties.getOrDefault(CodegenConstants.API_PACKAGE, DEFAULT_PACKAGE_NAME + ".api")
                    .toString();
        }

        public String getModelPackage(Map<String, Object> additionalProperties) {
            return additionalProperties.getOrDefault(CodegenConstants.MODEL_PACKAGE, DEFAULT_PACKAGE_NAME + ".model")
                    .toString();
        }

        public String getInvokerPackage(Map<String, Object> additionalProperties) {
            return additionalProperties.getOrDefault(CodegenConstants.INVOKER_PACKAGE, DEFAULT_PACKAGE_NAME + ".core")
                    .toString();
        }
    }

    private static class JavadocLambda extends CustomLambda {
        @Override
        public String formatFragment(String fragment) {
            final String[] lines = fragment.split("\\r?\\n");
            final StringBuilder sb = new StringBuilder();
            sb.append("  /**\n");
            for (String line : lines) {
                sb.append("   * ").append(line).append("\n");
            }
            sb.append("   */\n");
            return sb.toString();
        }
    }

    private static class CapitalizeLambda extends CustomLambda {
        @Override
        public String formatFragment(String fragment) {
            return StringUtils.capitalize(fragment);
        }
    }

    /** A Scala string literal of the fragment, quotes included: {@code say "hi"} gives {@code "say \"hi\""}. */
    private static class StringLiteralLambda extends CustomLambda {
        @Override
        public String formatFragment(String fragment) {
            StringBuilder sb = new StringBuilder("\"");
            for (char c : fragment.toCharArray()) {
                switch (c) {
                    case '"': sb.append("\\\""); break;
                    case '\\': sb.append("\\\\"); break;
                    case '\n': sb.append("\\n"); break;
                    case '\r': sb.append("\\r"); break;
                    case '\t': sb.append("\\t"); break;
                    default:
                        if (c < 0x20) {
                            sb.append(String.format(Locale.ROOT, "\\u%04x", (int) c));
                        } else {
                            sb.append(c);
                        }
                }
            }
            return sb.append('"').toString();
        }
    }

    /** A case name: the value, backquoted. Scala reads escapes in a backquoted name too, so a backslash is doubled. */
    private static class EnumEntryLambda extends CustomLambda {
        @Override
        public String formatFragment(String fragment) {
            if (fragment.isBlank()) {
                return "NotPresent";
            }
            // Scala reads escapes inside backquotes, so a backslash, a line break or another
            // control character is written as one; a backtick cannot appear in the name at all,
            // even escaped, and is replaced by a look-alike. The wire value is the codec's own
            // string literal, so it is unaffected.
            StringBuilder sb = new StringBuilder("`");
            for (char c : fragment.toCharArray()) {
                switch (c) {
                    case '\\': sb.append("\\\\"); break;
                    case '\n': sb.append("\\n"); break;
                    case '\r': sb.append("\\r"); break;
                    case '\t': sb.append("\\t"); break;
                    case '`': sb.append("\\u02cb"); break;
                    default:
                        if (c < 0x20) {
                            sb.append(String.format(Locale.ROOT, "\\u%04x", (int) c));
                        } else {
                            sb.append(c);
                        }
                }
            }
            return sb.append('`').toString();
        }
    }

    private static class EnumLeafLambda extends CustomLambda {
        @Override
        public String formatFragment(String fragment) {
            if (fragment.isBlank()) {
                return "NotPresent";
            }
            return fragment.replace("`", "");
        }
    }

    /**
     * Turns a numeric Scala type into the jsoniter-scala {@code JsonReader} call that reads it,
     * e.g. {@code Long} into {@code in.readLong()}.
     */
    private static class JsonReadLambda extends CustomLambda {
        @Override
        public String formatFragment(String fragment) {
            String type = fragment.trim();
            if ("BigDecimal".equals(type)) {
                return "in.readBigDecimal(null)";
            }
            return "in.read" + type + "()";
        }
    }

    private class CodecNameLambda extends CustomLambda {
        @Override
        public String formatFragment(String fragment) {
            return codecName(fragment);
        }
    }

    /**
     * The name of a type's codec: petCodec, seqPetCodec. formatIdentifier backticks a keyword
     * and a one-letter name (a model T is `t`), which the Codec suffix makes plain again.
     */
    private String codecName(String type) {
        return formatIdentifier(type, false).replace("`", "") + "Codec";
    }

    private static class HandleDownloadLambda extends CustomLambda {
        @Override
        public String formatFragment(String fragment) {
            if (fragment.equals("asJson[File]")) {
                // asFile gives Left with the body for a non-2xx status: an unexpected status, not a
                // body that failed to parse
                return "asFile(File.createTempFile(\"download\", \".tmp\")).mapWithMetadata((result, metadata) => result.left.map(body => ResponseException.UnexpectedStatusCode(body, metadata)))";
            } else {
                return fragment;
            }
        }
    }

}
