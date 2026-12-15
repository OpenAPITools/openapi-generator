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
            "URI", "URL", "File", "Path", jsonClassBaseName, jsonValueClass,
            // AdditionalTypeSerializers has their codecs: a derived one would be taken in their place
            "OffsetDateTime", "Array[Byte]"
    ));

    private final Logger LOGGER = LoggerFactory.getLogger(ScalaSttp4JsoniterClientCodegen.class);

    protected String groupId = "org.openapitools";
    protected String artifactId = "openapi-client";
    protected String artifactVersion = "1.0.0";
    protected boolean renderJavadoc = true;
    protected boolean removeOAuthSecurities = true;

    protected Map<String, String> typesNeedingJsonCodec = new HashMap<>();

    Map<String, ModelsMap> enumModelsByName = new HashMap<>();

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
                .includeSchemaSupportFeatures(
                        SchemaSupportFeature.allOf,
                        SchemaSupportFeature.oneOf,
                        SchemaSupportFeature.anyOf,
                        SchemaSupportFeature.Union)
                .includeDataTypeFeatures(DataTypeFeature.Null)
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
        additionalProperties.put("typesNeedingJsonCodec", typesNeedingJsonCodec.entrySet());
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
        additionalProperties.put("fnStripBackticks", new StripBackticksLambda());
        additionalProperties.put("fnJsonRead", new JsonReadLambda());

        // TODO: there is no specific sttp mapping. All Scala Type mappings should be in
        // AbstractScala
        typeMapping = new HashMap<>();
        typeMapping.put("array", "Seq");
        typeMapping.put("set", "Set");
        // without it a map is named as a model is, with the modelNamePrefix and modelNameSuffix
        typeMapping.put("map", "Map");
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
        addMissingSchemas(openAPI);
        nameParameterContentUnions(openAPI);
        markNullableUnions(openAPI);
        resolvePrimitiveUnions(openAPI);
        resolveObjectUnions(openAPI);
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
    private void addMissingSchemas(OpenAPI openAPI) {
        if (openAPI.getPaths() != null) {
            for (PathItem item : openAPI.getPaths().values()) {
                if (item == null) {
                    continue;
                }
                for (Operation op : item.readOperations()) {
                    if (op.getRequestBody() != null) {
                        addMissingSchema(op.getRequestBody().getContent());
                    }
                    if (op.getResponses() != null) {
                        op.getResponses().values().forEach(r -> addMissingSchema(r.getContent()));
                    }
                }
            }
        }
        if (openAPI.getComponents() != null) {
            if (openAPI.getComponents().getRequestBodies() != null) {
                openAPI.getComponents().getRequestBodies().values().forEach(b -> addMissingSchema(b.getContent()));
            }
            if (openAPI.getComponents().getResponses() != null) {
                openAPI.getComponents().getResponses().values().forEach(r -> addMissingSchema(r.getContent()));
            }
        }
    }

    private void addMissingSchema(Content content) {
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

    /**
     * Makes a component of a oneOf/anyOf that is written in a parameter's {@code content}: the
     * inline model resolver names every other one, but does not look there.
     */
    private void nameParameterContentUnions(OpenAPI openAPI) {
        if (openAPI.getPaths() == null) {
            return;
        }
        openAPI.getPaths().forEach((path, item) -> item.readOperationsMap().forEach((method, operation) -> {
            String owner = operation.getOperationId() != null ? operation.getOperationId() : method + "_" + path;
            List<Parameter> parameters = new ArrayList<>(operation.getParameters() == null ? List.of() : operation.getParameters());
            parameters.addAll(item.getParameters() == null ? List.of() : item.getParameters());
            for (Parameter reference : parameters) {
                Parameter parameter = ModelUtils.getReferencedParameter(openAPI, reference);
                if (parameter == null || parameter.getContent() == null) {
                    continue;
                }
                for (MediaType mediaType : parameter.getContent().values()) {
                    if (mediaType.getSchema() != null) {
                        String name = owner.replaceAll("\\W+", "_") + "_" + parameter.getName().replaceAll("\\W+", "_") + "_parameter";
                        mediaType.setSchema(nameInlineUnions(openAPI, mediaType.getSchema(), name));
                    }
                }
            }
        }));
    }

    /**
     * A oneOf/anyOf can be null when one of its members can, {@code oneOf: [{type: [string, 'null']}, Cat]},
     * as when null is a member of its own: an Option of the union of the members, which have no null.
     */
    private static void markNullableUnions(OpenAPI openAPI) {
        if (openAPI.getComponents() == null || openAPI.getComponents().getSchemas() == null) {
            return;
        }
        for (Schema<?> schema : openAPI.getComponents().getSchemas().values()) {
            if (isUnion(schema) && canBeNull(openAPI, schema, new HashSet<>())) {
                schema.setNullable(true);
            }
        }
    }

    /**
     * Whether null is a value of a schema: by itself, by what it refers to, or by a member of its
     * oneOf/anyOf. The normalizer makes {@code oneOf: [{$ref: X}, {type: 'null'}]} a reference to X
     * that is nullable itself, so a reference's own flag counts too.
     */
    private static boolean canBeNull(OpenAPI openAPI, Schema<?> schema, Set<String> seen) {
        if (schema == null) {
            return false;
        }
        if (schema.get$ref() != null) {
            if (ModelUtils.isNullable(schema)) {
                return true;
            }
            return seen.add(schema.get$ref()) && canBeNull(openAPI, ModelUtils.getReferencedSchema(openAPI, schema), seen);
        }
        return ModelUtils.isNullable(schema)
                || isUnion(schema) && unionMembers(schema).stream().anyMatch(member -> canBeNull(openAPI, member, seen));
    }

    /** The schema, with a reference to a new component for each oneOf/anyOf written in it. */
    private static Schema<?> nameInlineUnions(OpenAPI openAPI, Schema<?> schema, String name) {
        if (schema == null || schema.get$ref() != null) {
            return schema;
        }
        if (schema.getItems() != null) {
            schema.setItems(nameInlineUnions(openAPI, schema.getItems(), name + "_inner"));
        }
        if (schema.getAdditionalProperties() instanceof Schema) {
            schema.setAdditionalProperties(nameInlineUnions(openAPI, (Schema<?>) schema.getAdditionalProperties(), name + "_value"));
        }
        if (schema.getProperties() != null) {
            schema.getProperties().replaceAll((property, value) -> nameInlineUnions(openAPI, value, name + "_" + property));
        }
        if (!isUnion(schema)) {
            return schema;
        }
        if (openAPI.getComponents() == null) {
            openAPI.setComponents(new io.swagger.v3.oas.models.Components());
        }
        if (openAPI.getComponents().getSchemas() == null) {
            openAPI.getComponents().setSchemas(new LinkedHashMap<>());
        }
        String unique = name;
        while (openAPI.getComponents().getSchemas().containsKey(unique)) {
            unique += "_";
        }
        openAPI.getComponents().getSchemas().put(unique, schema);
        return new Schema<>().$ref("#/components/schemas/" + unique);
    }

    /** The vendor extension of a union schema: the Scala union type it is written as. */
    static final String INLINE_UNION = "x-sttp-inline-union";

    /**
     * One member of a union: its Scala type, the PrimitiveUnionCodec member that reads and
     * writes it, what a file using it imports (or null), and its place when a value is decoded.
     */
    private static final class UnionMember {
        final String type;
        /** A lowerCamel name of the type (uuid, offsetDateTime, status), for the codec's name. */
        final String id;
        final String codec;
        final String importPath;
        final int rank;

        UnionMember(String type, String id, String codec, String importPath, int rank) {
            this.type = type;
            this.id = id;
            this.codec = codec;
            this.importPath = importPath;
            this.rank = rank;
        }
    }

    // The order a JSON value is tried in, the same in every union: the members that accept
    // few values first, the ones that accept any string or number last. So "2024-01-02" is a
    // LocalDate in LocalDate | String, 3 an Int in Double | Int, 1.5 a BigDecimal (exact) in
    // Double | BigDecimal. Enums are ordered by name.
    private static final int RANK_UUID = 0, RANK_DATE_TIME = 1, RANK_DATE = 2, RANK_ENUM = 3, RANK_INT = 4,
            RANK_LONG = 5, RANK_DECIMAL = 6, RANK_DOUBLE = 7, RANK_FLOAT = 8, RANK_BOOLEAN = 9, RANK_URI = 10,
            RANK_STRING = 11;

    /**
     * A model that is only a oneOf/anyOf of primitive types, such as the OAS 3.1
     * {@code type: [string, integer]} (which the normalizer turns into an anyOf). It becomes a
     * Scala union ({@code String | Int}) of the members' types: plain strings, booleans and
     * numbers, the string formats with a Scala type (date-time, date, uuid, uri), and references
     * to enums and to other primitive schemas. Members of one Scala type make that type
     * (a string or an email is a String). A primitive the JSON cannot tell from another (bytes
     * as base64, an inline enum) makes it any JSON value. A union with an object or an array
     * among its members is for {@link #resolveObjectUnions}.
     */
    private void resolvePrimitiveUnions(OpenAPI openAPI) {
        if (openAPI.getComponents() == null || openAPI.getComponents().getSchemas() == null) {
            return;
        }
        for (Map.Entry<String, Schema> entry : openAPI.getComponents().getSchemas().entrySet()) {
            Schema<?> schema = entry.getValue();
            List<Schema> members = schema.getOneOf() != null ? schema.getOneOf() : schema.getAnyOf();
            if (members == null || members.isEmpty() || schema.getAllOf() != null
                    || schema.getProperties() != null || schema.getDiscriminator() != null) {
                continue;
            }
            if (!members.stream().allMatch(b -> isPrimitiveMember(openAPI, b, 0))) {
                // an object or an array among them, see resolveObjectUnions
                continue;
            }
            List<UnionMember> types = new ArrayList<>();
            List<Schema<?>> schemas = new ArrayList<>();
            if (!collectPrimitiveMembers(openAPI, members, 0, types, schemas)) {
                types = null;
            }
            Schema<?> first = schemas.isEmpty() ? null : schemas.get(0);
            if (types == null) {
                // not all primitives: any JSON value
                Schema<?> any = new Schema<>();
                ModelUtils.copyMetadata(schema, any);
                entry.setValue(any);
            } else if (types.size() == 1) {
                // one Scala type (a string or an email): that type, as the member is
                Schema<?> one = first.get$ref() != null ? new Schema<>().$ref(first.get$ref())
                        : new Schema<>().type(ModelUtils.getType(first)).format(first.getFormat());
                ModelUtils.copyMetadata(schema, one);
                entry.setValue(one);
            } else {
                String union = types.stream().map(t -> t.type).collect(java.util.stream.Collectors.joining(" | "));
                // written in the spec's order where it is used
                schema.addExtension(INLINE_UNION, union);
                inlineUnionTypes.put(toModelName(entry.getKey()), union);
                // String | Int and Int | String are one Scala type: one codec, in one order
                // (the order a value is tried in), whatever order each schema lists them in:
                // two givens would be ambiguous
                List<UnionMember> canonical = new ArrayList<>(types);
                canonical.sort(Comparator.<UnionMember>comparingInt(t -> t.rank).thenComparing(t -> t.type));
                warnOfOverlappingMembers(entry.getKey(), union, canonical);
                String codecName = canonical.get(0).id + canonical.stream().skip(1)
                        .map(t -> "Or" + StringUtils.capitalize(t.id)).collect(java.util.stream.Collectors.joining()) + "Codec";
                String canonicalType = canonical.stream().map(t -> t.type).collect(java.util.stream.Collectors.joining(" | "));
                unionCodecs.put(codecName, Map.of("type", canonicalType, "codec", primitiveUnionCodec(canonicalType, canonical)));
                Set<String> imports = new TreeSet<>();
                types.stream().map(t -> t.importPath).filter(Objects::nonNull).forEach(imports::add);
                unionImports.put(union, imports);
                imports.stream().filter(i -> i.startsWith("java.util.") || i.startsWith("java.net."))
                        .forEach(jsonSupportImports::add);
            }
        }
    }

    /** The vendor extension of a union with objects or arrays: the union its type alias stands for. */
    static final String NAMED_UNION = "x-sttp-named-union";

    /** An object member of a union: the model it is, and the JSON fields that tell it from the others. */
    private static final class ObjectMember {
        final String type;
        final Map<String, Schema> properties;
        final Set<String> required;

        ObjectMember(String type, Map<String, Schema> properties, Set<String> required) {
            this.type = type;
            this.properties = properties;
            this.required = required;
        }
    }

    /** A property whose value names the member: the spec's discriminator, or one found in the members. */
    private static final class UnionDiscriminator {
        final String property;
        /** The member (its Scala type) of each value. */
        final Map<String, String> memberByTag = new LinkedHashMap<>();

        UnionDiscriminator(String property) {
            this.property = property;
        }
    }

    /** What a oneOf/anyOf with an object or an array among its members is made of. */
    private static final class ObjectUnion {
        /** The members' Scala types, in the spec's order. */
        final Set<String> types = new LinkedHashSet<>();
        final List<ObjectMember> objects = new ArrayList<>();
        final List<UnionDiscriminator> discriminators = new ArrayList<>();
        /** The members that are not objects, and the PrimitiveUnionCodec member that reads each. */
        final List<UnionMember> values = new ArrayList<>();
        /** The component of each object member, when there is only one member. */
        final List<String> refs = new ArrayList<>();
        /** Why it can only be any JSON value, or null. */
        String unsupported;
    }

    private static final int RANK_CONTAINER = 12;

    private static List<Schema> unionMembers(Schema<?> schema) {
        return schema.getOneOf() != null && !schema.getOneOf().isEmpty() ? schema.getOneOf() : schema.getAnyOf();
    }

    /**
     * A schema that is a oneOf/anyOf of types. Members that only constrain the schema they are in
     * ({@code anyOf: [{required: [a]}, {required: [b]}]}) make no types: that is one model.
     */
    private static boolean isUnion(Schema<?> schema) {
        List<Schema> members = schema == null ? null : unionMembers(schema);
        return members != null && !members.isEmpty() && !members.stream().allMatch(b -> b.get$ref() == null
                && ModelUtils.getType(b) == null && b.getProperties() == null && b.getAllOf() == null
                && b.getOneOf() == null && b.getAnyOf() == null);
    }

    /**
     * A oneOf/anyOf with an object or an array among its members: a Scala union of the members'
     * types, {@code Cat | Dog} or {@code String | Seq[String]}. Not a sealed trait: a schema can be
     * in several unions, and each model has a file of its own. With an object among the members
     * the union has a name, {@code type Pet = Cat | Dog}; one of single values and arrays of them
     * is written where it is used, as a union of primitives is.
     *
     * <p>The codec tells the members apart by the JSON type, then by the discriminator, or by a
     * property with other constant values in each member, or by the fields that are there. A union
     * whose members the JSON cannot tell apart at all (two arrays) is any JSON value, with a warning.
     */
    private void resolveObjectUnions(OpenAPI openAPI) {
        if (openAPI.getComponents() == null || openAPI.getComponents().getSchemas() == null) {
            return;
        }
        Map<String, Schema> schemas = openAPI.getComponents().getSchemas();
        // a form body is not a value: its fields, of all the members, are the method's parameters,
        // and DefaultGenerator writes no model for it
        Set<String> forms = new HashSet<>(ModelUtils.getSchemasUsedOnlyInFormParam(openAPI));
        for (Map.Entry<String, Schema> entry : schemas.entrySet()) {
            if (!forms.contains(entry.getKey())) {
                turnAllOfIntoUnion(openAPI, entry.getKey(), entry.getValue(), 0);
            }
        }
        List<String> names = new ArrayList<>();
        schemas.forEach((name, schema) -> {
            if (isUnion(schema) && !isPrimitiveUnion(schema) && !forms.contains(name)) {
                names.add(name);
            }
        });
        if (names.isEmpty()) {
            return;
        }
        // the types of arrays and maps are looked up through it
        setOpenAPI(openAPI);
        names.forEach(name -> addSharedPropertiesToMembers(openAPI, name));

        Map<String, ObjectUnion> unions = new LinkedHashMap<>();
        for (String name : names) {
            ObjectUnion union = new ObjectUnion();
            collectObjectUnionMembers(openAPI, name, schemas.get(name), union, 0);
            if (union.unsupported == null && isRecursiveAlias(openAPI, schemas.get(name), name, new HashSet<>())) {
                union.unsupported = "it contains itself with no object in between, which a type alias cannot";
            }
            unions.put(name, union);
        }
        // one codec per union type, whatever schemas have it: two givens would be ambiguous
        Map<String, String> codecByType = new HashMap<>();
        Map<String, ObjectUnion> unionByCodec = new LinkedHashMap<>();
        Map<String, String> typeByCodec = new HashMap<>();
        for (Map.Entry<String, ObjectUnion> entry : unions.entrySet()) {
            String name = entry.getKey();
            ObjectUnion union = entry.getValue();
            Schema<?> schema = schemas.get(name);
            if (union.unsupported != null) {
                warnOfUnion(String.format(Locale.ROOT, "Schema %s: %s. It is generated as any JSON value.", name, union.unsupported));
                Schema<?> any = new Schema<>();
                ModelUtils.copyMetadata(schema, any);
                schemas.put(name, any);
                continue;
            }
            if (union.types.size() == 1 && union.refs.size() == 1) {
                // one object, listed twice or with nothing else: that object
                Schema<?> one = new Schema<>().$ref(union.refs.get(0));
                ModelUtils.copyMetadata(schema, one);
                schemas.put(name, one);
                continue;
            }
            String type = String.join(" | ", union.types);
            String key = String.join(" | ", new TreeSet<>(union.types));
            boolean named = !union.types.stream().allMatch(ScalaSttp4JsoniterClientCodegen::isBuiltInType);
            Set<String> imports = new TreeSet<>();
            Matcher words = Pattern.compile("\\w+").matcher(type);
            while (words.find()) {
                String path = importMapping.get(words.group());
                if (path != null) {
                    imports.add(path);
                }
            }
            // JsonSupport has java.time.* and the models
            imports.stream().filter(i -> !i.startsWith("java.time.") && !i.startsWith("java.io.") && !i.startsWith("scala.")
                    && !i.equals(jsonAstCodecImport)).forEach(jsonSupportImports::add);
            if (named) {
                schema.addExtension(NAMED_UNION, type);
                namedUnionImports.put(toModelName(name), imports);
            } else {
                union.values.stream().map(v -> v.importPath).filter(Objects::nonNull).forEach(imports::add);
                schema.addExtension(INLINE_UNION, type);
                inlineUnionTypes.put(toModelName(name), type);
                unionImports.put(type, imports);
            }
            warnOfAlikeMembers(name, union);
            String codecName = codecByType.get(key);
            if (codecName == null) {
                codecName = named ? codecName(toModelName(name)) : codecName(String.join("Or", union.types));
                codecByType.put(key, codecName);
                unionByCodec.put(codecName, union);
                typeByCodec.put(codecName, named ? toModelName(name) : type);
            } else {
                // the same members, told apart by another property too
                ObjectUnion first = unionByCodec.get(codecName);
                for (UnionDiscriminator other : union.discriminators) {
                    UnionDiscriminator same = first.discriminators.stream()
                            .filter(d -> d.property.equals(other.property)).findFirst().orElse(null);
                    if (same == null) {
                        first.discriminators.add(other);
                    } else {
                        other.memberByTag.forEach(same.memberByTag::putIfAbsent);
                    }
                }
            }
        }
        unionByCodec.forEach((codecName, union) -> {
            String type = typeByCodec.get(codecName);
            unionCodecs.put(codecName, Map.of("type", type, "codec", objectUnionCodec(type, union)));
            // each object is read and written by its model's codec
            union.objects.forEach(o -> typesNeedingJsonCodec.put(codecName(o.type), o.type));
        });
    }

    /**
     * An allOf of a union and other schemas, {@code allOf: [Pet, {properties: ...}]}, is a union of
     * the members with those: what {@link #addSharedPropertiesToMembers} makes of an allOf next to a oneOf.
     * Not for a member of that very union, which takes only the properties next to its oneOf.
     */
    private void turnAllOfIntoUnion(OpenAPI openAPI, String name, Schema<?> schema, int depth) {
        if (schema == null || schema.getAllOf() == null || isUnion(schema) || depth > 8) {
            return;
        }
        Schema union = null;
        Schema unionPart = null;
        for (Schema part : schema.getAllOf()) {
            Schema target = part.get$ref() != null ? ModelUtils.getReferencedSchema(openAPI, part) : part;
            if (part.get$ref() != null) {
                // an allOf of its own first
                turnAllOfIntoUnion(openAPI, ModelUtils.getSimpleRef(part.get$ref()), target, depth + 1);
            }
            if (!isUnion(target) || isPrimitiveUnion(target)) {
                continue;
            }
            if (union != null || hasMember(openAPI, target, name, new HashSet<>())) {
                return;
            }
            union = target;
            unionPart = part;
        }
        if (union == null || !((List<Schema>) unionMembers(union)).stream().allMatch(b -> {
            Schema<?> target = b.get$ref() != null ? ModelUtils.getReferencedSchema(openAPI, b) : b;
            return target != null && (isUnion(target) || isObjectModel(openAPI, target));
        })) {
            return;
        }
        List<Schema> others = new ArrayList<>(schema.getAllOf());
        others.remove(unionPart);
        if (union.getAllOf() != null) {
            others.addAll(union.getAllOf());
        }
        if (union.getProperties() != null) {
            Schema<?> own = new io.swagger.v3.oas.models.media.ObjectSchema();
            own.setProperties(union.getProperties());
            own.setRequired(union.getRequired());
            others.add(own);
        }
        schema.setAllOf(others.isEmpty() ? null : others);
        schema.setOneOf(new ArrayList<>(unionMembers(union)));
        schema.setDiscriminator(union.getDiscriminator());
    }

    private static boolean hasMember(OpenAPI openAPI, Schema<?> union, String name, Set<String> seen) {
        for (Schema<?> member : unionMembers(union)) {
            String ref = member.get$ref() == null ? null : ModelUtils.getSimpleRef(member.get$ref());
            if (name.equals(ref)) {
                return true;
            }
            Schema<?> target = ref == null ? member : openAPI.getComponents().getSchemas().get(ref);
            if ((ref == null || seen.add(ref)) && isUnion(target) && hasMember(openAPI, target, name, seen)) {
                return true;
            }
        }
        return false;
    }

    /** Whether resolvePrimitiveUnions made this schema a union: asked before resolveObjectUnions marks its own. */
    private static boolean isPrimitiveUnion(Schema<?> schema) {
        return schema.getExtensions() != null && schema.getExtensions().containsKey(INLINE_UNION);
    }

    /**
     * A type that is not generated, or one array of them: {@code String}, {@code Seq[UUID]}. Not a
     * map, nor an array of arrays.
     */
    private static boolean isBuiltInType(String type) {
        return BUILT_IN_TYPE.matcher(type).matches();
    }

    private static final Pattern BUILT_IN_TYPE = Pattern.compile(
            "((Seq|Set)\\[)?(Option\\[)?(String|Boolean|Int|Long|Float|Double|BigDecimal|UUID|URI|LocalDate|OffsetDateTime)\\]{0,2}");

    /** The models of unions that are written as a type alias, with what its file imports. */
    private final Map<String, Set<String>> namedUnionImports = new HashMap<>();

    /**
     * A union can have properties next to its oneOf: every member has them too. A member that
     * lists them already (through an allOf of the union's own schema, usually) is used as it is,
     * and any other is made a model with both.
     */
    private void addSharedPropertiesToMembers(OpenAPI openAPI, String name) {
        Map<String, Schema> schemas = openAPI.getComponents().getSchemas();
        Schema<?> union = schemas.get(name);
        boolean hasProperties = union.getProperties() != null && !union.getProperties().isEmpty();
        boolean hasAllOf = union.getAllOf() != null && !union.getAllOf().isEmpty();
        if (!hasProperties && !hasAllOf) {
            return;
        }
        List<Schema> base = new ArrayList<>();
        if (hasAllOf) {
            base.addAll(union.getAllOf());
        }
        if (hasProperties) {
            Schema<?> own = new io.swagger.v3.oas.models.media.ObjectSchema();
            own.setProperties(union.getProperties());
            own.setRequired(union.getRequired());
            base.add(own);
        }
        ObjectMember common = new ObjectMember(name, new LinkedHashMap<>(), new LinkedHashSet<>());
        base.forEach(b -> collectProperties(openAPI, b, common, 0));
        List<Schema> members = unionMembers(union);
        for (int i = 0; i < members.size(); i++) {
            Schema<?> member = members.get(i);
            String ref = member.get$ref() == null ? null : ModelUtils.getSimpleRef(member.get$ref());
            Schema<?> target = ref == null ? member : schemas.get(ref);
            if (target == null || !isObjectModel(openAPI, target)) {
                continue;
            }
            ObjectMember fields = new ObjectMember(name, new LinkedHashMap<>(), new LinkedHashSet<>());
            collectProperties(openAPI, target, fields, 0);
            if (target.getAllOf() != null) {
                // allOf the union itself: only what the union's schema says besides its oneOf
                List<Schema> parts = new ArrayList<>();
                for (Schema part : target.getAllOf()) {
                    if (part.get$ref() != null && name.equals(ModelUtils.getSimpleRef(part.get$ref()))) {
                        parts.addAll(base);
                    } else {
                        parts.add(part);
                    }
                }
                target.setAllOf(parts);
            }
            if (fields.properties.keySet().containsAll(common.properties.keySet())) {
                continue;
            }
            String composed = name + "_" + (ref == null ? "oneOf" + i : ref);
            while (schemas.containsKey(composed)) {
                composed += "_";
            }
            List<Schema> parts = new ArrayList<>(base);
            parts.add(member);
            Schema<?> model = new io.swagger.v3.oas.models.media.ComposedSchema();
            model.setAllOf(parts);
            schemas.put(composed, model);
            if (ref != null) {
                originalNameOf.put(composed, ref);
            }
            members.set(i, new Schema<>().$ref("#/components/schemas/" + composed));
        }
    }

    /** For a model made of a member and shared properties, the member's own name: a discriminator may still say it. */
    private final Map<String, String> originalNameOf = new HashMap<>();

    /** A schema that is generated as a case class. */
    private static boolean isObjectModel(OpenAPI openAPI, Schema<?> schema) {
        ObjectMember fields = new ObjectMember("", new LinkedHashMap<>(), new LinkedHashSet<>());
        collectProperties(openAPI, schema, fields, 0);
        return !isUnion(schema) && !fields.properties.isEmpty();
    }

    /** The properties of an object, its own and those of its allOf. */
    private static void collectProperties(OpenAPI openAPI, Schema<?> schema, ObjectMember into, int depth) {
        Schema<?> target = schema.get$ref() != null ? ModelUtils.getReferencedSchema(openAPI, schema) : schema;
        if (target == null || depth > 12) {
            return;
        }
        if (target.getAllOf() != null) {
            target.getAllOf().forEach(part -> collectProperties(openAPI, part, into, depth + 1));
        }
        if (target.getProperties() != null) {
            into.properties.putAll(target.getProperties());
        }
        if (target.getRequired() != null) {
            into.required.addAll(target.getRequired());
        }
    }

    /** Adds the members of a union, and those of the unions among them: a union of unions is one. */
    private void collectObjectUnionMembers(OpenAPI openAPI, String name, Schema<?> schema, ObjectUnion union, int depth) {
        Map<String, String> typeByRef = new LinkedHashMap<>();
        for (Schema<?> member : unionMembers(schema)) {
            String ref = member.get$ref();
            Schema<?> target = member;
            for (int hops = 0; target != null && target.get$ref() != null && hops < 12; hops++) {
                ref = target.get$ref();
                target = openAPI.getComponents().getSchemas().get(ModelUtils.getSimpleRef(ref));
            }
            if (target == null || depth > 8) {
                union.unsupported = "a member refers to a schema that is not there";
                return;
            }
            if (isUnion(target)) {
                collectObjectUnionMembers(openAPI, name, target, union, depth + 1);
                if (union.unsupported != null) {
                    return;
                }
                continue;
            }
            if (isObjectModel(openAPI, target)) {
                if (ref == null) {
                    // written in the member itself: a model is made for it
                    String own = name + "_oneOf" + union.objects.size();
                    while (openAPI.getComponents().getSchemas().containsKey(own)) {
                        own += "_";
                    }
                    openAPI.getComponents().getSchemas().put(own, target);
                    ref = "#/components/schemas/" + own;
                    member.set$ref(ref);
                }
                String refName = ModelUtils.getSimpleRef(ref);
                // the model, or what a schema, type or import mapping has for it
                String type = getSchemaType(new Schema<>().$ref(ref));
                if (jsonValueClass.equals(type)) {
                    if (union.types.add(type)) {
                        union.values.add(new UnionMember(type, "object", "ObjectUnionCodec.jsonObject", null, RANK_CONTAINER));
                    }
                    continue;
                }
                typeByRef.put(refName, type);
                if (union.types.add(type)) {
                    ObjectMember object = new ObjectMember(type, new LinkedHashMap<>(), new LinkedHashSet<>());
                    collectProperties(openAPI, target, object, 0);
                    union.objects.add(object);
                    union.refs.add(ref);
                }
                continue;
            }
            UnionMember value = containerMember(openAPI, target);
            if (value == null) {
                value = ModelUtils.isArraySchema(target) || ModelUtils.isMapSchema(target) ? null : primitiveMember(openAPI, member, 0);
            }
            if (value == null && target.getEnum() != null && "string".equals(ModelUtils.getType(target))) {
                // some strings next to an object ("auto" or a Tool): a String, as the enum has no name
                value = builtIn("String", "string", RANK_STRING, null);
            }
            if (value == null) {
                union.unsupported = "it has a member that JSON does not tell from the others, or with no Scala type";
                return;
            }
            if (union.types.add(value.type)) {
                for (UnionMember other : union.values) {
                    if (other.rank == RANK_CONTAINER && value.rank == RANK_CONTAINER && other.id.equals(value.id)) {
                        union.unsupported = "JSON does not tell " + other.type + " from " + value.type;
                        return;
                    }
                }
                union.values.add(value);
            }
        }
        addDiscriminator(openAPI, schema, typeByRef, union);
    }

    /** An array, a map or an object with no known fields, or null for any other schema. */
    private UnionMember containerMember(OpenAPI openAPI, Schema<?> target) {
        if (ModelUtils.isArraySchema(target)) {
            String type = getTypeDeclaration(target);
            return cannotBeUnionMember(openAPI, target, type) ? null
                    : new UnionMember(type, "array", "ObjectUnionCodec.array(\"" + type + "\", deriveJsonCodec[" + type + "])", null, RANK_CONTAINER);
        }
        if (ModelUtils.isMapSchema(target) && target.getAdditionalProperties() instanceof Schema
                && ModelUtils.getType((Schema) target.getAdditionalProperties()) != null
                || ModelUtils.isMapSchema(target) && target.getAdditionalProperties() instanceof Schema
                && ((Schema) target.getAdditionalProperties()).get$ref() != null) {
            String type = getTypeDeclaration(target);
            return cannotBeUnionMember(openAPI, target, type) ? null
                    : new UnionMember(type, "object", "ObjectUnionCodec.map(\"" + type + "\", deriveJsonCodec[" + type + "])", null, RANK_CONTAINER);
        }
        if ("object".equals(ModelUtils.getType(target))) {
            return new UnionMember(jsonValueClass, "object", "ObjectUnionCodec.jsonObject", null, RANK_CONTAINER);
        }
        return null;
    }

    /** The type of a file, and not a model such as ProfileFile. */
    private static final Pattern FILE_TYPE = Pattern.compile("\\bFile\\b");

    /** An array or map of files, or of numbers sent as strings, which only a field's annotation says. */
    private static boolean cannotBeUnionMember(OpenAPI openAPI, Schema<?> container, String type) {
        return hasStringNumbers(openAPI, container) || FILE_TYPE.matcher(type).find();
    }

    /** A number sent as a JSON string, alone or in arrays and maps. */
    private static boolean hasStringNumbers(OpenAPI openAPI, Schema<?> schema) {
        Schema<?> value = schema;
        for (int depth = 0; value != null && depth < 8; depth++) {
            value = value.get$ref() != null ? ModelUtils.getReferencedSchema(openAPI, value) : value;
            if (value != null && "string".equals(ModelUtils.getType(value))
                    && ("decimal".equals(value.getFormat()) || "number".equals(value.getFormat()))) {
                return true;
            }
            value = value == null ? null : value.getItems() != null ? value.getItems()
                    : value.getAdditionalProperties() instanceof Schema ? (Schema<?>) value.getAdditionalProperties() : null;
        }
        return false;
    }

    /** Whether a type alias would refer to itself: through arrays, maps and unions, but no model. */
    private static boolean isRecursiveAlias(OpenAPI openAPI, Schema<?> schema, String name, Set<String> seen) {
        if (schema == null) {
            return false;
        }
        List<Schema<?>> parts = new ArrayList<>();
        if (schema.get$ref() != null) {
            String ref = ModelUtils.getSimpleRef(schema.get$ref());
            if (ref.equals(name)) {
                return true;
            }
            return seen.add(ref) && isRecursiveAlias(openAPI, openAPI.getComponents().getSchemas().get(ref), name, seen);
        }
        if (isUnion(schema)) {
            unionMembers(schema).forEach(parts::add);
        } else if (schema.getItems() != null) {
            parts.add(schema.getItems());
        } else if (schema.getProperties() == null && schema.getAdditionalProperties() instanceof Schema) {
            parts.add((Schema<?>) schema.getAdditionalProperties());
        }
        return parts.stream().anyMatch(part -> isRecursiveAlias(openAPI, part, name, seen));
    }

    /**
     * The spec's discriminator, with the values its mapping gives and the schemas' own names, which
     * need no mapping; or else a property all the objects require, with constant values that are
     * different in each.
     */
    private void addDiscriminator(OpenAPI openAPI, Schema<?> schema, Map<String, String> typeByRef, ObjectUnion union) {
        Set<String> here = new LinkedHashSet<>(typeByRef.values());
        List<ObjectMember> objects = union.objects.stream().filter(o -> here.contains(o.type)).collect(java.util.stream.Collectors.toList());
        if (schema.getDiscriminator() != null && schema.getDiscriminator().getPropertyName() != null && !objects.isEmpty()) {
            UnionDiscriminator discriminator = new UnionDiscriminator(schema.getDiscriminator().getPropertyName());
            Map<String, String> typeByName = new LinkedHashMap<>();
            typeByRef.forEach((ref, type) -> typeByName.put(originalNameOf.getOrDefault(ref, ref), type));
            if (schema.getDiscriminator().getMapping() != null) {
                schema.getDiscriminator().getMapping().forEach((tag, ref) -> {
                    // "#/components/schemas/Dog", or just "Dog"
                    String type = typeByName.get(ref.substring(ref.lastIndexOf('/') + 1));
                    if (type != null) {
                        discriminator.memberByTag.put(tag, type);
                    }
                });
            }
            for (ObjectMember object : objects) {
                // a constant in the member says the value even when the mapping is left out
                constantValues(openAPI, object, discriminator.property).forEach(v -> discriminator.memberByTag.putIfAbsent(v, object.type));
            }
            typeByName.forEach(discriminator.memberByTag::putIfAbsent);
            union.discriminators.add(discriminator);
            return;
        }
        if (objects.size() < 2) {
            return;
        }
        for (String property : objects.get(0).required) {
            UnionDiscriminator discriminator = new UnionDiscriminator(property);
            boolean tellsApart = objects.stream().allMatch(object -> {
                List<String> values = object.required.contains(property) ? constantValues(openAPI, object, property) : List.of();
                return !values.isEmpty() && values.stream().allMatch(v -> discriminator.memberByTag.putIfAbsent(v, object.type) == null);
            });
            if (tellsApart) {
                union.discriminators.add(discriminator);
                return;
            }
        }
    }

    /** The values of a string property that is an enum or a const. */
    private static List<String> constantValues(OpenAPI openAPI, ObjectMember object, String property) {
        Schema<?> schema = object.properties.get(property);
        schema = schema != null && schema.get$ref() != null ? ModelUtils.getReferencedSchema(openAPI, schema) : schema;
        if (schema == null || !"string".equals(ModelUtils.getType(schema))) {
            return List.of();
        }
        if (schema.getConst() != null) {
            return List.of(schema.getConst().toString());
        }
        return schema.getEnum() == null ? List.of() : schema.getEnum().stream().filter(Objects::nonNull)
                .map(Object::toString).collect(java.util.stream.Collectors.toList());
    }

    /** Warns of objects with the same fields and types: the first one is read, whatever was sent. */
    private void warnOfAlikeMembers(String name, ObjectUnion union) {
        for (int i = 0; i < union.objects.size(); i++) {
            for (int j = i + 1; j < union.objects.size(); j++) {
                ObjectMember a = union.objects.get(i);
                ObjectMember b = union.objects.get(j);
                boolean discriminated = union.discriminators.stream()
                        .anyMatch(d -> d.memberByTag.containsValue(a.type) && d.memberByTag.containsValue(b.type));
                if (!discriminated && a.properties.keySet().equals(b.properties.keySet()) && a.properties.entrySet().stream()
                        .allMatch(e -> jsonShape(e.getValue()).equals(jsonShape(b.properties.get(e.getKey()))))) {
                    warnOfUnion(String.format(Locale.ROOT,
                            "Schema %s: JSON cannot tell %s from %s, which have the same fields: it is read as %s. "
                                    + "Add a discriminator to the schema.", name, b.type, a.type, a.type));
                }
            }
        }
    }

    private static String jsonShape(Schema<?> schema) {
        return schema.get$ref() != null ? schema.get$ref() : ModelUtils.getType(schema) + "/" + schema.getFormat() + "/"
                + schema.getEnum() + (schema.getItems() == null ? "" : "[" + jsonShape(schema.getItems()) + "]");
    }

    private static String primitiveUnionCodec(String type, List<UnionMember> tryOrder) {
        return "PrimitiveUnionCodec[" + type + "]("
                + tryOrder.stream().map(t -> t.codec).collect(java.util.stream.Collectors.joining(", ")) + ")";
    }

    /** The Scala expression that makes the codec of a union with objects or arrays. */
    private String objectUnionCodec(String type, ObjectUnion union) {
        List<UnionMember> values = new ArrayList<>(union.values);
        values.sort(Comparator.<UnionMember>comparingInt(t -> t.rank).thenComparing(t -> t.type));
        List<String> objects = new ArrayList<>();
        for (ObjectMember object : union.objects) {
            Set<String> optional = new LinkedHashSet<>(object.properties.keySet());
            optional.removeAll(object.required);
            StringBuilder member = new StringBuilder("ObjectUnionCodec.objectOf[" + object.type + "](" + literal(object.type)
                    + ", " + codecName(object.type) + ", required = " + literals(object.required) + ", optional = " + literals(optional));
            // a discriminator the member does not declare has no field: the codec writes it
            union.discriminators.stream().filter(d -> !object.properties.containsKey(d.property)).findFirst()
                    .flatMap(d -> d.memberByTag.entrySet().stream().filter(e -> e.getValue().equals(object.type)).findFirst()
                            .map(e -> ", undeclaredTag = Some(" + literal(d.property) + " -> " + literal(e.getKey()) + ")"))
                    .ifPresent(member::append);
            objects.add(member.append(")").toString());
        }
        String discriminators = union.discriminators.stream().map(d -> "ObjectUnionCodec.Discriminator(" + literal(d.property) + ", Map("
                + d.memberByTag.entrySet().stream().map(e -> literal(e.getKey()) + " -> " + literal(e.getValue()))
                .collect(java.util.stream.Collectors.joining(", ")) + "))").collect(java.util.stream.Collectors.joining(", "));
        String separator = ",\n      ";
        return "ObjectUnionCodec[" + type + "](\n    discriminators = Seq(" + discriminators + "),\n    objects = Seq(" + (objects.isEmpty() ? "" : "\n      ")
                + String.join(separator, objects) + "),\n    values = Seq("
                + values.stream().map(v -> v.codec).collect(java.util.stream.Collectors.joining(", ")) + "))";
    }

    private String literals(Collection<String> values) {
        return "Seq(" + values.stream().map(this::literal).collect(java.util.stream.Collectors.joining(", ")) + ")";
    }

    private String literal(String value) {
        return "\"" + value.replace("\\", "\\\\").replace("\"", "\\\"").replace("\n", "\\n").replace("\r", "\\r") + "\"";
    }

    private static final Set<String> PRIMITIVE_TYPES = Set.of("string", "integer", "number", "boolean");

    /** A JSON primitive, directly or through references, or a union of them. */
    private static boolean isPrimitiveMember(OpenAPI openAPI, Schema<?> member, int depth) {
        Schema<?> target = member.get$ref() != null ? ModelUtils.getReferencedSchema(openAPI, member) : member;
        if (target == null || depth > 8 || target.getProperties() != null || target.getAllOf() != null) {
            return false;
        }
        List<Schema> nested = target.getOneOf() != null ? target.getOneOf() : target.getAnyOf();
        if (nested != null) {
            return nested.stream().allMatch(b -> isPrimitiveMember(openAPI, b, depth + 1));
        }
        // no type, as of a member with only a description: anything, so not one of them
        String type = ModelUtils.getType(target);
        return type != null && PRIMITIVE_TYPES.contains(type);
    }

    /**
     * Adds the distinct Scala types of the members, and the schema of each, flattening a
     * reference to another union (a Scala union of unions is one union). False when a member is
     * none the union codec can read.
     */
    private boolean collectPrimitiveMembers(OpenAPI openAPI, List<Schema> members, int depth,
            List<UnionMember> types, List<Schema<?>> schemas) {
        for (Schema<?> member : members) {
            Schema<?> target = member.get$ref() != null ? ModelUtils.getReferencedSchema(openAPI, member) : null;
            List<Schema> nested = target == null ? null : target.getOneOf() != null ? target.getOneOf() : target.getAnyOf();
            if (nested != null) {
                if (depth > 8 || target.getProperties() != null || target.getAllOf() != null
                        || target.getDiscriminator() != null
                        || !collectPrimitiveMembers(openAPI, nested, depth + 1, types, schemas)) {
                    return false;
                }
                continue;
            }
            UnionMember type = primitiveMember(openAPI, member, depth);
            if (type == null) {
                return false;
            }
            if (types.stream().noneMatch(t -> t.type.equals(type.type))) {
                types.add(type);
                schemas.add(member);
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
     * Warns of members the JSON cannot tell apart, in the order values are tried in: one never
     * read, as an earlier one reads all its values; or a URI and a string, where the text alone
     * decides (a valid URI is a URI, any other string a String).
     */
    private void warnOfOverlappingMembers(String schemaName, String union, List<UnionMember> tryOrder) {
        List<String> types = tryOrder.stream().map(t -> t.type).collect(java.util.stream.Collectors.toList());
        // each member never read once, with the first member that reads its numbers
        for (int j = 1; j < types.size(); j++) {
            String later = types.get(j);
            types.subList(0, j).stream()
                    .filter(earlier -> READS_EVERY_NUMBER_OF.getOrDefault(earlier, Set.of()).contains(later))
                    .findFirst()
                    .ifPresent(earlier -> warnOfUnion(String.format(Locale.ROOT,
                            "Schema %s (%s): %s is never read, as %s reads every JSON number first. "
                                    + "List one number format, or give the members different types.",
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

    /** A member the union codec can read, or null for any other. */
    private UnionMember primitiveMember(OpenAPI openAPI, Schema<?> member, int depth) {
        if (member.get$ref() != null) {
            Schema<?> target = ModelUtils.getReferencedSchema(openAPI, member);
            if (target == null || depth > 8 || target.getProperties() != null || target.getOneOf() != null
                    || target.getAnyOf() != null || target.getAllOf() != null) {
                return null;
            }
            if (target.getEnum() == null || target.getEnum().isEmpty()) {
                // another name for a primitive (an Email that is a string): that primitive
                return primitiveMember(openAPI, target, depth + 1);
            }
            String type = ModelUtils.getType(target);
            String firstChars = "string".equals(type) ? "PrimitiveUnionCodec.stringStart"
                    : "integer".equals(type) || "number".equals(type) ? "PrimitiveUnionCodec.numberStart" : null;
            if (firstChars == null) {
                return null;
            }
            // an enum model: read and written by its own codec
            String name = toModelName(ModelUtils.getSimpleRef(member.get$ref()));
            return new UnionMember(name, StringUtils.uncapitalize(name), "PrimitiveUnionCodec.enumOf[" + name + "](\"" + name + "\", " + firstChars + ")",
                    modelPackage() + "." + name, RANK_ENUM);
        }
        if (member.getEnum() != null || member.getContentEncoding() != null || member.getContentMediaType() != null
                || member.getProperties() != null) {
            return null;
        }
        String format = member.getFormat();
        String type = ModelUtils.getType(member);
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

    private static UnionMember builtIn(String type, String codec, int rank, String importPath) {
        return new UnionMember(type, codec, "PrimitiveUnionCodec." + codec, importPath, rank);
    }

    /** What a file that writes each union type imports for its members, by union type. */
    private final Map<String, Set<String>> unionImports = new HashMap<>();

    /** The imports JsonSupport needs for its union codecs beyond java.time.* and the models. */
    private final Set<String> jsonSupportImports = new TreeSet<>();

    /**
     * Each union type, by its codec's name, with its members in decoding order: JsonSupport
     * gives one codec per union type, however many schemas have it.
     */
    private final Map<String, Map<String, String>> unionCodecs = new TreeMap<>();

    /**
     * The Scala union type of each union model, by model name: the model has no file, and the
     * union is written wherever the base codegen would write the model's name.
     */
    private final Map<String, String> inlineUnionTypes = new HashMap<>();

    /** A parameter whose schema refers to a union model: the union, as for a field. */
    @Override
    protected String getParameterDataType(Parameter parameter, Schema schema) {
        String type = super.getParameterDataType(parameter, schema);
        return type == null ? null : inlineUnionTypes.getOrDefault(type, type);
    }

    /**
     * An array or a map whose items can be null: {@code Seq[Option[String]]}. Not for JSON, which
     * has a null of its own, nor for files.
     */
    @Override
    public String getTypeDeclaration(Schema p) {
        Schema<?> target = p == null ? null : unaliasSchema(p);
        Schema<?> items = target == null ? null : ModelUtils.isArraySchema(target) ? ModelUtils.getSchemaItems(target)
                : ModelUtils.isMapSchema(target) && target.getAdditionalProperties() instanceof Schema
                ? (Schema<?>) target.getAdditionalProperties() : null;
        if (items == null || !isNullableItem(items)) {
            return super.getTypeDeclaration(p);
        }
        String type = getTypeDeclaration(items);
        if (!jsonValueClass.equals(type) && !"File".equals(type)) {
            type = "Option[" + type + "]";
        }
        return getSchemaType(target) + "[" + (ModelUtils.isArraySchema(target) ? "" : "String, ") + type + "]";
    }

    private boolean isNullableItem(Schema<?> items) {
        return ModelUtils.isNullable(items) || items.get$ref() != null && ModelUtils.isNullable(ModelUtils.getReferencedSchema(openAPI, items));
    }

    /** A body (and any type the base codegen names by its model) that is a union model: the union. */
    @Override
    public String getTypeDeclaration(String name) {
        return inlineUnionTypes.getOrDefault(name, super.getTypeDeclaration(name));
    }

    /** OAS 3.1 {@code contentEncoding: base64} is the {@code format: byte} of 3.0: bytes, sent as base64. */
    @Override
    public String getSchemaType(Schema p) {
        // a union is written as itself, String | Int, wherever it is used (through a
        // reference or not): it has no model of its own
        Schema<?> target = p != null && p.get$ref() != null && openAPI != null ? ModelUtils.getReferencedSchema(openAPI, p) : p;
        if (target != null && target.getExtensions() != null && target.getExtensions().get(INLINE_UNION) != null) {
            return target.getExtensions().get(INLINE_UNION).toString();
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
        List<CodegenParameter> parameters = formParametersWithFiles(body, imports);
        parameters.forEach(ScalaSttp4JsoniterClientCodegen::unshareExtensions);
        Schema<?> form = ModelUtils.getReferencedSchema(openAPI, ModelUtils.getSchemaFromRequestBody(body));
        if (form != null && form.getProperties() != null) {
            for (CodegenParameter parameter : parameters) {
                Schema<?> field = form.getProperties().get(parameter.baseName);
                if (field != null && hasStringNumbers(openAPI, field)) {
                    parameter.vendorExtensions.put(STRING_NUMBERS, true);
                }
                if (parameter.required) {
                    markNullable(parameter, field);
                }
                // the field, or an array's items, may be a reference to the schema that says it
                Schema<?> resolved = ModelUtils.getReferencedSchema(openAPI, field);
                Schema<?> value = resolved == null ? null
                        : ModelUtils.isArraySchema(resolved) ? ModelUtils.getReferencedSchema(openAPI, resolved.getItems()) : resolved;
                if (value != null && !parameter.isFile && value.getContentEncoding() != null) {
                    parameter.vendorExtensions.put(CONTENT_ENCODED, true);
                }
            }
        }
        return parameters;
    }

    /**
     * Marks a required parameter, form field or body whose schema allows null: its Scala type is
     * an Option, with no default. A None is what RFC 6570 calls undefined, left out of a URL, a
     * header, a cookie and a form; a JSON body or JSON content sends it as null. Not for any JSON
     * value, which has a null of its own.
     */
    private void markNullable(CodegenParameter parameter, Schema<?> schema) {
        if (schema != null && canBeNull(openAPI, schema, new HashSet<>()) && parameter.dataType != null
                && !jsonValueClass.equals(parameter.dataType) && !parameter.dataType.startsWith("Option[")) {
            parameter.vendorExtensions.put(NULLABLE, true);
        }
    }

    /** Marks a required parameter, form field or body whose schema allows null, see markNullable. */
    private static final String NULLABLE = "x-sttp-nullable";

    private List<CodegenParameter> formParametersWithFiles(RequestBody body, Set<String> imports) {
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
        // an empty Security Requirement Object makes security optional (OAS 3.1.1 4.8.10.1): the
        // call is allowed without credentials too. Read where the operation's auth methods are
        // written, which DefaultGenerator sets after this
        List<io.swagger.v3.oas.models.security.SecurityRequirement> security =
                operation.getSecurity() != null ? operation.getSecurity() : openAPI.getSecurity();
        if (security != null && security.stream().anyMatch(requirement -> requirement == null || requirement.isEmpty())) {
            op.vendorExtensions.put("x-sttp-optional-auth", true);
        }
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

    /**
     * The credentials an operation accepts, as the type its client's Auth must conform to: one
     * per kind of scheme, the alternatives of its security requirements (OAS 3.1.1 4.8.10.1), and
     * NoAuthorization when an empty requirement makes security optional. A union is in
     * parentheses: in a type, {@code <:<} binds tighter than {@code |}. A scheme of another kind
     * (HTTP digest or signature, OpenID Connect) is left to the caller, on the request the method
     * returns: the client's credentials are not sent for it.
     */
    private void setAuthType(CodegenOperation operation) {
        if (operation.authMethods == null || operation.authMethods.isEmpty()) {
            return;
        }
        String authorization = invokerPackage + ".Authorization.";
        Set<String> types = new LinkedHashSet<>();
        for (CodegenSecurity method : operation.authMethods) {
            if (Boolean.TRUE.equals(method.isApiKey)) {
                types.add(authorization + "ApiKey");
            } else if (Boolean.TRUE.equals(method.isBasicBasic)) {
                types.add(authorization + "BasicAuth");
            } else if (Boolean.TRUE.equals(method.isBasicBearer)) {
                types.add(authorization + "BearerToken");
            }
        }
        if (types.isEmpty()) {
            LOGGER.warn("Operation {} accepts only security schemes this generator does not support ({}): its method"
                            + " sends no credentials, add them to the request it returns", operation.operationId,
                    operation.authMethods.stream().map(method -> method.name).collect(java.util.stream.Collectors.joining(", ")));
            return;
        }
        if (operation.vendorExtensions.containsKey("x-sttp-optional-auth")) {
            types.add(authorization + "NoAuthorization.type");
        }
        String union = String.join(" | ", types);
        operation.vendorExtensions.put("x-sttp-auth-type", types.size() == 1 ? union : "(" + union + ")");
    }

    /** A form field's Encoding Object contentType, as the spec gives it. */
    private static final String ENCODING_CONTENT_TYPE = "x-sttp-encoding-content-type";

    /** A form field whose string values have a contentEncoding, such as base64. */
    private static final String CONTENT_ENCODED = "x-sttp-content-encoded";

    /**
     * The Content-Type of a multipart part where it is not its kind's default (OAS 3.1.1
     * 4.8.15.1.1): the Encoding Object's contentType when it names one media type, or
     * application/octet-stream for a string with a contentEncoding. A list or a wildcard names
     * none, so the default stays. A JSON part takes only a JSON type, and a text part only
     * another, as that is what each writes; a part whose style lays it out has no contentType.
     */
    private void setPartContentType(CodegenOperation operation, CodegenParameter p) {
        if (p.vendorExtensions.containsKey("x-sttp-styled-part") || p.vendorExtensions.containsKey("x-sttp-union-part")) {
            return;
        }
        String declared = (String) p.vendorExtensions.get(ENCODING_CONTENT_TYPE);
        String type = declared != null && !declared.contains(",") && !declared.contains("*") ? declared
                : declared == null && p.vendorExtensions.containsKey(CONTENT_ENCODED) ? "application/octet-stream"
                : null;
        if (type == null) {
            return;
        }
        boolean jsonPart = !p.isFile && (p.isModel || p.isMap || p.vendorExtensions.containsKey("x-sttp-json-items"));
        boolean jsonType = isJsonMimeType(type) || isJsonVendorMimeType(type);
        if (!p.isFile && jsonPart != jsonType) {
            LOGGER.warn("Multipart field {} of {} is sent as {}, not as its encoding's contentType {}",
                    p.baseName, operation.operationId, jsonPart ? "JSON" : "text", type);
            return;
        }
        // a Scala string literal
        p.vendorExtensions.put("x-sttp-part-content-type", type.replace("\\", "\\\\").replace("\"", "\\\""));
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
            if (model.vendorExtensions.containsKey(NAMED_UNION)) {
                // type Pet = Cat | Dog: the fields merged from its members are not its own
                model.vars.clear();
                model.hasEnums = false;
                objs.setImports(new ArrayList<>());
                addImports(objs, namedUnionImports.getOrDefault(model.classname, Set.of()));
                continue;
            }
            // a nullable enum lists null among its values; null is not a case, the field that
            // uses the enum is generated as Option instead
            if (model.isEnum && model.allowableValues != null
                    && model.allowableValues.get("values") instanceof List) {
                List<Object> values = new ArrayList<>((List<?>) model.allowableValues.get("values"));
                values.removeIf(Objects::isNull);
                model.allowableValues.put("values", values);
            }
            for (CodegenProperty property : model.vars) {
                // a map of its own, see unshareExtensions
                property.vendorExtensions = new LinkedHashMap<>(property.vendorExtensions);
                if (isStringEncodedNumber(property)) {
                    property.vendorExtensions.put("x-sttp-string-numbers", true);
                    // on the model too, so its file imports the annotation only when it is used
                    model.vendorExtensions.put("x-sttp-string-numbers", true);
                }
                if (property.isEnum) {
                    setInlineEnumType(model, property);
                }
            }
            // the members of a union field (an enum member is in this package already)
            Set<String> memberImports = new TreeSet<>();
            model.vars.forEach(v -> addUnionImports(v.dataType, memberImports));
            memberImports.removeIf(i -> i.startsWith(modelPackage() + "."));
            addImports(objs, memberImports);
        }
        // fills allowableValues.enumVars (name via toEnumVarName, Scala literal via toEnumValue),
        // which the numeric enum template renders
        return postProcessModelsEnum(objs);
    }

    /**
     * The type of a property that is an inline enum, or an array or map of one at any depth: the
     * containers it is in, around the enum that is declared in the model's companion object, as
     * {@code Action.Status}, the way Java and Kotlin nest it in the model.
     */
    private static void setInlineEnumType(CodegenModel model, CodegenProperty property) {
        String enumName = property.enumName;
        String type = model.classname + "." + enumName;
        if (property.mostInnerItems != null) {
            int at = property.dataType.lastIndexOf(property.mostInnerItems.dataType);
            type = property.dataType.substring(0, at) + type
                    + property.dataType.substring(at + property.mostInnerItems.dataType.length());
            if (property._enum == null) {
                property._enum = property.mostInnerItems._enum;
            }
        }
        property.datatypeWithEnum = enumName;
        property.vendorExtensions.put("x-sttp-enum-type", type);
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
        CodegenProperty value = property.mostInnerItems != null ? property.mostInnerItems : property;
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
                .anyMatch(m -> m.getModel().vendorExtensions.containsKey(INLINE_UNION)));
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

        enumModelsByName = getEnumModels(models);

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
                    if (isEnumModel(importPath, enumModelsByName)) {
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

    private Map<String, ModelsMap> getEnumModels(final Map<String, ModelsMap> models) {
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

    private boolean isEnumModel(final String importPath, final Map<String, ModelsMap> enumModels) {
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
     * A request body that is a $ref to an enum model is typed by DefaultCodegen as the enum's
     * values are (String, Int); give it the model's type, as a response or a parameter of that
     * schema already gets.
     */
    @Override
    public CodegenParameter fromRequestBody(RequestBody body, Set<String> imports, String bodyParameterName) {
        CodegenParameter p = super.fromRequestBody(body, imports, bodyParameterName);
        unshareExtensions(p);
        Schema<?> schema = ModelUtils.getSchemaFromRequestBody(ModelUtils.getReferencedRequestBody(openAPI, body));
        if (p != null && schema != null && hasStringNumbers(openAPI, schema)) {
            p.vendorExtensions.put(STRING_NUMBERS, true);
        }
        if (p != null && p.required) {
            markNullable(p, schema);
        }
        if (p != null && schema != null && schema.get$ref() != null) {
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
        unshareExtensions(p);
        if (parameter.getContent() != null
                && (isJsonMimeType(p.contentType) || isJsonVendorMimeType(p.contentType))) {
            p.vendorExtensions.put("x-sttp-json-content", true);
            if (parameter.getContent().values().stream().anyMatch(m -> m.getSchema() != null && hasStringNumbers(openAPI, m.getSchema()))) {
                p.vendorExtensions.put(STRING_NUMBERS, true);
            }
        }
        if (p.required) {
            Parameter resolved = ModelUtils.getReferencedParameter(openAPI, parameter);
            Schema<?> schema = resolved.getSchema() != null ? resolved.getSchema()
                    : resolved.getContent() == null ? null
                    : resolved.getContent().values().stream().map(MediaType::getSchema).filter(Objects::nonNull).findFirst().orElse(null);
            markNullable(p, schema);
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
        if (operation.bodyParam != null && typeByParam.containsKey(operation.bodyParam.paramName)) {
            operation.bodyParam.dataType = typeByParam.get(operation.bodyParam.paramName);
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
        if (encoding.getContentType() != null) {
            codegenParameter.vendorExtensions.put(ENCODING_CONTENT_TYPE, encoding.getContentType().trim());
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
            setAuthType(operation);
            extractInlineParamEnums(operation);

            // A form field without an Encoding entry has the Encoding Object's defaults,
            // style=form and explode=true (an array repeats its name); DefaultCodegen only
            // applies them when the entry exists, and leaves style unset otherwise.
            for (CodegenParameter p : operation.formParams) {
                if (p.style == null) {
                    p.isExplode = true;
                }
                // a union of primitives is a single value, not the object its model would be
                if (inlineUnionTypes.containsValue(p.dataType)) {
                    p.isModel = false;
                }
                // a union with objects: a value of it can be one, or a string
                if (namedUnionImports.containsKey(p.dataType)) {
                    // an object, though one with no fields of its own
                    p.isModel = true;
                }
                if (namedUnionImports.containsKey(p.dataType)
                        || p.isArray && p.items != null && namedUnionImports.containsKey(p.items.dataType)) {
                    p.vendorExtensions.put("x-sttp-union-part", true);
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
                if (operation.isMultipart) {
                    setPartContentType(operation, p);
                }
            }

            // a String that is served as text/plain is the body itself, not a JSON string
            if ("String".equals(operation.returnType) && operation.produces != null && !operation.produces.isEmpty()
                    && operation.produces.stream().allMatch(p -> String.valueOf(p.get("mediaType")).startsWith("text/"))) {
                operation.vendorExtensions.put("x-sttp-text-response", true);
            }

            // any other single value served as text: a date, an enum, a union of them
            else if (operation.returnType != null && operation.produces != null && !operation.produces.isEmpty()
                    && isSentAsOneText(operation.returnType, enumModels)
                    && operation.produces.stream().allMatch(p -> String.valueOf(p.get("mediaType")).startsWith("text/"))) {
                operation.vendorExtensions.put("x-sttp-text-value-response", true);
            }

            if (operation.bodyParam != null) {
                CodegenParameter body = operation.bodyParam;
                // a file, or a String sent as text, is the body itself; anything else is JSON
                String sentAs = operation.consumes == null || operation.consumes.isEmpty() ? null
                        : String.valueOf(operation.consumes.get(0).get("mediaType"));
                boolean sentAsText = sentAs != null && sentAs.startsWith("text/");
                if (body.isFile || ("String".equals(body.dataType) && sentAsText)) {
                    body.vendorExtensions.put("x-sttp-raw-body", true);
                } else if (sentAsText && isSentAsOneText(body.dataType, enumModels)) {
                    body.vendorExtensions.put("x-sttp-text-body", true);
                }
                if (sentAsText || body.isFile) {
                    // text has no null to send: the body is its value. allParams, which writes the
                    // method's signature, has a copy of its own
                    body.vendorExtensions.remove(NULLABLE);
                    java.util.stream.Stream.concat(operation.allParams.stream(), operation.bodyParams.stream())
                            .filter(p -> p.isBodyParam).forEach(p -> p.vendorExtensions.remove(NULLABLE));
                }
                // an optional body is an Option: None sends no body. An array or a map too, unlike an
                // optional parameter: an empty one is a body, [] or {}
                if (!body.required) {
                    body.vendorExtensions.put("x-sttp-optional-body", true);
                    operation.vendorExtensions.put("x-sttp-optional-body", true);
                }
            }

            String successCondition = successCodeCondition(operation);
            if (successCondition != null) {
                operation.vendorExtensions.put("x-sttp-success-condition", successCondition);
            }

            // a JSON response that can be null is an Option: null is read as None
            String returned = operation.returnType;
            if (returned != null && !"File".equals(returned) && !jsonValueClass.equals(returned) && !returned.startsWith("Option[")
                    && !operation.vendorExtensions.containsKey("x-sttp-text-response")
                    && !operation.vendorExtensions.containsKey("x-sttp-text-value-response")
                    && operation.responses.stream().anyMatch(r -> r.is2xx && returned.equals(r.dataType)
                    && r.schema instanceof Schema && canBeNull(openAPI, (Schema<?>) r.schema, new HashSet<>()))) {
                operation.returnType = "Option[" + returned + "]";
            }

            if (returned != null && operation.responses.stream().anyMatch(r -> returned.equals(r.dataType)
                    && r.schema instanceof Schema && hasStringNumbers(openAPI, (Schema<?>) r.schema))) {
                operation.vendorExtensions.put(STRING_NUMBERS, true);
            }
            if (operation.returnType != null) {
                addJsonCodec(operation.returnType, enumModels, operation.vendorExtensions);
            }
            if (operation.bodyParam != null) {
                addJsonCodec(operation.bodyParam.dataType, enumModels, operation.bodyParam.vendorExtensions);
            }
        }

        // update imports for enum class
        List<Map<String, String>> newImports = new ArrayList<>();
        List<Map<String, String>> imports = objs.getImports();
        if (imports != null && !imports.isEmpty()) {
            for (Map<String, String> anImport : imports) {
                String importPath = anImport.get("import");
                // a union model has no file: it is written as its union type
                if (inlineUnionTypes.containsKey(importPath.substring(importPath.lastIndexOf('.') + 1))) {
                    continue;
                }
                Map<String, String> item = new HashMap<>();
                if (isEnumModel(importPath, enumModelsByName)) {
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

        // the members of the union parameters, bodies and responses
        Set<String> memberImports = new TreeSet<>();
        for (CodegenOperation operation : objs.getOperations().getOperation()) {
            operation.allParams.forEach(p -> addUnionImports(p.dataType, memberImports));
            addUnionImports(operation.returnType, memberImports);
        }
        for (String path : memberImports) {
            if (newImports.stream().noneMatch(i -> path.equals(i.get("import")))) {
                newImports.add(new HashMap<>(Map.of("import", path)));
            }
        }

        objs.setImports(newImports);

        return super.postProcessOperationsWithModels(objs, allModels);
    }

    /**
     * The codec of a body or a response. JsonSupport gives it, but for decimals: whether one is a
     * JSON number or a string ({@code type: string, format: decimal}) is not in the Scala type, so
     * the call names the codec. One in JsonSupport would also be taken for the models' fields.
     */
    private void addJsonCodec(String type, Set<String> enumModels, Map<String, Object> extensions) {
        if (type.startsWith("Option[")) {
            // a response that can be null: derived where it is read. A given in JsonSupport would
            // also be taken for every Option field of that type
            extensions.put("x-sttp-codec", (extensions.containsKey(STRING_NUMBERS) ? "deriveStringNumbersCodec" : "deriveJsonCodec") + "[" + type + "]");
            return;
        }
        if (NO_JSON_CODEC_TYPES.contains(type) || enumModels.contains(type) || namedUnionImports.containsKey(type)
                || inlineUnionTypes.containsValue(type)) {
            return;
        }
        if (DECIMAL.matcher(type).find()) {
            extensions.put("x-sttp-codec", (extensions.containsKey(STRING_NUMBERS) ? "deriveStringNumbersCodec" : "deriveJsonCodec") + "[" + type + "]");
            return;
        }
        // an inline enum is declared next to the API, and JsonSupport does not import those
        typesNeedingJsonCodec.put(codecName(type), PARAM_ENUM.matcher(type).replaceAll(Matcher.quoteReplacement(apiPackage() + ".") + "$0"));
    }

    private static final Pattern DECIMAL = Pattern.compile("\\bBigDecimal\\b");
    private static final Pattern PARAM_ENUM = Pattern.compile("\\w+Enums\\.");

    /**
     * The vendorExtensions of a parameter are its schema's, one map for all that refer to the
     * schema: what this generator marks one parameter with must not be on the others.
     */
    private static void unshareExtensions(CodegenParameter parameter) {
        if (parameter != null) {
            parameter.vendorExtensions = new LinkedHashMap<>(parameter.vendorExtensions);
        }
    }

    /** Marks a body, response or parameter whose numbers are JSON strings. */
    private static final String STRING_NUMBERS = "x-sttp-string-numbers";

    /**
     * A type whose values are one text each, or a union with such a member: in a text body, what
     * JSON would put in quotes is not.
     */
    private boolean isSentAsOneText(String type, Set<String> enumModels) {
        return "Array[Byte]".equals(type) || namedUnionImports.containsKey(type) || inlineUnionTypes.containsValue(type) || Arrays.stream(type.split(" \\| ")).allMatch(t -> !t.contains("[") && isBuiltInType(t) || enumModels.contains(t));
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
    private static String successCodeCondition(CodegenOperation operation) {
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

    private static class StripBackticksLambda extends CustomLambda {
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
            if (fragment.equals("asJsonBody[File]")) {
                // asFile gives Left with the body for a non-2xx status: an unexpected status, not a
                // body that failed to parse
                return "asFile(temporaryDownloadFile()).mapWithMetadata((result, metadata) => result.left.map(body => ResponseException.UnexpectedStatusCode(body, metadata)))";
            } else {
                return fragment;
            }
        }
    }

}
