package org.openapitools.codegen.languages;

import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.media.Schema;
import org.openapitools.codegen.*;
import org.openapitools.codegen.meta.GeneratorMetadata;
import org.openapitools.codegen.meta.Stability;
import org.openapitools.codegen.meta.features.*;
import org.openapitools.codegen.model.ModelMap;
import org.openapitools.codegen.model.ModelsMap;
import org.openapitools.codegen.model.OperationMap;
import org.openapitools.codegen.model.OperationsMap;

import java.io.File;
import java.util.*;
import java.util.stream.Collectors;

import static org.openapitools.codegen.utils.StringUtils.camelize;

public class BloodServerCodegen extends DefaultCodegen implements CodegenConfig {
    protected String packageName = "openapi_server";

    /** Names of every type in the generated package, so that new ones do not collide. */
    private final Set<String> typeNames = new HashSet<>(RESERVED_MODELS);
    /** Enums and form structs that the operations need, by declaration order. */
    private final List<String> parameterTypes = new ArrayList<>();
    /** The error structs that the operations raise, by status. */
    private final Map<String, String> errorTypes = new TreeMap<>();

    private static final Map<String, String> STATUS_NAMES = Map.ofEntries(
            Map.entry("400", "BadRequestError"), Map.entry("401", "UnauthorizedError"),
            Map.entry("403", "ForbiddenError"), Map.entry("404", "NotFoundError"),
            Map.entry("405", "MethodNotAllowedError"), Map.entry("409", "ConflictError"),
            Map.entry("415", "UnsupportedMediaTypeError"), Map.entry("422", "UnprocessableContentError"),
            Map.entry("429", "TooManyRequestsError"), Map.entry("500", "InternalServerError"),
            Map.entry("502", "BadGatewayError"), Map.entry("503", "ServiceUnavailableError"));

    /** Words that cannot be used as identifiers in Blood. */
    private static final Set<String> KEYWORDS = new HashSet<>(Arrays.asList(
            "_", "namespace", "priv", "pub", "fn", "struct", "enum", "const", "test", "requires", "ensures", "view",
            "mut", "move", "let", "if", "else", "match", "loop", "for", "recur", "continue", "while", "return", "break",
            "region", "self", "Self", "true", "false", "assert", "fail", "try", "provide", "scope", "fork", "all",
            "race", "race_ok", "quote", "with_timeout", "dyn", "buf", "simd", "String", "Substring", "is", "as", "in",
            "where", "from", "needs", "fails", "catch", "extern", "service", "layer", "bundle", "default", "trait",
            "impl", "type", "linear", "defer", "copy", "errdefer", "shareable", "prop"));

    /** Operation names that `@derive(http.Api)` keeps for its URL builders. */
    private static final Set<String> RESERVED_OPERATIONS = new HashSet<>(Arrays.asList(
            "of", "copy", "clone", "to_owned"));

    /** Type names that the generated package already uses. */
    private static final Set<String> RESERVED_MODELS = new HashSet<>(Arrays.asList(
            "Api", "NotImplemented", "Self", "String", "Substring", "Vec", "Option"));

    public CodegenType getTag() {
        return CodegenType.SERVER;
    }

    public String getName() {
        return "blood-server";
    }

    public String getHelp() {
        return "Generates a blood server.";
    }

    public BloodServerCodegen() {
        super();

        generatorMetadata = GeneratorMetadata.newBuilder(generatorMetadata)
                .stability(Stability.EXPERIMENTAL)
                .build();

        modifyFeatureSet(features -> features
                .includeDocumentationFeatures(DocumentationFeature.Readme)
                .wireFormatFeatures(EnumSet.of(WireFormatFeature.JSON))
                .securityFeatures(EnumSet.noneOf(SecurityFeature.class))
                .excludeGlobalFeatures(
                        GlobalFeature.XMLStructureDefinitions,
                        GlobalFeature.Callbacks,
                        GlobalFeature.LinkObjects,
                        GlobalFeature.ParameterStyling,
                        GlobalFeature.MultiServer,
                        GlobalFeature.ParameterizedServer)
                .excludeSchemaSupportFeatures(SchemaSupportFeature.Composite, SchemaSupportFeature.Polymorphism)
                .excludeParameterFeatures(ParameterFeature.FormMultipart));

        reservedWords.addAll(KEYWORDS);

        outputFolder = "generated-code" + File.separator + "blood-server";
        modelTemplateFiles.put("model.mustache", ".blood");
        embeddedTemplateDir = templateDir = "blood-server";
        modelPackage = "Models";

        supportingFiles.add(new SupportingFile("README.mustache", "", "README.md"));
        supportingFiles.add(new SupportingFile("package.blood.mustache", "", "package.blood"));
        supportingFiles.add(new SupportingFile("main.blood.mustache", "", "main.blood"));
        supportingFiles.add(new SupportingFile("service.blood.mustache", "", "service.blood"));
        supportingFiles.add(new SupportingFile("handlers.blood.mustache", "", "handlers.blood"));
        supportingFiles.add(new SupportingFile("errors.blood.mustache", "", "errors.blood"));
        supportingFiles.add(new SupportingFile("params.blood.mustache", "", "params.blood"));
        supportingFiles.add(new SupportingFile("AGENTS.md.mustache", "", "AGENTS.md"));
        supportingFiles.add(new SupportingFile("gitignore.mustache", "", ".gitignore"));
        supportingFiles.add(new SupportingFile("gitattributes.mustache", "", ".gitattributes"));

        cliOptions.add(new CliOption(CodegenConstants.PACKAGE_NAME, "Blood package name.")
                .defaultValue(packageName));

        typeMapping.clear();
        typeMapping.put("string", "str");
        typeMapping.put("boolean", "bool");
        typeMapping.put("integer", "i32");
        typeMapping.put("long", "i64");
        typeMapping.put("float", "f32");
        typeMapping.put("double", "f64");
        typeMapping.put("number", "f64");
        typeMapping.put("decimal", "str");
        typeMapping.put("UUID", "str");
        typeMapping.put("URI", "str");
        typeMapping.put("date", "str");
        typeMapping.put("DateTime", "str");
        typeMapping.put("password", "str");
        typeMapping.put("ByteArray", "str");
        typeMapping.put("binary", "Vec<u8>");
        typeMapping.put("file", "Vec<u8>");
        typeMapping.put("object", "std.json.Value");
        typeMapping.put("AnyType", "std.json.Value");

        languageSpecificPrimitives.clear();
        languageSpecificPrimitives.addAll(typeMapping.values());
    }

    @Override
    public void processOpts() {
        super.processOpts();

        if (additionalProperties.containsKey(CodegenConstants.PACKAGE_NAME)) {
            packageName = (String) additionalProperties.get(CodegenConstants.PACKAGE_NAME);
        } else {
            additionalProperties.put(CodegenConstants.PACKAGE_NAME, packageName);
        }
    }

    @Override
    public String escapeReservedWord(String name) {
        return name + "_";
    }

    /** Text from the document is used as is: comments need no escaping and literals use `quote`. */
    @Override
    public String escapeText(String input) {
        return input;
    }

    @Override
    public String getSchemaType(Schema schema) {
        String type = super.getSchemaType(schema);
        return typeMapping.getOrDefault(type, type);
    }

    @Override
    public String toModelName(String name) {
        String model = camelize(sanitizeName(name));
        if (model.isEmpty() || Character.isDigit(model.charAt(0))) {
            model = "Model" + model;
        }
        return RESERVED_MODELS.contains(model) ? model + "Model" : model;
    }

    @Override
    public String toModelFilename(String name) {
        return toModelName(name);
    }

    /** Puts every operation into one group, because a Blood program serves a single service. */
    @Override
    public void addOperationToGroup(String tag, String resourcePath, Operation operation, CodegenOperation co,
                                    Map<String, List<CodegenOperation>> operations) {
        // An operation with several tags arrives once per tag.
        boolean added = operations.getOrDefault("api", Collections.emptyList()).stream()
                .anyMatch(other -> other.path.equals(co.path) && other.httpMethod.equals(co.httpMethod));
        if (!added) {
            super.addOperationToGroup("api", resourcePath, operation, co, operations);
        }
    }

    /**
     * Sets `x-blood-doc` and, on each model, the declaration of its fields or of its enum. It runs once every
     * model is known, so that the names of inline enums cannot collide with a model.
     */
    @Override
    public Map<String, ModelsMap> postProcessAllModels(Map<String, ModelsMap> objs) {
        Map<String, ModelsMap> result = super.postProcessAllModels(objs);

        List<CodegenModel> models = new ArrayList<>();
        for (ModelsMap modelsMap : result.values()) {
            for (ModelMap modelMap : modelsMap.getModels()) {
                models.add(modelMap.getModel());
            }
        }
        models.sort(Comparator.comparing(model -> model.classname));
        models.forEach(model -> typeNames.add(model.classname));
        models.forEach(this::declareModel);
        return result;
    }

    private void declareModel(CodegenModel model) {
        model.vendorExtensions.put("x-blood-doc", docLines(model.description));

        if (model.isEnum) {
            List<String> values = enumValues(model.allowableValues);
            if ("str".equals(model.dataType) && !values.isEmpty()) {
                model.vendorExtensions.put("x-blood-enum", enumDeclaration(model.classname, values));
            } else {
                model.vendorExtensions.put("x-blood-enum", "@derive(std.Json, std.JsonSchema)\n@std.Json(transparent)\n"
                        + "struct " + model.classname + " {\n    value: " + scalarType(model.dataType) + ",\n}");
            }
            return;
        }

        Set<String> used = new HashSet<>();
        List<String> enums = new ArrayList<>();
        for (CodegenProperty property : model.vars) {
            String field = unique(toIdentifier(property.baseName), used);
            CodegenProperty values = property.isArray ? property.items : property;
            String type = bloodType(property);
            if (values != null && isInlineEnum(values.dataType, values.allowableValues)) {
                String name = unique(model.classname + camelize(toIdentifier(property.baseName)), typeNames);
                enums.add(enumDeclaration(name, enumValues(values.allowableValues)));
                type = property.isArray ? "Vec<" + name + ">" : name;
            }
            boolean optional = !property.required || property.isNullable;

            List<String> attributes = new ArrayList<>();
            if (!field.equals(property.baseName)) {
                attributes.add("rename: " + quote(property.baseName));
            }
            if (!property.required) {
                attributes.add("omit_empty: true");
            }

            String declaration = attributes.isEmpty() ? "" : "@std.Json(" + String.join(", ", attributes) + ") ";
            declaration += field + ": " + (optional ? "Option<" + type + "> = .None" : type);
            property.vendorExtensions.put("x-blood-doc", docLines(property.description));
            property.vendorExtensions.put("x-blood-field", declaration + ",");
        }
        model.vendorExtensions.put("x-blood-enums", enums);
    }

    /** Sets `x-blood-doc`, `x-blood-attributes` and `x-blood-signature` for the service and its stub. */
    @Override
    public OperationsMap postProcessOperationsWithModels(OperationsMap objs, List<ModelMap> allModels) {
        OperationMap operations = objs.getOperations();
        for (CodegenOperation op : operations.getOperation()) {
            declareOperation(op);
        }

        // Supporting files are rendered after this, and see the additional properties.
        additionalProperties.put("x-blood-parameter-types", parameterTypes);
        additionalProperties.put("x-blood-errors", errorTypes.entrySet().stream()
                .map(error -> Map.of("status", error.getKey(), "name", error.getValue()))
                .collect(Collectors.toList()));
        return objs;
    }

    private void declareOperation(CodegenOperation op) {
        Set<String> used = new HashSet<>();
        List<String> parameters = new ArrayList<>();
        String path = op.path;

        for (CodegenParameter param : op.pathParams) {
            String name = unique(toIdentifier(param.baseName), used);
            path = path.replace("{" + param.baseName + "}", "{" + name + "}");
            parameters.add(name + ": " + parameterType(op, param));
        }

        List<String> attributes = new ArrayList<>();
        String method = op.httpMethod.toLowerCase(Locale.ROOT);
        String status = successStatus(op);
        // A HEAD response has no body.
        boolean returnsBody = op.returnProperty != null && !method.equals("head");
        // Without a status, `pkg/http` answers 204 for an operation that returns nothing.
        boolean writeStatus = !status.equals("200") || !returnsBody;
        attributes.add("@http." + method + "(path: " + quote(path) + (writeStatus ? ", status: " + status : "") + ")");

        addBindings(op, "query_params", op.queryParams, used, parameters, attributes);
        addBindings(op, "headers", op.headerParams, used, parameters, attributes);
        addBindings(op, "cookies", op.cookieParams, used, parameters, attributes);

        CodegenParameter body = op.bodyParam;
        if (body != null) {
            String name = unique("body", used);
            boolean raw = body.isBinary || body.isFile;
            attributes.add("@http." + (raw ? "raw_body" : "body") + "(" + name + ")");
            parameters.add(name + ": " + (raw ? "Vec<u8>" : bloodType(body)));
        } else if (!op.formParams.isEmpty()) {
            String name = unique("body", used);
            // `pkg/http` cannot parse multipart, so the handler gets the bytes.
            attributes.add("@http." + (op.isMultipart ? "raw_body" : "form") + "(" + name + ")");
            parameters.add(name + ": " + (op.isMultipart ? "Vec<u8>" : declareForm(op)));
        }

        String operationName = op.operationIdSnakeCase;
        if (KEYWORDS.contains(operationName) || RESERVED_OPERATIONS.contains(operationName)) {
            operationName += "_";
        }

        String signature = operationName + "(" + String.join(", ", parameters) + ")";
        if (returnsBody) {
            signature += " -> " + bloodType(op.returnProperty);
        }
        signature += " fails { " + String.join(", ", errorsOf(op)) + " }";

        List<String> doc = docLines(op.summary);
        if (op.notes != null && !op.notes.equals(op.summary)) {
            doc.addAll(docLines(op.notes));
        }

        op.vendorExtensions.put("x-blood-doc", doc);
        op.vendorExtensions.put("x-blood-attributes", attributes);
        op.vendorExtensions.put("x-blood-signature", signature);
    }

    /** The stub's own error, then one for each error status that the document declares. */
    private List<String> errorsOf(CodegenOperation op) {
        List<String> errors = new ArrayList<>();
        errors.add("NotImplemented");
        op.responses.stream()
                .map(response -> response.code)
                .filter(code -> code.matches("[45]\\d{2}") && !code.equals("501"))
                .sorted()
                .forEach(code -> errors.add(errorTypes.computeIfAbsent(code,
                        key -> STATUS_NAMES.getOrDefault(key, "Status" + key + "Error"))));
        return errors;
    }

    private void addBindings(CodegenOperation op, String attribute, List<CodegenParameter> params, Set<String> used,
                             List<String> parameters, List<String> attributes) {
        List<String> bindings = new ArrayList<>();
        for (CodegenParameter param : params) {
            String name = unique(toIdentifier(param.baseName), used);
            bindings.add(name + ": " + quote(param.baseName));

            String type = parameterType(op, param);
            // An absent list is empty, so it needs no Option.
            if (!param.required && !param.isArray) {
                type = "Option<" + type + ">";
            }
            parameters.add(name + ": " + type);
        }
        if (!bindings.isEmpty()) {
            attributes.add("@http." + attribute + "(" + String.join(", ", bindings) + ")");
        }
    }

    /** The type of a parameter or form field, declaring an enum for an inline one. */
    private String parameterType(CodegenOperation op, CodegenParameter param) {
        String dataType = param.dataType;
        Map<String, Object> allowable = param.allowableValues;
        if (param.isArray && param.items != null) {
            dataType = param.items.dataType;
            allowable = param.items.allowableValues;
        }
        if (!isInlineEnum(dataType, allowable)) {
            return bloodType(param);
        }
        String name = unique(camelize(op.operationId) + camelize(toIdentifier(param.baseName)), typeNames);
        parameterTypes.add(enumDeclaration(name, enumValues(allowable)));
        return param.isArray ? "Vec<" + name + ">" : name;
    }

    /** Declares the struct that a URL-encoded body is read into, and returns its name. */
    private String declareForm(CodegenOperation op) {
        String form = unique(camelize(op.operationId) + "Form", typeNames);
        Set<String> used = new HashSet<>();
        StringBuilder declaration = new StringBuilder("@derive(http.Query)\nstruct " + form + " {\n");
        for (CodegenParameter param : op.formParams) {
            String field = unique(toIdentifier(param.baseName), used);
            String type = parameterType(op, param);
            if (!param.required && !param.isArray) {
                type = "Option<" + type + ">";
            }
            declaration.append("    ");
            if (!field.equals(param.baseName)) {
                declaration.append("@http.Query(name: ").append(quote(param.baseName)).append(") ");
            }
            declaration.append(field).append(": ").append(type).append(",\n");
        }
        parameterTypes.add(declaration.append("}").toString());
        return form;
    }

    private static boolean isInlineEnum(String dataType, Map<String, Object> allowableValues) {
        return "str".equals(dataType) && !enumValues(allowableValues).isEmpty();
    }

    private static List<String> enumValues(Map<String, Object> allowableValues) {
        if (allowableValues == null || !(allowableValues.get("values") instanceof List)) {
            return Collections.emptyList();
        }
        return ((List<?>) allowableValues.get("values")).stream()
                .filter(Objects::nonNull)
                .map(Object::toString)
                .distinct()
                .collect(Collectors.toList());
    }

    /** A unit enum that reads and writes the document's spelling, as JSON and as a parameter. */
    private String enumDeclaration(String name, List<String> values) {
        Set<String> used = new HashSet<>();
        StringBuilder declaration = new StringBuilder(
                "@derive(Copy, Eq, Show, std.Json, std.JsonSchema, http.ParamValue)\nenum " + name + " {\n");
        for (String value : values) {
            String variant = camelize(value.replaceAll("[^A-Za-z0-9]", "_"));
            if (variant.isEmpty() || !Character.isLetter(variant.charAt(0))) {
                variant = "V" + variant;
            }
            if (KEYWORDS.contains(variant)) {
                variant += "Value";
            }
            declaration.append("    @std.Json(rename: ").append(quote(value))
                    .append(") @http.ParamValue(name: ").append(quote(value)).append(") ")
                    .append(unique(variant, used)).append(",\n");
        }
        return declaration.append("}").toString();
    }

    /** The lines of a `///` comment. */
    private static List<String> docLines(String text) {
        List<String> lines = new ArrayList<>();
        if (text != null && !text.isBlank()) {
            text.strip().lines().forEach(line -> lines.add(("/// " + line).stripTrailing()));
        }
        return lines;
    }

    private String successStatus(CodegenOperation op) {
        return op.responses.stream()
                .filter(response -> response.is2xx && response.code.matches("\\d{3}"))
                .map(response -> response.code)
                .sorted()
                .findFirst()
                .orElse("200");
    }

    private String bloodType(CodegenProperty property) {
        if (property.isArray) {
            return "Vec<" + bloodType(property.items) + ">";
        }
        if (property.isMap) {
            return mapType(property.items);
        }
        return scalarType(property.dataType);
    }

    private String bloodType(CodegenParameter param) {
        if (param.isArray) {
            return "Vec<" + bloodType(param.items) + ">";
        }
        if (param.isMap) {
            return mapType(param.items);
        }
        return scalarType(param.dataType);
    }

    private String mapType(CodegenProperty values) {
        return values == null ? "std.json.Value" : "std.Map<str, " + bloodType(values) + ">";
    }

    private String scalarType(String dataType) {
        return languageSpecificPrimitives.contains(dataType) ? dataType : toModelName(dataType);
    }

    private static String toIdentifier(String name) {
        String identifier = name.replaceAll("[^A-Za-z0-9_]", "_");
        if (identifier.isEmpty() || Character.isDigit(identifier.charAt(0))) {
            identifier = "_" + identifier;
        }
        return KEYWORDS.contains(identifier) ? identifier + "_" : identifier;
    }

    private static String unique(String name, Set<String> used) {
        String candidate = name;
        for (int i = 2; !used.add(candidate); i++) {
            candidate = name + "_" + i;
        }
        return candidate;
    }

    /** A Blood string literal; `$` is doubled because it starts an interpolation. */
    private static String quote(String text) {
        return "\"" + text.replace("\\", "\\\\").replace("\"", "\\\"").replace("$", "$$") + "\"";
    }
}
