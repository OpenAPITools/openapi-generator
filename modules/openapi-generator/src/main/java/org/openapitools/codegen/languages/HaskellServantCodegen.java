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
import io.swagger.v3.oas.models.security.SecurityRequirement;
import io.swagger.v3.oas.models.servers.Server;
import org.apache.commons.io.FilenameUtils;
import org.apache.commons.lang3.StringUtils;
import org.openapitools.codegen.*;
import org.openapitools.codegen.meta.features.*;
import org.openapitools.codegen.model.ApiInfoMap;
import org.openapitools.codegen.model.OperationsMap;
import org.openapitools.codegen.utils.ModelUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.util.*;
import java.util.regex.Pattern;

import static org.openapitools.codegen.utils.CamelizeOption.LOWERCASE_FIRST_LETTER;
import static org.openapitools.codegen.utils.StringUtils.camelize;

/**
 * <p>Mustache templates are located in {@code src/main/resources/haskell-servant/}.
 */
public class HaskellServantCodegen extends DefaultCodegen implements CodegenConfig {
    private final Logger LOGGER = LoggerFactory.getLogger(HaskellServantCodegen.class);

    // source folder where to write the files
    protected String sourceFolder = "src";
    protected String apiVersion = "0.0.1";
    private static final Pattern LEADING_UNDERSCORE = Pattern.compile("^_+");

    public static final String PROP_SERVE_STATIC = "serveStatic";
    public static final String PROP_SERVE_STATIC_DESC = "serve will serve files from the directory 'static'.";
    public static final Boolean PROP_SERVE_STATIC_DEFAULT = Boolean.TRUE;

    public static final String USE_CUSTOM_MONAD = "useCustomMonad";
    public static final String USE_CUSTOM_MONAD_DESC = "use a custom monad instead of the default Handler";
    public static final Boolean USE_CUSTOM_MONAD_DEFAULT = Boolean.FALSE;

    /**
     * Configures the type of generator.
     *
     * @return the CodegenType for this generator
     */
    @Override
    public CodegenType getTag() {
        return CodegenType.SERVER;
    }

    /**
     * Configures a friendly name for the generator.  This will be used by the generator
     * to select the library with the -g flag.
     *
     * @return the friendly name for the generator
     */
    @Override
    public String getName() {
        return "haskell";
    }

    /**
     * Returns human-friendly help for the generator.  Provide the consumer with help
     * tips, parameters here
     *
     * @return A string value for the help message
     */
    @Override
    public String getHelp() {
        return "Generates a Haskell server and client library.";
    }

    public HaskellServantCodegen() {
        super();

        modifyFeatureSet(features -> features
                .includeDocumentationFeatures(DocumentationFeature.Readme)
                .wireFormatFeatures(EnumSet.of(WireFormatFeature.JSON, WireFormatFeature.XML))
                .securityFeatures(EnumSet.of(
                        SecurityFeature.BasicAuth,
                        SecurityFeature.BearerToken,
                        SecurityFeature.ApiKey,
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
                .includeParameterFeatures(
                        ParameterFeature.Cookie
                )
        );

        // override the mapping to keep the original mapping in Haskell
        specialCharReplacements.put("-", "Dash");
        specialCharReplacements.put(">", "GreaterThan");
        specialCharReplacements.put("<", "LessThan");

        // set the output folder here
        outputFolder = "generated-code/haskell-servant";

        /*
         * Template Location.  This is the location which templates will be read from.  The generator
         * will use the resource stream to attempt to read the templates.
         */
        embeddedTemplateDir = templateDir = "haskell-servant";

        /*
         * Api Package.  Optional, if needed, this can be used in templates
         */
        apiPackage = "API";

        /*
         * Model Package.  Optional, if needed, this can be used in templates
         */
        modelPackage = "Types";

        // Haskell keywords and reserved function names, taken mostly from https://wiki.haskell.org/Keywords
        setReservedWordsLowerCase(
                Arrays.asList(
                        // Keywords
                        "as", "case", "of",
                        "class", "data", "family",
                        "default", "deriving",
                        "do", "forall", "foreign", "hiding",
                        "if", "then", "else",
                        "import", "infix", "infixl", "infixr",
                        "instance", "let", "in",
                        "mdo", "module", "newtype",
                        "proc", "qualified", "rec",
                        "type", "where"
                )
        );

        /*
         * Additional Properties.  These values can be passed to the templates and
         * are available in models, apis, and supporting files
         */
        additionalProperties.put("apiVersion", apiVersion);

        /*
         * Supporting Files.  You can write single files for the generator with the
         * entire object tree available.  If the input file has a suffix of `.mustache
         * it will be processed by the template engine.  Otherwise, it will be copied
         */
        supportingFiles.add(new SupportingFile("README.mustache", "", "README.md"));
        supportingFiles.add(new SupportingFile("stack.mustache", "", "stack.yaml"));
        supportingFiles.add(new SupportingFile("Setup.mustache", "", "Setup.hs"));

        /*
         * Language Specific Primitives.  These types will not trigger imports by
         * the client generator
         */
        languageSpecificPrimitives = new HashSet<>(
                Arrays.asList(
                        "Bool",
                        "String",
                        "Int",
                        "Integer",
                        "Float",
                        "Char",
                        "Double",
                        "List",
                        "FilePath"
                )
        );

        typeMapping.clear();
        typeMapping.put("array", "List");
        typeMapping.put("set", "Set");
        typeMapping.put("boolean", "Bool");
        typeMapping.put("string", "Text");
        typeMapping.put("integer", "Int");
        typeMapping.put("long", "Integer");
        typeMapping.put("short", "Int");
        typeMapping.put("char", "Char");
        typeMapping.put("float", "Float");
        typeMapping.put("double", "Double");
        typeMapping.put("DateTime", "UTCTime");
        typeMapping.put("Date", "Day");
        typeMapping.put("file", "FilePath");
        typeMapping.put("binary", "FilePath");
        typeMapping.put("number", "Double");
        typeMapping.put("BigDecimal", "Double");
        typeMapping.put("any", "Value");
        typeMapping.put("AnyType", "Value");
        typeMapping.put("UUID", "UUID");
        typeMapping.put("URI", "Text");
        typeMapping.put("ByteArray", "Text");
        typeMapping.put("object", "Value");

        importMapping.clear();
        importMapping.put("Map", "qualified Data.Map as Map");

        cliOptions.add(new CliOption(CodegenConstants.MODEL_PACKAGE, CodegenConstants.MODEL_PACKAGE_DESC));
        cliOptions.add(new CliOption(CodegenConstants.API_PACKAGE, CodegenConstants.API_PACKAGE_DESC));
        cliOptions.add(new CliOption(PROP_SERVE_STATIC, PROP_SERVE_STATIC_DESC).defaultValue(PROP_SERVE_STATIC_DEFAULT.toString()));
        cliOptions.add(new CliOption(USE_CUSTOM_MONAD, USE_CUSTOM_MONAD_DESC).defaultValue(USE_CUSTOM_MONAD_DEFAULT.toString()));
    }

    public void setBooleanProperty(String property, Boolean defaultValue) {
        if (additionalProperties.containsKey(property)) {
            additionalProperties.put(property, convertPropertyToBoolean(property));
        } else {
            additionalProperties.put(property, defaultValue);
        }
    }

    @Override
    public void processOpts() {
        super.processOpts();

        if (StringUtils.isEmpty(System.getenv("HASKELL_POST_PROCESS_FILE"))) {
            LOGGER.info("Hint: Environment variable HASKELL_POST_PROCESS_FILE not defined so the Haskell code may not be properly formatted. To define it, try 'export HASKELL_POST_PROCESS_FILE=\"$HOME/.local/bin/hfmt -w\"' (Linux/Mac)");
        } else if (!this.isEnablePostProcessFile()) {
            LOGGER.info("Warning: Environment variable 'HASKELL_POST_PROCESS_FILE' is set but file post-processing is not enabled. To enable file post-processing, 'enablePostProcessFile' must be set to `true` (--enable-post-process-file for CLI).");
        }

        setBooleanProperty(PROP_SERVE_STATIC, PROP_SERVE_STATIC_DEFAULT);
        setBooleanProperty(USE_CUSTOM_MONAD, USE_CUSTOM_MONAD_DEFAULT);
    }

    /**
     * Escapes a reserved word as defined in the `reservedWords` array. Handle escaping
     * those terms here.  This logic is only called if a variable matches the reserved words
     *
     * @return the escaped term
     */
    @Override
    public String escapeReservedWord(String name) {
        if (this.reservedWordsMappings().containsKey(name)) {
            return this.reservedWordsMappings().get(name);
        }
        return "_" + name;
    }

    public String firstLetterToUpper(String word) {
        if (word.length() == 0) {
            return word;
        } else if (word.length() == 1) {
            return word.substring(0, 1).toUpperCase(Locale.ROOT);
        } else {
            return word.substring(0, 1).toUpperCase(Locale.ROOT) + word.substring(1);
        }
    }

    public String firstLetterToLower(String word) {
        if (word.length() == 0) {
            return word;
        } else if (word.length() == 1) {
            return word.substring(0, 1).toLowerCase(Locale.ROOT);
        } else {
            return word.substring(0, 1).toLowerCase(Locale.ROOT) + word.substring(1);
        }
    }

    @Override
    public void preprocessOpenAPI(OpenAPI openAPI) {
        // From the title, compute a reasonable name for the package and the API
        String title = openAPI.getInfo().getTitle();

        // Drop any API suffix
        if (title == null) {
            title = "OpenAPI";
        } else {
            title = title.trim();
            if (title.toUpperCase(Locale.ROOT).endsWith("API")) {
                title = title.substring(0, title.length() - 3);
            }
        }

        String[] words = title.split(" ");

        // The package name is made by appending the lowercased words of the title interspersed with dashes
        List<String> wordsLower = new ArrayList<>();
        for (String word : words) {
            wordsLower.add(word.toLowerCase(Locale.ROOT));
        }
        String cabalName = joinStrings("-", wordsLower);

        // The API name is made by appending the capitalized words of the title
        List<String> wordsCaps = new ArrayList<>();
        for (String word : words) {
            wordsCaps.add(firstLetterToUpper(word));
        }
        String apiName = joinStrings("", wordsCaps);

        // Set the filenames to write for the API
        supportingFiles.add(new SupportingFile("haskell-servant-codegen.mustache", "", cabalName + ".cabal"));
        supportingFiles.add(new SupportingFile("API.mustache", "lib/" + apiName, "API.hs"));
        supportingFiles.add(new SupportingFile("Types.mustache", "lib/" + apiName, "Types.hs"));


        additionalProperties.put("title", apiName);
        additionalProperties.put("titleLower", firstLetterToLower(apiName));
        additionalProperties.put("package", cabalName);

        // Due to the way servant resolves types, we need a high context stack limit
        additionalProperties.put("contextStackLimit", openAPI.getPaths().size() * 2 + 300);

        List<Map<String, Object>> replacements = new ArrayList<>();
        Object[] replacementChars = specialCharReplacements.keySet().toArray();
        for (Object replacementChar : replacementChars) {
            String c = (String) replacementChar;
            Map<String, Object> o = new HashMap<>();
            o.put("char", c);
            o.put("replacement", specialCharReplacements.get(c));
            replacements.add(o);
        }
        additionalProperties.put("specialCharReplacements", replacements);

        // See docstring for setGenerateToSchema for why we do this
        additionalProperties.put("generateToSchema", true);

        super.preprocessOpenAPI(openAPI);
    }

    /**
     * Internal method to set the generateToSchema parameter.
     * <p>
     * Basically we're generating ToSchema instances (generically) for all schemas.
     * However, if any of the contained datatypes doesn't have the ToSchema instance,
     * we cannot generate it for its "ancestor" type.
     * This is the case with the "Data.Aeson.Value" type: it doesn't (and cannot) have
     * a Swagger-compatible ToSchema instance. So we have to detect its presence "downstream"
     * the current schema, and if we find it we just don't generate any ToSchema instance.
     *
     * @param model
     */
    private void setGenerateToSchema(CodegenModel model) {
        for (CodegenProperty var : model.vars) {
            if (var.dataType.contentEquals("Value") || var.dataType.contains(" Value")) {
                additionalProperties.put("generateToSchema", false);
            }
            if (var.items != null) {
                if (var.items.dataType.contentEquals("Value") || var.dataType.contains(" Value")) {
                    additionalProperties.put("generateToSchema", false);
                }
            }
        }

        List<CodegenModel> children = model.getChildren();
        if (children != null) {
            for (CodegenModel child : children) {
                setGenerateToSchema(child);
            }
        }
    }


    /**
     * Optional - type declaration.  This is a String which is used by the templates to instantiate your
     * types.  There is typically special handling for different property types
     *
     * @return a string value used as the `dataType` field for model templates, `returnType` for api templates
     */
    @Override
    public String getTypeDeclaration(Schema p) {
        if (ModelUtils.isArraySchema(p)) {
            Schema inner = ModelUtils.getSchemaItems(p);
            return "[" + getTypeDeclaration(inner) + "]";
        } else if (ModelUtils.isMapSchema(p)) {
            Schema inner = ModelUtils.getAdditionalProperties(p);
            return "(Map.Map String " + getTypeDeclaration(inner) + ")";
        }
        return fixModelChars(super.getTypeDeclaration(p));
    }

    /**
     * Optional - OpenAPI type conversion.  This is used to map OpenAPI types in a `Schema` into
     * either language specific types via `typeMapping` or into complex models if there is not a mapping.
     *
     * @return a string value of the type or complex model for this property
     */
    @Override
    public String getSchemaType(Schema p) {
        String schemaType = super.getSchemaType(p);
        LOGGER.debug("debugging OpenAPI type: {}, {} => {}", p.getType(), p.getFormat(), schemaType);
        String type = null;
        if (typeMapping.containsKey(schemaType)) {
            type = typeMapping.get(schemaType);
            return type;
            //if (languageSpecificPrimitives.contains(type))
            //    return toModelName(type);
        } else if (typeMapping.containsValue(schemaType)) {
            // TODO what's this case for?
            type = schemaType + "_";
        } else {
            type = schemaType;
        }
        // it's a model
        return toModelName(type);
    }

    @Override
    public String toInstantiationType(Schema p) {
        if (ModelUtils.isMapSchema(p)) {
            Schema additionalProperties2 = ModelUtils.getAdditionalProperties(p);
            String type = additionalProperties2.getType();
            if (null == type) {
                LOGGER.error("No Type defined for Additional Property {}\n\tIn Property: {}", additionalProperties2, p);
            }
            String inner = getSchemaType(additionalProperties2);
            return "(Map.Map Text " + inner + ")";
        } else if (ModelUtils.isArraySchema(p)) {
            String inner = getSchemaType(ModelUtils.getSchemaItems(p));
            // Return only the inner type; the wrapping with QueryList is done
            // somewhere else, where we have access to the collection format.
            return inner;
        } else {
            return null;
        }
    }


    // Intersperse a separator string between a list of strings, like String.join.
    private String joinStrings(String sep, List<String> ss) {
        StringBuilder sb = new StringBuilder();
        for (String s : ss) {
            if (sb.length() > 0) {
                sb.append(sep);
            }
            sb.append(s);
        }
        return sb.toString();
    }

    // Convert an HTTP path to a Servant route, including captured parameters.
    // For example, the path /api/jobs/info/{id}/last would become:
    //      "api" :> "jobs" :> "info" :> Capture "id" IdType :> "last"
    // IdType is provided by the capture params.
    private List<String> pathToServantRoute(String path, List<CodegenParameter> pathParams) {
        // Map the capture params by their names.
        HashMap<String, String> captureTypes = new HashMap<>();
        for (CodegenParameter param : pathParams) {
            captureTypes.put(param.baseName, param.dataType);
        }

        // Properly handle root-only routes (#3256)
        if (path.contentEquals("/")) {
            return new ArrayList<>();
        }

        // Cut off the leading slash, if it is present.
        if (path.startsWith("/")) {
            path = path.substring(1);
        }

        // Convert the path into a list of servant route components.
        List<String> pathComponents = new ArrayList<>();
        for (String piece : path.split("/")) {
            if (piece.startsWith("{") && piece.endsWith("}")) {
                String name = piece.substring(1, piece.length() - 1);
                pathComponents.add("Capture \"" + name + "\" " + captureTypes.get(name));
            } else {
                pathComponents.add("\"" + piece + "\"");
            }
        }

        // Intersperse the servant route pieces with :> to construct the final API type
        return pathComponents;
    }

    // Extract the arguments that are passed in the route path parameters
    private List<String> pathToClientType(String path, List<CodegenParameter> pathParams) {
        // Map the capture params by their names.
        HashMap<String, String> captureTypes = new HashMap<>();
        for (CodegenParameter param : pathParams) {
            captureTypes.put(param.baseName, param.dataType);
        }

        // Cut off the leading slash, if it is present.
        if (path.startsWith("/")) {
            path = path.substring(1);
        }

        // Convert the path into a list of servant route components.
        List<String> type = new ArrayList<>();
        for (String piece : path.split("/")) {
            if (piece.startsWith("{") && piece.endsWith("}")) {
                String name = piece.substring(1, piece.length() - 1);
                type.add(captureTypes.get(name));
            }
        }

        return type;
    }


    @Override
    public CodegenOperation fromOperation(String resourcePath, String httpMethod, Operation operation, List<Server> servers) {
        CodegenOperation op = super.fromOperation(resourcePath, httpMethod, operation, servers);

        // DefaultGenerator flattens the alternatives into authMethods after fromOperation.
        // Keep the original groups and distinguish an absent override from security: [].
        List<SecurityRequirement> security = operation.getSecurity() == null ? openAPI.getSecurity() : operation.getSecurity();
        if (security != null && security.stream().anyMatch(requirement -> !requirement.isEmpty())) {
            op.vendorExtensions.put("x-security-requirements", security);
        }

        List<String> path = pathToServantRoute(op.path, op.pathParams);
        List<String> type = pathToClientType(op.path, op.pathParams);

        // Query parameters appended to routes
        for (CodegenParameter param : op.queryParams) {
            String paramType = param.dataType;
            if ("application/json".equals(param.contentType)) {
                if (param.isArray) {
                    paramType = "[JSONQueryParam " + paramType.substring(1, paramType.length() - 1) + "]";
                } else {
                    paramType = "(JSONQueryParam " + paramType + ")";
                }
            }
            if (param.isArray) {
                if (StringUtils.isEmpty(param.collectionFormat)) {
                    param.collectionFormat = "csv";
                }
                paramType = makeQueryListType(paramType, param.collectionFormat);
            }
            path.add("QueryParam \"" + param.baseName + "\" " + paramType);
            type.add("Maybe " + param.dataType);
        }

        // Either body or form data parameters appended to route
        // As far as I know, you cannot have two ReqBody routes.
        // Is it possible to have body params AND have form params?
        String bodyType = null;
        if (op.getHasBodyParam()) {
            for (CodegenParameter param : op.bodyParams) {
                path.add("ReqBody '[JSON] " + param.dataType);
                bodyType = param.dataType;
            }
        } else if (op.getHasFormParams()) {
            // Use the FormX data type, where X is the conglomerate of all things being passed
            String formName = "Form" + camelize(op.operationId);
            bodyType = formName;
            path.add("ReqBody '[FormUrlEncoded] " + formName);
        }

        if (bodyType != null) {
            type.add(bodyType);
        }

        // Special headers appended to route
        for (CodegenParameter param : op.headerParams) {
            path.add("Header \"" + param.baseName + "\" " + param.dataType);

            String paramType = param.dataType;
            if ("application/json".equals(param.contentType)) {
                if (param.isArray) {
                    paramType = "(JSONQueryParam " + paramType.substring(1, paramType.length() - 1) + ")";
                } else {
                    paramType = "(JSONQueryParam " + paramType + ")";
                }
            }
            if (param.isArray) {
                if (StringUtils.isEmpty(param.collectionFormat)) {
                    param.collectionFormat = "csv";
                }
                paramType = makeQueryListType(paramType, param.collectionFormat);
            }
            type.add("Maybe " + paramType);
        }

        // store form parameter name in the vendor extensions
        for (CodegenParameter param : op.formParams) {
            param.vendorExtensions.put("x-form-param-name", camelize(param.baseName));
        }

        // Add the HTTP method and return type
        String returnType = op.returnType;
        if (returnType == null || returnType.equals("null")) {
            returnType = "NoContent";
        }
        if (returnType.indexOf(" ") >= 0) {
            returnType = "(" + returnType + ")";
        }

        List<CodegenProperty> headers = new ArrayList<>();
        for (CodegenResponse r : op.responses) {
            headers.addAll(r.headers);
        }
        if (!headers.isEmpty()) {
            List<String> headerContents = new ArrayList<>();
            for (CodegenProperty h : headers) {
                // Because headers is a Map multiple Set-Cookie headers are currently not possible. If someone
                // uses the workaround with null bytes, remove them and add add each header to the list:
                // https://github.com/OAI/OpenAPI-Specification/issues/1237#issuecomment-906603675
                String headerName = h.baseName.replaceAll("\0", "");
                String headerType = h.dataType;
                headerContents.add("Header \"" + headerName + "\" " + headerType);
            }
            String headerContent = String.join(", ", headerContents);

            returnType = "(Headers '[" + headerContent + "] " + returnType + ")";
        }

        String code = "200";
        for (CodegenResponse r : op.responses) {
            if (r.code.matches("2[0-9][0-9]")) {
                code = r.code;
                break;
            }
        }

        path.add("Verb '" + op.httpMethod.toUpperCase(Locale.ROOT) + " " + code + " '[JSON] " + returnType);
        type.add("m " + returnType);

        op.vendorExtensions.put("x-route-type", joinStrings(" :> ", path));
        op.vendorExtensions.put("x-client-type", joinStrings(" -> ", type));
        op.vendorExtensions.put("x-form-name", "Form" + camelize(op.operationId));
        for (CodegenParameter param : op.formParams) {
            param.vendorExtensions.put("x-form-prefix", camelize(op.operationId, LOWERCASE_FIRST_LETTER));
        }
        return op;
    }

    /**
     * Servant selects an AuthHandler by its result type. Give each distinct security policy
     * its own type, sharing the handler between operations with identical requirements.
     * Keep the original API for a single Basic, Bearer or header API key scheme.
     */
    @Override
    @SuppressWarnings("unchecked")
    public Map<String, Object> postProcessSupportingFileData(Map<String, Object> data) {
        Map<String, CodegenSecurity> declared = new LinkedHashMap<>();
        for (CodegenSecurity scheme : (List<CodegenSecurity>) data.getOrDefault("authMethods", Collections.emptyList())) {
            declared.putIfAbsent(scheme.name, scheme); // One entry per OAuth flow, one validator per scheme.
        }

        Map<List<SecurityRequirement>, List<CodegenOperation>> policies = securityPolicies((ApiInfoMap) data.get("apiInfo"));
        Set<String> used = new LinkedHashSet<>();
        policies.keySet().forEach(security -> security.forEach(group -> used.addAll(group.keySet())));

        // A single declared scheme historically exported clientAuth and Protected
        // even for public-only APIs. Keep those exports without securing any route.
        if (used.isEmpty() && declared.size() == 1) {
            CodegenSecurity scheme = declared.values().iterator().next();
            if (supportsSingleAuth(scheme)) {
                used.add(scheme.name);
            }
        }

        Set<String> identifiers = new HashSet<>();
        List<CodegenSecurity> schemes = new ArrayList<>();
        for (String name : used) {
            CodegenSecurity scheme = declared.get(name);
            if (scheme == null || !(supportsSingleAuth(scheme) || scheme.isOAuth)) {
                throw new IllegalArgumentException("Unsupported or undefined Servant security scheme: " + name);
            }
            String suffix = StringUtils.defaultIfEmpty(camelize(sanitizeName(name)), "Scheme");
            scheme.vendorExtensions.put("x-auth-name", uniqueAuthName(suffix, identifiers));
            scheme.vendorExtensions.put("x-bearer", scheme.isBasicBearer || scheme.isOAuth);
            schemes.add(scheme);
        }
        boolean basic = schemes.stream().anyMatch(s -> s.isBasicBasic);
        boolean bearer = schemes.stream().anyMatch(s -> s.isBasicBearer || s.isOAuth);
        data.put("usesBasic", basic);
        data.put("usesBearer", bearer);
        data.put("usesHttpAuth", basic || bearer);
        data.put("hasAuthMethods", !schemes.isEmpty());

        if (schemes.size() == 1 && !schemes.get(0).isOAuth
                && policies.keySet().stream().allMatch(security -> security.size() == 1
                        && security.get(0).get(schemes.get(0).name).isEmpty())) {
            data.put("singleAuth", schemes.get(0));
        } else if (!schemes.isEmpty()) {
            data.put("multiAuth", true);
            data.put("authSchemes", schemes);
            List<Map<String, Object>> handlers = new ArrayList<>();
            policies.forEach((security, operations) -> {
                int id = handlers.size() + 1;
                operations.forEach(op -> op.vendorExtensions.put("x-policy", id));
                handlers.add(Map.of("policy", id, "routes", operations,
                        "alternatives", authAlternatives(security, declared, id)));
            });
            data.put("authPolicies", handlers);
        }
        return data;
    }

    /** Schemes supported by the original single-handler API. */
    private boolean supportsSingleAuth(CodegenSecurity scheme) {
        return scheme.isBasicBasic || scheme.isBasicBearer || (scheme.isApiKey && scheme.isKeyInHeader);
    }

    /** Group generated routes by their original requirements, including OAuth scopes. */
    @SuppressWarnings("unchecked")
    private Map<List<SecurityRequirement>, List<CodegenOperation>> securityPolicies(ApiInfoMap info) {
        Map<List<SecurityRequirement>, List<CodegenOperation>> policies = new LinkedHashMap<>();
        for (OperationsMap api : info.getApis()) {
            for (CodegenOperation op : api.getOperations().getOperation()) {
                List<SecurityRequirement> security = (List<SecurityRequirement>) op.vendorExtensions.remove("x-security-requirements");
                op.hasAuthMethods = security != null;
                if (security != null) {
                    policies.computeIfAbsent(security, key -> new ArrayList<>()).add(op);
                }
            }
        }
        return policies;
    }

    /** Model each OR branch as a client constructor and a list of mandatory server checks. */
    private List<Map<String, Object>> authAlternatives(List<SecurityRequirement> security,
                                                       Map<String, CodegenSecurity> declared, int id) {
        List<Map<String, Object>> alternatives = new ArrayList<>();
        Set<String> constructors = new HashSet<>();
        for (SecurityRequirement group : security) {
            if (group.isEmpty()) {
                continue; // Try credentials before allowing anonymous access.
            }
            Set<String> headers = new TreeSet<>(String.CASE_INSENSITIVE_ORDER);
            List<Map<String, Object>> checks = new ArrayList<>();
            StringJoiner names = new StringJoiner("And");
            group.forEach((name, scopes) -> {
                CodegenSecurity scheme = declared.get(name);
                String header = scheme.isApiKey ? scheme.keyParamName : "Authorization";
                if (!headers.add(header)) {
                    throw new IllegalArgumentException("Servant cannot require multiple credentials in header " + header);
                }
                if (!scheme.isOAuth && !scopes.isEmpty()) {
                    throw new IllegalArgumentException("Servant cannot enforce roles for security scheme " + name);
                }
                names.add((String) scheme.vendorExtensions.get("x-auth-name"));
                List<String> requiredScopes = new ArrayList<>();
                scopes.forEach(scope -> requiredScopes.add(escapeText(scope)));
                checks.add(Map.of("method", scheme, "key", "key" + (checks.size() + 1), "requiredScopes", requiredScopes));
            });
            String constructor = uniqueAuthName("Auth" + id + "Via" + names, constructors);
            alternatives.add(Map.of("constructor", constructor, "checks", checks));
        }
        if (security.stream().anyMatch(Map::isEmpty)) {
            alternatives.add(Map.of("constructor", "Auth" + id + "Anonymous", "checks", Collections.emptyList(), "anonymous", true));
        }
        return alternatives;
    }

    /** Disambiguate scheme names that normalize to the same Haskell identifier. */
    private String uniqueAuthName(String base, Set<String> used) {
        String name = base;
        for (int i = 2; !used.add(name); i++) {
            name = base + i;
        }
        return name;
    }

    private String makeQueryListType(String type, String collectionFormat) {
        type = type.substring(1, type.length() - 1);
        switch (collectionFormat) {
            case "csv":
                return "(QueryList 'CommaSeparated (" + type + "))";
            case "tsv":
                return "(QueryList 'TabSeparated (" + type + "))";
            case "space":
            case "ssv":
                return "(QueryList 'SpaceSeparated (" + type + "))";
            case "pipes":
                return "(QueryList 'PipeSeparated (" + type + "))";
            case "multi":
                return "(QueryList 'MultiParamArray (" + type + "))";
            default:
                throw new UnsupportedOperationException(collectionFormat + " (collection format) not supported");
        }
    }

    // Remove characters from a string that do not belong in a model classname
    private String fixModelChars(String string) {
        return string.replace(".", "").replace("-", "");
    }

    // Override fromModel to create the appropriate model namings
    @Override
    public CodegenModel fromModel(String name, Schema mod) {
        CodegenModel model = super.fromModel(name, mod);

        setGenerateToSchema(model);

        // Clean up the class name to remove invalid characters
        model.classname = fixModelChars(model.classname);
        if (typeMapping.containsValue(model.classname)) {
            model.classname += "_";
        }

        // From the model name, compute the prefix for the fields.
        String prefix = camelize(model.classname, LOWERCASE_FIRST_LETTER);
        for (CodegenProperty prop : model.vars) {
            prop.name = toVarName(prefix + camelize(prop.name));
            prop.vendorExtensions.put("x-base-name-string-literal", "\"" + escapeText(prop.getBaseName()) + "\"");
        }

        // Create newtypes for things with non-object types
        String dataOrNewtype = "data";
        if (!"object".equals(model.dataType) && typeMapping.containsKey(model.dataType)) {
            String newtype = typeMapping.get(model.dataType);
            // note; newtype is a single lowercase word in Haskell (not separated by hyphen)
            model.vendorExtensions.put("x-custom-newtype", newtype);
        }

        model.vendorExtensions.put("x-data", dataOrNewtype);

        return model;
    }

    @Override
    public String escapeQuotationMark(String input) {
        // remove " to avoid code injection
        return input.replace("\"", "");
    }

    @Override
    public String escapeUnsafeCharacters(String input) {
        return input.replace("{-", "{_-").replace("-}", "-_}");
    }

    @Override
    public void postProcessFile(File file, String fileType) {
        super.postProcessFile(file, fileType);
        if (file == null) {
            return;
        }
        String haskellPostProcessFile = System.getenv("HASKELL_POST_PROCESS_FILE");
        if (StringUtils.isEmpty(haskellPostProcessFile)) {
            return; // skip if HASKELL_POST_PROCESS_FILE env variable is not defined
        }

        // only process files with hs extension
        if ("hs".equals(FilenameUtils.getExtension(file.toString()))) {
            this.executePostProcessor(new String[]{haskellPostProcessFile, file.toString()});
        }
    }

    @Override
    public GeneratorLanguage generatorLanguage() {
        return GeneratorLanguage.HASKELL;
    }
}
