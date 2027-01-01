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

import io.swagger.v3.oas.models.*;
import io.swagger.v3.oas.models.media.Schema;
import org.openapitools.codegen.*;
import org.openapitools.codegen.languages.rubynextgen.RubyApiRouting;
import org.openapitools.codegen.model.*;
import org.openapitools.codegen.meta.GeneratorMetadata;
import org.openapitools.codegen.meta.Stability;
import org.openapitools.codegen.meta.features.ParameterFeature;
import org.openapitools.codegen.meta.features.SchemaSupportFeature;
import org.openapitools.codegen.meta.features.SecurityFeature;
import org.openapitools.codegen.meta.features.WireFormatFeature;
import org.openapitools.codegen.templating.mustache.IndentedLambda;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.util.*;
import java.util.regex.Pattern;

import static org.openapitools.codegen.utils.StringUtils.camelize;
import static org.openapitools.codegen.utils.StringUtils.underscore;

public class RubyNextgenClientCodegen extends AbstractRubyCodegen {
    private final Logger LOGGER = LoggerFactory.getLogger(RubyNextgenClientCodegen.class);

    private static final String GEM_VERSION = "gemVersion";
    private static final String GEM_VERSION_DESC = "gem version.";

    private static final String GEM_AUTHOR = "gemAuthor";
    private static final String GEM_AUTHOR_EMAIL = "gemAuthorEmail";
    private static final String GEM_HOMEPAGE = "gemHomepage";
    private static final String GEM_SUMMARY = "gemSummary";
    private static final String GEM_DESCRIPTION = "gemDescription";
    private static final String GEM_LICENSE = "gemLicense";

    public static final String API_NAMESPACE = "apiNamespace";

    // Names of infra classes generated at the moduleName root (client.rb, connection.rb, ...).
    // Model names that clash with these are renamed (e.g. "Client" -> "ModelClient") to avoid
    // Zeitwerk const collisions.
    private static final Set<String> RESERVED_MODEL_NAMES = new HashSet<>(Arrays.asList(
            "Client", "Connection", "Configuration", "Response", "ApiError", "Serializable", "Validations", "Polymorphism"));

    // Methods already defined on the generated Client (Client#initialize plus the
    // configuration/connection attr_readers), and public methods inherited by every Ruby
    // namespace class from Object/Kernel. A generated accessor whose name would shadow one
    // of these is suffixed so the namespace or resource remains reachable without changing
    // normal Ruby object behavior.
    private static final Set<String> RESERVED_ACCESSOR_NAMES = new HashSet<>(Arrays.asList(
            "initialize", "configuration", "connection", "client",
            "class", "singleton_class", "clone", "dup", "itself", "freeze", "frozen?",
            "nil?", "hash", "eql?", "==",
            "equal?", "!", "!=", "instance_of?", "kind_of?", "is_a?", "display",
            "send", "__send__", "public_send", "public_method", "respond_to?", "extend", "method",
            "define_singleton_method", "singleton_method", "tap", "yield_self", "then",
            "instance_eval", "instance_exec", "enum_for", "to_enum", "to_s", "inspect",
            "methods", "public_methods", "protected_methods", "private_methods",
            "singleton_methods", "__id__", "object_id", "instance_variable_get",
            "instance_variable_set", "instance_variable_defined?", "remove_instance_variable",
            "instance_variables"));

    // Prefix for enum constants whose value begins with a digit. A bare "_" prefix would
    // collide with Ruby 3.0+ numbered block parameters (_1.._9 are reserved and raise on
    // assignment); a letter keeps the constant legal. Mirrors the stock ruby generator.
    private static final String NUMERIC_ENUM_PREFIX = "N";

    // Upper bound (in bytes/chars) for a model file's *base* name (before ".rb"/"_spec.rb").
    // The tar ustar format used by `gem build` caps every path component at 100 bytes, so
    // deeply-nested inline body models (whose name concatenates the full request path) must
    // be shortened. 72 leaves room for the "_spec.rb" test-file suffix (-> <= 80) with margin.
    private static final int MODEL_FILE_MAX = 72;

    protected String gemName;
    protected String moduleName;
    protected String gemVersion = "1.0.0";
    protected String libFolder = "lib";
    protected String apiNamespace = "Api";
    protected String gemAuthor = "OpenAPI-Generator";
    protected String gemAuthorEmail = "";
    protected String gemHomepage = "https://openapitools.org";
    protected String gemSummary = "A Ruby client generated by openapi-generator";
    protected String gemDescription = "A Ruby client generated by openapi-generator";
    protected String gemLicense = "unlicense";

    private Set<String> resourceSegments = Collections.emptySet();
    private String apiBasePrefix = "";
    private int emptyMethodNameCounter = 0;
    private final Map<String, Map<String, Object>> rubyNamespacesByRoute = new TreeMap<>();
    // Accumulated across postProcessModels calls: file basename -> class name, for every
    // autoloaded model. Consumed by postProcessSupportingFileData to emit Zeitwerk
    // inflections for names whose acronym casing diverges from the default inflector.
    private final java.util.LinkedHashMap<String, String> modelFileToClass = new java.util.LinkedHashMap<>();

    public RubyNextgenClientCodegen() {
        super();
        generatorMetadata = GeneratorMetadata.newBuilder(generatorMetadata)
                .stability(Stability.BETA)
                .build();
        // Honest capability declaration (final whole-branch review FIX 4): the default
        // FeatureSet inherited from DefaultCodegen claims XML wire format, Cookie params,
        // OAuth2 security, and no Union/anyOf/oneOf/allOf schema support -- the exact
        // inverse of what this generator actually does. Correct it here.
        modifyFeatureSet(features -> features
                .wireFormatFeatures(EnumSet.of(WireFormatFeature.JSON))
                .includeSchemaSupportFeatures(
                        SchemaSupportFeature.Union,
                        SchemaSupportFeature.allOf,
                        SchemaSupportFeature.anyOf,
                        SchemaSupportFeature.oneOf
                )
                .excludeParameterFeatures(
                        ParameterFeature.Cookie
                )
                .securityFeatures(EnumSet.of(
                        SecurityFeature.ApiKey,
                        SecurityFeature.BasicAuth,
                        SecurityFeature.BearerToken
                ))
        );
        outputFolder = "generated-code" + File.separator + "ruby-nextgen";
        modelTemplateFiles.put("model.mustache", ".rb");
        apiTemplateFiles.put("api.mustache", ".rb");
        modelTestTemplateFiles.put("model_test.mustache", ".rb");
        apiTestTemplateFiles.put("api_test.mustache", ".rb");
        embeddedTemplateDir = templateDir = "ruby-nextgen";
        modelPackage = "models";
        apiPackage = "api";
        cliOptions.add(new CliOption(CodegenConstants.GEM_NAME, CodegenConstants.GEM_NAME_DESC));
        cliOptions.add(new CliOption(CodegenConstants.MODULE_NAME, CodegenConstants.MODULE_NAME_DESC));
        cliOptions.add(new CliOption(GEM_VERSION, GEM_VERSION_DESC));
        cliOptions.add(new CliOption(API_NAMESPACE, "Module wrapper nesting the API resource classes (default 'Api'); set empty to disable the wrapper.").defaultValue("Api"));
        cliOptions.add(new CliOption(GEM_AUTHOR, "gem author (only one is supported).").defaultValue(gemAuthor));
        cliOptions.add(new CliOption(GEM_AUTHOR_EMAIL, "gem author email (only one is supported)."));
        cliOptions.add(new CliOption(GEM_HOMEPAGE, "gem homepage.").defaultValue(gemHomepage));
        cliOptions.add(new CliOption(GEM_SUMMARY, "gem summary.").defaultValue(gemSummary));
        cliOptions.add(new CliOption(GEM_DESCRIPTION, "gem description.").defaultValue(gemDescription));
        cliOptions.add(new CliOption(GEM_LICENSE, "gem license.").defaultValue(gemLicense));
    }

    @Override
    public void processOpts() {
        super.processOpts();
        if (additionalProperties.containsKey(CodegenConstants.GEM_NAME)) {
            setGemName((String) additionalProperties.get(CodegenConstants.GEM_NAME));
        }
        if (additionalProperties.containsKey(CodegenConstants.MODULE_NAME)) {
            setModuleName((String) additionalProperties.get(CodegenConstants.MODULE_NAME));
        }
        if (gemName == null && moduleName == null) {
            setGemName("openapi_client");
            setModuleName(generateModuleName(gemName));
        } else if (gemName == null) {
            setGemName(generateGemName(moduleName));
        } else if (moduleName == null) {
            setModuleName(generateModuleName(gemName));
        }
        additionalProperties.put(CodegenConstants.GEM_NAME, gemName);
        additionalProperties.put(CodegenConstants.MODULE_NAME, moduleName);
        if (additionalProperties.containsKey(GEM_VERSION)) {
            setGemVersion((String) additionalProperties.get(GEM_VERSION));
        }
        additionalProperties.put(GEM_VERSION, gemVersion);
        if (additionalProperties.containsKey(API_NAMESPACE)) {
            setApiNamespace((String) additionalProperties.get(API_NAMESPACE));
        }
        additionalProperties.put(API_NAMESPACE, apiNamespace);
        if (additionalProperties.containsKey(GEM_AUTHOR)) {
            setGemAuthor((String) additionalProperties.get(GEM_AUTHOR));
        }
        additionalProperties.put(GEM_AUTHOR, gemAuthor);
        if (additionalProperties.containsKey(GEM_AUTHOR_EMAIL)) {
            setGemAuthorEmail((String) additionalProperties.get(GEM_AUTHOR_EMAIL));
        }
        additionalProperties.put(GEM_AUTHOR_EMAIL, gemAuthorEmail);
        if (additionalProperties.containsKey(GEM_HOMEPAGE)) {
            setGemHomepage((String) additionalProperties.get(GEM_HOMEPAGE));
        }
        additionalProperties.put(GEM_HOMEPAGE, gemHomepage);
        if (additionalProperties.containsKey(GEM_SUMMARY)) {
            setGemSummary((String) additionalProperties.get(GEM_SUMMARY));
        }
        additionalProperties.put(GEM_SUMMARY, gemSummary);
        if (additionalProperties.containsKey(GEM_DESCRIPTION)) {
            setGemDescription((String) additionalProperties.get(GEM_DESCRIPTION));
        }
        additionalProperties.put(GEM_DESCRIPTION, gemDescription);
        if (additionalProperties.containsKey(GEM_LICENSE)) {
            setGemLicense((String) additionalProperties.get(GEM_LICENSE));
        }
        additionalProperties.put(GEM_LICENSE, gemLicense);
        // explicit boolean: jmustache treats an empty string section as truthy, so guard the
        // api namespace `module` wrapper on this instead of on {{#apiNamespace}}.
        additionalProperties.put("apiNamespacePresent", apiNamespace != null && !apiNamespace.isEmpty());
        // api.mustache renders the class body from a single column-0 partial (api_operations)
        // and re-indents it via these lambdas so the body sits at the right depth in BOTH module
        // shapes: 4 spaces when the `module <apiNamespace>` wrapper is present (moduleName + Api +
        // class), 2 spaces when it is absent (single `module <moduleName>` + class, the nested
        // moduleName case). skipEmptyLines=true keeps blank separator lines free of the trailing
        // whitespace RuboCop's Layout/TrailingWhitespace would otherwise flag.
        additionalProperties.put("indent2", new IndentedLambda(2, " ", false, true));
        additionalProperties.put("indent4", new IndentedLambda(4, " ", false, true));
        // Nested moduleName support (e.g. "Dolibarr::Api"): the generated files open
        // `module Dolibarr::Api` directly, which raises NameError unless the parent
        // `Dolibarr` already exists. Expose the cumulative parent prefixes so gem.rb /
        // the gemspec can pre-define them, and flag the nested case so those templates
        // switch to `Zeitwerk::Loader.new` + `push_dir(namespace:)` (for_gem can't target
        // a nested namespace). Single-level modules keep the exact prior output.
        String[] moduleParts = moduleName.split("::");
        boolean moduleNameNested = moduleParts.length > 1;
        additionalProperties.put("moduleNameNested", moduleNameNested);
        if (moduleNameNested) {
            List<String> parents = new ArrayList<>();
            StringBuilder acc = new StringBuilder();
            for (int i = 0; i < moduleParts.length - 1; i++) {
                if (i > 0) acc.append("::");
                acc.append(moduleParts[i]);
                parents.add(acc.toString());
            }
            additionalProperties.put("moduleNameParents", parents);
        }
        // LICENSE.mustache emits the Unlicense text by default; flag MIT so it can render
        // the MIT license body (and keep s.license in the gemspec consistent with the file).
        additionalProperties.put("isLicenseMIT", "MIT".equalsIgnoreCase(gemLicense));

        String gemFolder = libFolder + File.separator + gemName;
        supportingFiles.add(new SupportingFile("gem.mustache", libFolder, gemName + ".rb"));
        supportingFiles.add(new SupportingFile("client.mustache", gemFolder, "client.rb"));
        supportingFiles.add(new SupportingFile("connection.mustache", gemFolder, "connection.rb"));
        supportingFiles.add(new SupportingFile("configuration.mustache", gemFolder, "configuration.rb"));
        supportingFiles.add(new SupportingFile("response.mustache", gemFolder, "response.rb"));
        supportingFiles.add(new SupportingFile("api_error.mustache", gemFolder, "api_error.rb"));
        supportingFiles.add(new SupportingFile("query_params.mustache", gemFolder, "query_params.rb"));
        supportingFiles.add(new SupportingFile("serializable.mustache", gemFolder, "serializable.rb"));
        supportingFiles.add(new SupportingFile("validations.mustache", gemFolder, "validations.rb"));
        supportingFiles.add(new SupportingFile("polymorphism.mustache", gemFolder, "polymorphism.rb"));
        supportingFiles.add(new SupportingFile("version.mustache", gemFolder, "version.rb"));
        supportingFiles.add(new SupportingFile("gemspec.mustache", "", gemName + ".gemspec"));
        supportingFiles.add(new SupportingFile("Gemfile.mustache", "", "Gemfile"));
        supportingFiles.add(new SupportingFile("Rakefile.mustache", "", "Rakefile"));
        supportingFiles.add(new SupportingFile("README.mustache", "", "README.md"));
        supportingFiles.add(new SupportingFile("LICENSE.mustache", "", "LICENSE"));
        supportingFiles.add(new SupportingFile("rubocop.mustache", "", ".rubocop.yml"));
        supportingFiles.add(new SupportingFile("rspec.mustache", "", ".rspec"));
        supportingFiles.add(new SupportingFile("gitignore.mustache", "", ".gitignore"));
        supportingFiles.add(new SupportingFile("spec_helper.mustache", "spec", "spec_helper.rb"));
        supportingFiles.add(new SupportingFile("github-workflow.mustache", ".github/workflows", "ci.yml"));
        supportingFiles.add(new SupportingFile("bin_rspec.mustache", "bin", "rspec"));
        supportingFiles.add(new SupportingFile("bin_rubocop.mustache", "bin", "rubocop"));
    }

    public void setGemName(String gemName) {
        this.gemName = gemName;
    }

    public void setModuleName(String moduleName) {
        this.moduleName = moduleName;
    }

    public void setGemVersion(String v) {
        this.gemVersion = v;
    }

    public void setApiNamespace(String apiNamespace) {
        this.apiNamespace = apiNamespace;
    }

    public void setGemAuthor(String gemAuthor) {
        this.gemAuthor = gemAuthor;
    }

    public void setGemAuthorEmail(String gemAuthorEmail) {
        this.gemAuthorEmail = gemAuthorEmail;
    }

    public void setGemHomepage(String gemHomepage) {
        this.gemHomepage = gemHomepage;
    }

    public void setGemSummary(String gemSummary) {
        this.gemSummary = gemSummary;
    }

    public void setGemDescription(String gemDescription) {
        this.gemDescription = gemDescription;
    }

    public void setGemLicense(String gemLicense) {
        this.gemLicense = gemLicense;
    }

    public String generateModuleName(String gemName) {
        return camelize(gemName.replaceAll("[^\\w]+", "_"));
    }

    public String generateGemName(String moduleName) {
        return underscore(moduleName.replaceAll("[^\\w]+", ""));
    }

    @Override
    public String apiFileFolder() {
        return outputFolder + File.separator + libFolder + File.separator + gemName + File.separator + apiPackage.replace("/", File.separator);
    }

    @Override
    public String modelFileFolder() {
        return outputFolder + File.separator + libFolder + File.separator + gemName + File.separator + modelPackage.replace("/", File.separator);
    }

    @Override
    public String apiTestFileFolder() {
        return outputFolder + File.separator + "spec" + File.separator + apiPackage.replace("/", File.separator);
    }

    @Override
    public String modelTestFileFolder() {
        return outputFolder + File.separator + "spec" + File.separator + modelPackage.replace("/", File.separator);
    }

    @Override
    public CodegenType getTag() {
        return CodegenType.CLIENT;
    }

    @Override
    public String getName() {
        return "ruby-nextgen";
    }

    @Override
    public String getHelp() {
        return "Generates an idiomatic Ruby client library (Faraday, Zeitwerk, namespaced sub-clients).";
    }

    // Ruby method names cannot be empty or begin with a digit. Non-pathological names are
    // delegated unchanged to the parent (reserved-word handling + underscore), so existing
    // generated method names are untouched; only empty and digit-leading actions are renamed
    // (e.g. OVH price-plan segments like "2013v1_bhs1a_filer_hourly" -> "call_2013v1_...").
    @Override
    public String toOperationId(String operationId) {
        if (operationId == null || operationId.isEmpty()) {
            String renamed = "empty_method_name_" + emptyMethodNameCounter++;
            LOGGER.warn("ruby-nextgen: empty method name renamed to `{}`", renamed);
            return renamed;
        }
        if (operationId.matches("^\\d.*")) {
            String renamed = underscore("call_" + operationId);
            LOGGER.warn("ruby-nextgen: method name `{}` starts with a digit, renamed to `{}`", operationId, renamed);
            return renamed;
        }
        return super.toOperationId(operationId);
    }

    // AbstractRubyCodegen escapes a keyword-named identifier by PREPENDING "_" (module ->
    // _module). But these params are *used* in the method body, so a leading underscore
    // trips RuboCop's Lint/UnderscorePrefixedVariableName ("used variable with `_` prefix").
    // Append the underscore instead (module -> module_): the conventional keyword escape that
    // no cop flags. reservedWordsMappings still win, matching the parent's contract.
    @Override
    public String escapeReservedWord(String name) {
        if (this.reservedWordsMappings().containsKey(name)) {
            return this.reservedWordsMappings().get(name);
        }
        return name + "_";
    }

    @Override
    public String toModelName(String name) {
        String camelized = camelize(sanitizeName(name));
        if (RESERVED_MODEL_NAMES.contains(camelized) || isReservedWord(camelized.toLowerCase(Locale.ROOT))) {
            camelized = "Model" + camelized;
        }
        return shortenModelName(camelized);
    }

    // Shorten model names whose file form would overflow tar's per-component limit (see
    // MODEL_FILE_MAX). The head is trimmed until underscore(head + suffix) fits, and a stable
    // hash of the *full* name is appended so distinct long names never collide even when
    // their truncated heads coincide. This is the single source of truth for model naming --
    // toModelFilename derives the file from underscore(this), keeping Zeitwerk consistent.
    private String shortenModelName(String camelized) {
        if (underscore(camelized).length() <= MODEL_FILE_MAX) {
            return camelized;
        }
        // "H" keeps the suffix a clean camel segment (uppercase-led, underscores to one word).
        String suffix = "H" + fnv1a32Hex(camelized);
        String head = camelized;
        while (!head.isEmpty() && underscore(head + suffix).length() > MODEL_FILE_MAX) {
            head = head.substring(0, head.length() - 1);
        }
        String shortened = head + suffix;
        LOGGER.warn("ruby-nextgen: model name too long for tar, shortened `{}` -> `{}`", camelized, shortened);
        return shortened;
    }

    // Deterministic 32-bit FNV-1a hash rendered as 8 lowercase hex chars. Used only to
    // disambiguate truncated model names; no cryptographic properties are required.
    private static String fnv1a32Hex(String s) {
        int h = 0x811c9dc5;
        for (int i = 0; i < s.length(); i++) {
            h ^= s.charAt(i);
            h *= 0x01000193;
        }
        return String.format(Locale.ROOT, "%08x", h);
    }

    // DefaultCodegen prefixes a leading-digit enum value with "_", producing illegal Ruby
    // constants (_1.._9 are reserved numbered block parameters in Ruby 3.0+). Mirror the
    // stock ruby generator instead: a letter prefix keeps every constant legal.
    @Override
    public String toEnumVarName(String name, String datatype) {
        if (enumNameMapping.containsKey(name)) {
            return enumNameMapping.get(name);
        }
        if (name.isEmpty()) {
            return "EMPTY";
        }
        if ("Integer".equals(datatype) || "Float".equals(datatype)) {
            String varName = name
                    .replace("-", "MINUS_")
                    .replace("+", "PLUS_")
                    .replace(".", "_DOT_")
                    .toUpperCase(Locale.ROOT);
            return varName.matches("^\\d.*") ? NUMERIC_ENUM_PREFIX + varName : varName;
        }
        // Standard case (mirrors the stock ruby generator): upcase the underscored value.
        // Keeps meaningful separators intact -- "average_vector" -> "AVERAGE_VECTOR",
        // "best-score" -> "BEST_SCORE".
        String enumName = sanitizeName(underscore(name).toUpperCase(Locale.ROOT))
                .replaceFirst("^_+", "")
                .replaceFirst("_+$", "");
        if (enumName.isEmpty()) {
            // Purely-symbolic values (telephony IVR keys "#"/"*", comparison operators, ...)
            // sanitize to nothing. Translate each symbol to its word name (e.g. "#" -> "Hash",
            // "*" -> "Star") so the constant is legal AND meaningful.
            String translated = org.openapitools.codegen.utils.StringUtils
                    .escape(name, specialCharReplacements, null, null);
            enumName = sanitizeName(underscore(translated).toUpperCase(Locale.ROOT))
                    .replaceFirst("^_+", "")
                    .replaceFirst("_+$", "");
        }
        if (enumName.isEmpty()) {
            // Nothing survived even word-translation -> deterministic, collision-free fallback.
            enumName = "VALUE_" + fnv1a32Hex(name).toUpperCase(Locale.ROOT);
        }
        return enumName.matches("^\\d.*") ? NUMERIC_ENUM_PREFIX + enumName : enumName;
    }

    @Override
    public String toModelFilename(String name) {
        return underscore(toModelName(name));
    }

    @Override
    public String toModelTestFilename(String name) {
        return toModelFilename(name) + "_spec";
    }

    @Override
    public String toApiTestFilename(String name) {
        return toApiFilename(name) + "_spec";
    }

    @Override
    public String toApiFilename(String name) {
        String[] parts = name.split("/");
        List<String> out = new ArrayList<>();
        for (String p : parts) out.add(underscore(p.replace('-', '_')));
        // Join with '/' (not File.separator): the api sub-path must be identical on all
        // platforms so generated output and the FILES manifest match on Windows too.
        return String.join("/", out);
    }

    @Override
    public String toApiName(String name) {
        // HYBRID NAMESPACING (design spec decision #13, mirrors CrystalClientCodegen):
        // this produces the COMPACT resource leaf ("dcim/cable-terminations" ->
        // "Dcim::CableTerminations"). The api.mustache template nests moduleName + the
        // `Api` wrapper as `module` blocks, then declares `class <this>` compact.
        // Unlike Crystal, we deliberately do NOT prefix the api-namespace wrapper here
        // (Crystal prefixes then strips via x-cr-api-inner-class) -- keep this split.
        // The `Api` wrapper itself is templated via the `apiNamespace` CliOption (default
        // "Api", empty disables it) and applied purely in api.mustache; see API_NAMESPACE.
        String[] parts = name.split("/");
        List<String> out = new ArrayList<>();
        for (String p : parts) out.add(camelize(p.replace('-', '_')));
        return String.join("::", out);
    }

    @Override
    public String toEnumValue(String value, String datatype) {
        if ("Integer".equals(datatype) || "Float".equals(datatype)) {
            return value;
        }
        return "'" + escapeText(value).replace("'", "\\'") + "'";
    }

    // DefaultCodegen#getSchemaType returns the raw OAI type (e.g. "number", "integer") for
    // top-level (model-level) enum schemas, whereas CodegenProperty#dataType goes through
    // getTypeDeclaration/typeMapping and already yields "Integer"/"Float". Without this
    // override, model-level numeric enums (e.g. a schema whose type is `number`/`integer` with
    // an `enum:` list) would never match the toEnumValue check above and would stay quoted.
    // Mirrors RubyClientCodegen.getSchemaType.
    @Override
    public String getSchemaType(Schema schema) {
        String openAPIType = super.getSchemaType(schema);
        String type;
        if (typeMapping.containsKey(openAPIType)) {
            type = typeMapping.get(openAPIType);
            if (languageSpecificPrimitives.contains(type)) {
                return type;
            }
        } else {
            type = openAPIType;
        }
        if (type == null) {
            return null;
        }
        return toModelName(type);
    }

    @Override
    public void preprocessOpenAPI(OpenAPI openAPI) {
        super.preprocessOpenAPI(openAPI);
        Set<String> paths = openAPI.getPaths() == null
                ? Collections.emptySet() : openAPI.getPaths().keySet();
        this.resourceSegments = RubyApiRouting.resourceSegments(paths);
        this.apiBasePrefix = additionalProperties.containsKey("apiBasePath")
                ? stripSlashes((String) additionalProperties.get("apiBasePath"))
                : RubyApiRouting.commonBasePrefix(paths);
        rubyNamespacesByRoute.clear();
        additionalProperties.remove("rbNamespaces");
    }

    private static String stripSlashes(String s) {
        return s == null ? "" : s.replaceAll("^/+", "").replaceAll("/+$", "");
    }

    @SuppressWarnings("unchecked")
    private Map<String, Object> registerRubyRoute(RubyApiRouting.Route route) {
        Map<String, Object> namespace = rubyNamespacesByRoute.computeIfAbsent(route.namespace, key -> {
            Map<String, Object> data = new LinkedHashMap<>();
            String base = underscore(sanitizeName(key.replace('-', '_')));
            data.put("routeName", key);
            data.put("name", base);
            data.put("accessor", safeAccessorName(base));
            data.put("className", toApiName(key));
            data.put("resources", new ArrayList<Map<String, Object>>());
            return data;
        });
        if (route.resource != null) {
            List<Map<String, Object>> resources = (List<Map<String, Object>>) namespace.get("resources");
            boolean registered = resources.stream()
                    .anyMatch(resource -> route.resource.equals(resource.get("routeName")));
            if (!registered) {
                Map<String, Object> resource = new LinkedHashMap<>();
                String name = underscore(sanitizeName(route.resource.replace('-', '_')));
                resource.put("routeName", route.resource);
                resource.put("name", name);
                // Direct-operation names are reconciled from the final operation list below.
                resource.put("accessor", safeResourceAccessorName(name, Collections.emptySet()));
                resource.put("className", toApiName(route.namespace + "/" + route.resource));
                resources.add(resource);
                resources.sort(Comparator.comparing(item -> (String) item.get("routeName")));
            }
        }
        return namespace;
    }

    private Map<String, Object> findRubyNamespace(String routeName) {
        if (routeName == null) {
            return null;
        }
        for (Map<String, Object> namespace : rubyNamespacesByRoute.values()) {
            if (routeName.equals(namespace.get("routeName"))) {
                return namespace;
            }
        }
        return null;
    }

    private Map<String, Object> findRubyNamespaceByClassName(String className) {
        if (className == null) {
            return null;
        }
        for (Map<String, Object> namespace : rubyNamespacesByRoute.values()) {
            if (className.equals(namespace.get("className"))) {
                return namespace;
            }
        }
        return null;
    }

    @Override
    public void addOperationToGroup(String tag, String resourcePath, Operation operation,
                                    CodegenOperation co, Map<String, List<CodegenOperation>> operations) {
        RubyApiRouting.Route r = RubyApiRouting.route(
                co.path, co.httpMethod, co.operationId, resourceSegments, apiBasePrefix);
        String groupKey = r.resource == null ? r.namespace : r.namespace + "/" + r.resource;
        registerRubyRoute(r);
        co.operationId = toOperationId(r.action);
        co.vendorExtensions.put("x-rb-namespace", r.namespace);
        if (r.resource != null) co.vendorExtensions.put("x-rb-resource", r.resource);
        co.baseName = groupKey;
        if (r.resource != null) {
            // Keep an empty namespace operation group so DefaultGenerator still renders the
            // namespace file. The empty group is intentional: a synthetic CodegenOperation
            // would flow through operation post-processing and API templates as a fake method.
            operations.computeIfAbsent(r.namespace, k -> new ArrayList<>());
        }
        List<CodegenOperation> opList = operations.computeIfAbsent(groupKey, k -> new ArrayList<>());
        // An operation carrying multiple tags is delivered once per tag; because we group by
        // PATH (not by tag), those extra deliveries would emit duplicate methods (a single
        // GET .../cluster becoming both `cluster` and `cluster_get`). A path+verb pair is
        // unique in an OpenAPI document, so if it is already present this is a re-delivery --
        // skip it.
        for (CodegenOperation existing : opList) {
            if (existing.path.equals(co.path) && existing.httpMethod.equals(co.httpMethod)) {
                return;
            }
        }
        // operationId uniqueness within the group (verb suffix on collision);
        // re-scan after each mutation so 2+ prior collisions are handled correctly.
        String unique = co.operationId;
        int counter = 0;
        boolean clash = uniqueClash(opList, unique);
        while (clash) {
            unique = co.operationId + "_" + co.httpMethod.toLowerCase(Locale.ROOT)
                    + (counter == 0 ? "" : "_" + counter);
            counter++;
            clash = uniqueClash(opList, unique);
        }
        if (!unique.equals(co.operationId)) {
            LOGGER.warn("ruby-nextgen: action collision, renamed `{}` -> `{}`", co.operationId, unique);
            co.operationId = unique;
        }
        opList.add(co);
    }

    /**
     * Returns true if any operation in {@code opList} already uses {@code candidate} as its operationId.
     */
    private static boolean uniqueClash(List<CodegenOperation> opList, String candidate) {
        for (CodegenOperation op : opList) {
            if (op.operationId.equals(candidate)) return true;
        }
        return false;
    }

    // Zeitwerk's default Inflector#camelize, reproduced to detect divergence:
    // basename.split('_').map { seg -> Character.toUpperCase(seg[0]) + seg.substring(1) }.join
    // Segments are already lowercase in file names, so acronyms lose their casing here.
    private static String zeitwerkCamelize(String filename) {
        StringBuilder b = new StringBuilder();
        for (String seg : filename.split("_")) {
            if (seg.isEmpty()) continue;
            b.append(Character.toUpperCase(seg.charAt(0))).append(seg.substring(1));
        }
        return b.toString();
    }

    // Last "::"-separated component of a (possibly qualified) constant name -- the leaf that
    // Zeitwerk resolves from a single file/dir basename. "DedicatedCloud::TwoFAWhitelist" ->
    // "TwoFAWhitelist"; a bare "Config" is returned unchanged.
    private static String lastConstantSegment(String className) {
        int i = className.lastIndexOf("::");
        return i < 0 ? className : className.substring(i + 2);
    }

    // A namespace accessor that would collide with the Client's own methods is suffixed
    // (e.g. a namespace named "connection" -> `client.connection_api`) so the real
    // configuration/connection accessors keep working.
    private static String safeAccessorName(String name) {
        return RESERVED_ACCESSOR_NAMES.contains(name) ? name + "_api" : name;
    }

    @SuppressWarnings("unchecked")
    private static void updateResourceAccessors(Map<String, Object> namespace, Set<String> reservedNames) {
        List<Map<String, Object>> resources = (List<Map<String, Object>>) namespace.get("resources");
        if (resources == null) {
            return;
        }
        for (Map<String, Object> resource : resources) {
            String name = (String) resource.get("name");
            resource.put("accessor", safeResourceAccessorName(name, reservedNames));
        }
    }

    // Resource methods live on the namespace class beside its constructor and any direct
    // operations. Rename a resource accessor deterministically when either would collide.
    private static String safeResourceAccessorName(String name, Set<String> reservedNames) {
        String candidate = safeAccessorName(name);
        while (reservedNames.contains(candidate)) {
            candidate += "_api";
        }
        return candidate;
    }

    @Override
    @SuppressWarnings("unchecked")
    public Map<String, Object> postProcessSupportingFileData(Map<String, Object> objs) {
        // Limit accessors and inflections to API groups that survived generator filtering
        // (for example --global-property apis=pet).
        List<Map<String, Object>> nsList = generatedRubyNamespaces(objs);
        additionalProperties.put("rbNamespaces", nsList);
        objs.put("rbNamespaces", nsList);

        // Zeitwerk inflections: for every autoloaded file whose constant name does not match
        // what the default inflector would camelize from the file name (acronyms like HTTP,
        // IP, API, URL, FA, ...), register an explicit exception on the loader. This covers
        // BOTH models (models/http_config.rb -> HTTPConfig) AND API resource/namespace classes
        // (api/dedicated_cloud/two_fa_whitelist.rb -> DedicatedCloud::TwoFAWhitelist). Emitting
        // an extra inflection is harmless (it just re-asserts the default); OMITTING one breaks
        // autoloading -- so when in doubt, emit. Keyed by file basename and thus GLOBAL to the
        // loader: if two files in different dirs shared a basename with divergent constants the
        // last would win, but generated names are specific enough that this cannot occur.
        Map<String, String> fileToConstant = new LinkedHashMap<>(modelFileToClass);
        // API namespace directories (dir basename -> namespace module) and their resource
        // files (file basename -> leaf class). className is qualified (A::B); Zeitwerk keys on
        // the single path segment, so only the last "::" component matters per basename.
        for (Map<String, Object> ns : nsList) {
            fileToConstant.putIfAbsent((String) ns.get("name"), lastConstantSegment((String) ns.get("className")));
            List<Map<String, Object>> resources = (List<Map<String, Object>>) ns.get("resources");
            for (Map<String, Object> res : resources) {
                fileToConstant.putIfAbsent((String) res.get("name"), lastConstantSegment((String) res.get("className")));
            }
        }
        List<Map<String, String>> inflections = new ArrayList<>();
        for (Map.Entry<String, String> e : fileToConstant.entrySet()) {
            String file = e.getKey();
            String klass = e.getValue();
            if (!klass.equals(zeitwerkCamelize(file))) {
                Map<String, String> inflection = new LinkedHashMap<>();
                inflection.put("key", file);
                inflection.put("value", klass);
                inflections.add(inflection);
            }
        }
        additionalProperties.put("zeitwerkInflections", inflections);
        objs.put("zeitwerkInflections", inflections);
        return objs;
    }

    @SuppressWarnings("unchecked")
    private List<Map<String, Object>> generatedRubyNamespaces(Map<String, Object> objs) {
        Set<String> generatedClassNames = new HashSet<>();
        Object apiInfoValue = objs.get("apiInfo");
        if (apiInfoValue instanceof ApiInfoMap) {
            List<OperationsMap> apis = ((ApiInfoMap) apiInfoValue).getApis();
            if (apis != null) {
                for (OperationsMap api : apis) {
                    OperationMap operations = api.getOperations();
                    if (operations != null && operations.getClassname() != null) {
                        generatedClassNames.add(operations.getClassname());
                    }
                }
            }
        }

        List<Map<String, Object>> result = new ArrayList<>();
        for (Map<String, Object> namespace : rubyNamespacesByRoute.values()) {
            List<Map<String, Object>> resources = (List<Map<String, Object>>) namespace.get("resources");
            List<Map<String, Object>> generatedResources = new ArrayList<>();
            for (Map<String, Object> resource : resources) {
                if (generatedClassNames.contains(resource.get("className"))) {
                    generatedResources.add(resource);
                }
            }
            if (!generatedClassNames.contains(namespace.get("className")) && generatedResources.isEmpty()) {
                continue;
            }
            Map<String, Object> generatedNamespace = new LinkedHashMap<>(namespace);
            generatedNamespace.put("resources", generatedResources);
            result.add(generatedNamespace);
        }
        return result;
    }

    @Override
    protected void addAdditionPropertiesToCodeGenModel(CodegenModel model, Schema schema) {
        super.addAdditionPropertiesToCodeGenModel(model, schema);
        // Extra keys live in additional_properties. Inheriting Hash would give the
        // model a second, empty store that nested serialization would read instead.
        if ("Hash".equals(model.parent)) {
            model.parent = null;
        }
    }

    @Override
    public ModelsMap postProcessModels(ModelsMap objs) {
        objs = postProcessModelsEnum(objs);
        for (ModelMap mo : objs.getModels()) {
            CodegenModel cm = mo.getModel();
            // Record file basename -> class name so postProcessSupportingFileData can emit
            // Zeitwerk inflections for acronym names (e.g. http_config.rb -> HTTPConfig).
            modelFileToClass.put(cm.classFilename, cm.classname);
            for (CodegenProperty prop : cm.vars) {
                boolean validated = prop.isEnum || prop.hasValidation || prop.required;
                prop.vendorExtensions.put("x-rb-validated", validated);
                // Schema `default` is deliberately NOT materialized into the constructor.
                // from_hash bypasses initialize (allocate), so materializing would only ever
                // fire on client-built request objects: on optional fields it force-sends the
                // default and overrides the server's own default (to_hash omits nil optionals
                // precisely to let the server decide), and on required fields it is inert since
                // the caller must always supply the value. The default stays documentation-only.
            }
            if (cm.discriminator != null) {
                cm.vendorExtensions.put("x-rb-discriminator-prop", cm.discriminator.getPropertyBaseName());
                // Templates iterating `{{#discriminator}}` switch the mustache context to the
                // CodegenDiscriminator instance, which carries its own (normally empty)
                // vendorExtensions map; that shadows the model's map and breaks fallback
                // lookups. Mirror the extension onto the discriminator itself so
                // `{{vendorExtensions.x-rb-discriminator-prop}}` resolves inside that section too.
                cm.discriminator.getVendorExtensions().put("x-rb-discriminator-prop", cm.discriminator.getPropertyBaseName());
            }
            // Models that permit additionalProperties (either a typed map --
            // additionalPropertiesType set -- or a bare `additionalProperties: true`/free-form
            // object -- isAdditionalPropertiesTrue) get an overflow store so unknown JSON keys
            // round-trip through from_hash/to_hash instead of being silently dropped. Gated so
            // models without additionalProperties are byte-for-byte unchanged.
            if (cm.getAdditionalPropertiesType() != null || cm.isAdditionalPropertiesTrue) {
                cm.vendorExtensions.put("x-rb-additional-properties", true);
            }
        }
        return objs;
    }

    @Override
    public OperationsMap postProcessOperationsWithModels(OperationsMap objs, List<ModelMap> allModels) {
        objs = super.postProcessOperationsWithModels(objs, allModels);
        OperationMap ops = objs.getOperations();
        List<CodegenOperation> operationList = ops == null || ops.getOperation() == null
                ? Collections.emptyList() : ops.getOperation();
        if (ops != null) {
            Map<String, Object> namespace = findRubyNamespaceByClassName(ops.getClassname());
            if (namespace != null) {
                boolean namespaceOnly = operationList.isEmpty();
                if (namespaceOnly) {
                    updateResourceAccessors(namespace, Collections.emptySet());
                    ops.put("rbNamespaceOnly", true);
                    ops.put("rbNamespaceClassName", namespace.get("className"));
                    ops.put("rbNamespaceResources", namespace.get("resources"));
                    ops.put("rbNamespaceAccessor", namespace.get("accessor"));
                } else {
                    Set<String> directOperationNames = new HashSet<>();
                    for (CodegenOperation operation : operationList) {
                        directOperationNames.add(operation.operationId);
                    }
                    updateResourceAccessors(namespace, directOperationNames);
                    ops.put("rbNamespaceHasDirectOperations", true);
                    ops.put("rbNamespaceResources", namespace.get("resources"));
                    ops.put("rbNamespaceAccessor", namespace.get("accessor"));
                }
            }
        }
        Set<String> objectModelNames = objectModelNames(allModels);
        for (CodegenOperation co : operationList) {
            String rt;
            if (co.returnBaseType == null) {
                rt = "nil";
            } else {
                // returnBaseType is the raw OAS type for primitives (e.g. "integer") but the
                // already-mapped Ruby class name for models (e.g. "Pet"); run it through
                // typeMapping so primitive returns render as `Integer`/`String`/etc.
                String mapped = typeMapping().getOrDefault(co.returnBaseType, co.returnBaseType);
                // Primitives are top-level Ruby core classes (Integer, String, ...) and must
                // NOT be module-qualified; only generated model classes live under moduleName.
                // languageSpecificPrimitives (Boolean, Integer, Float, String, ...) and Object are
                // not Ruby constants Connection#deserialize can dispatch on -- Boolean in
                // particular is not a real Ruby class/module and referencing it bare raises
                // NameError before the HTTP call is even made. Connection#deserialize returns the
                // parsed JSON unchanged when `type` is nil, which is the correct behavior for all
                // of these, so emit `nil` instead of a bare/qualified primitive class reference.
                boolean isPrimitive = languageSpecificPrimitives().contains(mapped) || "Object".equals(mapped);
                // Generated models/enums/oneOf-anyOf wrappers live under `<moduleName>::Models::`
                // (see model.mustache). The return type must include the Models:: segment, otherwise
                // the bare `<moduleName>::<Model>` reference raises NameError the first time an
                // operation is actually invoked (api specs only check reachability, so this stays
                // latent until a real call).
                String baseType = (moduleName == null || isPrimitive) ? mapped : moduleName + "::Models::" + mapped;
                // Connection#deserialize only special-cases Array (`type.is_a?(Array)`); everything
                // else (scalars, maps) is passed through as a bare class reference.
                if (isPrimitive) {
                    // primitive (or array-of-primitive/map-of-primitive): pass the data through
                    // unchanged rather than referencing an undefined/non-dispatchable Ruby type.
                    rt = "nil";
                } else if (co.isMap) {
                    // typed map-of-model deserialization not yet supported; pass through as Hash
                    rt = "nil";
                } else {
                    rt = co.isArray ? "[" + baseType + "]" : baseType;
                }
            }
            co.vendorExtensions.put("x-rb-return-type", rt);
            // Whether any parameter is required, so api.mustache can emit the required-nil
            // guard block followed by a single blank line (and omit both when there are none).
            boolean hasRequired = co.allParams.stream().anyMatch(p -> p.required);
            co.vendorExtensions.put("x-rb-has-required-params", hasRequired);
            // A JSON-content, object or delimited-array query parameter contributes zero, one or
            // several query entries depending on its content type or style/explode, so it cannot
            // be a fixed `'name' => value` pair. As soon as an operation has one, api_operations.mustache
            // merges one Hash per parameter (x-rb-query-expr); otherwise it keeps the plain
            // Hash literal.
            boolean hasSerializedQuery = false;
            for (CodegenParameter p : co.queryParams) {
                String expression = jsonQueryExpression(p);
                if (expression == null) {
                    expression = objectQueryExpression(p, objectModelNames);
                }
                if (expression == null) {
                    expression = arrayQueryExpression(p);
                }
                hasSerializedQuery |= expression != null;
                p.vendorExtensions.put(
                        "x-rb-query-expr",
                        expression != null
                                ? expression
                                : "{ " + rubyString(p.baseName) + " => " + p.paramName + " }.compact");
            }
            co.vendorExtensions.put("x-rb-has-serialized-query", hasSerializedQuery);
        }
        return objs;
    }

    // application/json, or any structured-syntax JSON subtype (RFC 6839 `+json`), with or
    // without media type parameters.
    private static final Pattern JSON_CONTENT_TYPE =
            Pattern.compile("(?i)application/([^;]*\\+)?json\\s*(;.*)?");

    /**
     * Single-quoted Ruby literal for a string coming from the document.
     *
     * @param value the raw string
     * @return the literal, quotes included
     */
    private static String rubyString(String value) {
        return "'" + value.replace("\\", "\\\\").replace("'", "\\'") + "'";
    }

    /**
     * Class names of the models generated as objects with properties. Enums and oneOf/anyOf
     * wrappers are models too, but their values can be scalars (an anyOf of an integer and an
     * enum, say), so they must not be serialized as objects. Neither must an allOf wrapper
     * that brings no property of its own, since it may wrap one of those.
     *
     * @param allModels every model of the document
     * @return the class names of the object models
     */
    private static Set<String> objectModelNames(List<ModelMap> allModels) {
        Set<String> names = new HashSet<>();
        for (ModelMap mo : allModels) {
            CodegenModel cm = mo.getModel();
            boolean hasProperties =
                    !cm.allVars.isEmpty()
                            || cm.isAdditionalPropertiesTrue
                            || cm.getAdditionalProperties() != null;
            boolean isBareAllOfWrapper = !cm.allOf.isEmpty() && !hasProperties;
            if (!cm.isEnum && cm.oneOf.isEmpty() && cm.anyOf.isEmpty() && !isBareAllOfWrapper) {
                names.add(cm.classname);
            }
        }
        return names;
    }

    /**
     * Ruby expression serializing an object query parameter (a map or a model) according to its
     * style and explode, through the generated {@code QueryParams} module.
     *
     * @param p a query parameter
     * @param objectModelNames class names of the models generated as objects
     * @return the expression, or null when the parameter is not an object, is sent as JSON
     *     content, or uses a style that defines no object serialization
     */
    private String objectQueryExpression(CodegenParameter p, Set<String> objectModelNames) {
        boolean isObject = p.isMap || (p.isModel && objectModelNames.contains(p.dataType));
        if (!isObject || p.queryIsJsonMimeType) {
            return null;
        }
        String serializer;
        if (p.isDeepObject) {
            serializer = "deep_object";
        } else if (p.isFormStyle) {
            serializer = p.isExplode ? "explode" : "join";
        } else {
            return null;
        }
        return moduleName
                + "::QueryParams."
                + serializer
                + "("
                + rubyString(p.baseName)
                + ", "
                + p.paramName
                + ")";
    }

    /**
     * Ruby expression serializing an array query parameter whose style sends it as a single
     * delimited value ({@code form} with {@code explode: false}, {@code spaceDelimited},
     * {@code pipeDelimited}), through the generated {@code QueryParams} module. An exploded
     * array needs no expression: the client's query encoder repeats its name for each item.
     *
     * @param p a query parameter
     * @return the expression, or null when the parameter is not an array, is sent as JSON
     *     content, or is exploded
     */
    private String arrayQueryExpression(CodegenParameter p) {
        if (!p.isArray || p.queryIsJsonMimeType || p.isExplode) {
            return null;
        }
        String delimiter;
        if (p.isSpaceDelimited) {
            delimiter = " ";
        } else if (p.isPipeDelimited) {
            delimiter = "|";
        } else if (p.isFormStyle) {
            delimiter = ",";
        } else {
            return null;
        }
        return moduleName
                + "::QueryParams.delimited("
                + rubyString(p.baseName)
                + ", "
                + p.paramName
                + ", "
                + rubyString(delimiter)
                + ")";
    }

    /**
     * Ruby expression serializing a query parameter declared with {@code content:
     * application/json}, or a structured-syntax JSON media type such as
     * {@code application/vnd.example+json}, through the generated {@code QueryParams} module:
     * the whole value is sent as one JSON-encoded entry.
     *
     * @param p a query parameter
     * @return the expression, or null when the parameter is not sent as JSON content
     */
    private String jsonQueryExpression(CodegenParameter p) {
        // DefaultCodegen#isJsonMimeType only matches application/json itself.
        boolean json = p.queryIsJsonMimeType
                || (p.contentType != null && JSON_CONTENT_TYPE.matcher(p.contentType).matches());
        if (!json) {
            return null;
        }
        return moduleName + "::QueryParams.json(" + rubyString(p.baseName) + ", " + p.paramName + ")";
    }
}
