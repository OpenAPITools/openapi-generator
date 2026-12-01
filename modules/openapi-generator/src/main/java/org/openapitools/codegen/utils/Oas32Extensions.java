package org.openapitools.codegen.utils;

import io.swagger.v3.core.util.Json31;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.PathItem;
import io.swagger.v3.oas.models.parameters.Parameter;

import java.lang.ref.Reference;
import java.lang.ref.ReferenceQueue;
import java.lang.ref.WeakReference;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Accessor for the OpenAPI 3.2 members that
 * {@link org.openapitools.codegen.config.Oas32CompatSpecLoader} moves to
 * {@code x-oas32-*} specification extensions while reading a 3.2 document with
 * the released (3.1) swagger-parser. When swagger-core/swagger-parser ship
 * native 3.2 support, this accessor and the rewrite are the two places that
 * change (issue #25477).
 *
 * <p>Every read is gated on the document being an instance the
 * compatibility loader returned this JVM (see
 * {@link #markCompatDocument(OpenAPI)}): only those documents have their
 * {@code x-oas32-*} members interpreted. The mark is kept on the instance
 * — by identity, in a weak set — rather than in the document: a marker
 * extension would appear in generated output and differ per JVM, and any
 * marker a document could carry is forgeable — a plain 3.0/3.1 document
 * may legitimately use the same extension names (e.g.
 * {@code x-oas32-query: memo}), and its extensions must be passed through
 * untouched.
 */
public final class Oas32Extensions {

    /**
     * Root extension keeping the document's original {@code openapi}
     * value. Written by the loader only — an authored extension of the
     * same name is moved aside to {@code x-oas32-authored-openapi}, so a
     * present value is always the loader's record.
     */
    public static final String OPENAPI_VERSION_EXT = "x-oas32-openapi";
    /** Path-item extension holding the 3.2 {@code query} operation. */
    public static final String QUERY_OPERATION_EXT = "x-oas32-query";
    /** Path-item extension holding the 3.2 {@code additionalOperations} map. */
    public static final String ADDITIONAL_OPERATIONS_EXT = "x-oas32-additionalOperations";
    /**
     * Parameter extension keeping the original {@code in} value. Written
     * by the loader only — an authored extension of the same name is
     * moved aside to {@code x-oas32-authored-in}, so a present value is
     * always the loader's mark.
     */
    public static final String PARAMETER_IN_EXT = "x-oas32-in";
    /**
     * Marker placed on a {@link org.openapitools.codegen.CodegenParameter}'s
     * vendor extensions when the source parameter was {@code in: "querystring"}.
     */
    public static final String QUERYSTRING_PARAMETER_EXT = "x-oas32-querystring";
    /**
     * Marker placed on a {@link org.openapitools.codegen.CodegenOperation}'s
     * vendor extensions when the source operation was restored from a 3.2
     * member (the {@code query} method or an {@code additionalOperations}
     * entry). Its wire method name keeps the declared capitalization, and
     * wire method names are case-sensitive, so the REST-style predicates
     * on {@link org.openapitools.codegen.CodegenOperation} match it
     * exactly — unlike unmarked operations, which generators may rewrite
     * in any case (e.g. Erlang lowercases the method for its own output)
     * and which therefore keep master's case-insensitive classification.
     */
    public static final String DECLARED_METHOD_EXT = "x-oas32-declared-method";

    /**
     * The {@link OpenAPI} instances {@link #markCompatDocument} registered,
     * compared by identity and held weakly so a collected document releases
     * its slot. A plain {@link java.util.WeakHashMap} would compare keys by
     * {@code equals} (which the model implements), and an
     * {@link java.util.IdentityHashMap} would grow without bound.
     */
    private static final ReferenceQueue<OpenAPI> COMPAT_DOCS_QUEUE = new ReferenceQueue<>();
    private static final Set<CompatRef> COMPAT_DOCS =
            Collections.synchronizedSet(new HashSet<>());

    private Oas32Extensions() {
    }

    /**
     * A weak reference that compares by referent identity: two distinct
     * {@link OpenAPI} instances that happen to be {@code equals} are still
     * two different members of {@link #COMPAT_DOCS}, and a collected
     * document releases its slot through {@link #COMPAT_DOCS_QUEUE}.
     */
    private static final class CompatRef extends WeakReference<OpenAPI> {
        private final int hash;

        private CompatRef(OpenAPI referent) {
            super(referent, COMPAT_DOCS_QUEUE);
            hash = System.identityHashCode(referent);
        }

        @Override
        public int hashCode() {
            return hash;
        }

        @Override
        public boolean equals(Object other) {
            return other instanceof CompatRef
                    && get() != null && get() == ((CompatRef) other).get();
        }
    }

    private static void expungeCompatDocs() {
        for (Reference<? extends OpenAPI> ref = COMPAT_DOCS_QUEUE.poll();
                ref != null; ref = COMPAT_DOCS_QUEUE.poll()) {
            COMPAT_DOCS.remove(ref);
        }
    }

    /**
     * Registers {@code openAPI} as a document the 3.2 compatibility loader
     * produced: every {@code x-oas32-*} read in this class is gated on that
     * mark. Called by {@code Oas32CompatSpecLoader} once it has the parsed
     * instance; the mark lives on the instance, never in the document, so
     * nothing can leak into serialized output or be declared by an
     * authored file.
     */
    public static void markCompatDocument(OpenAPI openAPI) {
        if (openAPI != null) {
            expungeCompatDocs();
            COMPAT_DOCS.add(new CompatRef(openAPI));
        }
    }

    /**
     * Returns the operations a 3.2 path item carries in its
     * {@code x-oas32-query} / {@code x-oas32-additionalOperations} extensions,
     * keyed by HTTP method name ({@code QUERY} for the former, the map key
     * verbatim for the latter). The restored set is returned as declared —
     * including an {@code additionalOperations} entry naming a fixed method
     * (spec 3.2.1 forbids it, but a document can carry one): consumers that
     * must not process the same wire method twice (code generation) skip it,
     * while consumers operating on the declared operations (the FILTER
     * normalizer) can still see and mark it. Wire method names are
     * case-sensitive, so an {@code additionalOperations} key is a duplicate
     * only when it is the same name — {@code "QUERY"} beside the restored
     * QUERY operation keeps the member's operation via
     * {@link Map#putIfAbsent}; {@code "get"} or {@code "GeT"} are distinct
     * wire methods from the fixed {@code get} field's {@code "GET"} and are
     * all returned. Empty unless {@code openAPI} is a document read through
     * the 3.2 compatibility loader (see class javadoc).
     */
    public static Map<String, Operation> operations(OpenAPI openAPI, PathItem pathItem) {
        Map<String, Operation> operations = new LinkedHashMap<>();
        if (!isCompatDocument(openAPI) || pathItem == null) {
            return operations;
        }
        Map<String, Object> extensions = pathItem.getExtensions();
        if (extensions == null) {
            return operations;
        }
        Operation query = toOperation(extensions.get(QUERY_OPERATION_EXT),
                "path item member 'query'");
        if (query != null) {
            operations.put("QUERY", query);
            // a converted operation is written back so later reads return
            // the same instance — mutations by callers (e.g.
            // InlineModelResolver) must not be lost between calls
            if (!(extensions.get(QUERY_OPERATION_EXT) instanceof Operation)) {
                extensions.put(QUERY_OPERATION_EXT, query);
            }
        }
        Object additional = extensions.get(ADDITIONAL_OPERATIONS_EXT);
        if (additional instanceof Map) {
            ((Map<?, ?>) additional).forEach((method, operation) -> {
                Operation parsed = toOperation(operation,
                        "'additionalOperations' member '" + method + "'");
                if (method instanceof String && parsed != null) {
                    // putIfAbsent: a contradictory additionalOperations entry
                    // keyed "QUERY" must not replace the real query operation
                    operations.putIfAbsent((String) method, parsed);
                    // cache the converted operation back (see above)
                    if (!(operation instanceof Operation)) {
                        cacheConverted((Map<?, ?>) additional, (String) method, parsed);
                    }
                }
            });
        }
        return operations;
    }

    /**
     * Returns every operation a path item exposes, keyed by method name:
     * the fixed 3.1 HTTP methods first (in {@link PathItem#readOperationsMap()}
     * order, keyed by the enum name such as {@code "GET"}), then the 3.2
     * operations restored from the {@code x-oas32-*} extensions
     * ({@code "QUERY"}, then the {@code additionalOperations} keys). A
     * restored key equal to a fixed method's wire name (a {@code "GET"}
     * additionalOperations entry beside the fixed {@code get} field) is the
     * same wire method and is skipped — the fixed operation wins; the
     * verbatim set stays available through {@link #operations}. Wire method
     * names are case-sensitive, so keys that merely spell a fixed name in a
     * different case ({@code "get"}, {@code "GeT"}) are distinct wire
     * methods and are all returned. For a document that never went through
     * the compatibility loader the result is exactly the
     * {@code readOperationsMap()} enumeration under string keys — nothing
     * is added or reordered.
     */
    public static Map<String, Operation> allOperations(OpenAPI openAPI, PathItem pathItem) {
        Map<String, Operation> operations = new LinkedHashMap<>();
        if (pathItem == null) {
            return operations;
        }
        Map<PathItem.HttpMethod, Operation> fixed = pathItem.readOperationsMap();
        if (fixed != null) {
            fixed.forEach((method, operation) -> operations.put(method.name(), operation));
        }
        // the fixed methods win over a contradictory additionalOperations
        // key naming the same wire method ("GET" beside the fixed get
        // field): the duplicate stays visible through operations(), whose
        // verbatim view serves consumers inspecting the declared set
        Set<String> fixedNames = fixedMethodNames(pathItem);
        operations(openAPI, pathItem).forEach((method, operation) -> {
            if (!fixedNames.contains(method)) {
                operations.putIfAbsent(method, operation);
            }
        });
        return operations;
    }

    /**
     * Returns every operation a path item exposes as a list: the fixed 3.1
     * HTTP methods first in {@link PathItem#readOperations()} order, then
     * the 3.2 operations restored from the {@code x-oas32-*} extensions
     * ({@code QUERY}, then the {@code additionalOperations} values in
     * declaration order, except keys equal to a fixed method's wire name
     * — see {@link #allOperations}). For a document that
     * never went through the compatibility loader the result is the
     * {@code readOperations()} enumeration — nothing is added or
     * reordered. Use this variant wherever the replaced code iterated
     * {@code readOperations()}, whose order differs from {@link
     * PathItem#readOperationsMap}.
     */
    public static List<Operation> allOperationsList(OpenAPI openAPI, PathItem pathItem) {
        List<Operation> operations = new ArrayList<>();
        if (pathItem == null) {
            return operations;
        }
        List<Operation> fixed = pathItem.readOperations();
        if (fixed != null) {
            operations.addAll(fixed);
        }
        // same duplicate rule as allOperations: a restored key equal to a
        // fixed method's wire name is the same wire method and the fixed
        // operation wins
        Set<String> fixedNames = fixedMethodNames(pathItem);
        operations(openAPI, pathItem).forEach((method, operation) -> {
            if (!fixedNames.contains(method)) {
                operations.add(operation);
            }
        });
        return operations;
    }

    /**
     * The wire names of the HTTP methods a path item declares through its
     * fixed fields ({@code "GET"}, {@code "POST"}, ...). A restored 3.2
     * operation whose key equals one of these names names a wire method
     * the path item already defines — consumers that must not process the
     * same method twice skip it (the verbatim {@link #operations} view
     * keeps it for consumers inspecting the declared set). Wire method
     * names are case-sensitive, so a key that merely spells a fixed name
     * in a different case ({@code "get"} beside {@code "GET"}) is a
     * distinct method, not a duplicate. Empty for {@code null} or
     * fixed-operation-free items.
     */
    public static Set<String> fixedMethodNames(PathItem pathItem) {
        Map<PathItem.HttpMethod, Operation> fixed =
                pathItem == null ? null : pathItem.readOperationsMap();
        if (fixed == null) {
            return Collections.emptySet();
        }
        Set<String> names = new HashSet<>();
        fixed.keySet().forEach(method -> names.add(method.name()));
        return names;
    }

    /**
     * Whether the parsed document is in the shape the 3.2 compatibility
     * loader produces: its {@link #OPENAPI_VERSION_EXT} record holds a
     * {@code "3.2"} version string. Serializing such a document (a merged
     * or collapsed spec file) yields a 3.1 document rather than the input
     * document, which is why outputs refuse it; a plain document that
     * merely authors an {@code x-oas32-openapi} extension of another value
     * passes through.
     */
    public static boolean isCompatShaped(OpenAPI openAPI) {
        Map<String, Object> extensions = openAPI == null ? null : openAPI.getExtensions();
        Object versionRecord = extensions == null ? null : extensions.get(OPENAPI_VERSION_EXT);
        return versionRecord instanceof String
                && ("3.2".equals(versionRecord)
                        || ((String) versionRecord).startsWith("3.2."));
    }

    /**
     * Whether the parameter was declared {@code in: "querystring"} in the
     * source document (the loader keeps the original value in
     * {@link #PARAMETER_IN_EXT} after lowering {@code in} to {@code query}).
     * False unless {@code openAPI} is a document read through the 3.2
     * compatibility loader.
     */
    public static boolean isQueryStringParam(OpenAPI openAPI, Parameter parameter) {
        if (!isCompatDocument(openAPI)) {
            return false;
        }
        Map<String, Object> extensions = parameter.getExtensions();
        return extensions != null && "querystring".equals(extensions.get(PARAMETER_IN_EXT));
    }

    /**
     * Whether {@code openAPI} is an instance the 3.2 compatibility loader
     * returned (see {@link #markCompatDocument}). Checking instance
     * identity rather than a marker inside the document is what a plain
     * 3.0/3.1 document cannot forge — it may carry
     * {@code x-oas32-query: memo} but it is never the instance the loader
     * produced. ({@link #OPENAPI_VERSION_EXT} stays on the document as the
     * readable record of the original version, but gates nothing.)
     */
    private static boolean isCompatDocument(OpenAPI openAPI) {
        if (openAPI == null) {
            return false;
        }
        expungeCompatDocs();
        return COMPAT_DOCS.contains(new CompatRef(openAPI));
    }

    /**
     * Converts a loosely-typed extension value to {@link Operation}. A
     * malformed value fails {@code convertValue} with an {@link
     * IllegalArgumentException} that names neither the extension nor the
     * document location, so the failure is rethrown with {@code source}
     * naming the member the value was read from — the parsed model carries
     * no document position, which makes the member name the only usable
     * pointer back into the source file.
     */
    private static Operation toOperation(Object value, String source) {
        if (value == null) {
            return null;
        }
        if (value instanceof Operation) {
            return (Operation) value;
        }
        try {
            return Json31.mapper().convertValue(value, Operation.class);
        } catch (IllegalArgumentException e) {
            throw new IllegalArgumentException("the " + source
                    + " does not hold a valid Operation object: " + e.getMessage(), e);
        }
    }

    /**
     * Stores the converted {@link Operation} back into the loosely-typed
     * extension map it was read from, so every subsequent read sees the same
     * instance and caller mutations are not lost between calls.
     */
    @SuppressWarnings("unchecked")
    private static void cacheConverted(Map<?, ?> holder, String key, Operation parsed) {
        ((Map<String, Object>) holder).put(key, parsed);
    }
}
