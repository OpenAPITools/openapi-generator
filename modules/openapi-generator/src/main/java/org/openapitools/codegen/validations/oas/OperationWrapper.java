package org.openapitools.codegen.validations.oas;

import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.Operation;
import io.swagger.v3.oas.models.PathItem;
import lombok.Getter;

/**
 * Encapsulates an operation with its HTTP Method. In OAS, the {@link PathItem} structure contains more than what we'd
 * want to evaluate for operation-only checks.
 */
public class OperationWrapper {
    OpenAPI specification;
    /**
     * -- GETTER --
     * Gets the operation associated with the http method
     *
     * @return An operation instance
     */
    @Getter private Operation operation;
    /**
     * -- GETTER --
     * Gets the http method associated with the operation, or {@code null}
     * when the wire method name has no {@link PathItem.HttpMethod} constant
     * (an OpenAPI 3.2 method such as {@code QUERY}, or a name declared by an
     * {@code additionalOperations} member)
     *
     * @return The http method
     */
    @Getter private PathItem.HttpMethod httpMethod;
    /**
     * -- GETTER --
     * Gets the wire method name associated with the operation as declared —
     * the {@link PathItem.HttpMethod} name for the fixed fields, the
     * verbatim restored key for OpenAPI 3.2 methods.
     *
     * @return The wire method name
     */
    @Getter private String httpMethodName;

    /**
     * Constructs a new instance of {@link OperationWrapper}
     *
     * @param operation  The operation instances to wrap
     * @param httpMethod The http method to wrap
     */
    OperationWrapper(OpenAPI specification, Operation operation, PathItem.HttpMethod httpMethod) {
        this(specification, operation, httpMethod.name());
    }

    /**
     * Constructs a new instance of {@link OperationWrapper} from a wire
     * method name. The name resolves to the {@link PathItem.HttpMethod}
     * constant of the same spelling; a differently cased name or a name
     * without a constant (an OpenAPI 3.2 method restored by the
     * compatibility loader) leaves {@link #getHttpMethod()} {@code null}
     * while {@link #getHttpMethodName()} still reports the declared name.
     *
     * @param operation  The operation instances to wrap
     * @param httpMethod The wire method name to wrap
     */
    OperationWrapper(OpenAPI specification, Operation operation, String httpMethod) {
        this.specification = specification;
        this.operation = operation;
        this.httpMethodName = httpMethod;
        PathItem.HttpMethod method = null;
        if (httpMethod != null) {
            try {
                // wire method names are case-sensitive, so only the exact
                // enum spelling resolves: an additionalOperations key like
                // "get" is a distinct wire method, not the fixed GET field
                method = PathItem.HttpMethod.valueOf(httpMethod);
            } catch (IllegalArgumentException ignored) {
                // a wire method name without an enum constant
            }
        }
        this.httpMethod = method;
    }


    /**
     * Returns the OpenAPI specification.
     *
     * @return The OpenAPI specification.
     */
    public OpenAPI getOpenAPI() {
        return specification;
    }
}
