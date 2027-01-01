package org.openapitools.codegen.utils;

import com.fasterxml.jackson.annotation.JsonInclude;
import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.databind.ObjectWriter;
import io.swagger.v3.core.util.Json;
import io.swagger.v3.oas.models.Components;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.examples.Example;
import io.swagger.v3.oas.models.media.Content;
import io.swagger.v3.oas.models.media.MediaType;
import io.swagger.v3.oas.models.media.Schema;
import io.swagger.v3.oas.models.parameters.RequestBody;
import io.swagger.v3.oas.models.responses.ApiResponse;
import org.apache.commons.text.StringEscapeUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.*;

import static org.openapitools.codegen.utils.OnceLogger.once;

public class ExamplesUtils {

    private static final Logger LOGGER = LoggerFactory.getLogger(ExamplesUtils.class);

    private static final String APPLICATION_JSON = "application/json";

    // Keep the OpenAPI date/time serializers and retain explicit nulls in example objects.
    private static final ObjectWriter EXAMPLE_WRITER = Json.mapper().copy()
            .setDefaultPropertyInclusion(JsonInclude.Include.ALWAYS).writer();

    /**
     * Return examples of API response.
     *
     * @param openAPI OpenAPI spec.
     * @param response ApiResponse of the operation
     * @return examples of API response
     */
    public static Map<String, Example> getExamplesFromResponse(OpenAPI openAPI, ApiResponse response) {
        ApiResponse result = ModelUtils.getReferencedApiResponse(openAPI, response);
        if (result == null) {
            return Collections.emptyMap();
        } else {
            return getExamplesFromContent(openAPI, result.getContent());
        }
    }

    /**
     * Returns the example object for a request body. Note that the current implementation only fetches the first example
     * found. If there are an {@code example} defined, then {@code examples} is not considered.
     * <p>
     * Only the first media type is considered.
     * @see ModelUtils#getSchemaFromRequestBody(RequestBody)
     * @see ModelUtils#getSchemaFromResponse(OpenAPI, ApiResponse)
     *
     * @param content The request body content
     * @return The first example found, or an empty optional if no example is found
     */
    public static Optional<Object> getContentExample(Content content) {
        if (content.size() > 1) {
            once(LOGGER).debug("Multiple MediaTypes found, using only the first one");
        }

        MediaType mediaType = content.values().iterator().next();
        if (mediaType.getExample() != null) {
            return Optional.of(mediaType.getExample());
        }

        if (mediaType.getExamples() != null && !mediaType.getExamples().isEmpty()) {
            Example example = mediaType.getExamples().values().iterator().next();
            if (example.getValue() != null) {
                return Optional.of(example.getValue());
            }
        }
        return Optional.empty();
    }

    private static Map<String, Example> getExamplesFromContent(OpenAPI openAPI, Content content) {
        if (content == null || content.isEmpty())
            return Collections.emptyMap();

        MediaType json = content.get(APPLICATION_JSON);
        if (json != null) {
            Map<String, Example> examples = getResponseExamples(openAPI, json);
            if (content.size() > 1 && !examples.isEmpty()) {
                once(LOGGER).info("More than one content media type found in response. Only response examples of the application/json will be taken for codegen.");
            }

            return examples;
        }

        if (content.values().stream().anyMatch(mediaType -> !getResponseExamples(openAPI, mediaType).isEmpty())) {
            once(LOGGER).info("Found one or more content media type(s) with examples in response, but none was application/json. Examples can currently only be generated for application/json media type.");
        }

        return Collections.emptyMap();
    }

    private static Map<String, Example> getResponseExamples(OpenAPI openAPI, MediaType mediaType) {
        // An example on the media type overrides any example on its schema.
        if (mediaType.getExamples() != null && !mediaType.getExamples().isEmpty()) {
            return mediaType.getExamples();
        }
        if (mediaType.getExample() != null || mediaType.getExampleSetFlag()) {
            return Collections.singletonMap("default", new Example().value(mediaType.getExample()));
        }

        Schema<?> schema = mediaType.getSchema();
        if (schema != null && schema.get$ref() != null && schema.getExample() == null) {
            schema = ModelUtils.getReferencedSchemaChain(openAPI, schema);
        }
        // ExampleGenerator also caches generated stub values on schemas, with the flag cleared.
        if (schema != null && schema.getExampleSetFlag() && schema.getExample() != null) {
            return Collections.singletonMap("default", new Example().value(schema.getExample()));
        }
        return Collections.emptyMap();
    }

    /**
     * Return actual examples objects of API response with values and processed from references (unaliased)
     *
     * @param openapi OpenAPI spec.
     * @param apiRespExamples examples of API response
     * @return unaliased examples of API response
     */
    public static List<Map<String, Object>> unaliasExamples(OpenAPI openapi, Map<String, Example> apiRespExamples) {
        Map<String, Example> definitions = Optional.ofNullable(openapi)
                .map(OpenAPI::getComponents)
                .map(Components::getExamples)
                .orElseGet(Collections::emptyMap);
        List<Map<String, Object>> result = new ArrayList<>();
        for (Map.Entry<String, Example> entry : apiRespExamples.entrySet()) {
            String name = entry.getKey();
            Example example = entry.getValue();
            if (example.get$ref() != null) {
                String ref = example.get$ref();
                name = ModelUtils.getSimpleRef(ref);
                example = name == null ? null : definitions.get(name);
                if (example == null) {
                    LOGGER.warn("Could not resolve response example {}", ref);
                    continue;
                }
            }

            try {
                Map<String, Object> exampleRepr = new LinkedHashMap<>();
                exampleRepr.put("exampleName", StringEscapeUtils.escapeJava(name));
                exampleRepr.put("exampleSummary", StringEscapeUtils.escapeJava(example.getSummary()));
                exampleRepr.put("exampleDescription", StringEscapeUtils.escapeJava(example.getDescription()));
                // Escape the serialized JSON, including its own backslashes, for the annotation string.
                exampleRepr.put("exampleValue", StringEscapeUtils.escapeJava(EXAMPLE_WRITER.writeValueAsString(example.getValue())));
                result.add(exampleRepr);
            } catch (JsonProcessingException e) {
                LOGGER.error("Failed to serialize example value", e);
                throw new RuntimeException(e);
            }
        }

        return result;
    }
}
