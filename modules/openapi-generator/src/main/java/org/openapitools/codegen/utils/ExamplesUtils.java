package org.openapitools.codegen.utils;

import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.databind.ObjectMapper;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.examples.Example;
import io.swagger.v3.oas.models.media.Content;
import io.swagger.v3.oas.models.media.MediaType;
import io.swagger.v3.oas.models.parameters.RequestBody;
import io.swagger.v3.oas.models.responses.ApiResponse;
import org.openapitools.codegen.DefaultCodegen;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.*;
import java.util.regex.Pattern;

import static org.openapitools.codegen.utils.OnceLogger.once;

public class ExamplesUtils {

    private static final Logger LOGGER = LoggerFactory.getLogger(ExamplesUtils.class);

    private static final String APPLICATION_JSON = "application/json";

    private static final Pattern JSON_SUFFIX_MIME_PATTERN = Pattern.compile("(?i)[^;/\\s]+/[^;/\\s]+\\+json\\s*(;.*)?");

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
            return getExamplesFromContent(result.getContent());
        }
    }

    public static Optional<String> getJsonSuffixMediaTypeWithExamples(OpenAPI openAPI, ApiResponse response) {
        ApiResponse result = ModelUtils.getReferencedApiResponse(openAPI, response);
        if (result == null || result.getContent() == null
                || result.getContent().keySet().stream().anyMatch(DefaultCodegen::isJsonMimeType)) {
            return Optional.empty();
        }
        return result.getContent().entrySet().stream()
                .filter(entry -> JSON_SUFFIX_MIME_PATTERN.matcher(entry.getKey()).matches())
                .filter(entry -> hasExamples(entry.getValue()))
                .map(Map.Entry::getKey)
                .findFirst();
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

    private static Map<String, Example> getExamplesFromContent(Content content) {
        if (content == null || content.isEmpty())
            return Collections.emptyMap();

        if (content.containsKey(APPLICATION_JSON)) {
            Map<String, Example> examples = content.get(APPLICATION_JSON).getExamples();
            if (content.size() > 1 && examples != null && !examples.isEmpty()) {
                once(LOGGER).info("More than one content media type found in response. Only response examples of the application/json will be taken for codegen.");
            }

            return examples;
        }

        if (containsContextMediaTypeWithExamples(content)) {
            once(LOGGER).info("Found one or more content media type(s) with examples in response, but none was application/json. Examples can currently only be generated for application/json media type.");
        }

        return Collections.emptyMap();
    }

    private static boolean containsContextMediaTypeWithExamples(Content content) {
        return content.values().stream().anyMatch(ExamplesUtils::hasExamples);
    }

    private static boolean hasExamples(MediaType mediaType) {
        return mediaType.getExamples() != null && !mediaType.getExamples().isEmpty();
    }

    /**
     * Return actual examples objects of API response with values and processed from references (unaliased)
     *
     * @param openapi OpenAPI spec.
     * @param apiRespExamples examples of API response
     * @return unaliased examples of API response
     */
    public static List<Map<String, Object>> unaliasExamples(OpenAPI openapi, Map<String, Example> apiRespExamples) {
        Map<String, Example> actualComponentsExamples = getAllExamples(openapi);

        List<Map<String, Object>> result = new ArrayList<>();
        for (Map.Entry<String, Example> example : apiRespExamples.entrySet()) {
            try {
                Map<String, Object> exampleRepr = new LinkedHashMap<>();
                String exampleName = ModelUtils.getSimpleRef(example.getValue().get$ref());

                // api response example can both be a reference and specified directly in the code
                // if the reference is null, we get the value directly from the example -- no unaliasing is needed
                // if it isn't, we get the value from the components examples
                Object exampleValue;
                if(example.getValue().get$ref() != null) {
                    exampleValue = actualComponentsExamples.get(exampleName).getValue();
                    LOGGER.debug("Unaliased example value from components examples: {}", exampleValue);
                } else {
                    exampleValue = example.getValue().getValue();
                    LOGGER.debug("Retrieved example value directly from the api response example definition: {}", exampleValue);
                }

                exampleRepr.put("exampleName", exampleName);
                exampleRepr.put("exampleValue", new ObjectMapper().writeValueAsString(exampleValue)
                        .replace("\"", "\\\""));

                result.add(exampleRepr);
            } catch (JsonProcessingException e) {
                LOGGER.error("Failed to serialize example value", e);
                throw new RuntimeException(e);
            }
        }

        return result;
    }

    private static Map<String, Example> getAllExamples(OpenAPI openapi) {
        return openapi.getComponents().getExamples();
    }
}
