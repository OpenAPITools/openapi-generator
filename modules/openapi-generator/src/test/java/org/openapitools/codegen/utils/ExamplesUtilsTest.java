package org.openapitools.codegen.utils;

import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.examples.Example;
import io.swagger.v3.oas.models.media.Content;
import io.swagger.v3.oas.models.media.MediaType;
import io.swagger.v3.oas.models.responses.ApiResponse;
import org.testng.annotations.Test;

import static org.assertj.core.api.Assertions.assertThat;

public class ExamplesUtilsTest {

    private static final OpenAPI OPEN_API = new OpenAPI();

    @Test
    public void examplesFromResponseAreOnlyTakenFromApplicationJson() {
        assertThat(ExamplesUtils.getExamplesFromResponse(OPEN_API, response("application/json"))).containsOnlyKeys("application/json");
        assertThat(ExamplesUtils.getExamplesFromResponse(OPEN_API, response("application/problem+json"))).isEmpty();
    }

    @Test
    public void jsonSuffixMediaTypeWithExamplesIsFound() {
        assertThat(ExamplesUtils.getJsonSuffixMediaTypeWithExamples(OPEN_API, response("application/xml", "application/problem+json")))
                .contains("application/problem+json");
        assertThat(ExamplesUtils.getJsonSuffixMediaTypeWithExamples(OPEN_API, response("application/vnd.error+json; charset=utf-8")))
                .contains("application/vnd.error+json; charset=utf-8");
    }

    @Test
    public void firstJsonSuffixMediaTypeThatHasExamplesIsUsed() {
        ApiResponse firstWithoutExamples = response("application/problem+json", "application/vnd.error+json", "application/hal+json");
        firstWithoutExamples.getContent().get("application/problem+json").setExamples(null);

        assertThat(ExamplesUtils.getJsonSuffixMediaTypeWithExamples(OPEN_API, firstWithoutExamples))
                .contains("application/vnd.error+json");
    }

    @Test
    public void jsonSuffixMediaTypeIsNotUsedWhenApplicationJsonHasParametersOrOtherCase() {
        assertThat(ExamplesUtils.getJsonSuffixMediaTypeWithExamples(OPEN_API, response("application/problem+json", "application/json; charset=utf-8"))).isEmpty();
        assertThat(ExamplesUtils.getJsonSuffixMediaTypeWithExamples(OPEN_API, response("application/problem+json", "Application/JSON"))).isEmpty();
    }

    @Test
    public void jsonSuffixMediaTypeWithExamplesIsEmptyWhenNotApplicable() {
        ApiResponse withoutExamples = new ApiResponse().content(new Content().addMediaType("application/problem+json", new MediaType()));

        assertThat(ExamplesUtils.getJsonSuffixMediaTypeWithExamples(OPEN_API, response("application/problem+json", "application/json"))).isEmpty();
        assertThat(ExamplesUtils.getJsonSuffixMediaTypeWithExamples(OPEN_API, response("application/problem+xml"))).isEmpty();
        assertThat(ExamplesUtils.getJsonSuffixMediaTypeWithExamples(OPEN_API, withoutExamples)).isEmpty();
        assertThat(ExamplesUtils.getJsonSuffixMediaTypeWithExamples(OPEN_API, new ApiResponse())).isEmpty();
    }

    private static ApiResponse response(String... mediaTypes) {
        Content content = new Content();
        for (String mediaType : mediaTypes) {
            content.addMediaType(mediaType, new MediaType().addExamples(mediaType, new Example().value("value")));
        }
        return new ApiResponse().content(content);
    }
}
