package org.openapitools.api;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.autoconfigure.web.servlet.AutoConfigureMockMvc;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.test.web.servlet.MockMvc;

import static org.assertj.core.api.Assertions.assertThat;
import static org.springframework.http.MediaType.APPLICATION_FORM_URLENCODED;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.get;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

@SpringBootTest
@AutoConfigureMockMvc
class InlineEnumParameterTest {

    private static final String PATH = "/v2" + FakeApi.PATH_TEST_ENUM_PARAMETERS;

    @Autowired
    MockMvc mockMvc;

    @Autowired
    ObjectMapper objectMapper;

    @Test
    void acceptsLiteralValuesAndDefaults() throws Exception {
        // Successful validation reaches the generated stub, which returns 501.
        mockMvc.perform(get(PATH).contentType(APPLICATION_FORM_URLENCODED)
                        .param("enum_query_string", "(xyz)").header("enum_header_string", "(xyz)"))
                .andExpect(status().isNotImplemented());
        mockMvc.perform(get(PATH).contentType(APPLICATION_FORM_URLENCODED))
                .andExpect(status().isNotImplemented());
    }

    @Test
    void rejectsValuesMissingLiteralParentheses() throws Exception {
        mockMvc.perform(get(PATH).contentType(APPLICATION_FORM_URLENCODED).param("enum_query_string", "xyz"))
                .andExpect(status().isBadRequest());
        mockMvc.perform(get(PATH).contentType(APPLICATION_FORM_URLENCODED).header("enum_header_string", "xyz"))
                .andExpect(status().isBadRequest());
    }

    @Test
    void springdocPublishesTheAllowedValues() throws Exception {
        byte[] response = mockMvc.perform(get("/v3/api-docs")).andExpect(status().isOk())
                .andReturn().getResponse().getContentAsByteArray();
        JsonNode parameters = objectMapper.readTree(response).path("paths").path(PATH).path("get").path("parameters");
        JsonNode schema = parameters.findParents("name").stream()
                .filter(p -> "enum_query_string".equals(p.path("name").asText()))
                .findFirst().orElseThrow().path("schema");
        assertThat(schema.path("enum")).extracting(JsonNode::asText).containsExactly("_abc", "-efg", "(xyz)");
        if (schema.has("pattern")) {
            assertThat("(xyz)").matches(schema.get("pattern").asText());
            assertThat("xyz").doesNotMatch(schema.get("pattern").asText());
        }
    }
}
