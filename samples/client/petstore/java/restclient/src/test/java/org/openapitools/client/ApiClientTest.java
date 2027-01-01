package org.openapitools.client;

import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.Test;
import org.openapitools.client.model.Animal;
import org.openapitools.client.model.Cat;
import org.openapitools.client.model.Dog;
import org.springframework.core.ParameterizedTypeReference;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.http.MediaType;
import org.springframework.util.LinkedMultiValueMap;

import java.io.BufferedReader;
import java.io.IOException;
import java.io.InputStreamReader;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class ApiClientTest {

    private final ApiClient apiClient = new ApiClient();

    @Test
    void selectHeaderContentTypePrefersJson() {
        assertEquals(MediaType.APPLICATION_JSON,
                apiClient.selectHeaderContentType(new String[]{"application/xml", "application/json"}));
    }

    @Test
    void selectHeaderContentTypeReturnsFirstConcreteTypeWhenNoJson() {
        assertEquals(MediaType.IMAGE_PNG,
                apiClient.selectHeaderContentType(new String[]{"image/png", "application/xml"}));
    }

    // https://github.com/OpenAPITools/openapi-generator/issues/24118
    // A wildcard media type must never be returned: it cannot be used as a request
    // Content-Type header (Spring throws "Content-Type cannot contain wildcard type '*'").

    @Test
    void selectHeaderContentTypeFallsBackToJsonForJsonCompatibleWildcard() {
        // "application/*" / "*/*" are reported JSON-compatible by isJsonMime, but are wildcards.
        for (String wildcard : new String[]{"application/*", "*/*"}) {
            MediaType selected = apiClient.selectHeaderContentType(new String[]{wildcard});
            assertEquals(MediaType.APPLICATION_JSON, selected);
            assertFalse(selected.isWildcardType());
            assertFalse(selected.isWildcardSubtype());
        }
    }

    @Test
    void selectHeaderContentTypeSkipsNonJsonWildcardForConcreteType() {
        MediaType selected = apiClient.selectHeaderContentType(new String[]{"image/*", "text/plain"});
        assertEquals(MediaType.TEXT_PLAIN, selected);
        assertFalse(selected.isWildcardType());
        assertFalse(selected.isWildcardSubtype());
    }

    @Test
    void collectionBodyKeepsDiscriminator() throws IOException {
        List<Animal> animals = Arrays.asList(new Dog().breed("Labrador"), new Cat().declawed(true));

        String body = postBody(animals);

        assertTrue(body.contains("\"className\":\"DOG\""), body);
        assertTrue(body.contains("\"className\":\"CAT\""), body);
    }

    private String postBody(Object body) throws IOException {
        AtomicReference<String> requestBody = new AtomicReference<>();
        HttpServer server = HttpServer.create(new InetSocketAddress(InetAddress.getLoopbackAddress(), 0), 0);
        server.createContext("/", exchange -> {
            try (BufferedReader reader = new BufferedReader(new InputStreamReader(exchange.getRequestBody(), StandardCharsets.UTF_8))) {
                requestBody.set(reader.lines().collect(Collectors.joining()));
            }
            exchange.sendResponseHeaders(204, -1);
            exchange.close();
        });
        server.start();
        try {
            apiClient.setBasePath("http://localhost:" + server.getAddress().getPort());
            apiClient.invokeAPI("/", HttpMethod.POST, Collections.emptyMap(), new LinkedMultiValueMap<>(), body,
                    new HttpHeaders(), new LinkedMultiValueMap<>(), new LinkedMultiValueMap<>(),
                    Collections.singletonList(MediaType.APPLICATION_JSON), MediaType.APPLICATION_JSON, new String[0],
                    new ParameterizedTypeReference<Void>() {}).toBodilessEntity();
        } finally {
            server.stop(0);
        }
        return requestBody.get();
    }
}
