package org.openapitools.client;

import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.Test;
import org.openapitools.client.model.Apple;
import org.openapitools.client.model.Banana;
import org.openapitools.client.model.Fruit;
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

import static org.junit.jupiter.api.Assertions.*;

class ApiClientTest {

    @Test
    void testCollectionBodyKeepsDiscriminator() throws IOException {
        // Given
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
        ApiClient apiClient = new ApiClient().setBasePath("http://localhost:" + server.getAddress().getPort());
        List<Fruit> fruits = Arrays.asList(new Apple().seeds(5), new Banana().length(20));

        // When
        try {
            apiClient.invokeAPI("/fruits", HttpMethod.POST, Collections.emptyMap(), new LinkedMultiValueMap<>(), fruits,
                    new HttpHeaders(), new LinkedMultiValueMap<>(), new LinkedMultiValueMap<>(),
                    Collections.singletonList(MediaType.APPLICATION_JSON), MediaType.APPLICATION_JSON, new String[0],
                    new ParameterizedTypeReference<Void>() {}).toBodilessEntity().block();
        } finally {
            server.stop(0);
        }

        // Then
        String body = requestBody.get();
        assertTrue(body.contains("\"fruitType\":\"APPLE\""), body);
        assertTrue(body.contains("\"fruitType\":\"BANANA\""), body);
    }
}
