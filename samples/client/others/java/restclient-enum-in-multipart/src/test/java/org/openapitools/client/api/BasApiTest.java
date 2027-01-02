package org.openapitools.client.api;

import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.Test;
import org.openapitools.client.ApiClient;
import org.openapitools.client.model.DataChannel;
import org.openapitools.client.model.DataDirection;

import java.io.File;
import java.io.IOException;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.List;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class BasApiTest {

    @Test
    void sendsEachTagAsASeparatePart() throws IOException {
        String body = createMessage(Set.of("blue", "red"));
        List<String> tags = Arrays.stream(body.split("\r\n--"))
                .filter(part -> part.contains("name=\"tags\""))
                .map(part -> part.split("\r\n\r\n", 2)[1])
                .sorted()
                .toList();
        assertEquals(List.of("blue", "red"), tags);
    }

    @Test
    void sendsEnumAsTextAndOmitsAbsentTags() throws IOException {
        String body = createMessage(null);
        assertTrue(body.contains("Content-Disposition: form-data; name=\"dataChannel\"\r\nContent-Type: text/plain;charset=UTF-8"));
        assertFalse(body.contains("name=\"tags\""));
    }

    private String createMessage(Set<String> tags) throws IOException {
        AtomicReference<String> body = new AtomicReference<>();
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        server.createContext("/messages", exchange -> {
            try (exchange) {
                body.set(new String(exchange.getRequestBody().readAllBytes(), StandardCharsets.UTF_8));
                exchange.sendResponseHeaders(201, -1);
            }
        });
        server.start();
        try {
            ApiClient apiClient = new ApiClient().setBasePath("http://127.0.0.1:" + server.getAddress().getPort());
            new BasApi(apiClient).createMessage(new File("src/test/resources/testdata.xml"), UUID.randomUUID().toString(),
                    DataDirection.INGOING, DataChannel.BIKE, tags);
            return body.get();
        } finally {
            server.stop(0);
        }
    }
}
