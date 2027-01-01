package org.openapitools.client;

import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.Test;
import org.springframework.core.ParameterizedTypeReference;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.http.MediaType;
import org.springframework.util.LinkedMultiValueMap;
import org.springframework.util.MultiValueMap;
import org.springframework.util.StreamUtils;

import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.Arrays;
import java.util.Collections;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

class FormEncodingTest {

    @Test
    void preservesRepeatedUrlEncodedFormValues() throws Exception {
        AtomicReference<String> contentType = new AtomicReference<>();
        AtomicReference<String> body = new AtomicReference<>();
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        server.createContext("/submit", exchange -> {
            try {
                contentType.set(exchange.getRequestHeaders().getFirst(HttpHeaders.CONTENT_TYPE));
                body.set(StreamUtils.copyToString(exchange.getRequestBody(), StandardCharsets.UTF_8));
                exchange.sendResponseHeaders(204, -1);
            } finally {
                exchange.close();
            }
        });
        server.start();
        try {
            ApiClient client = new ApiClient().setBasePath("http://127.0.0.1:" + server.getAddress().getPort());
            MultiValueMap<String, Object> form = new LinkedMultiValueMap<>();
            form.addAll("tags", Arrays.asList("blue + green", "red&gold", "blue + green"));
            form.addAll("ids", Arrays.asList(4, 2));
            form.add("active", false);
            form.addAll("empty", Collections.emptyList());

            client.invokeAPI("/submit", HttpMethod.POST, Collections.emptyMap(), new LinkedMultiValueMap<>(),
                    null, new HttpHeaders(), new LinkedMultiValueMap<>(), form, Collections.emptyList(),
                    MediaType.APPLICATION_FORM_URLENCODED, new String[0], new ParameterizedTypeReference<Void>() {})
                    .bodyToMono(Void.class).block(Duration.ofSeconds(10));

            assertTrue(MediaType.APPLICATION_FORM_URLENCODED.isCompatibleWith(MediaType.parseMediaType(contentType.get())));
            assertEquals("tags=blue+%2B+green&tags=red%26gold&tags=blue+%2B+green&ids=4&ids=2&active=false", body.get());
        } finally {
            server.stop(0);
        }
    }
}
