package org.openapitools.client;

import com.fasterxml.jackson.annotation.JsonSubTypes;
import com.fasterxml.jackson.annotation.JsonTypeInfo;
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

import static org.junit.jupiter.api.Assertions.*;

class ApiClientTest {

    @JsonTypeInfo(use = JsonTypeInfo.Id.NAME, include = JsonTypeInfo.As.PROPERTY, property = "shapeType")
    @JsonSubTypes({
            @JsonSubTypes.Type(value = Circle.class, name = "CIRCLE"),
            @JsonSubTypes.Type(value = Square.class, name = "SQUARE"),
            @JsonSubTypes.Type(value = Triangle.class, name = "TRIANGLE"),
            @JsonSubTypes.Type(value = Hexagon.class, name = "HEXAGON"),
    })
    interface Shape extends Named {
    }

    interface Named {
    }

    interface Labeled {
    }

    interface RoundShape extends Shape {
    }

    static class Circle implements Named, Labeled, RoundShape {
        public int radius = 1;
    }

    static class Square implements Labeled, Shape {
        public int side = 2;
    }

    static class Polygon {
        public int sides;
    }

    static class Triangle extends Polygon implements Shape {
        Triangle() {
            sides = 3;
        }
    }

    static class Hexagon extends Polygon implements Shape {
        Hexagon() {
            sides = 6;
        }
    }

    @Test
    void testCollectionBodyKeepsDiscriminator() throws IOException {
        // Given
        List<Animal> animals = Arrays.asList(new Dog().breed("Labrador"), new Cat().declawed(true));

        // When
        String body = postBody(animals);

        // Then
        assertTrue(body.contains("\"className\":\"DOG\""), body);
        assertTrue(body.contains("\"className\":\"CAT\""), body);
    }

    @Test
    void testCollectionBodyKeepsDiscriminatorOfSharedInterface() throws IOException {
        // Given
        List<Shape> shapes = Arrays.asList(new Circle(), new Square());

        // When
        String body = postBody(shapes);

        // Then
        assertTrue(body.contains("\"shapeType\":\"CIRCLE\""), body);
        assertTrue(body.contains("\"shapeType\":\"SQUARE\""), body);
    }

    @Test
    void testCollectionBodyKeepsDiscriminatorOfInterfaceOverSuperclass() throws IOException {
        // Given
        List<Shape> shapes = Arrays.asList(new Triangle(), new Hexagon());

        // When
        String body = postBody(shapes);

        // Then
        assertTrue(body.contains("\"shapeType\":\"TRIANGLE\""), body);
        assertTrue(body.contains("\"shapeType\":\"HEXAGON\""), body);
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
            ApiClient apiClient = new ApiClient().setBasePath("http://localhost:" + server.getAddress().getPort());
            apiClient.invokeAPI("/", HttpMethod.POST, Collections.emptyMap(), new LinkedMultiValueMap<>(), body,
                    new HttpHeaders(), new LinkedMultiValueMap<>(), new LinkedMultiValueMap<>(),
                    Collections.singletonList(MediaType.APPLICATION_JSON), MediaType.APPLICATION_JSON, new String[0],
                    new ParameterizedTypeReference<Void>() {}).toBodilessEntity().block();
        } finally {
            server.stop(0);
        }
        return requestBody.get();
    }
}
