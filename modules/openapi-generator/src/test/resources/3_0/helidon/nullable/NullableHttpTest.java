import com.fasterxml.jackson.core.JsonGenerator;
import com.fasterxml.jackson.databind.JsonSerializer;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.PropertyNamingStrategies;
import com.fasterxml.jackson.databind.SerializerProvider;
import com.fasterxml.jackson.databind.module.SimpleModule;
import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.openapitools.client.model.Patch;

import java.io.IOException;
import java.net.InetSocketAddress;
import java.net.URI;
import java.time.LocalDate;
import java.util.concurrent.atomic.AtomicReference;

import static java.nio.charset.StandardCharsets.UTF_8;
import static org.junit.jupiter.api.Assertions.assertEquals;

abstract class NullableHttpTest {
    interface Echo {
        Patch send(Patch body) throws Exception;
    }

    abstract Echo client(URI address, ObjectMapper mapper);

    private final AtomicReference<String> request = new AtomicReference<>();
    private HttpServer server;
    private URI address;

    @BeforeEach
    void start() throws IOException {
        server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        server.createContext("/echo", exchange -> {
            try (exchange) {
                byte[] body = exchange.getRequestBody().readAllBytes();
                request.set(new String(body, UTF_8));
                exchange.getResponseHeaders().set("Content-Type", "application/json");
                exchange.sendResponseHeaders(200, body.length);
                exchange.getResponseBody().write(body);
            }
        });
        server.start();
        address = URI.create("http://127.0.0.1:" + server.getAddress().getPort());
    }

    @AfterEach
    void stop() {
        server.stop(0);
    }

    @Test
    void defaultMapper() throws Exception {
        Echo echo = client(address, null);
        check(echo, new Patch(), "{}", null);
        check(echo, new Patch().nickname(null), "{\"nickname\":null}", null);
        check(echo, new Patch().nickname("Alice"), "{\"nickname\":\"Alice\"}", "Alice");
        LocalDate date = LocalDate.of(2000, 1, 2);
        assertEquals(date, echo.send(new Patch().birthDate(date)).getBirthDate());
    }

    @Test
    void customMapper() throws Exception {
        ObjectMapper mapper = new ObjectMapper().registerModule(new SimpleModule().addSerializer(String.class,
                new JsonSerializer<String>() {
                    @Override
                    public void serialize(String value, JsonGenerator gen, SerializerProvider serializers) throws IOException {
                        gen.writeString(value.toUpperCase(java.util.Locale.ROOT));
                    }
                }));
        mapper.setPropertyNamingStrategy(PropertyNamingStrategies.SNAKE_CASE);
        Echo echo = client(address, mapper);
        check(echo, new Patch(), "{}", null);
        check(echo, new Patch().nickname(null), "{\"nickname\":null}", null);
        check(echo, new Patch().nickname("Alice"), "{\"nickname\":\"ALICE\"}", "ALICE");
    }

    private void check(Echo echo, Patch patch, String json, String expected) throws Exception {
        Patch response = echo.send(patch);
        assertEquals(json, request.getAndSet(null));
        assertEquals(expected, response.getNickname());
        // A second trip distinguishes a missing response property from an explicit null.
        echo.send(response);
        assertEquals(json, request.getAndSet(null));
    }
}
