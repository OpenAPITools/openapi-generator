import com.fasterxml.jackson.databind.JsonNode;
import feign.Headers;
import feign.Param;
import feign.Request;
import feign.RequestLine;
import feign.Response;
import feign.codec.EncodeException;
import org.junit.jupiter.api.Test;
import org.openapitools.client.ApiClient;
import org.openapitools.client.api.FakeApi;

import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Collections;
import java.util.Map;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.*;

class FeignJacksonBinaryBodyRuntimeTest {
    interface ControlApi extends ApiClient.Api {
        @RequestLine("POST /binary")
        @Headers("Content-Type: application/octet-stream")
        void binary(File body);

        @RequestLine("POST /json")
        @Headers("Content-Type: application/json")
        void json(Map<String, Object> body);

        @RequestLine("POST /multipart")
        @Headers("Content-Type: multipart/form-data")
        void multipart(@Param("file") File file);
    }

    private ApiClient capture(AtomicReference<Request> captured) {
        ApiClient client = new ApiClient();
        client.getFeignBuilder().client((request, options) -> {
            captured.set(request);
            return Response.builder().request(request).status(204).reason("No Content")
                    .headers(Collections.emptyMap()).build();
        });
        return client;
    }

    @Test
    void sendsBinaryAndEmptyFiles() throws Exception {
        for (byte[] bytes : new byte[][]{{0, 1, 10, 13, 127, (byte) 255}, {}}) {
            Path file = Files.createTempFile("feign-binary-", ".bin");
            try {
                Files.write(file, bytes);
                AtomicReference<Request> captured = new AtomicReference<>();
                ApiClient client = capture(captured);
                client.buildClient(FakeApi.class).testBodyWithBinary(file.toFile());
                assertArrayEquals(bytes, captured.get().body());
                assertEquals(Collections.singletonList("image/png"),
                        captured.get().headers().get("Content-Type"));
                client.buildClient(ControlApi.class).binary(file.toFile());
                assertArrayEquals(bytes, captured.get().body());
                assertEquals(Collections.singletonList("application/octet-stream"),
                        captured.get().headers().get("Content-Type"));
            } finally {
                Files.deleteIfExists(file);
            }
        }
    }

    @Test
    void preservesJsonEncodingOfNestedFiles() throws Exception {
        Path file = Files.createTempFile("feign-json-", ".bin");
        try {
            AtomicReference<Request> captured = new AtomicReference<>();
            ApiClient client = capture(captured);
            client.buildClient(ControlApi.class).json(Collections.singletonMap("file", file.toFile()));
            JsonNode body = client.getObjectMapper().readTree(captured.get().body());
            assertEquals(file.toFile().getAbsolutePath(), body.get("file").asText());
        } finally {
            Files.deleteIfExists(file);
        }
    }

    @Test
    void preservesMultipartEncoding() throws Exception {
        Path file = Files.createTempFile("feign-multipart-", ".bin");
        byte[] bytes = {0, 1, 10, 13, 127, (byte) 255};
        try {
            Files.write(file, bytes);
            AtomicReference<Request> captured = new AtomicReference<>();
            capture(captured).buildClient(ControlApi.class).multipart(file.toFile());
            assertTrue(captured.get().headers().get("Content-Type").iterator().next()
                    .startsWith("multipart/form-data;"));
            String body = new String(captured.get().body(), StandardCharsets.ISO_8859_1);
            assertTrue(body.contains(new String(bytes, StandardCharsets.ISO_8859_1)));
            assertTrue(body.contains(file.getFileName().toString()));
        } finally {
            Files.deleteIfExists(file);
        }
    }

    @Test
    void propagatesFileReadErrors() throws Exception {
        Path directory = Files.createTempDirectory("feign-missing-");
        try {
            AtomicReference<Request> captured = new AtomicReference<>();
            FakeApi api = capture(captured).buildClient(FakeApi.class);
            EncodeException error = assertThrows(EncodeException.class,
                    () -> api.testBodyWithBinary(directory.resolve("missing.bin").toFile()));
            assertInstanceOf(IOException.class, error.getCause());
            assertNull(captured.get());
        } finally {
            Files.deleteIfExists(directory);
        }
    }
}
