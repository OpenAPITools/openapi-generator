import com.fasterxml.jackson.core.JsonGenerator;
import com.fasterxml.jackson.databind.JsonSerializer;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.SerializerProvider;
import com.fasterxml.jackson.databind.SerializationFeature;
import com.fasterxml.jackson.databind.module.SimpleModule;
import com.sun.net.httpserver.Headers;
import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.openapitools.client.ApiClient;
import org.openapitools.client.ApiException;
import org.openapitools.client.api.DefaultApi;
import org.openapitools.client.model.HeaderArg;

import java.io.ByteArrayInputStream;
import java.io.File;
import java.io.IOException;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Collections;
import java.util.concurrent.atomic.AtomicReference;
import java.util.zip.GZIPInputStream;

import static org.junit.jupiter.api.Assertions.*;

class NativeContentRuntimeTest {
    private static final byte[] BYTES = {0, 1, 10, 13, (byte) 128, (byte) 255};
    private final AtomicReference<byte[]> receivedBody = new AtomicReference<>();
    private final AtomicReference<Headers> receivedHeaders = new AtomicReference<>();
    private final AtomicReference<String> responseDisposition = new AtomicReference<>();
    private HttpServer server;
    private ApiClient client;
    private DefaultApi api;
    private Path file;

    @BeforeEach
    void setUp() throws Exception {
        server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        server.createContext("/", exchange -> {
            receivedHeaders.set(exchange.getRequestHeaders());
            receivedBody.set(exchange.getRequestBody().readAllBytes());
            if (exchange.getRequestURI().getPath().equals("/download")) {
                exchange.getResponseHeaders().set("Content-Type", "application/octet-stream");
                if (responseDisposition.get() != null) {
                    exchange.getResponseHeaders().set("Content-Disposition", responseDisposition.get());
                }
                exchange.sendResponseHeaders(200, BYTES.length);
                exchange.getResponseBody().write(BYTES);
            } else {
                exchange.sendResponseHeaders(204, -1);
            }
            exchange.close();
        });
        server.start();
        client = new ApiClient(java.net.http.HttpClient.newBuilder(), ApiClient.createDefaultObjectMapper(),
                "http://127.0.0.1:" + server.getAddress().getPort());
        api = new DefaultApi(client);
        file = Files.createTempFile("native-content-", ".bin");
        Files.write(file, BYTES);
    }

    @AfterEach
    void tearDown() throws Exception {
        if (server != null) server.stop(0);
        if (file != null) Files.deleteIfExists(file);
    }

    private byte[] body() throws IOException {
        byte[] bytes = receivedBody.get();
        if ("gzip".equals(receivedHeaders.get().getFirst("Content-Encoding"))) {
            try (GZIPInputStream gzip = new GZIPInputStream(new ByteArrayInputStream(bytes))) {
                return gzip.readAllBytes();
            }
        }
        return bytes;
    }

    @Test
    void uploadsFileBytesWithoutJsonHeaders() throws Exception {
        api.upload("plain", file.toFile(), null, null);
        assertArrayEquals(BYTES, body());
        assertEquals("application/octet-stream", receivedHeaders.get().getFirst("Content-Type"));
        assertEquals("plain", receivedHeaders.get().getFirst("X-Plain"));
        assertNull(receivedHeaders.get().getFirst("X-Json-Arg"));
    }

    @Test
    void uploadsEmptyFile() throws Exception {
        Files.write(file, new byte[0]);
        api.upload("plain", file.toFile(), null, null);
        assertArrayEquals(new byte[0], body());
    }

    @Test
    void serializesJsonAndVendorHeadersAsAsciiSafeJson() throws Exception {
        HeaderArg arg = new HeaderArg().path("/тест😀\u007f");
        api.upload("plain", file.toFile(), arg, arg);
        for (String name : Arrays.asList("X-Json-Arg", "X-Vendor-Json")) {
            String header = receivedHeaders.get().getFirst(name);
            assertTrue(header.chars().allMatch(c -> c < 127), header);
            assertEquals(arg.getPath(), new ObjectMapper().readTree(header).get("path").asText());
        }
        assertArrayEquals(BYTES, body());
    }

    @Test
    void downloadsUsingRequiredJsonHeader() throws Exception {
        File downloaded = api.download(new HeaderArg().path("/x"));
        try {
            assertArrayEquals(BYTES, Files.readAllBytes(downloaded.toPath()));
            assertEquals("{\"path\":\"/x\"}", receivedHeaders.get().getFirst("X-Json-Arg"));
        } finally {
            Files.deleteIfExists(downloaded.toPath());
        }
    }

    @Test
    void downloadsWithSafeDeclaredFilename() throws Exception {
        responseDisposition.set("attachment; filename=report.bin");
        File downloaded = api.download(new HeaderArg().path("/x"));
        try {
            assertEquals("report.bin", downloaded.getName());
            assertArrayEquals(BYTES, Files.readAllBytes(downloaded.toPath()));
        } finally {
            Files.deleteIfExists(downloaded.toPath());
            Files.deleteIfExists(downloaded.toPath().getParent());
        }
    }

    @Test
    void downloadsWithNonNormalizedTempDirectory() throws Exception {
        Path root = Files.createTempDirectory("native-non-normalized-");
        try {
            for (String tempDirectory : Arrays.asList(root.toString() + File.separator + ".", "." + File.separator)) {
                Process process = new ProcessBuilder(
                        Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                        "-Djava.io.tmpdir=" + tempDirectory,
                        "-cp", System.getProperty("surefire.test.class.path", System.getProperty("java.class.path")),
                        NativeContentRuntimeTest.class.getName())
                        .directory(root.toFile()).redirectErrorStream(true).start();
                try {
                    assertTrue(process.waitFor(30, java.util.concurrent.TimeUnit.SECONDS));
                    assertEquals(0, process.exitValue(), new String(process.getInputStream().readAllBytes(), StandardCharsets.UTF_8));
                } finally {
                    process.destroyForcibly();
                }
            }
        } finally {
            Files.deleteIfExists(root);
        }
    }

    public static void main(String[] args) throws Exception {
        NativeContentRuntimeTest probe = new NativeContentRuntimeTest();
        try {
            probe.setUp();
            probe.responseDisposition.set("attachment; filename=report.bin");
            File downloaded = probe.api.download(new HeaderArg().path("/x"));
            try {
                assertArrayEquals(BYTES, Files.readAllBytes(downloaded.toPath()));
            } finally {
                Files.deleteIfExists(downloaded.toPath());
                Files.deleteIfExists(downloaded.toPath().getParent());
            }
        } finally {
            probe.tearDown();
        }
    }

    @Test
    void rejectsRelativeDownloadFilenameOutsideTempDirectory() throws Exception {
        Path outside = Files.createTempFile("native-relative-", ".bin");
        Files.delete(outside);
        try {
            responseDisposition.set("attachment; filename=../" + outside.getFileName());
            assertThrows(ApiException.class, () -> api.download(new HeaderArg().path("/x")));
            assertFalse(Files.exists(outside));
        } finally {
            Files.deleteIfExists(outside);
        }
    }

    @Test
    void rejectsAbsoluteDownloadFilenameOutsideTempDirectory() throws Exception {
        Path outside = Files.createTempFile("native-absolute-", ".bin");
        Files.delete(outside);
        try {
            responseDisposition.set("attachment; filename=" + outside.toAbsolutePath());
            assertThrows(ApiException.class, () -> api.download(new HeaderArg().path("/x")));
            assertFalse(Files.exists(outside));
        } finally {
            Files.deleteIfExists(outside);
        }
    }

    @Test
    void serializesArrayHeaderAsOneJsonValue() throws Exception {
        api.arrayHeader(Arrays.asList(new HeaderArg().path("/a"), new HeaderArg().path("/b")));
        assertEquals(Collections.singletonList("[{\"path\":\"/a\"},{\"path\":\"/b\"}]"),
                receivedHeaders.get().get("X-Json-Array"));
        api.arrayHeader(Collections.emptyList());
        assertEquals("[]", receivedHeaders.get().getFirst("X-Json-Array"));
    }

    @Test
    void usesConfiguredMapperWithoutChangingItsEscaping() throws Exception {
        ObjectMapper mapper = client.getObjectMapper();
        SimpleModule module = new SimpleModule();
        module.addSerializer(HeaderArg.class, new JsonSerializer<HeaderArg>() {
            @Override
            public void serialize(HeaderArg value, JsonGenerator generator, SerializerProvider provider) throws IOException {
                generator.writeString("é");
            }
        });
        mapper.registerModule(module);
        client.setObjectMapper(mapper);
        api = new DefaultApi(client);
        api.upload("plain", file.toFile(), new HeaderArg().path("/x"), null);
        assertEquals("\"\\u00E9\"", receivedHeaders.get().getFirst("X-Json-Arg"));
        assertEquals("\"é\"", mapper.writeValueAsString(new HeaderArg().path("/x")));
    }

    @Test
    void keepsHeadersCompactWithoutChangingBodyFormatting() throws Exception {
        ObjectMapper mapper = client.getObjectMapper().enable(SerializationFeature.INDENT_OUTPUT);
        client.setObjectMapper(mapper);
        api = new DefaultApi(client);
        HeaderArg arg = new HeaderArg().path("/x");
        api.upload("plain", file.toFile(), arg, arg);
        assertEquals("{\"path\":\"/x\"}", receivedHeaders.get().getFirst("X-Json-Arg"));
        assertEquals("{\"path\":\"/x\"}", receivedHeaders.get().getFirst("X-Vendor-Json"));
        api.jsonBody(arg);
        String json = new String(body(), StandardCharsets.UTF_8);
        assertTrue(json.contains("\n"), json);
        assertEquals("/x", mapper.readTree(json).get("path").asText());
        assertTrue(mapper.isEnabled(SerializationFeature.INDENT_OUTPUT));
    }

    @Test
    void handlesOptionalFileBodies() throws Exception {
        api.optionalUpload(null);
        assertArrayEquals(new byte[0], body());
        assertNull(receivedHeaders.get().getFirst("Content-Encoding"));
        api.optionalUpload(file.toFile());
        assertArrayEquals(BYTES, body());
    }

    @Test
    void propagatesHeaderSerializationErrors() {
        ObjectMapper mapper = client.getObjectMapper();
        SimpleModule module = new SimpleModule();
        module.addSerializer(HeaderArg.class, new JsonSerializer<HeaderArg>() {
            @Override
            public void serialize(HeaderArg value, JsonGenerator generator, SerializerProvider provider) throws IOException {
                generator.writeStartObject();
                generator.writeString("missing field name");
            }
        });
        mapper.registerModule(module);
        client.setObjectMapper(mapper);
        api = new DefaultApi(client);
        assertThrows(ApiException.class,
                () -> api.upload("plain", file.toFile(), new HeaderArg().path("/x"), null));
        assertNull(receivedHeaders.get());
    }

    @Test
    void preservesJsonAndStringBodies() throws Exception {
        api.jsonBody(new HeaderArg().path("/x"));
        assertEquals("/x", new ObjectMapper().readTree(body()).get("path").asText());
        api.textBody("plain body");
        assertEquals("plain body", new String(body(), StandardCharsets.UTF_8));
    }

    @Test
    void propagatesFileReadErrors() throws Exception {
        Files.delete(file);
        assertThrows(ApiException.class, () -> api.upload("plain", file.toFile(), null, null));
    }
}
