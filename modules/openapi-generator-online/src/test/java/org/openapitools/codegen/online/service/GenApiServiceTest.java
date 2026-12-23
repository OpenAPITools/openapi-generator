package org.openapitools.codegen.online.service;

import com.fasterxml.jackson.databind.ObjectMapper;
import org.junit.jupiter.api.Test;
import org.openapitools.codegen.online.model.Generated;
import org.openapitools.codegen.online.model.ResponseCode;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.autoconfigure.web.servlet.AutoConfigureMockMvc;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.http.MediaType;
import org.springframework.test.web.servlet.MockMvc;

import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.net.InetAddress;
import java.net.ServerSocket;
import java.net.Socket;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.time.Instant;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.*;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.get;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.post;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

@SpringBootTest
@AutoConfigureMockMvc
public class GenApiServiceTest {

    private static final String LOCAL_PETSTORE_URL = localPetstoreUrl();
    private static final String PETSTORE_SPEC = loadPetstoreSpec();

    private static String localPetstoreUrl() {
        URL resource = GenApiServiceTest.class.getClassLoader().getResource("petstore.json");
        if (resource == null) {
            throw new IllegalStateException("petstore.json not found in test resources");
        }
        return resource.toExternalForm();
    }

    private static String loadPetstoreSpec() {
        try (InputStream in = GenApiServiceTest.class.getClassLoader().getResourceAsStream("petstore.json")) {
            if (in == null) {
                throw new IllegalStateException("petstore.json not found in test resources");
            }
            return new String(in.readAllBytes(), StandardCharsets.UTF_8);
        } catch (IOException e) {
            throw new IllegalStateException("Failed to load petstore.json", e);
        }
    }

    @Autowired
    private MockMvc mockMvc;

    @Autowired
    private GenApiService genApiService;

    // Fix #1: TTL cleanup removes expired entries and deletes the temp directory
    @Test
    public void cleanExpiredFilesRemovesExpiredEntry() throws Exception {
        File tempDir = Files.createTempDirectory("codegen-test").toFile();
        File bundle = new File(tempDir, "bundle.zip");
        bundle.createNewFile();

        Generated entry = new Generated();
        entry.setFilename(bundle.getAbsolutePath());
        entry.setFriendlyName("test");
        entry.setCreatedAt(Instant.now().minusSeconds(25 * 3600));
        genApiService.putFileEntry("test-expired-key", entry);

        genApiService.cleanExpiredFiles();

        assertNull(genApiService.getFileEntry("test-expired-key"), "Expired entry should have been evicted");
        assertFalse(tempDir.exists(), "Temp directory should have been deleted");
    }

    // Fix: entry is retained if directory deletion fails (no orphaned files)
    @Test
    public void cleanExpiredFilesRetainsEntryWhenDeletionFails() throws Exception {
        // Point filename at a path whose "parent" is a regular file — deleteDirectory will fail
        File fakeParent = Files.createTempFile("codegen-not-a-dir", ".tmp").toFile();
        try {
            Generated entry = new Generated();
            entry.setFilename(new File(fakeParent, "bundle.zip").getAbsolutePath());
            entry.setFriendlyName("test");
            entry.setCreatedAt(Instant.now().minusSeconds(25 * 3600));
            genApiService.putFileEntry("test-deletion-fail-key", entry);

            genApiService.cleanExpiredFiles();

            assertNotNull(genApiService.getFileEntry("test-deletion-fail-key"), "Entry should be retained when deletion fails");
        } finally {
            fakeParent.delete();
            genApiService.removeFileEntry("test-deletion-fail-key");
        }
    }

    // Fix #1: recent entry is not evicted by cleanup
    @Test
    public void cleanExpiredFilesKeepsRecentEntry() throws Exception {
        File tempDir = Files.createTempDirectory("codegen-test").toFile();
        try {
            Generated entry = new Generated();
            entry.setFilename(new File(tempDir, "bundle.zip").getAbsolutePath());
            entry.setFriendlyName("test");
            genApiService.putFileEntry("test-recent-key", entry);

            genApiService.cleanExpiredFiles();

            assertNotNull(genApiService.getFileEntry("test-recent-key"), "Recent entry should not be evicted");
        } finally {
            genApiService.removeFileEntry("test-recent-key");
            tempDir.delete();
        }
    }

    // Fix #1: missing fileId returns 404
    @Test
    public void downloadMissingFileReturns404() throws Exception {
        mockMvc.perform(get("/api/gen/download/nonexistent-id"))
                .andExpect(status().isNotFound());
    }

    // Fix #1: existing entry past TTL returns 404 (TTL enforced at request time)
    @Test
    public void downloadExpiredEntryReturns404() throws Exception {
        String result = mockMvc.perform(post("/api/gen/clients/java")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content("{\"spec\": " + PETSTORE_SPEC + "}"))
                .andExpect(status().isOk())
                .andReturn().getResponse().getContentAsString();
        String code = new ObjectMapper().readValue(result, ResponseCode.class).getCode();

        genApiService.getFileEntry(code).setCreatedAt(Instant.now().minusSeconds(25 * 3600));

        mockMvc.perform(get("/api/gen/download/" + code))
                .andExpect(status().isNotFound());
    }

    // Fix #1: concurrent generation does not lose entries (thread-safety)
    @Test
    public void concurrentGenerationDoesNotLoseEntries() throws Exception {
        int threads = 5;
        CountDownLatch latch = new CountDownLatch(threads);
        ExecutorService executor = Executors.newFixedThreadPool(threads);
        List<String> codes = new ArrayList<>();

        for (int i = 0; i < threads; i++) {
            executor.submit(() -> {
                try {
                    String result = mockMvc.perform(post("/api/gen/clients/java")
                                    .contentType(MediaType.APPLICATION_JSON)
                                    .content("{\"spec\": " + PETSTORE_SPEC + "}"))
                            .andExpect(status().isOk())
                            .andReturn().getResponse().getContentAsString();
                    synchronized (codes) {
                        codes.add(new ObjectMapper().readValue(result, ResponseCode.class).getCode());
                    }
                } catch (Exception e) {
                    fail("Concurrent generation failed: " + e.getMessage());
                } finally {
                    latch.countDown();
                }
            });
        }

        latch.await();
        executor.shutdown();
        assertEquals(threads, codes.size(), "All concurrent generations should succeed");
        assertEquals(threads, codes.stream().distinct().count(), "All codes should be unique");
    }

    private static ServerSocket startLoopbackListener(AtomicInteger hits, String responseBody) throws IOException {
        ServerSocket server = new ServerSocket(0, 50, InetAddress.getLoopbackAddress());
        byte[] bodyBytes = responseBody.getBytes(StandardCharsets.UTF_8);
        byte[] headerBytes = ("HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: "
                + bodyBytes.length + "\r\nConnection: close\r\n\r\n").getBytes(StandardCharsets.UTF_8);
        Thread acceptor = new Thread(() -> {
            while (!server.isClosed()) {
                try (Socket client = server.accept();
                     OutputStream os = client.getOutputStream()) {
                    hits.incrementAndGet();
                    os.write(headerBytes);
                    os.write(bodyBytes);
                    os.flush();
                } catch (IOException ignored) {
                    // Server closed during teardown
                }
            }
        }, "loopback-ssrf-test-listener");
        acceptor.setDaemon(true);
        acceptor.start();
        return server;
    }

    @Test
    public void rejectsLoopbackAndFileOpenAPIUrls() throws Exception {
        AtomicInteger hits = new AtomicInteger(0);
        try (ServerSocket server = startLoopbackListener(hits, PETSTORE_SPEC)) {
            int port = server.getLocalPort();
            mockMvc.perform(post("/api/gen/clients/java")
                            .contentType(MediaType.APPLICATION_JSON)
                            .content("{\"openAPIUrl\": \"http://127.0.0.1:" + port + "/spec.json\"}"))
                    .andExpect(status().isBadRequest());
            assertEquals(0, hits.get(), "Server must not issue outbound requests to loopback openAPIUrl");

            mockMvc.perform(post("/api/gen/clients/java")
                            .contentType(MediaType.APPLICATION_JSON)
                            .content("{\"openAPIUrl\": \"" + LOCAL_PETSTORE_URL + "\"}"))
                    .andExpect(status().isBadRequest());
        }
    }

    @Test
    public void blocksLoopbackExternalRefInInlineSpecs() throws Exception {
        AtomicInteger hits = new AtomicInteger(0);
        try (ServerSocket server = startLoopbackListener(hits, "{\"type\":\"string\"}")) {
            int port = server.getLocalPort();
            String oas3Payload = "{\"spec\": {\"openapi\": \"3.0.0\", \"info\": {\"title\": \"demo\", \"version\": \"1.0.0\"}, \"paths\": {}, \"components\": {\"schemas\": {\"Remote\": {\"$ref\": \"http://127.0.0.1:" + port + "/ref.json\"}}}}}";
            mockMvc.perform(post("/api/gen/clients/java")
                            .contentType(MediaType.APPLICATION_JSON)
                            .content(oas3Payload))
                    .andExpect(status().isBadRequest());
            assertEquals(0, hits.get(), "OpenAPI 3.0 external $ref resolution must not hit loopback address");

            String swagger2Payload = "{\"spec\": {\"swagger\": \"2.0\", \"info\": {\"title\": \"demo\", \"version\": \"1.0.0\"}, \"paths\": {}, \"definitions\": {\"Remote\": {\"$ref\": \"http://127.0.0.1:" + port + "/ref.json\"}}}}";
            mockMvc.perform(post("/api/gen/clients/java")
                            .contentType(MediaType.APPLICATION_JSON)
                            .content(swagger2Payload))
                    .andExpect(status().isBadRequest());
            assertEquals(0, hits.get(), "Swagger 2.0 external $ref resolution must not hit loopback address");

            String swagger2RelativePayload = "{\"spec\": {\"swagger\": \"2.0\", \"info\": {\"title\": \"demo\", \"version\": \"1.0.0\"}, \"paths\": {}, \"definitions\": {\"Local\": {\"$ref\": \"../../../../etc/passwd\"}}}}";
            mockMvc.perform(post("/api/gen/clients/java")
                            .contentType(MediaType.APPLICATION_JSON)
                            .content(swagger2RelativePayload))
                    .andExpect(status().isBadRequest());
        }
    }

    @Test
    public void rejectsCustomNormalizerClassInOnlineGeneration() throws Exception {
        String inlineSpec = "{\"openapi\":\"3.0.0\",\"info\":{\"title\":\"Test\",\"version\":\"1.0.0\"},\"paths\":{}}";
        String clientPayload = "{\"spec\": " + inlineSpec + ", \"openapiNormalizer\": [\"NORMALIZER_CLASS=org.openapitools.codegen.OpenAPINormalizer\"]}";
        mockMvc.perform(post("/api/gen/clients/java")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(clientPayload))
                .andExpect(status().isBadRequest());

        String serverPayload = "{\"spec\": " + inlineSpec + ", \"openapiNormalizer\": [\" normalizer_class =java.lang.Object\"]}";
        mockMvc.perform(post("/api/gen/servers/spring")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(serverPayload))
                .andExpect(status().isBadRequest());
    }

    @Test
    public void allowsStandardNormalizerRulesInOnlineGeneration() throws Exception {
        String inlineSpec = "{\"openapi\":\"3.0.0\",\"info\":{\"title\":\"Test\",\"version\":\"1.0.0\"},\"paths\":{\"/pets\":{\"get\":{\"operationId\":\"getPetById\",\"responses\":{\"200\":{\"description\":\"ok\"}}}}}}";
        String payload = "{\"spec\": " + inlineSpec + ", \"openapiNormalizer\": [\"FILTER=operationId:getPetById\"]}";
        mockMvc.perform(post("/api/gen/clients/java")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(payload))
                .andExpect(status().isOk());
    }
}
