package org.openapitools.client;

import com.sun.net.httpserver.HttpExchange;
import com.sun.net.httpserver.HttpServer;
import org.apache.hc.client5.http.impl.async.CloseableHttpAsyncClient;
import org.apache.hc.client5.http.impl.async.HttpAsyncClients;
import org.apache.hc.core5.reactor.IOReactorStatus;
import org.apache.hc.core5.util.TimeValue;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Timeout;
import org.junit.jupiter.api.io.TempDir;
import org.openapitools.client.api.PetApi;
import org.openapitools.client.model.Pet;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Collections;
import java.util.Random;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.*;

@Timeout(20)
class AsyncClientTest {
    private final ExecutorService workers = Executors.newCachedThreadPool();
    private final CountDownLatch release = new CountDownLatch(1);
    private HttpServer server;
    private ApiClient client;
    private PetApi api;

    @BeforeEach
    void start() throws IOException {
        server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        server.setExecutor(workers);
        server.start();
        client = new ApiClient().setBasePath("http://127.0.0.1:" + server.getAddress().getPort());
        api = new PetApi(client);
    }

    @AfterEach
    void stop() throws IOException {
        release.countDown();
        server.stop(0);
        workers.shutdownNow();
        client.close();
    }

    private static void reply(HttpExchange exchange, int status, String json) throws IOException {
        byte[] bytes = json.getBytes(StandardCharsets.UTF_8);
        exchange.getResponseHeaders().set("Content-Type", "application/json");
        exchange.sendResponseHeaders(status, bytes.length == 0 ? -1 : bytes.length);
        if (bytes.length > 0) {
            exchange.getResponseBody().write(bytes);
        }
        exchange.close();
    }

    private static void await(CountDownLatch latch) throws IOException {
        try {
            if (!latch.await(10, TimeUnit.SECONDS)) {
                throw new IOException("Timed out waiting for the client");
            }
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw new IOException(e);
        }
    }

    private static byte[] readBytes(InputStream input) throws IOException {
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        byte[] buffer = new byte[4096];
        int n;
        while ((n = input.read(buffer)) != -1) {
            out.write(buffer, 0, n);
        }
        return out.toByteArray();
    }

    private static String read(InputStream input) throws IOException {
        return new String(readBytes(input), StandardCharsets.UTF_8);
    }

    private static long fileCount(Path directory) throws IOException {
        try (Stream<Path> files = Files.list(directory)) {
            return files.count();
        }
    }

    private static ApiException failure(CompletableFuture<?> request) {
        ExecutionException ex = assertThrows(ExecutionException.class, () -> request.get(5, TimeUnit.SECONDS));
        assertTrue(ex.getCause() instanceof ApiException, ex::toString);
        return (ApiException) ex.getCause();
    }

    @Test
    void concurrentRequestsKeepTheirOwnHeaders() throws Exception {
        CountDownLatch first = new CountDownLatch(1);
        AtomicInteger requests = new AtomicInteger();
        server.createContext("/pets/", exchange -> {
            requests.incrementAndGet();
            String id = exchange.getRequestHeaders().getFirst("X-Id");
            if ("1".equals(id)) {
                first.countDown();
                await(release);
            }
            exchange.getResponseHeaders().set("ETag", id);
            reply(exchange, 200, "{\"name\":\"" + id + "\"}");
        });
        CompletableFuture<ApiResponse<Pet>> slow = api.getPetByIdWithHttpInfo(1L, Collections.singletonMap("X-Id", "1"));
        assertTrue(first.await(5, TimeUnit.SECONDS));
        ApiResponse<Pet> fast = api.getPetByIdWithHttpInfo(2L, Collections.singletonMap("X-Id", "2")).get();
        assertFalse(slow.isDone());
        release.countDown();
        assertEquals("2", fast.getData().getName());
        assertEquals(Collections.singletonList("2"), fast.getHeaders().get("Etag"));
        assertEquals("1", slow.get().getData().getName());
        assertEquals(Collections.singletonList("1"), slow.get().getHeaders().get("Etag"));
        assertEquals(2, requests.get());
    }

    @Test
    void jsonBodyAndEmptyResponses() throws Exception {
        server.createContext("/pets", exchange -> {
            if ("POST".equals(exchange.getRequestMethod())) {
                reply(exchange, 201, read(exchange.getRequestBody()));
            } else {
                exchange.getResponseHeaders().set("X-Deleted", "yes");
                reply(exchange, 204, "");
            }
        });
        Pet pet = new Pet().name("Milo");
        assertEquals("Milo", api.addPet(pet).get().getName());
        assertEquals(201, api.addPetWithHttpInfo(pet).get().getStatusCode());
        assertNull(api.deletePet(1L).get());
        ApiResponse<Void> response = api.deletePetWithHttpInfo(1L).get();
        assertEquals(204, response.getStatusCode());
        assertNull(response.getData());
        assertEquals(Collections.singletonList("yes"), response.getHeaders().get("X-deleted"));
    }

    @Test
    void invalidRequestsAndResponsesFailTheFuture() throws Exception {
        AtomicInteger requests = new AtomicInteger();
        server.createContext("/pets/", exchange -> {
            requests.incrementAndGet();
            exchange.getResponseHeaders().set("Retry-After", "60");
            switch (exchange.getRequestURI().getPath()) {
                case "/pets/1": reply(exchange, 422, "busy"); break;
                case "/pets/2": reply(exchange, 404, ""); break;
                default: reply(exchange, 200, "{");
            }
        });
        assertEquals(400, failure(api.getPetById(null)).getCode());
        assertEquals(400, failure(api.getPetByIdWithHttpInfo(null, Collections.emptyMap())).getCode());
        assertEquals(0, requests.get());
        ApiException error = failure(api.getPetById(1L));
        assertEquals(422, error.getCode());
        assertEquals("busy", error.getResponseBody());
        assertEquals(Collections.singletonList("60"), error.getResponseHeaders().get("Retry-after"));
        assertEquals(404, failure(api.getPetByIdWithHttpInfo(2L)).getCode());
        assertNotNull(failure(api.getPetById(3L)).getCause());
    }

    @Test
    void directInvocationAndDefaultHeaders() throws Exception {
        server.createContext("/pets/42", exchange -> {
            String name = exchange.getRequestHeaders().getFirst("X-Name");
            reply(exchange, 200, "{\"name\":\"" + name + "\"}");
        });
        client.addDefaultHeader("X-Name", "Milo");
        CompletableFuture<Void> result = api.invokeAPI("/pets/42", "GET");
        assertNull(result.get());
        assertEquals("Milo", api.getPetById(42L).get().getName());
    }

    @Test
    void closeOnlyShutsDownTheOwnedTransport() throws Exception {
        server.createContext("/pets/", exchange -> reply(exchange, 200, "{}"));
        CloseableHttpAsyncClient owned;
        try (ApiClient local = new ApiClient().setBasePath(client.getBasePath())) {
            assertNotNull(new PetApi(local).getPetById(1L).get());
            owned = local.getHttpClient();
            assertEquals(IOReactorStatus.ACTIVE, owned.getStatus());
        }
        assertEquals(IOReactorStatus.SHUT_DOWN, owned.getStatus());

        try (CloseableHttpAsyncClient shared = HttpAsyncClients.createDefault()) {
            shared.start();
            try (ApiClient other = new ApiClient(shared).setBasePath(client.getBasePath())) {
                assertNotNull(new PetApi(other).getPetById(1L).get());
            }
            assertNotNull(api.getPetById(2L).get());
            CloseableHttpAsyncClient replaced = client.getHttpClient();
            client.setHttpClient(shared);
            replaced.awaitShutdown(TimeValue.ofSeconds(5));
            assertEquals(IOReactorStatus.SHUT_DOWN, replaced.getStatus());
            assertNotNull(api.getPetById(3L).get());
            client.close();
            assertEquals(IOReactorStatus.ACTIVE, shared.getStatus());
        }
    }

    @Test
    void timeoutAndCancellation() throws Exception {
        CountDownLatch started = new CountDownLatch(2);
        server.createContext("/pets/", exchange -> {
            started.countDown();
            await(release);
            reply(exchange, 200, "{}");
        });
        CompletableFuture<Pet> body = api.getPetById(1L);
        CompletableFuture<ApiResponse<Pet>> info = api.getPetByIdWithHttpInfo(2L);
        assertTrue(started.await(5, TimeUnit.SECONDS));
        assertTrue(body.cancel(true));
        assertTrue(info.cancel(true));
        client.setReadTimeout(300);
        assertTrue(failure(api.getPetById(3L)).getCause() instanceof java.net.SocketTimeoutException);
    }

    @Test
    void urlEncodedForm() throws Exception {
        AtomicReference<String> form = new AtomicReference<>();
        server.createContext("/name", exchange -> {
            form.set(read(exchange.getRequestBody()));
            reply(exchange, 204, "");
        });
        api.updateName("Tom & Jerry").get();
        assertEquals("name=Tom+%26+Jerry", form.get());
    }

    @Test
    void requestPreparationFailureDoesNotReachTheServer() throws Exception {
        AtomicInteger requests = new AtomicInteger();
        server.createContext("/pets", exchange -> {
            requests.incrementAndGet();
            reply(exchange, 201, "{}");
        });
        Pet invalid = new Pet() {
            @Override
            public String getName() {
                throw new IllegalStateException("Cannot encode this pet");
            }
        };
        assertNotNull(failure(api.addPet(invalid)).getCause());
        assertEquals(0, requests.get());
    }

    @Test
    void fileAndMultipartUploads(@TempDir Path directory) throws Exception {
        byte[] bytes = new byte[256 * 1024 + 3];
        new Random(42).nextBytes(bytes);
        Path file = Files.write(directory.resolve("photo.bin"), bytes);
        AtomicReference<byte[]> body = new AtomicReference<>();
        AtomicReference<String> type = new AtomicReference<>();
        server.createContext("/photo", exchange -> {
            type.set(exchange.getRequestHeaders().getFirst("Content-Type"));
            body.set(readBytes(exchange.getRequestBody()));
            reply(exchange, 204, "");
        });
        api.uploadPhoto(file.toFile()).get();
        assertEquals("application/octet-stream", type.get());
        assertArrayEquals(bytes, body.get());

        api.uploadNamedPhoto("Milo", file.toFile()).get();
        assertTrue(type.get().startsWith("multipart/form-data;"));
        String boundary = type.get().split("boundary=")[1].split(";")[0].replace("\"", "");
        String multipart = new String(body.get(), StandardCharsets.ISO_8859_1);
        assertTrue(multipart.startsWith("--" + boundary + "\r\n"));
        assertTrue(multipart.contains("name=\"name\""));
        assertTrue(multipart.contains("\r\n\r\nMilo\r\n"));
        assertTrue(multipart.contains("name=\"photo\"; filename=\"photo.bin\""));
        assertTrue(multipart.contains("\r\n\r\n" + new String(bytes, StandardCharsets.ISO_8859_1) + "\r\n"));
        assertTrue(multipart.endsWith("--" + boundary + "--\r\n"));
        assertArrayEquals(bytes, Files.readAllBytes(file));
    }

    @Test
    void downloadUsesConfiguredDirectoryAndPreservesHttpErrors(@TempDir Path directory) throws Exception {
        byte[] bytes = new byte[128 * 1024 + 1];
        new Random(42).nextBytes(bytes);
        AtomicInteger calls = new AtomicInteger();
        client.setTempFolderPath(directory.toString());
        server.createContext("/photo", exchange -> {
            if (calls.incrementAndGet() == 1) {
                reply(exchange, 404, "missing");
                return;
            }
            exchange.getResponseHeaders().set("Content-Disposition", "attachment; filename=\"photo.bin\"");
            exchange.sendResponseHeaders(200, 0);
            exchange.getResponseBody().write(bytes);
            exchange.close();
        });
        ApiException error = failure(api.downloadPhoto());
        assertEquals(404, error.getCode());
        assertEquals("missing", error.getResponseBody());
        assertEquals(0, fileCount(directory));
        Path result = api.downloadPhotoWithHttpInfo().get().getData().toPath();
        assertEquals(directory, result.getParent());
        assertTrue(result.getFileName().toString().endsWith(".bin"));
        assertArrayEquals(bytes, Files.readAllBytes(result));
    }

    @Test
    void cancellationRemovesPartialDownload(@TempDir Path directory) throws Exception {
        client.setTempFolderPath(directory.toString());
        server.createContext("/photo", exchange -> {
            exchange.sendResponseHeaders(200, 0);
            exchange.getResponseBody().write(new byte[64 * 1024]);
            exchange.getResponseBody().flush();
            await(release);
            exchange.close();
        });
        CompletableFuture<?> download = api.downloadPhoto();
        long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5);
        while (fileCount(directory) == 0 && System.nanoTime() < deadline) {
            Thread.sleep(10);
        }
        assertEquals(1, fileCount(directory));
        assertTrue(download.cancel(true));
        assertEquals(0, fileCount(directory));
    }
}
