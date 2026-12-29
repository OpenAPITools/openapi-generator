package org.openapitools.client;

import okhttp3.RequestBody;
import okio.Buffer;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import retrofit2.Call;
import retrofit2.http.Body;
import retrofit2.http.Headers;
import retrofit2.http.PUT;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;

class FileUploadTest {
    interface UploadApi {
        @Headers("Content-Type: application/octet-stream")
        @PUT("avatar")
        Call<Void> upload(@Body File file);
    }

    @Test
    void sendsRawFileContents(@TempDir Path directory) throws IOException {
        byte[] bytes = {0, (byte) 0xff, 13, 10, 42};
        Path file = Files.write(directory.resolve("avatar.bin"), bytes);
        UploadApi api = new ApiClient().createService(UploadApi.class);
        RequestBody body = api.upload(file.toFile()).request().body();

        assertEquals("application/octet-stream", body.contentType().toString());
        Buffer buffer = new Buffer();
        body.writeTo(buffer);
        assertArrayEquals(bytes, buffer.readByteArray());
    }
}
