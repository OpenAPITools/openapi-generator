package org.openapitools.client.infrastructure

import io.kotlintest.shouldBe
import io.kotlintest.specs.ShouldSpec
import okio.Buffer
import retrofit2.Call
import retrofit2.http.Body
import retrofit2.http.Headers
import retrofit2.http.PUT
import java.io.File
import java.nio.file.Files

class FileUploadTest : ShouldSpec() {
    interface UploadApi {
        @Headers("Content-Type: image/png")
        @PUT("avatar")
        fun upload(@Body file: File): Call<Unit>
    }

    init {
        should("send the raw file contents with the declared media type") {
            val bytes = byteArrayOf(0, -1, 13, 10, 42)
            val file = Files.createTempFile("avatar", ".png")
            try {
                Files.write(file, bytes)
                val api = ApiClient().createService(UploadApi::class.java)
                val body = requireNotNull(api.upload(file.toFile()).request().body)
                body.contentType().toString() shouldBe "image/png"
                val buffer = Buffer()
                body.writeTo(buffer)
                buffer.readByteArray().contentEquals(bytes) shouldBe true
            } finally {
                Files.deleteIfExists(file)
            }
        }
    }
}
