package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.specs.ShouldSpec
import org.openapitools.client.infrastructure.ApiClient
import org.openapitools.client.infrastructure.RequestConfig
import org.openapitools.client.infrastructure.RequestMethod
import java.io.File

private class UploadClient(server: FakeServer) : ApiClient("http://localhost", server.client) {
    fun <T> upload(body: T, contentType: String?) {
        val headers = contentType?.let { mutableMapOf("Content-Type" to it) } ?: mutableMapOf()
        request<Any, Unit>(RequestConfig(RequestMethod.POST, "/upload", headers = headers, requiresAuthentication = false, body = body as Any))
    }
}

/** Files, bytes and strings need no serializer, so they can be sent with any media type. */
class OtherMediaTypesTest : ShouldSpec() {
    init {
        should("send a file with the declared media type") {
            val server = FakeServer()

            UploadClient(server).upload(fileWithContent("image"), "image/png")

            server.request.body?.contentType().toString() shouldBe "image/png"
            server.requestBody() shouldBe "image"
        }

        should("guess the media type of a file if none is declared") {
            val server = FakeServer()

            UploadClient(server).upload(fileWithContent("image"), null)

            server.request.body?.contentType().toString() shouldBe "image/png"
        }

        should("send bytes as octet stream if no media type is declared") {
            val server = FakeServer()

            UploadClient(server).upload("bytes".toByteArray(), null)

            server.request.body?.contentType().toString() shouldBe "application/octet-stream"
            server.requestBody() shouldBe "bytes"
        }

        should("send a string as it is") {
            for (contentType in listOf("text/csv", "application/xml", "application/yaml")) {
                val server = FakeServer()

                UploadClient(server).upload("a;b", contentType)

                server.request.header("Content-Type") shouldBe contentType
                server.requestBody() shouldBe "a;b"
            }
        }
    }

    private fun fileWithContent(content: String): File =
        File.createTempFile("upload", ".png").apply { deleteOnExit(); writeText(content) }
}
