package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.specs.ShouldSpec
import java.io.File
import org.openapitools.client.apis.BodyApi
import org.openapitools.client.infrastructure.ApiClient

class UploadFileNamesTest : ShouldSpec({
    fun dispositionOf(fileName: String): String {
        val server = FakeServer()
        val file = File(java.nio.file.Files.createTempDirectory("upload").toFile().apply { deleteOnExit() }, fileName).apply { writeText("content"); deleteOnExit() }

        BodyApi(client = server.client).testBodyMultipartFormdataSingleBinary(file)

        return server.requestBody().lines().single { it.startsWith("Content-Disposition") }
    }

    should("send a plain file name unchanged") {
        dispositionOf("report 1.txt") shouldBe "Content-Disposition: form-data; name=\"my-file\"; filename=\"report 1.txt\""
    }

    should("send a file name with non-ASCII characters as UTF-8") {
        dispositionOf("\u00dcbersicht.txt") shouldBe "Content-Disposition: form-data; name=\"my-file\"; filename=\"\u00dcbersicht.txt\""
    }

    should("escape line breaks and quotes in a file name") {
        val client = object : ApiClient("http://localhost") {
            fun disposition(name: String, fileName: String) = buildPartHeaders(name, mapOf("Content-Type" to "text/plain"), fileName)["Content-Disposition"]
        }

        client.disposition("a\"b", "c\"\r\nd.txt") shouldBe "form-data; name=\"a%22b\"; filename=\"c%22%0D%0Ad.txt\""
    }
})
