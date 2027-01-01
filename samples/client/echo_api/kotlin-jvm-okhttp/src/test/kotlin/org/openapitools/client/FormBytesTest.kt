package org.openapitools.client

import io.kotlintest.matchers.string.shouldContain
import io.kotlintest.shouldBe
import io.kotlintest.specs.ShouldSpec
import org.openapitools.client.infrastructure.ApiClient
import org.openapitools.client.infrastructure.PartConfig
import org.openapitools.client.infrastructure.RequestConfig
import org.openapitools.client.infrastructure.RequestMethod

private class FormBytesClient(server: FakeServer) : ApiClient("http://localhost", server.client) {
    fun send(contentType: String, value: Any) {
        val form: Map<String, PartConfig<*>> = mapOf("data" to PartConfig(body = value))
        request<Map<String, PartConfig<*>>, Unit>(
            RequestConfig(RequestMethod.POST, "/upload", headers = mutableMapOf("Content-Type" to contentType), requiresAuthentication = false, body = form))
    }
}

class FormBytesTest : ShouldSpec() {
    init {
        should("send bytes as the content of a part") {
            val server = FakeServer()

            FormBytesClient(server).send("multipart/form-data", "hello".toByteArray())

            server.requestBody().replace("\r\n", "\n") shouldContain "\n\nhello\n--"
        }

        should("send bytes in lists and in urlencoded forms as Base64") {
            val multipart = FakeServer()
            val urlencoded = FakeServer()

            FormBytesClient(multipart).send("multipart/form-data", listOf("hello".toByteArray()))
            FormBytesClient(urlencoded).send("application/x-www-form-urlencoded", "hello".toByteArray())

            multipart.requestBody() shouldContain "aGVsbG8="
            urlencoded.requestBody() shouldBe "data=aGVsbG8%3D"
        }
    }
}
