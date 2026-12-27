package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.shouldThrow
import io.kotlintest.specs.ShouldSpec
import okhttp3.OkHttpClient
import org.openapitools.client.apis.BodyApi
import org.openapitools.client.apis.QueryApi
import org.openapitools.client.infrastructure.ApiClient
import org.openapitools.client.infrastructure.RequestConfig
import org.openapitools.client.infrastructure.RequestMethod

class TextMediaTypesTest : ShouldSpec({
    should("read other text types than text/plain") {
        val server = FakeServer(contentType = "text/csv; charset=utf-8", body = "a;b")

        QueryApi(client = server.client).testQueryIntegerBooleanString() shouldBe "a;b"
    }

    should("not read a text type as an object") {
        val server = FakeServer(contentType = "text/html", body = "<html/>")

        shouldThrow<UnsupportedOperationException> { BodyApi(client = server.client).testEchoBodyPet() }
    }

    should("send other text types than text/plain") {
        val server = FakeServer()

        TextClient(server.client).send("a;b", "text/csv")

        server.requestBody() shouldBe "a;b"
        server.request.body?.contentType().toString() shouldBe "text/csv; charset=utf-8"
    }
})

private class TextClient(client: OkHttpClient) : ApiClient("http://localhost", client) {
    fun send(text: String, contentType: String) = request<String, Unit>(
        RequestConfig(
            method = RequestMethod.POST,
            path = "/",
            headers = mutableMapOf("Content-Type" to contentType),
            requiresAuthentication = false,
            body = text
        )
    )
}
