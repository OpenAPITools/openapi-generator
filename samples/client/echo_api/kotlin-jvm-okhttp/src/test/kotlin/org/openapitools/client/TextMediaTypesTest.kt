package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.shouldThrow
import io.kotlintest.specs.ShouldSpec
import okhttp3.Interceptor
import okhttp3.MediaType.Companion.toMediaTypeOrNull
import okhttp3.OkHttpClient
import okhttp3.Protocol
import okhttp3.Request
import okhttp3.Response
import okhttp3.ResponseBody.Companion.toResponseBody
import okio.Buffer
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

/** Answers every request itself and remembers it, so that these tests need no server. */
private class FakeServer(
    private val code: Int = 200,
    private val contentType: String? = "text/plain",
    private val body: String = "",
    private val contentDisposition: String? = null
) : Interceptor {
    lateinit var request: Request
    val client: OkHttpClient = OkHttpClient.Builder().addInterceptor(this).build()

    override fun intercept(chain: Interceptor.Chain): Response {
        request = chain.request()
        return Response.Builder().request(request).protocol(Protocol.HTTP_1_1).code(code).message("message")
            .apply { contentType?.let { header("Content-Type", it) } }
            .apply { contentDisposition?.let { header("Content-Disposition", it) } }
            .body(body.toResponseBody(contentType?.toMediaTypeOrNull()))
            .build()
    }

    fun requestBody(): String = Buffer().also { request.body?.writeTo(it) }.readUtf8()
}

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
