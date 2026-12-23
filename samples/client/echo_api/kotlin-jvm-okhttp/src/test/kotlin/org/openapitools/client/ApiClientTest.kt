package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.specs.ShouldSpec
import okhttp3.Interceptor
import okhttp3.OkHttpClient
import okhttp3.Protocol
import okhttp3.Request
import okhttp3.Response
import okhttp3.ResponseBody.Companion.toResponseBody
import org.openapitools.client.infrastructure.ApiClient
import org.openapitools.client.infrastructure.RequestConfig
import org.openapitools.client.infrastructure.RequestMethod

class ApiClientTest : ShouldSpec({

    should("fall back to octet-stream when the content type of the bytes is unknown") {
        TestApiClient().contentTypeOf(byteArrayOf(1, 2, 3)) shouldBe "application/octet-stream"
    }

    should("recognize the content type of known bytes") {
        TestApiClient().contentTypeOf("<html>".toByteArray()) shouldBe "text/html"
    }

    should("ignore case and parameters of the content type when serializing the body") {
        val request = TestApiClient().post("text", mutableMapOf("Content-Type" to "Text/Plain; charset=utf-8"))

        request.header("Content-Type") shouldBe "Text/Plain; charset=utf-8"
        request.body?.contentLength() shouldBe "text".length.toLong()
    }

    should("default to JSON when neither content type nor accept is set") {
        val request = TestApiClient().post("text", mutableMapOf())

        request.header("Content-Type") shouldBe "application/json"
        request.header("Accept") shouldBe "application/json"
        request.body?.contentLength() shouldBe "\"text\"".length.toLong()
    }
})

private class TestApiClient(
    private val recorder: RecordingInterceptor = RecordingInterceptor()
) : ApiClient("http://localhost", OkHttpClient.Builder().addInterceptor(recorder).build()) {

    fun contentTypeOf(bytes: ByteArray): String = guessContentTypeFromByteArray(bytes)

    fun post(body: String, headers: MutableMap<String, String>): Request {
        request<String, Unit>(
            RequestConfig(
                method = RequestMethod.POST,
                path = "/",
                headers = headers,
                requiresAuthentication = false,
                body = body
            )
        )
        return recorder.requests.single()
    }
}

/** Answers every request itself, so that no server is needed. */
private class RecordingInterceptor : Interceptor {
    val requests = mutableListOf<Request>()

    override fun intercept(chain: Interceptor.Chain): Response {
        requests += chain.request()
        return Response.Builder()
            .request(chain.request())
            .protocol(Protocol.HTTP_1_1)
            .code(200)
            .message("OK")
            .body("".toResponseBody())
            .build()
    }
}
