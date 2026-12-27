package org.openapitools.client

import io.kotlintest.data.forall
import io.kotlintest.shouldBe
import io.kotlintest.specs.ShouldSpec
import io.kotlintest.tables.row
import okhttp3.Interceptor
import okhttp3.MediaType.Companion.toMediaTypeOrNull
import okhttp3.OkHttpClient
import okhttp3.Protocol
import okhttp3.Request
import okhttp3.Response
import okhttp3.ResponseBody.Companion.toResponseBody
import okio.Buffer
import org.openapitools.client.apis.BodyApi
import org.openapitools.client.infrastructure.ApiClient

class DownloadFileNamesTest : ShouldSpec({
    should("read the file name from the Content-Disposition header") {
        forall(
            row("attachment; filename=\"report.pdf\"", "report.pdf"),
            row("attachment; filename=report.pdf; size=1", "report.pdf"),
            row("attachment; filename='report.pdf'", "report.pdf"),
            row("attachment; filename=\"annual report; 2026.pdf\"", "annual report; 2026.pdf"),
            row("attachment; filename=\"it's.pdf\"", "it's.pdf"),
            row("attachment; filename=\"a\\\"b.pdf\"", "a\"b.pdf"),
            row("attachment; filename*=UTF-8''%C3%9Cbersicht%20a+b.pdf", "\u00dcbersicht a+b.pdf"),
            row("attachment; filename=\"fallback.pdf\"; filename*=utf-8'en'better.pdf", "better.pdf"),
            row("attachment; filename=\"fallback.pdf\"; filename*=unknown''x.pdf", "fallback.pdf"),
            row("attachment; filename=\"../../etc/passwd\"", "passwd"),
            row("attachment; filename*=UTF-8''..%2F..%2Fetc%2Fpasswd", "passwd"),
            row("attachment; filename=\"\"", null),
            row("attachment", null)
        ) { header, fileName -> FileNameClient.read(header) shouldBe fileName }
    }

    should("keep the extension of a downloaded file whose name has a space") {
        val server = FakeServer(contentType = "image/gif", body = "gif", contentDisposition = "attachment; filename=\"my picture.gif\"")

        val file = BodyApi(client = server.client).testBinaryGif()

        file.name.startsWith("my picture") shouldBe true
        file.extension shouldBe "gif"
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

private object FileNameClient : ApiClient("http://localhost") {
    fun read(contentDisposition: String): String? = fileNameFromContentDisposition(contentDisposition)
}
