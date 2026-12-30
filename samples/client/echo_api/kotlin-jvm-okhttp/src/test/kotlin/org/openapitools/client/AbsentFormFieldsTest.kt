package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.specs.ShouldSpec
import okhttp3.OkHttpClient
import org.openapitools.client.apis.BodyApi
import org.openapitools.client.apis.FormApi
import org.openapitools.client.infrastructure.ApiClient
import org.openapitools.client.infrastructure.PartConfig
import org.openapitools.client.infrastructure.RequestConfig
import org.openapitools.client.infrastructure.RequestMethod

class AbsentFormFieldsTest : ShouldSpec({
    should("omit absent fields of a url-encoded form") {
        val server = FakeServer()

        FormApi(client = server.client).testFormIntegerBooleanString(booleanForm = true)

        server.requestBody() shouldBe "boolean_form=true"
    }

    should("still send fields with an empty value") {
        val server = FakeServer()

        FormApi(client = server.client).testFormIntegerBooleanString(stringForm = "")

        server.requestBody() shouldBe "string_form="
    }

    should("send a multipart body without parts if every field is absent") {
        val server = FakeServer()

        BodyApi(client = server.client).testBodyMultipartFormdataSingleBinary(null)

        val boundary = server.request.body?.contentType()?.parameter("boundary")
        server.requestBody() shouldBe "--$boundary--\r\n"
    }

    should("omit only the absent parts of a multipart body") {
        val server = FakeServer()

        MultipartClient(server.client).send(mapOf("absent" to PartConfig(body = null), "present" to PartConfig(body = "text")))

        server.requestBody().contains("absent") shouldBe false
        server.requestBody().contains("name=\"present\"") shouldBe true
    }
})

private class MultipartClient(client: OkHttpClient) : ApiClient("http://localhost", client) {
    fun send(parts: Map<String, PartConfig<*>>) = request<Map<String, PartConfig<*>>, Unit>(
        RequestConfig(
            method = RequestMethod.POST,
            path = "/",
            headers = mutableMapOf("Content-Type" to "multipart/form-data"),
            requiresAuthentication = false,
            body = parts
        )
    )
}
