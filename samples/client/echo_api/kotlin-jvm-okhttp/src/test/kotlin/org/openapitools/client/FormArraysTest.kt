package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.specs.ShouldSpec
import okhttp3.OkHttpClient
import org.openapitools.client.infrastructure.ApiClient
import org.openapitools.client.infrastructure.PartConfig
import org.openapitools.client.infrastructure.RequestConfig
import org.openapitools.client.infrastructure.RequestMethod

class FormArraysTest : ShouldSpec({
    should("repeat the name for every item of an array in a url-encoded form") {
        val server = FakeServer()

        FormClient(server.client).send(mapOf("tags" to PartConfig(body = listOf("a", "b & c")), "name" to PartConfig(body = "rex")))

        server.requestBody() shouldBe "tags=a&tags=b+%26+c&name=rex"
    }

    should("join nested collections without brackets") {
        FormClient(OkHttpClient()).text(listOf(listOf(1, 2), 3)) shouldBe "1,2,3"
        FormClient(OkHttpClient()).text(arrayOf("a", "b")) shouldBe "a,b"
    }
})

private class FormClient(client: OkHttpClient) : ApiClient("http://localhost", client) {
    fun send(fields: Map<String, PartConfig<*>>) = request<Map<String, PartConfig<*>>, Unit>(
        RequestConfig(
            method = RequestMethod.POST,
            path = "/",
            headers = mutableMapOf("Content-Type" to "application/x-www-form-urlencoded"),
            requiresAuthentication = false,
            body = fields
        )
    )

    fun text(value: Any?): String = parameterToString(value)
}
