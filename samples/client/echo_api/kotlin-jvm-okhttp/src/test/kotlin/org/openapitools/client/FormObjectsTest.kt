package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.specs.ShouldSpec
import org.openapitools.client.infrastructure.ApiClient
import org.openapitools.client.infrastructure.PartConfig
import org.openapitools.client.infrastructure.RequestConfig
import org.openapitools.client.infrastructure.RequestMethod
import org.openapitools.client.models.ApiTag

private class FormObjectsClient(server: FakeServer) : ApiClient("http://localhost", server.client) {
    fun send(field: PartConfig<*>) {
        val headers = mutableMapOf("Content-Type" to "application/x-www-form-urlencoded")
        request<Map<String, PartConfig<*>>, Unit>(RequestConfig(RequestMethod.POST, "/form", headers = headers, requiresAuthentication = false, body = mapOf("tag" to field)))
    }
}

class FormObjectsTest : ShouldSpec() {
    init {
        should("send an object as JSON") {
            sentForm(ApiTag(1, "new")) shouldBe "tag=%7B%22id%22%3A1%2C%22name%22%3A%22new%22%7D"
        }

        should("send a list of objects as one field per object") {
            sentForm(listOf(ApiTag(1), ApiTag(2))) shouldBe "tag=%7B%22id%22%3A1%7D&tag=%7B%22id%22%3A2%7D"
        }

        should("send an empty field if an object is left out") {
            sentForm(null) shouldBe "tag="
        }
    }

    private fun sentForm(value: Any?): String {
        val server = FakeServer()
        FormObjectsClient(server).send(PartConfig(body = value, headers = mutableMapOf("Content-Type" to "application/json")))
        return server.requestBody()
    }
}
