package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.specs.ShouldSpec
import org.openapitools.client.apis.QueryApi
import org.openapitools.client.models.ApiPet
import org.openapitools.client.models.ApiTestQueryStyleFormExplodeTrueArrayStringQueryObjectParameter

class QueryObjectArraysTest : ShouldSpec({
    should("repeat the name for every item of an array in a form style object") {
        val server = FakeServer()
        val query = ApiTestQueryStyleFormExplodeTrueArrayStringQueryObjectParameter(propertyValues = listOf("a", "b"))

        QueryApi(client = server.client).testQueryStyleFormExplodeTrueArrayString(query)

        server.request.url.queryParameterValues("values") shouldBe listOf("a", "b")
    }

    should("repeat the name for every item of an array in a deepObject") {
        val server = FakeServer()

        QueryApi(client = server.client).testQueryStyleDeepObjectExplodeTrueObject(ApiPet(name = "rex", photoUrls = listOf("a", "b")))

        server.request.url.queryParameterValues("query_object[photoUrls]") shouldBe listOf("a", "b")
    }

    should("omit an empty array") {
        val server = FakeServer()

        QueryApi(client = server.client).testQueryStyleFormExplodeTrueObject(ApiPet(name = "rex", photoUrls = emptyList()))

        server.request.url.queryParameterNames shouldBe setOf("name")
    }
})
