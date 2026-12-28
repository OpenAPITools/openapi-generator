package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.shouldThrow
import io.kotlintest.specs.ShouldSpec
import org.openapitools.client.apis.BodyApi
import org.openapitools.client.models.ApiPet

class EmptySuccessBodyTest : ShouldSpec({
    should("explain that a required response body is missing") {
        val api = BodyApi(client = FakeServer(contentType = "application/json", body = "").client)

        val exception = shouldThrow<IllegalStateException> { api.testEchoBodyPet() }

        exception.message shouldBe "The API returned no content with status code 200, but the operation testEchoBodyPet requires it."
    }

    should("still return the body if there is one") {
        val api = BodyApi(client = FakeServer(contentType = "application/json", body = """{"name":"rex","photoUrls":[]}""").client)

        api.testEchoBodyPet() shouldBe ApiPet(name = "rex", photoUrls = emptyList())
    }

    should("still return null from the function with HTTP information") {
        val response = BodyApi(client = FakeServer(contentType = "application/json", body = "").client).testEchoBodyPetWithHttpInfo(null)

        response.statusCode shouldBe 200
    }
})
