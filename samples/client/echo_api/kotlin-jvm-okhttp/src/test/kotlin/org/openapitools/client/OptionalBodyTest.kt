package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.specs.ShouldSpec
import org.openapitools.client.apis.BodyApi

/** An optional request body can be left out, whatever its media type is. */
class OptionalBodyTest : ShouldSpec() {
    init {
        should("send an empty body if a binary body is left out") {
            val server = FakeServer()

            BodyApi("http://localhost", server.client).testBodyApplicationOctetstreamBinary(null)

            server.requestBody() shouldBe ""
        }
    }
}
