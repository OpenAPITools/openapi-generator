package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.specs.ShouldSpec
import org.openapitools.client.apis.QueryApi
import org.openapitools.client.infrastructure.ResponseType

class NotModifiedTest : ShouldSpec({
    listOf(301, 304, 305, 399).forEach { code ->
        should("report status code $code as a redirection") {
            val response = QueryApi(client = FakeServer(code = code).client).testQueryIntegerBooleanStringWithHttpInfo(null, null, null)

            response.responseType shouldBe ResponseType.Redirection
            response.statusCode shouldBe code
        }
    }

    should("still report status code 500 as a server error") {
        val response = QueryApi(client = FakeServer(code = 500).client).testQueryIntegerBooleanStringWithHttpInfo(null, null, null)

        response.responseType shouldBe ResponseType.ServerError
    }
})
