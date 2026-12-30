package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.specs.ShouldSpec
import org.openapitools.client.apis.AuthApi
import org.openapitools.client.apis.QueryApi

class OperationSecurityTest : ShouldSpec({
    should("send credentials to an operation with a security requirement") {
        val server = FakeServer()

        AuthApi(client = server.client).apply { userCredentialsProvider = { "user" to "secret" } }.testAuthHttpBasic()

        server.request.header("Authorization") shouldBe "Basic dXNlcjpzZWNyZXQ="
    }

    should("send only the credentials of the security scheme that the operation requires") {
        val server = FakeServer()

        AuthApi(client = server.client).apply {
            userCredentialsProvider = { "user" to "secret" }
            accessTokenProvider = { "token" }
        }.testAuthHttpBearer()

        server.request.header("Authorization") shouldBe "Bearer token"
    }

    should("not send credentials to an operation without a security requirement") {
        val server = FakeServer()

        QueryApi(client = server.client).apply { userCredentialsProvider = { "user" to "secret" } }.testQueryIntegerBooleanString()

        server.request.header("Authorization") shouldBe null
    }
})
