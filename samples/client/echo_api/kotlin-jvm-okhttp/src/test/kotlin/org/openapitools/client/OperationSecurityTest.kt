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

    should("not send credentials to an operation without a security requirement") {
        val server = FakeServer()

        QueryApi(client = server.client).apply { userCredentialsProvider = { "user" to "secret" } }.testQueryIntegerBooleanString()

        server.request.header("Authorization") shouldBe null
    }
})
