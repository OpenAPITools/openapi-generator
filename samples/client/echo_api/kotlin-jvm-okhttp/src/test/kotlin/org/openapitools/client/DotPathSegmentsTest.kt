package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.shouldThrow
import io.kotlintest.specs.ShouldSpec
import org.openapitools.client.apis.PathApi
import org.openapitools.client.models.ApiStringEnumRef

class DotPathSegmentsTest : ShouldSpec({
    fun requestWith(pathString: String): FakeServer {
        val server = FakeServer()
        PathApi(client = server.client).testsPathStringPathStringIntegerPathIntegerEnumNonrefStringPathEnumRefStringPath(
            pathString,
            1,
            PathApi.EnumNonrefStringPathTestsPathStringPathStringIntegerPathIntegerEnumNonrefStringPathEnumRefStringPath.success,
            ApiStringEnumRef.success
        )
        return server
    }

    listOf("", ".", "..").forEach { value ->
        should("reject the path parameter \"$value\"") {
            shouldThrow<IllegalStateException> { requestWith(value) }
        }
    }

    should("still encode path parameters") {
        requestWith("a/b c...").request.url.encodedPath.startsWith("/path/string/a%2Fb%20c.../integer/1/") shouldBe true
    }
})
