package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.specs.ShouldSpec
import org.openapitools.client.apis.PathApi
import org.openapitools.client.models.ApiStringEnumRef

/** Square brackets are not allowed in the path of a URL (RFC 3986), but OkHttp does not encode them. */
class PathBracketsTest : ShouldSpec() {
    init {
        should("encode square brackets in a path parameter") {
            val server = FakeServer()

            PathApi("http://localhost", server.client).testsPathStringPathStringIntegerPathIntegerEnumNonrefStringPathEnumRefStringPath(
                "a[1]/b", 2, PathApi.EnumNonrefStringPathTestsPathStringPathStringIntegerPathIntegerEnumNonrefStringPathEnumRefStringPath.success, ApiStringEnumRef.success)

            server.request.url.encodedPath shouldBe "/path/string/a%5B1%5D%2Fb/integer/2/success/success"
        }
    }
}
