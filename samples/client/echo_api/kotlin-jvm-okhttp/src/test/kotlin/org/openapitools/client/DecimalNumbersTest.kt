package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.specs.ShouldSpec
import org.openapitools.client.infrastructure.Serializer
import java.math.BigDecimal
import java.math.BigInteger
import org.openapitools.client.models.ApiNumberPropertiesOnly

class DecimalNumbersTest : ShouldSpec({
    val adapter = Serializer.moshi.adapter(ApiNumberPropertiesOnly::class.java)

    should("write a decimal as a JSON number without losing precision") {
        adapter.toJson(ApiNumberPropertiesOnly(number = BigDecimal("12345678901234567890.10"))) shouldBe """{"number":12345678901234567890.10}"""
    }

    should("write a big integer as a JSON number") {
        Serializer.moshi.adapter(BigInteger::class.java).toJson(BigInteger("12345678901234567890")) shouldBe "12345678901234567890"
    }

    should("read a decimal from a JSON number and from a string") {
        adapter.fromJson("""{"number":1.50}""")?.number shouldBe BigDecimal("1.50")
        adapter.fromJson("""{"number":"1.50"}""")?.number shouldBe BigDecimal("1.50")
    }
})
