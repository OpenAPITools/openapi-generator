package org.openapitools.client

import io.kotlintest.shouldBe
import io.kotlintest.specs.ShouldSpec
import org.openapitools.client.infrastructure.Serializer

class ByteFormatTest : ShouldSpec({
    val adapter = Serializer.moshi.adapter(ByteArray::class.java)
    val bytes = byteArrayOf(0x89.toByte(), 0x50, 0xff.toByte())

    should("write bytes as Base64") {
        adapter.toJson(bytes) shouldBe "\"iVD/\""
    }

    should("read bytes from Base64") {
        adapter.fromJson("\"iVD/\"")?.toList() shouldBe bytes.toList()
    }
})
