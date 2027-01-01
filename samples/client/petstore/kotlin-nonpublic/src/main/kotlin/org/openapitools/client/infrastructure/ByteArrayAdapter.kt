package org.openapitools.client.infrastructure

import com.squareup.moshi.FromJson
import com.squareup.moshi.ToJson
import java.util.Base64

internal class ByteArrayAdapter {
    @ToJson
    fun toJson(data: ByteArray): String = Base64.getEncoder().encodeToString(data)

    @FromJson
    fun fromJson(data: String): ByteArray = Base64.getDecoder().decode(data)
}
