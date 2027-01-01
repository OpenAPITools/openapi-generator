package org.openapitools.client.infrastructure

import com.squareup.moshi.FromJson
import com.squareup.moshi.ToJson
import java.util.Base64

public class ByteArrayAdapter {
    @ToJson
    public fun toJson(data: ByteArray): String = Base64.getEncoder().encodeToString(data)

    @FromJson
    public fun fromJson(data: String): ByteArray = Base64.getDecoder().decode(data)
}
