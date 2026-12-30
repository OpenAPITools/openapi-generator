package org.openapitools.client.infrastructure

import com.squareup.moshi.FromJson
import com.squareup.moshi.JsonWriter
import com.squareup.moshi.ToJson
import java.math.BigInteger

internal class BigIntegerAdapter {
    @ToJson
    fun toJson(writer: JsonWriter, value: BigInteger?) {
        writer.value(value)
    }

    @FromJson
    fun fromJson(value: String): BigInteger {
        return BigInteger(value)
    }
}
