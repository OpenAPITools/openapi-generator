package org.openapitools.client.infrastructure

import com.squareup.moshi.FromJson
import com.squareup.moshi.JsonWriter
import com.squareup.moshi.ToJson
import java.math.BigInteger

public class BigIntegerAdapter {
    @ToJson
    public fun toJson(writer: JsonWriter, value: BigInteger?) {
        writer.value(value)
    }

    @FromJson
    public fun fromJson(value: String): BigInteger {
        return BigInteger(value)
    }
}
