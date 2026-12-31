package org.openapitools.client.infrastructure

import com.squareup.moshi.JsonAdapter
import com.squareup.moshi.JsonQualifier
import com.squareup.moshi.JsonReader
import com.squareup.moshi.JsonWriter
import com.squareup.moshi.Moshi
import com.squareup.moshi.Types
import java.lang.reflect.Type

/**
 * Marks a required property that is written as `null` if it has no value. Moshi omits such properties by default.
 */
@JsonQualifier
internal annotation class SerializeNull

internal object SerializeNullAdapterFactory : JsonAdapter.Factory {
    override fun create(type: Type, annotations: Set<Annotation>, moshi: Moshi): JsonAdapter<*>? {
        val otherAnnotations = Types.nextAnnotations(annotations, SerializeNull::class.java) ?: return null
        return SerializeNullAdapter(moshi.adapter<Any>(type, otherAnnotations))
    }
}

private class SerializeNullAdapter(private val delegate: JsonAdapter<Any>) : JsonAdapter<Any>() {
    override fun fromJson(reader: JsonReader): Any? = delegate.fromJson(reader)

    override fun toJson(writer: JsonWriter, value: Any?) {
        if (value != null) {
            delegate.toJson(writer, value)
            return
        }
        val serializeNulls = writer.serializeNulls
        writer.serializeNulls = true
        try {
            writer.nullValue()
        } finally {
            writer.serializeNulls = serializeNulls
        }
    }
}
