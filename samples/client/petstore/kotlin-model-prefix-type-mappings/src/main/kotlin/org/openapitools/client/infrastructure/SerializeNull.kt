package org.openapitools.client.infrastructure

import com.google.gson.Gson
import com.google.gson.TypeAdapter
import com.google.gson.TypeAdapterFactory
import com.google.gson.reflect.TypeToken
import com.google.gson.stream.JsonReader
import com.google.gson.stream.JsonWriter

/**
 * Writes a required property as `null` if it has no value. Gson omits such properties by default.
 */
class SerializeNullAdapterFactory : TypeAdapterFactory {
    override fun <T> create(gson: Gson, type: TypeToken<T>): TypeAdapter<T> = SerializeNullAdapter(gson.getAdapter(type))
}

private class SerializeNullAdapter<T>(private val delegate: TypeAdapter<T>) : TypeAdapter<T>() {
    override fun read(reader: JsonReader): T? = delegate.read(reader)

    override fun write(writer: JsonWriter, value: T?) {
        if (value != null) {
            delegate.write(writer, value)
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
