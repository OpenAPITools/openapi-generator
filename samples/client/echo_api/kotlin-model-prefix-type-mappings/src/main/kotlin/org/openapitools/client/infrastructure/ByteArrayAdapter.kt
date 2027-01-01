package org.openapitools.client.infrastructure

import com.google.gson.TypeAdapter
import com.google.gson.stream.JsonReader
import com.google.gson.stream.JsonWriter
import com.google.gson.stream.JsonToken.NULL
import com.google.gson.JsonSyntaxException
import java.io.IOException
import java.util.Base64

class ByteArrayAdapter : TypeAdapter<ByteArray>() {
    @Throws(IOException::class)
    override fun write(out: JsonWriter?, value: ByteArray?) {
        if (value == null) {
            out?.nullValue()
        } else {
            out?.value(Base64.getEncoder().encodeToString(value))
        }
    }

    @Throws(IOException::class)
    override fun read(out: JsonReader?): ByteArray? {
        out ?: return null

        when (out.peek()) {
            NULL -> {
                out.nextNull()
                return null
            }
            else -> {
                val text = out.nextString()
                return try {
                    Base64.getDecoder().decode(text)
                } catch (e: IllegalArgumentException) {
                    throw JsonSyntaxException("Expected Base64 but was '$text' at path ${out.path}", e)
                }
            }
        }
    }
}
