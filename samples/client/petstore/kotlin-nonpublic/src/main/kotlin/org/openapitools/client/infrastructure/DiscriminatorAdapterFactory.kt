package org.openapitools.client.infrastructure

import com.squareup.moshi.JsonAdapter
import com.squareup.moshi.JsonDataException
import com.squareup.moshi.JsonReader
import com.squareup.moshi.JsonWriter
import com.squareup.moshi.Moshi
import com.squareup.moshi.Types
import java.lang.reflect.Type

/**
 * Reads a model with a discriminator as the subtype that the discriminator names, and writes it as the type it has.
 *
 * @param baseType the model that declares the discriminator
 * @param propertyName the JSON name of the discriminator
 * @param subtypes the types by the value of the discriminator
 */
internal class DiscriminatorAdapterFactory(
    private val baseType: Class<*>,
    private val propertyName: String,
    private val subtypes: Map<String, Class<*>>
) : JsonAdapter.Factory {

    override fun create(type: Type, annotations: Set<Annotation>, moshi: Moshi): JsonAdapter<*>? =
        if (Types.getRawType(type) == baseType && annotations.isEmpty()) DiscriminatorAdapter(moshi).nullSafe() else null

    private inner class DiscriminatorAdapter(private val moshi: Moshi) : JsonAdapter<Any>() {

        override fun fromJson(reader: JsonReader): Any? {
            val value = reader.peekJson().use { discriminatorOf(it) }
            val subtype = subtypes[value]
                ?: throw JsonDataException("Expected one of ${subtypes.keys} for '$propertyName' but was '$value' at path ${reader.path}")
            return moshi.adapter<Any>(subtype).fromJson(reader)
        }

        override fun toJson(writer: JsonWriter, value: Any?) {
            moshi.adapter<Any>(value!!.javaClass).toJson(writer, value)
        }

        private fun discriminatorOf(reader: JsonReader): String? {
            reader.beginObject()
            while (reader.hasNext()) {
                if (reader.nextName() == propertyName) {
                    return if (reader.peek() == JsonReader.Token.NULL) null else reader.nextString()
                }
                reader.skipValue()
            }
            return null
        }
    }
}
