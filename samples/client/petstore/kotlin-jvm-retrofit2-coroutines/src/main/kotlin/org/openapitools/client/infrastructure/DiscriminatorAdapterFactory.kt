package org.openapitools.client.infrastructure

import com.google.gson.Gson
import com.google.gson.JsonElement
import com.google.gson.JsonParseException
import com.google.gson.TypeAdapter
import com.google.gson.TypeAdapterFactory
import com.google.gson.reflect.TypeToken
import com.google.gson.stream.JsonReader
import com.google.gson.stream.JsonWriter

/**
 * Reads a model with a discriminator as the subtype that the discriminator names, and writes it as the type it has.
 *
 * @param baseType the model that declares the discriminator
 * @param propertyName the JSON name of the discriminator
 * @param subtypes the types by the value of the discriminator
 */
class DiscriminatorAdapterFactory(
    private val baseType: Class<*>,
    private val propertyName: String,
    private val subtypes: Map<String, Class<*>>
) : TypeAdapterFactory {

    @Suppress("UNCHECKED_CAST")
    override fun <T> create(gson: Gson, type: TypeToken<T>): TypeAdapter<T>? =
        if (type.rawType == baseType) DiscriminatorAdapter(gson).nullSafe() as TypeAdapter<T> else null

    private inner class DiscriminatorAdapter(private val gson: Gson) : TypeAdapter<Any>() {
        private val elementAdapter = gson.getAdapter(JsonElement::class.java)

        override fun read(reader: JsonReader): Any? {
            val path = reader.path
            val json = elementAdapter.read(reader)
            val value = json.takeIf { it.isJsonObject }?.asJsonObject?.get(propertyName)?.takeIf { it.isJsonPrimitive }?.asString
            val subtype = subtypes[value]
                ?: throw JsonParseException("Expected one of ${subtypes.keys} for '$propertyName' but was '$value' at path $path")
            return gson.getAdapter(subtype).fromJsonTree(json)
        }

        override fun write(writer: JsonWriter, value: Any) {
            gson.getAdapter(value.javaClass).write(writer, value)
        }
    }
}
