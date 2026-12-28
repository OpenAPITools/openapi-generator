package org.openapitools.client.infrastructure

import com.google.gson.Gson
import com.google.gson.JsonElement
import com.google.gson.JsonObject
import com.google.gson.JsonParseException
import com.google.gson.TypeAdapter
import com.google.gson.TypeAdapterFactory
import com.google.gson.annotations.SerializedName
import com.google.gson.reflect.TypeToken
import com.google.gson.stream.JsonReader
import com.google.gson.stream.JsonWriter

/**
 * Marks a property that must be present in the JSON and must not be null.
 */
@Target(AnnotationTarget.FIELD)
@Retention(AnnotationRetention.RUNTIME)
annotation class RequiredProperty

/**
 * Rejects JSON without a required property. Gson would leave the property null (or 0), although its type is not nullable.
 */
class RequiredPropertiesAdapterFactory : TypeAdapterFactory {
    override fun <T> create(gson: Gson, type: TypeToken<T>): TypeAdapter<T>? {
        val requiredNames = type.rawType.declaredFields
            .filter { it.isAnnotationPresent(RequiredProperty::class.java) }
            .map { it.getAnnotation(SerializedName::class.java).value }
        if (requiredNames.isEmpty()) {
            return null
        }
        return RequiredPropertiesAdapter(type.rawType.simpleName, requiredNames, gson.getDelegateAdapter(this, type), gson.getAdapter(JsonElement::class.java))
    }
}

private class RequiredPropertiesAdapter<T>(
    private val modelName: String,
    private val requiredNames: List<String>,
    private val delegate: TypeAdapter<T>,
    private val elementAdapter: TypeAdapter<JsonElement>
) : TypeAdapter<T>() {
    override fun read(reader: JsonReader): T? {
        val element = elementAdapter.read(reader)
        if (element is JsonObject) {
            val missingNames = requiredNames.filter { name -> element.get(name)?.isJsonNull ?: true }
            if (missingNames.isNotEmpty()) {
                throw JsonParseException("Required properties of $modelName are missing or null: ${missingNames.joinToString()}")
            }
        }
        return delegate.fromJsonTree(element)
    }

    override fun write(writer: JsonWriter, value: T?) = delegate.write(writer, value)
}
