package org.openapitools.client.infrastructure

import com.squareup.moshi.JsonAdapter
import com.squareup.moshi.JsonReader
import com.squareup.moshi.JsonWriter
import com.squareup.moshi.Moshi
import java.lang.reflect.ParameterizedType
import java.lang.reflect.Type

/**
 * Reads and writes a model that has declared properties and is a map of its additional properties.
 * Without it, Moshi only considers the declared properties.
 *
 * @param modelType the model, a direct subclass of a map with string keys
 * @param declaredNames the JSON names of the declared properties
 */
internal class AdditionalPropertiesAdapterFactory(
    private val modelType: Class<out MutableMap<String, *>>,
    private val declaredNames: Set<String>
) : JsonAdapter.Factory {

    override fun create(type: Type, annotations: Set<Annotation>, moshi: Moshi): JsonAdapter<*>? {
        if (type != modelType || annotations.isNotEmpty()) {
            return null
        }
        val (_, valueType) = (modelType.genericSuperclass as ParameterizedType).actualTypeArguments
        return ModelAdapter(moshi.nextAdapter(this, type, annotations), moshi.adapter(valueType)).nullSafe()
    }

    private inner class ModelAdapter(
        private val declaredAdapter: JsonAdapter<MutableMap<String, Any?>>,
        private val valueAdapter: JsonAdapter<Any?>
    ) : JsonAdapter<MutableMap<String, Any?>>() {

        override fun fromJson(reader: JsonReader): MutableMap<String, Any?>? {
            val model = reader.peekJson().use { declaredAdapter.fromJson(it) }
            reader.beginObject()
            while (reader.hasNext()) {
                val name = reader.nextName()
                if (name in declaredNames) {
                    reader.skipValue()
                } else {
                    model?.put(name, valueAdapter.fromJson(reader))
                }
            }
            reader.endObject()
            return model
        }

        override fun toJson(writer: JsonWriter, value: MutableMap<String, Any?>?) {
            writer.beginObject()
            val flattenToken = writer.beginFlatten()
            declaredAdapter.toJson(writer, value)
            writer.endFlatten(flattenToken)
            value?.forEach { (name, additionalValue) ->
                writer.name(name)
                valueAdapter.toJson(writer, additionalValue)
            }
            writer.endObject()
        }
    }
}
