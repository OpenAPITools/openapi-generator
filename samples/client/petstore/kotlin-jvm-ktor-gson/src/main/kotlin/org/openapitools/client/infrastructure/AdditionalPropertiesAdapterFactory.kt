package org.openapitools.client.infrastructure

import com.google.gson.Gson
import com.google.gson.JsonObject
import com.google.gson.JsonParseException
import com.google.gson.TypeAdapter
import com.google.gson.TypeAdapterFactory
import com.google.gson.annotations.JsonAdapter
import com.google.gson.annotations.SerializedName
import com.google.gson.reflect.TypeToken
import com.google.gson.stream.JsonReader
import com.google.gson.stream.JsonWriter
import java.lang.reflect.Constructor
import java.lang.reflect.InvocationTargetException
import java.lang.reflect.ParameterizedType

/**
 * Reads and writes a model that has declared properties and is a map of its additional properties.
 * Without it, Gson only considers the additional properties.
 *
 * @param modelType the model, a direct subclass of a map with string keys
 * @param declaredNames the JSON names of the declared properties, in the order of the constructor
 */
class AdditionalPropertiesAdapterFactory(
    private val modelType: Class<out MutableMap<String, *>>,
    private val declaredNames: List<String>
) : TypeAdapterFactory {

    override fun <T> create(gson: Gson, type: TypeToken<T>): TypeAdapter<T>? {
        if (type.rawType != modelType) {
            return null
        }
        val (_, valueType) = (modelType.genericSuperclass as ParameterizedType).actualTypeArguments
        @Suppress("UNCHECKED_CAST")
        return ModelAdapter(gson, gson.getAdapter(TypeToken.get(valueType)) as TypeAdapter<Any?>).nullSafe() as TypeAdapter<T>
    }

    private inner class ModelAdapter(
        private val gson: Gson,
        private val valueAdapter: TypeAdapter<Any?>
    ) : TypeAdapter<MutableMap<String, Any?>>() {
        private val fields = modelType.declaredFields
            .filter { it.isAnnotationPresent(SerializedName::class.java) }
            .associateBy { it.getAnnotation(SerializedName::class.java).value }
            .onEach { (_, field) -> field.isAccessible = true }

        @Suppress("UNCHECKED_CAST")
        private val constructor = modelType.declaredConstructors
            .first { !it.isSynthetic && it.parameterCount == declaredNames.size } as Constructor<MutableMap<String, Any?>>

        override fun read(reader: JsonReader): MutableMap<String, Any?> {
            val json = gson.getAdapter(JsonObject::class.java).read(reader)
            val model = newModel(json)
            json.entrySet().filter { it.key !in declaredNames }.forEach { (name, value) -> model[name] = valueAdapter.fromJsonTree(value) }
            return model
        }

        private fun newModel(json: JsonObject): MutableMap<String, Any?> {
            val arguments = declaredNames.zip(constructor.genericParameterTypes) { name, type ->
                json.get(name)?.let { gson.getAdapter(TypeToken.get(type)).fromJsonTree(it) }
            }
            try {
                return constructor.newInstance(*arguments.toTypedArray())
            } catch (e: InvocationTargetException) {
                throw JsonParseException("A required property of ${modelType.simpleName} is missing", e.targetException)
            } catch (e: IllegalArgumentException) {
                throw JsonParseException("A required property of ${modelType.simpleName} is missing", e)
            }
        }

        override fun write(writer: JsonWriter, value: MutableMap<String, Any?>) {
            writer.beginObject()
            declaredNames.forEach { name -> writeDeclared(writer, name, value) }
            value.forEach { (name, additionalValue) ->
                writer.name(name)
                valueAdapter.write(writer, additionalValue)
            }
            writer.endObject()
        }

        private fun writeDeclared(writer: JsonWriter, name: String, model: MutableMap<String, Any?>) {
            val field = fields.getValue(name)
            val type = TypeToken.get(field.genericType)
            val ownFactory = field.getAnnotation(JsonAdapter::class.java)?.value?.java?.getDeclaredConstructor()?.newInstance() as? TypeAdapterFactory
            @Suppress("UNCHECKED_CAST")
            val adapter = (ownFactory?.create(gson, type) ?: gson.getAdapter(type)) as TypeAdapter<Any?>
            writer.name(name)
            adapter.write(writer, field.get(model))
        }
    }
}
