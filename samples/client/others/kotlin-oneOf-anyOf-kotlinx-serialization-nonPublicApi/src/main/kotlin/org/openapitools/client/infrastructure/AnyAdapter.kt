package org.openapitools.client.infrastructure

import kotlinx.serialization.KSerializer
import kotlinx.serialization.descriptors.SerialDescriptor
import kotlinx.serialization.encoding.Decoder
import kotlinx.serialization.encoding.Encoder
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.JsonArray
import kotlinx.serialization.json.JsonElement
import kotlinx.serialization.json.JsonEncoder
import kotlinx.serialization.json.JsonNull
import kotlinx.serialization.json.JsonObject
import kotlinx.serialization.json.JsonPrimitive
import kotlinx.serialization.json.booleanOrNull
import kotlinx.serialization.json.doubleOrNull
import kotlinx.serialization.json.longOrNull
import kotlinx.serialization.serializer

/**
 * Writes and reads values without a schema. JSON objects are read as maps, arrays as lists and numbers as Long or Double.
 */
internal object AnyAdapter : KSerializer<Any> {
    override val descriptor: SerialDescriptor = JsonElement.serializer().descriptor

    override fun serialize(encoder: Encoder, value: Any) {
        check(encoder is JsonEncoder) { "Values without a schema can only be written as JSON." }
        encoder.encodeJsonElement(toJsonElement(value, encoder.json))
    }

    override fun deserialize(decoder: Decoder): Any =
        checkNotNull(fromJsonElement(decoder.decodeSerializableValue(JsonElement.serializer()))) { "Expected a value but was null." }

    private fun toJsonElement(value: Any?, json: Json): JsonElement = when (value) {
        null -> JsonNull
        is JsonElement -> value
        is String -> JsonPrimitive(value)
        is Boolean -> JsonPrimitive(value)
        is Number -> JsonPrimitive(value)
        is Map<*, *> -> JsonObject(value.entries.associate { (key, content) -> key.toString() to toJsonElement(content, json) })
        is Iterable<*> -> JsonArray(value.map { toJsonElement(it, json) })
        is Array<*> -> JsonArray(value.map { toJsonElement(it, json) })
        else -> json.encodeToJsonElement(json.serializersModule.serializer(value::class.java), value)
    }

    private fun fromJsonElement(element: JsonElement): Any? = when (element) {
        is JsonNull -> null
        is JsonObject -> element.mapValues { (_, content) -> fromJsonElement(content) }
        is JsonArray -> element.map { fromJsonElement(it) }
        is JsonPrimitive ->
            if (element.isString) element.content
            else element.booleanOrNull ?: element.longOrNull ?: element.doubleOrNull ?: element.content
    }
}
