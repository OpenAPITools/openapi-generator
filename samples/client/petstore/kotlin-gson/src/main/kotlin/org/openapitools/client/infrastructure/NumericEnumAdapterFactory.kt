package org.openapitools.client.infrastructure

import com.google.gson.Gson
import com.google.gson.TypeAdapter
import com.google.gson.TypeAdapterFactory
import com.google.gson.annotations.SerializedName
import com.google.gson.reflect.TypeToken
import com.google.gson.stream.JsonReader
import com.google.gson.stream.JsonToken
import com.google.gson.stream.JsonWriter
import java.math.BigDecimal

/**
 * Writes the constants of a numeric enum as JSON numbers. Gson writes them as strings by default.
 */
class NumericEnumAdapterFactory : TypeAdapterFactory {
    override fun <T> create(gson: Gson, type: TypeToken<T>): TypeAdapter<T> {
        @Suppress("UNCHECKED_CAST")
        val constants = type.rawType.enumConstants as Array<T>
        return NumericEnumAdapter(constants.associateWith { numberOf(it as Enum<*>) })
    }

    private fun numberOf(constant: Enum<*>): BigDecimal =
        BigDecimal(constant.declaringJavaClass.getField(constant.name).getAnnotation(SerializedName::class.java).value)
}

private class NumericEnumAdapter<T>(private val numbers: Map<T, BigDecimal>) : TypeAdapter<T>() {
    override fun read(reader: JsonReader): T? {
        if (reader.peek() == JsonToken.NULL) {
            reader.nextNull()
            return null
        }
        val number = reader.nextString().toBigDecimalOrNull() ?: return null
        // as for other enums, Gson reads an unknown value as null; 1.0 is the same number as 1
        return numbers.entries.firstOrNull { it.value.compareTo(number) == 0 }?.key
    }

    override fun write(writer: JsonWriter, value: T?) {
        writer.value(numbers[value])
    }
}
