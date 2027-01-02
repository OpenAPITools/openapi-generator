package org.openapitools.client.infrastructure

import com.squareup.moshi.JsonAdapter
import com.squareup.moshi.JsonDataException
import com.squareup.moshi.JsonReader
import com.squareup.moshi.JsonWriter
import java.math.BigDecimal

/**
 * Reads and writes an enum of numbers as a JSON number. Moshi's own enum adapters only support JSON strings.
 *
 * @param entries all constants of the enum
 * @param unknownFallback constant to use for unknown numbers, or null to throw a [JsonDataException]
 * @param valueOf returns the number of a constant
 */
internal class NumericEnumAdapter<T : Enum<T>>(
    private val entries: List<T>,
    private val unknownFallback: T? = null,
    private val valueOf: (T) -> Any
) : JsonAdapter<T>() {

    override fun fromJson(reader: JsonReader): T? {
        if (reader.peek() == JsonReader.Token.NULL) {
            return reader.nextNull<T>()
        }
        val path = reader.path
        val text = reader.nextString()
        val number = text.toBigDecimalOrNull()
        // compareTo ignores the scale, so 1 and 1.0 are the same value
        return entries.firstOrNull { number != null && numberOf(it).compareTo(number) == 0 }
            ?: unknownFallback
            ?: throw JsonDataException("Expected one of ${entries.map(valueOf)} but was $text at path $path")
    }

    override fun toJson(writer: JsonWriter, value: T?) {
        writer.value(value?.let { numberOf(it) })
    }

    private fun numberOf(constant: T): BigDecimal = BigDecimal(valueOf(constant).toString())
}
