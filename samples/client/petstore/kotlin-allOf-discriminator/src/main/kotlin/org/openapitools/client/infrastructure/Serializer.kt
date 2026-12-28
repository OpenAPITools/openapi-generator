package org.openapitools.client.infrastructure

import com.squareup.moshi.Moshi
import com.squareup.moshi.adapters.EnumJsonAdapter
import com.squareup.moshi.kotlin.reflect.KotlinJsonAdapterFactory

object Serializer {
    @JvmStatic
    val moshiBuilder: Moshi.Builder = Moshi.Builder()
        .add(OffsetDateTimeAdapter())
        .add(LocalDateTimeAdapter())
        .add(LocalDateAdapter())
        .add(UUIDAdapter())
        .add(ByteArrayAdapter())
        .add(URIAdapter())
        .add(SerializeNullAdapterFactory)
        .add(DiscriminatorAdapterFactory(org.openapitools.client.models.Animal::class.java, "type", mapOf(
            "BIRD" to org.openapitools.client.models.Bird::class.java
        )))
        .add(KotlinJsonAdapterFactory())
        .add(BigDecimalAdapter())
        .add(BigIntegerAdapter())

    @JvmStatic
    val moshi: Moshi by lazy {
        SerializerHelper.addEnumUnknownDefaultCase(moshiBuilder)
        moshiBuilder.build()
    }
}
