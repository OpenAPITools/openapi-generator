package org.openapitools.client.infrastructure


import okhttp3.Call
import okhttp3.Interceptor
import okhttp3.OkHttpClient
import okhttp3.RequestBody
import okhttp3.RequestBody.Companion.asRequestBody
import retrofit2.Retrofit
import okhttp3.logging.HttpLoggingInterceptor
import retrofit2.Converter
import retrofit2.CallAdapter
import retrofit2.converter.scalars.ScalarsConverterFactory
import retrofit2.http.Body
import java.io.File
import java.lang.reflect.Type

import retrofit2.converter.kotlinx.serialization.asConverterFactory
import org.openapitools.client.infrastructure.Serializer.kotlinxSerializationJson
import okhttp3.MediaType.Companion.toMediaType

private object BinaryRequestBodyConverterFactory : Converter.Factory() {
    override fun requestBodyConverter(
        type: Type,
        parameterAnnotations: Array<out Annotation>,
        methodAnnotations: Array<out Annotation>,
        retrofit: Retrofit
    ): Converter<*, RequestBody>? {
        if (parameterAnnotations.none { it is Body }) return null
        // Retrofit applies the operation's Content-Type from @Headers.
        return when {
            type == File::class.java -> Converter<File, RequestBody> { it.asRequestBody() }
            else -> null
        }
    }
}

public class ApiClient(
    private var baseUrl: String = defaultBasePath,
    private val okHttpClientBuilder: OkHttpClient.Builder? = null,
    private val callFactory: Call.Factory? = null,
    private val callAdapterFactories: List<CallAdapter.Factory> = listOf(
    ),
    private val converterFactories: List<Converter.Factory> = listOf(
        ScalarsConverterFactory.create(),
        BinaryRequestBodyConverterFactory,
        kotlinxSerializationJson.asConverterFactory("application/json".toMediaType()),
    )
) {
    private val apiAuthorizations = mutableMapOf<String, Interceptor>()
    public var logger: ((String) -> Unit)? = null

    private val retrofitBuilder: Retrofit.Builder by lazy {
        Retrofit.Builder()
            .baseUrl(baseUrl)
            .apply {
                callAdapterFactories.forEach {
                    addCallAdapterFactory(it)
                }
            }
            .apply {
                converterFactories.forEach {
                    addConverterFactory(it)
                }
            }
    }

    private val clientBuilder: OkHttpClient.Builder by lazy {
        okHttpClientBuilder ?: defaultClientBuilder
    }

    private val defaultClientBuilder: OkHttpClient.Builder by lazy {
        val logging = HttpLoggingInterceptor { message -> logger?.invoke(message) }
            .apply { level = HttpLoggingInterceptor.Level.BODY }
        OkHttpClient()
            .newBuilder()
            .addInterceptor { chain ->
                // BODY logging buffers the entire upload even if the logger discards it.
                if (logger == null) chain.proceed(chain.request()) else logging.intercept(chain)
            }
    }

    init {
        normalizeBaseUrl()
    }

    /**
     * Adds an authorization to be used by the client
     * @param authName Authentication name
     * @param authorization Authorization interceptor
     * @return ApiClient
     */
    public fun addAuthorization(authName: String, authorization: Interceptor): ApiClient {
        if (apiAuthorizations.containsKey(authName)) {
            throw RuntimeException("auth name $authName already in api authorizations")
        }
        apiAuthorizations[authName] = authorization
        clientBuilder.addInterceptor(authorization)
        return this
    }

    public fun setLogger(logger: (String) -> Unit): ApiClient {
        this.logger = logger
        return this
    }

    public fun <S> createService(serviceClass: Class<S>): S {
        val usedCallFactory = this.callFactory ?: clientBuilder.build()
        return retrofitBuilder.callFactory(usedCallFactory).build().create(serviceClass)
    }

    private fun normalizeBaseUrl() {
        if (!baseUrl.endsWith("/")) {
            baseUrl += "/"
        }
    }

    private inline fun <T, reified U> Iterable<T>.runOnFirst(callback: U.() -> Unit) {
        for (element in this) {
            if (element is U) {
                callback.invoke(element)
                break
            }
        }
    }

    public companion object {
        protected const val BASE_URL_KEY: String = "org.openapitools.client.baseUrl"
        @Deprecated(
          message = "Please use the capitalized constant `BASE_URL_KEY` instead.",
          replaceWith = ReplaceWith("BASE_URL_KEY")
        )
        protected const val baseUrlKey: String = BASE_URL_KEY

        @JvmStatic
        public val defaultBasePath: String by lazy {
            System.getProperties().getProperty(BASE_URL_KEY, "http://example.org")
        }
    }
}
