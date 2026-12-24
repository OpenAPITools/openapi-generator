package org.openapitools.client.apis

import org.openapitools.client.infrastructure.CollectionFormats.*
import retrofit2.http.*
import retrofit2.Response
import okhttp3.RequestBody
import com.google.gson.annotations.SerializedName

import org.openapitools.client.models.ApiPet

interface PetApi {
    /**
     * POST pet
     * Add a new pet to the store
     * 
     * Responses:
     *  - 200: successful operation
     *  - 405: Invalid input
     *
     * @param apiPet Pet object that needs to be added to the store
     * @return [ApiPet]
     */
    @POST("pet")
    suspend fun addPet(@Body apiPet: ApiPet): Response<ApiPet>

}
