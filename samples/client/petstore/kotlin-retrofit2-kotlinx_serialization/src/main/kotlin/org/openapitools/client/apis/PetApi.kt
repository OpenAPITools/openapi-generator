package org.openapitools.client.apis

import org.openapitools.client.infrastructure.CollectionFormats.*
import retrofit2.http.*
import retrofit2.Call
import okhttp3.RequestBody
import kotlinx.serialization.SerialName
import kotlinx.serialization.Serializable

import org.openapitools.client.models.Pet

interface PetApi {
    /**
     * POST pet
     * Add a new pet to the store
     * 
     * Responses:
     *  - 200: successful operation
     *  - 405: Invalid input
     *
     * @param pet Pet object that needs to be added to the store
     * @return [Call]<[Pet]>
     */
    @POST("pet")
    fun addPet(@Body pet: Pet): Call<Pet>

}
