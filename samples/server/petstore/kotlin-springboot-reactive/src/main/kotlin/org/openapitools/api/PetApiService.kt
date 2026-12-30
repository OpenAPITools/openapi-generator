package org.openapitools.api

import org.openapitools.model.Pet
import kotlinx.coroutines.flow.Flow

interface PetApiService {

    /**
     * POST /pet : Add a new pet to the store
     * 
     *
     * @param pet Pet object that needs to be added to the store (required)
     * @return successful operation (status code 200)
     *         or Invalid input (status code 405)
     * @see PetApi#addPet
     */
    suspend fun addPet(pet: Pet): Pet
}
