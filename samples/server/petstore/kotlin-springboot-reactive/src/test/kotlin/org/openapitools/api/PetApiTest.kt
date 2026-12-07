package org.openapitools.api

import org.openapitools.model.Pet
import org.junit.jupiter.api.Test
import kotlinx.coroutines.flow.Flow
import kotlinx.coroutines.test.runBlockingTest
import org.springframework.http.ResponseEntity

class PetApiTest {

    private val service: PetApiService = PetApiServiceImpl()
    private val api: PetApiController = PetApiController(service)

    /**
     * To test PetApiController.addPet
     *
     * @throws ApiException
     *          if the Api call fails
     */
    @Test
    fun addPetTest() = runBlockingTest {
        val pet: Pet = TODO()
        
        
        val response: ResponseEntity<Pet> = api.addPet(pet)

        // TODO: test validations
    }
}
