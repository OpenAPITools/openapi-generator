package org.openapitools.api

import org.openapitools.model.Pet
import kotlinx.coroutines.flow.Flow
import org.springframework.stereotype.Service
@Service
class PetApiServiceImpl : PetApiService {

    override suspend fun addPet(pet: Pet): Pet {
        TODO("Implement me")
    }
}
