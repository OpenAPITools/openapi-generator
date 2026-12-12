package org.openapitools.client.api;

import org.openapitools.client.ApiClient;
import org.openapitools.client.model.Pet;
import io.vertx.core.AsyncResult;
import io.vertx.core.Handler;
import io.vertx.core.Future;
import io.vertx.core.Promise;
import io.vertx.core.json.JsonObject;

import java.util.*;

public interface PetApi {

    void addPet(@javax.annotation.Nonnull Pet pet, Handler<AsyncResult<Pet>> handler);

    default Future<Pet> addPet(@javax.annotation.Nonnull Pet pet){
        Promise<Pet> promise = Promise.promise();
        addPet(pet, promise::handle);
        return promise.future();
    }

    void addPet(@javax.annotation.Nonnull Pet pet, ApiClient.AuthInfo authInfo, Handler<AsyncResult<Pet>> handler);

    default Future<Pet> addPet(@javax.annotation.Nonnull Pet pet, ApiClient.AuthInfo authInfo){
        Promise<Pet> promise = Promise.promise();
        addPet(pet, authInfo, promise::handle);
        return promise.future();
    }

}
