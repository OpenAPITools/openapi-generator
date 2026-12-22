package org.openapitools.client.api.rxjava;

import org.openapitools.client.model.Pet;
import org.openapitools.client.ApiClient;

import java.util.*;


import rx.Single;

import io.vertx.core.AsyncResult;
import io.vertx.core.Handler;

@javax.annotation.Generated(value = "org.openapitools.codegen.languages.JavaClientCodegen", comments = "Generator version: 7.29.0-SNAPSHOT")
public class PetApi {

    private final org.openapitools.client.api.PetApi delegate;

    public PetApi(org.openapitools.client.api.PetApi delegate) {
        this.delegate = delegate;
    }

    public org.openapitools.client.api.PetApi getDelegate() {
        return delegate;
    }

    /**
    * Add a new pet to the store
    * 
    * @param pet Pet object that needs to be added to the store (required)
    * @param resultHandler Asynchronous result handler
    */
    public void addPet(Pet pet, Handler<AsyncResult<Pet>> resultHandler) {
        delegate.addPet(pet, resultHandler);
    }

    /**
    * Add a new pet to the store
    * 
    * @param pet Pet object that needs to be added to the store (required)
    * @param authInfo call specific auth overrides
    * @param resultHandler Asynchronous result handler
    */
    public void addPet(Pet pet, ApiClient.AuthInfo authInfo, Handler<AsyncResult<Pet>> resultHandler) {
        delegate.addPet(pet, authInfo, resultHandler);
    }

    /**
    * Add a new pet to the store
    * 
    * @param pet Pet object that needs to be added to the store (required)
    * @return Asynchronous result handler (RxJava Single)
    */
    public Single<Pet> rxAddPet(Pet pet) {
    
        return Single.create(new io.vertx.rx.java.SingleOnSubscribeAdapter<>(fut ->
            delegate.addPet(pet, fut)
        ));
    
    }

    /**
    * Add a new pet to the store
    * 
    * @param pet Pet object that needs to be added to the store (required)
    * @param authInfo call specific auth overrides
    * @return Asynchronous result handler (RxJava Single)
    */
    public Single<Pet> rxAddPet(Pet pet, ApiClient.AuthInfo authInfo) {
    
        return Single.create(new io.vertx.rx.java.SingleOnSubscribeAdapter<>(fut ->
            delegate.addPet(pet, authInfo, fut)
        ));
    
    }

    public static PetApi newInstance(org.openapitools.client.api.PetApi arg) {
        return arg != null ? new PetApi(arg) : null;
    }
}
