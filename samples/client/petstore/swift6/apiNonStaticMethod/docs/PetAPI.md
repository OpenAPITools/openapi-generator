# PetAPI

All URIs are relative to *http://petstore.swagger.io:80/v2*

Method | HTTP request | Description
------------- | ------------- | -------------
[**addPet**](PetAPI.md#addpet) | **POST** /pet | Add a new pet to the store
[**deletePet**](PetAPI.md#deletepet) | **DELETE** /pet/{petId} | Deletes a pet
[**findPetsByStatus**](PetAPI.md#findpetsbystatus) | **GET** /pet/findByStatus | Finds Pets by status
[**findPetsByTags**](PetAPI.md#findpetsbytags) | **GET** /pet/findByTags | Finds Pets by tags
[**getPetById**](PetAPI.md#getpetbyid) | **GET** /pet/{petId} | Find pet by ID
[**updatePet**](PetAPI.md#updatepet) | **PUT** /pet | Update an existing pet
[**updatePetWithForm**](PetAPI.md#updatepetwithform) | **POST** /pet/{petId} | Updates a pet in the store with form data
[**uploadFile**](PetAPI.md#uploadfile) | **POST** /pet/{petId}/uploadImage | uploads an image
[**uploadFileWithRequiredFile**](PetAPI.md#uploadfilewithrequiredfile) | **POST** /fake/{petId}/uploadImageWithRequiredFile | uploads an image (required)


# **addPet**
```swift
    open func addPet(body: Pet, completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func addPet(body: Pet) -> Promise<Void>
    open func addPet(body: Pet) -> Observable<Void>
    open func addPet(body: Pet) -> AnyPublisher<Void, Error>
    open func addPet(body: Pet) async throws(ErrorResponse)
    open func addPet(body: Pet, completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```

Add a new pet to the store

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let body = Pet(id: 123, category: Category(id: 123, name: "name_example"), name: "name_example", photoUrls: ["photoUrls_example"], tags: [Tag(id: 123, name: "name_example")], status: "status_example") // Pet | Pet object that needs to be added to the store

// Add a new pet to the store
PetAPI().addPet(body: body) { response, error in
    if let error {
        print(error)
        return
    }
}
// Add a new pet to the store
PetAPI().addPet(body: body).done { _ in
}.catch { error in
    print(error)
}
// Add a new pet to the store
let disposable = PetAPI().addPet(body: body)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
// Add a new pet to the store
let cancellable = PetAPI().addPet(body: body)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
// Add a new pet to the store
do {
    try await PetAPI().addPet(body: body)
} catch {
    print(error)
}
// Add a new pet to the store
PetAPI().addPet(body: body) { result in
    switch result {
    case .success:
        break
    case .failure(let error):
        print(error)
    }
}
```

### Parameters

Name | Type | Description  | Notes
------------- | ------------- | ------------- | -------------
 **body** | [**Pet**](Pet.md) | Pet object that needs to be added to the store | 

### Return type

Void (empty response body)

### Authorization

[petstore_auth](../README.md#petstore_auth), [api_key_query](../README.md#api_key_query)

### HTTP request headers

 - **Content-Type**: application/json, application/xml
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **deletePet**
```swift
    open func deletePet(petId: Int64, apiKey: String? = nil, completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func deletePet(petId: Int64, apiKey: String? = nil) -> Promise<Void>
    open func deletePet(petId: Int64, apiKey: String? = nil) -> Observable<Void>
    open func deletePet(petId: Int64, apiKey: String? = nil) -> AnyPublisher<Void, Error>
    open func deletePet(petId: Int64, apiKey: String? = nil) async throws(ErrorResponse)
    open func deletePet(petId: Int64, apiKey: String? = nil, completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```

Deletes a pet

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let petId = 987 // Int64 | Pet id to delete
let apiKey = "apiKey_example" // String |  (optional)

// Deletes a pet
PetAPI().deletePet(petId: petId, apiKey: apiKey) { response, error in
    if let error {
        print(error)
        return
    }
}
// Deletes a pet
PetAPI().deletePet(petId: petId, apiKey: apiKey).done { _ in
}.catch { error in
    print(error)
}
// Deletes a pet
let disposable = PetAPI().deletePet(petId: petId, apiKey: apiKey)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
// Deletes a pet
let cancellable = PetAPI().deletePet(petId: petId, apiKey: apiKey)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
// Deletes a pet
do {
    try await PetAPI().deletePet(petId: petId, apiKey: apiKey)
} catch {
    print(error)
}
// Deletes a pet
PetAPI().deletePet(petId: petId, apiKey: apiKey) { result in
    switch result {
    case .success:
        break
    case .failure(let error):
        print(error)
    }
}
```

### Parameters

Name | Type | Description  | Notes
------------- | ------------- | ------------- | -------------
 **petId** | **Int64** | Pet id to delete | 
 **apiKey** | **String** |  | [optional] 

### Return type

Void (empty response body)

### Authorization

[petstore_auth](../README.md#petstore_auth)

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **findPetsByStatus**
```swift
    open func findPetsByStatus(status: [Status_findPetsByStatus], completion: @Sendable @escaping (_ data: [Pet]?, _ error: Error?) -> Void) -> RequestTask
    open func findPetsByStatus(status: [Status_findPetsByStatus]) -> Promise<[Pet]>
    open func findPetsByStatus(status: [Status_findPetsByStatus]) -> Observable<[Pet]>
    open func findPetsByStatus(status: [Status_findPetsByStatus]) -> AnyPublisher<[Pet], Error>
    open func findPetsByStatus(status: [Status_findPetsByStatus]) async throws(ErrorResponse) -> [Pet]
    open func findPetsByStatus(status: [Status_findPetsByStatus], completion: @Sendable @escaping (_ result: Swift.Result<[Pet], ErrorResponse>) -> Void) -> RequestTask
```

Finds Pets by status

Multiple status values can be provided with comma separated strings

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let status = ["status_example"] // [String] | Status values that need to be considered for filter

// Finds Pets by status
PetAPI().findPetsByStatus(status: status) { response, error in
    if let error {
        print(error)
        return
    }

    dump(response)
}
// Finds Pets by status
PetAPI().findPetsByStatus(status: status).done { response in
    dump(response)
}.catch { error in
    print(error)
}
// Finds Pets by status
let disposable = PetAPI().findPetsByStatus(status: status)
    .subscribe(onNext: { response in
        dump(response)
    }, onError: { error in
        print(error)
    })
// Finds Pets by status
let cancellable = PetAPI().findPetsByStatus(status: status)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { response in
        dump(response)
    })
// Finds Pets by status
do {
    let response = try await PetAPI().findPetsByStatus(status: status)
    dump(response)
} catch {
    print(error)
}
// Finds Pets by status
PetAPI().findPetsByStatus(status: status) { result in
    switch result {
    case .success(let response):
        dump(response)
    case .failure(let error):
        print(error)
    }
}
```

### Parameters

Name | Type | Description  | Notes
------------- | ------------- | ------------- | -------------
 **status** | [**[String]**](String.md) | Status values that need to be considered for filter | 

### Return type

[**[Pet]**](Pet.md)

### Authorization

[petstore_auth](../README.md#petstore_auth)

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: application/xml, application/json

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **findPetsByTags**
```swift
    open func findPetsByTags(tags: [String], completion: @Sendable @escaping (_ data: [Pet]?, _ error: Error?) -> Void) -> RequestTask
    open func findPetsByTags(tags: [String]) -> Promise<[Pet]>
    open func findPetsByTags(tags: [String]) -> Observable<[Pet]>
    open func findPetsByTags(tags: [String]) -> AnyPublisher<[Pet], Error>
    open func findPetsByTags(tags: [String]) async throws(ErrorResponse) -> [Pet]
    open func findPetsByTags(tags: [String], completion: @Sendable @escaping (_ result: Swift.Result<[Pet], ErrorResponse>) -> Void) -> RequestTask
```

Finds Pets by tags

Multiple tags can be provided with comma separated strings. Use tag1, tag2, tag3 for testing.

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let tags = ["inner_example"] // [String] | Tags to filter by

// Finds Pets by tags
PetAPI().findPetsByTags(tags: tags) { response, error in
    if let error {
        print(error)
        return
    }

    dump(response)
}
// Finds Pets by tags
PetAPI().findPetsByTags(tags: tags).done { response in
    dump(response)
}.catch { error in
    print(error)
}
// Finds Pets by tags
let disposable = PetAPI().findPetsByTags(tags: tags)
    .subscribe(onNext: { response in
        dump(response)
    }, onError: { error in
        print(error)
    })
// Finds Pets by tags
let cancellable = PetAPI().findPetsByTags(tags: tags)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { response in
        dump(response)
    })
// Finds Pets by tags
do {
    let response = try await PetAPI().findPetsByTags(tags: tags)
    dump(response)
} catch {
    print(error)
}
// Finds Pets by tags
PetAPI().findPetsByTags(tags: tags) { result in
    switch result {
    case .success(let response):
        dump(response)
    case .failure(let error):
        print(error)
    }
}
```

### Parameters

Name | Type | Description  | Notes
------------- | ------------- | ------------- | -------------
 **tags** | [**[String]**](String.md) | Tags to filter by | 

### Return type

[**[Pet]**](Pet.md)

### Authorization

[petstore_auth](../README.md#petstore_auth)

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: application/xml, application/json

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **getPetById**
```swift
    open func getPetById(petId: Int64, completion: @Sendable @escaping (_ data: Pet?, _ error: Error?) -> Void) -> RequestTask
    open func getPetById(petId: Int64) -> Promise<Pet>
    open func getPetById(petId: Int64) -> Observable<Pet>
    open func getPetById(petId: Int64) -> AnyPublisher<Pet, Error>
    open func getPetById(petId: Int64) async throws(ErrorResponse) -> Pet
    open func getPetById(petId: Int64, completion: @Sendable @escaping (_ result: Swift.Result<Pet, ErrorResponse>) -> Void) -> RequestTask
```

Find pet by ID

Returns a single pet

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let petId = 987 // Int64 | ID of pet to return

// Find pet by ID
PetAPI().getPetById(petId: petId) { response, error in
    if let error {
        print(error)
        return
    }

    dump(response)
}
// Find pet by ID
PetAPI().getPetById(petId: petId).done { response in
    dump(response)
}.catch { error in
    print(error)
}
// Find pet by ID
let disposable = PetAPI().getPetById(petId: petId)
    .subscribe(onNext: { response in
        dump(response)
    }, onError: { error in
        print(error)
    })
// Find pet by ID
let cancellable = PetAPI().getPetById(petId: petId)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { response in
        dump(response)
    })
// Find pet by ID
do {
    let response = try await PetAPI().getPetById(petId: petId)
    dump(response)
} catch {
    print(error)
}
// Find pet by ID
PetAPI().getPetById(petId: petId) { result in
    switch result {
    case .success(let response):
        dump(response)
    case .failure(let error):
        print(error)
    }
}
```

### Parameters

Name | Type | Description  | Notes
------------- | ------------- | ------------- | -------------
 **petId** | **Int64** | ID of pet to return | 

### Return type

[**Pet**](Pet.md)

### Authorization

[api_key](../README.md#api_key)

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: application/xml, application/json

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **updatePet**
```swift
    open func updatePet(body: Pet, completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func updatePet(body: Pet) -> Promise<Void>
    open func updatePet(body: Pet) -> Observable<Void>
    open func updatePet(body: Pet) -> AnyPublisher<Void, Error>
    open func updatePet(body: Pet) async throws(ErrorResponse)
    open func updatePet(body: Pet, completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```

Update an existing pet

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let body = Pet(id: 123, category: Category(id: 123, name: "name_example"), name: "name_example", photoUrls: ["photoUrls_example"], tags: [Tag(id: 123, name: "name_example")], status: "status_example") // Pet | Pet object that needs to be added to the store

// Update an existing pet
PetAPI().updatePet(body: body) { response, error in
    if let error {
        print(error)
        return
    }
}
// Update an existing pet
PetAPI().updatePet(body: body).done { _ in
}.catch { error in
    print(error)
}
// Update an existing pet
let disposable = PetAPI().updatePet(body: body)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
// Update an existing pet
let cancellable = PetAPI().updatePet(body: body)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
// Update an existing pet
do {
    try await PetAPI().updatePet(body: body)
} catch {
    print(error)
}
// Update an existing pet
PetAPI().updatePet(body: body) { result in
    switch result {
    case .success:
        break
    case .failure(let error):
        print(error)
    }
}
```

### Parameters

Name | Type | Description  | Notes
------------- | ------------- | ------------- | -------------
 **body** | [**Pet**](Pet.md) | Pet object that needs to be added to the store | 

### Return type

Void (empty response body)

### Authorization

[petstore_auth](../README.md#petstore_auth)

### HTTP request headers

 - **Content-Type**: application/json, application/xml
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **updatePetWithForm**
```swift
    open func updatePetWithForm(petId: Int64, name: String? = nil, status: String? = nil, completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func updatePetWithForm(petId: Int64, name: String? = nil, status: String? = nil) -> Promise<Void>
    open func updatePetWithForm(petId: Int64, name: String? = nil, status: String? = nil) -> Observable<Void>
    open func updatePetWithForm(petId: Int64, name: String? = nil, status: String? = nil) -> AnyPublisher<Void, Error>
    open func updatePetWithForm(petId: Int64, name: String? = nil, status: String? = nil) async throws(ErrorResponse)
    open func updatePetWithForm(petId: Int64, name: String? = nil, status: String? = nil, completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```

Updates a pet in the store with form data

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let petId = 987 // Int64 | ID of pet that needs to be updated
let name = "name_example" // String | Updated name of the pet (optional)
let status = "status_example" // String | Updated status of the pet (optional)

// Updates a pet in the store with form data
PetAPI().updatePetWithForm(petId: petId, name: name, status: status) { response, error in
    if let error {
        print(error)
        return
    }
}
// Updates a pet in the store with form data
PetAPI().updatePetWithForm(petId: petId, name: name, status: status).done { _ in
}.catch { error in
    print(error)
}
// Updates a pet in the store with form data
let disposable = PetAPI().updatePetWithForm(petId: petId, name: name, status: status)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
// Updates a pet in the store with form data
let cancellable = PetAPI().updatePetWithForm(petId: petId, name: name, status: status)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
// Updates a pet in the store with form data
do {
    try await PetAPI().updatePetWithForm(petId: petId, name: name, status: status)
} catch {
    print(error)
}
// Updates a pet in the store with form data
PetAPI().updatePetWithForm(petId: petId, name: name, status: status) { result in
    switch result {
    case .success:
        break
    case .failure(let error):
        print(error)
    }
}
```

### Parameters

Name | Type | Description  | Notes
------------- | ------------- | ------------- | -------------
 **petId** | **Int64** | ID of pet that needs to be updated | 
 **name** | **String** | Updated name of the pet | [optional] 
 **status** | **String** | Updated status of the pet | [optional] 

### Return type

Void (empty response body)

### Authorization

[petstore_auth](../README.md#petstore_auth)

### HTTP request headers

 - **Content-Type**: application/x-www-form-urlencoded
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **uploadFile**
```swift
    open func uploadFile(petId: Int64, additionalMetadata: String? = nil, file: Data? = nil, completion: @Sendable @escaping (_ data: ApiResponse?, _ error: Error?) -> Void) -> RequestTask
    open func uploadFile(petId: Int64, additionalMetadata: String? = nil, file: Data? = nil) -> Promise<ApiResponse>
    open func uploadFile(petId: Int64, additionalMetadata: String? = nil, file: Data? = nil) -> Observable<ApiResponse>
    open func uploadFile(petId: Int64, additionalMetadata: String? = nil, file: Data? = nil) -> AnyPublisher<ApiResponse, Error>
    open func uploadFile(petId: Int64, additionalMetadata: String? = nil, file: Data? = nil) async throws(ErrorResponse) -> ApiResponse
    open func uploadFile(petId: Int64, additionalMetadata: String? = nil, file: Data? = nil, completion: @Sendable @escaping (_ result: Swift.Result<ApiResponse, ErrorResponse>) -> Void) -> RequestTask
```

uploads an image

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let petId = 987 // Int64 | ID of pet to update
let additionalMetadata = "additionalMetadata_example" // String | Additional data to pass to server (optional)
let file = Data([9, 8, 7]) // Data | file to upload (optional)

// uploads an image
PetAPI().uploadFile(petId: petId, additionalMetadata: additionalMetadata, file: file) { response, error in
    if let error {
        print(error)
        return
    }

    dump(response)
}
// uploads an image
PetAPI().uploadFile(petId: petId, additionalMetadata: additionalMetadata, file: file).done { response in
    dump(response)
}.catch { error in
    print(error)
}
// uploads an image
let disposable = PetAPI().uploadFile(petId: petId, additionalMetadata: additionalMetadata, file: file)
    .subscribe(onNext: { response in
        dump(response)
    }, onError: { error in
        print(error)
    })
// uploads an image
let cancellable = PetAPI().uploadFile(petId: petId, additionalMetadata: additionalMetadata, file: file)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { response in
        dump(response)
    })
// uploads an image
do {
    let response = try await PetAPI().uploadFile(petId: petId, additionalMetadata: additionalMetadata, file: file)
    dump(response)
} catch {
    print(error)
}
// uploads an image
PetAPI().uploadFile(petId: petId, additionalMetadata: additionalMetadata, file: file) { result in
    switch result {
    case .success(let response):
        dump(response)
    case .failure(let error):
        print(error)
    }
}
```

### Parameters

Name | Type | Description  | Notes
------------- | ------------- | ------------- | -------------
 **petId** | **Int64** | ID of pet to update | 
 **additionalMetadata** | **String** | Additional data to pass to server | [optional] 
 **file** | **Data** | file to upload | [optional] 

### Return type

[**ApiResponse**](ApiResponse.md)

### Authorization

[petstore_auth](../README.md#petstore_auth)

### HTTP request headers

 - **Content-Type**: multipart/form-data
 - **Accept**: application/json

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **uploadFileWithRequiredFile**
```swift
    open func uploadFileWithRequiredFile(petId: Int64, requiredFile: Data, additionalMetadata: String? = nil, completion: @Sendable @escaping (_ data: ApiResponse?, _ error: Error?) -> Void) -> RequestTask
    open func uploadFileWithRequiredFile(petId: Int64, requiredFile: Data, additionalMetadata: String? = nil) -> Promise<ApiResponse>
    open func uploadFileWithRequiredFile(petId: Int64, requiredFile: Data, additionalMetadata: String? = nil) -> Observable<ApiResponse>
    open func uploadFileWithRequiredFile(petId: Int64, requiredFile: Data, additionalMetadata: String? = nil) -> AnyPublisher<ApiResponse, Error>
    open func uploadFileWithRequiredFile(petId: Int64, requiredFile: Data, additionalMetadata: String? = nil) async throws(ErrorResponse) -> ApiResponse
    open func uploadFileWithRequiredFile(petId: Int64, requiredFile: Data, additionalMetadata: String? = nil, completion: @Sendable @escaping (_ result: Swift.Result<ApiResponse, ErrorResponse>) -> Void) -> RequestTask
```

uploads an image (required)

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let petId = 987 // Int64 | ID of pet to update
let requiredFile = Data([9, 8, 7]) // Data | file to upload
let additionalMetadata = "additionalMetadata_example" // String | Additional data to pass to server (optional)

// uploads an image (required)
PetAPI().uploadFileWithRequiredFile(petId: petId, requiredFile: requiredFile, additionalMetadata: additionalMetadata) { response, error in
    if let error {
        print(error)
        return
    }

    dump(response)
}
// uploads an image (required)
PetAPI().uploadFileWithRequiredFile(petId: petId, requiredFile: requiredFile, additionalMetadata: additionalMetadata).done { response in
    dump(response)
}.catch { error in
    print(error)
}
// uploads an image (required)
let disposable = PetAPI().uploadFileWithRequiredFile(petId: petId, requiredFile: requiredFile, additionalMetadata: additionalMetadata)
    .subscribe(onNext: { response in
        dump(response)
    }, onError: { error in
        print(error)
    })
// uploads an image (required)
let cancellable = PetAPI().uploadFileWithRequiredFile(petId: petId, requiredFile: requiredFile, additionalMetadata: additionalMetadata)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { response in
        dump(response)
    })
// uploads an image (required)
do {
    let response = try await PetAPI().uploadFileWithRequiredFile(petId: petId, requiredFile: requiredFile, additionalMetadata: additionalMetadata)
    dump(response)
} catch {
    print(error)
}
// uploads an image (required)
PetAPI().uploadFileWithRequiredFile(petId: petId, requiredFile: requiredFile, additionalMetadata: additionalMetadata) { result in
    switch result {
    case .success(let response):
        dump(response)
    case .failure(let error):
        print(error)
    }
}
```

### Parameters

Name | Type | Description  | Notes
------------- | ------------- | ------------- | -------------
 **petId** | **Int64** | ID of pet to update | 
 **requiredFile** | **Data** | file to upload | 
 **additionalMetadata** | **String** | Additional data to pass to server | [optional] 

### Return type

[**ApiResponse**](ApiResponse.md)

### Authorization

[petstore_auth](../README.md#petstore_auth)

### HTTP request headers

 - **Content-Type**: multipart/form-data
 - **Accept**: application/json

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

