# StoreAPI

All URIs are relative to *http://petstore.swagger.io:80/v2*

Method | HTTP request | Description
------------- | ------------- | -------------
[**deleteOrder**](StoreAPI.md#deleteorder) | **DELETE** /store/order/{order_id} | Delete purchase order by ID
[**getInventory**](StoreAPI.md#getinventory) | **GET** /store/inventory | Returns pet inventories by status
[**getOrderById**](StoreAPI.md#getorderbyid) | **GET** /store/order/{order_id} | Find purchase order by ID
[**placeOrder**](StoreAPI.md#placeorder) | **POST** /store/order | Place an order for a pet


# **deleteOrder**
```swift
    open func deleteOrder(orderId: String, completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func deleteOrder(orderId: String) -> Promise<Void>
    open func deleteOrder(orderId: String) -> Observable<Void>
    open func deleteOrder(orderId: String) -> AnyPublisher<Void, Error>
    open func deleteOrder(orderId: String) async throws(ErrorResponse)
    open func deleteOrder(orderId: String, completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```

Delete purchase order by ID

For valid response try integer IDs with value < 1000. Anything above 1000 or nonintegers will generate API errors

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let orderId = "orderId_example" // String | ID of the order that needs to be deleted

// Delete purchase order by ID
StoreAPI().deleteOrder(orderId: orderId) { response, error in
    if let error {
        print(error)
        return
    }
}
// Delete purchase order by ID
StoreAPI().deleteOrder(orderId: orderId).done { _ in
}.catch { error in
    print(error)
}
// Delete purchase order by ID
let disposable = StoreAPI().deleteOrder(orderId: orderId)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
// Delete purchase order by ID
let cancellable = StoreAPI().deleteOrder(orderId: orderId)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
// Delete purchase order by ID
do {
    try await StoreAPI().deleteOrder(orderId: orderId)
} catch {
    print(error)
}
// Delete purchase order by ID
StoreAPI().deleteOrder(orderId: orderId) { result in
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
 **orderId** | **String** | ID of the order that needs to be deleted | 

### Return type

Void (empty response body)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **getInventory**
```swift
    open func getInventory(completion: @Sendable @escaping (_ data: [String: Int]?, _ error: Error?) -> Void) -> RequestTask
    open func getInventory() -> Promise<[String: Int]>
    open func getInventory() -> Observable<[String: Int]>
    open func getInventory() -> AnyPublisher<[String: Int], Error>
    open func getInventory() async throws(ErrorResponse) -> [String: Int]
    open func getInventory(completion: @Sendable @escaping (_ result: Swift.Result<[String: Int], ErrorResponse>) -> Void) -> RequestTask
```

Returns pet inventories by status

Returns a map of status codes to quantities

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine


// Returns pet inventories by status
StoreAPI().getInventory() { response, error in
    if let error {
        print(error)
        return
    }

    dump(response)
}
// Returns pet inventories by status
StoreAPI().getInventory().done { response in
    dump(response)
}.catch { error in
    print(error)
}
// Returns pet inventories by status
let disposable = StoreAPI().getInventory()
    .subscribe(onNext: { response in
        dump(response)
    }, onError: { error in
        print(error)
    })
// Returns pet inventories by status
let cancellable = StoreAPI().getInventory()
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { response in
        dump(response)
    })
// Returns pet inventories by status
do {
    let response = try await StoreAPI().getInventory()
    dump(response)
} catch {
    print(error)
}
// Returns pet inventories by status
StoreAPI().getInventory() { result in
    switch result {
    case .success(let response):
        dump(response)
    case .failure(let error):
        print(error)
    }
}
```

### Parameters
This endpoint does not need any parameter.

### Return type

**[String: Int]**

### Authorization

[api_key](../README.md#api_key)

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: application/json

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **getOrderById**
```swift
    open func getOrderById(orderId: Int64, completion: @Sendable @escaping (_ data: Order?, _ error: Error?) -> Void) -> RequestTask
    open func getOrderById(orderId: Int64) -> Promise<Order>
    open func getOrderById(orderId: Int64) -> Observable<Order>
    open func getOrderById(orderId: Int64) -> AnyPublisher<Order, Error>
    open func getOrderById(orderId: Int64) async throws(ErrorResponse) -> Order
    open func getOrderById(orderId: Int64, completion: @Sendable @escaping (_ result: Swift.Result<Order, ErrorResponse>) -> Void) -> RequestTask
```

Find purchase order by ID

For valid response try integer IDs with value <= 5 or > 10. Other values will generate exceptions

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let orderId = 987 // Int64 | ID of pet that needs to be fetched

// Find purchase order by ID
StoreAPI().getOrderById(orderId: orderId) { response, error in
    if let error {
        print(error)
        return
    }

    dump(response)
}
// Find purchase order by ID
StoreAPI().getOrderById(orderId: orderId).done { response in
    dump(response)
}.catch { error in
    print(error)
}
// Find purchase order by ID
let disposable = StoreAPI().getOrderById(orderId: orderId)
    .subscribe(onNext: { response in
        dump(response)
    }, onError: { error in
        print(error)
    })
// Find purchase order by ID
let cancellable = StoreAPI().getOrderById(orderId: orderId)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { response in
        dump(response)
    })
// Find purchase order by ID
do {
    let response = try await StoreAPI().getOrderById(orderId: orderId)
    dump(response)
} catch {
    print(error)
}
// Find purchase order by ID
StoreAPI().getOrderById(orderId: orderId) { result in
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
 **orderId** | **Int64** | ID of pet that needs to be fetched | 

### Return type

[**Order**](Order.md)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: application/xml, application/json

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **placeOrder**
```swift
    open func placeOrder(body: Order, completion: @Sendable @escaping (_ data: Order?, _ error: Error?) -> Void) -> RequestTask
    open func placeOrder(body: Order) -> Promise<Order>
    open func placeOrder(body: Order) -> Observable<Order>
    open func placeOrder(body: Order) -> AnyPublisher<Order, Error>
    open func placeOrder(body: Order) async throws(ErrorResponse) -> Order
    open func placeOrder(body: Order, completion: @Sendable @escaping (_ result: Swift.Result<Order, ErrorResponse>) -> Void) -> RequestTask
```

Place an order for a pet

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let body = Order(id: 123, petId: 123, quantity: 123, shipDate: Date(), status: "status_example", complete: false) // Order | order placed for purchasing the pet

// Place an order for a pet
StoreAPI().placeOrder(body: body) { response, error in
    if let error {
        print(error)
        return
    }

    dump(response)
}
// Place an order for a pet
StoreAPI().placeOrder(body: body).done { response in
    dump(response)
}.catch { error in
    print(error)
}
// Place an order for a pet
let disposable = StoreAPI().placeOrder(body: body)
    .subscribe(onNext: { response in
        dump(response)
    }, onError: { error in
        print(error)
    })
// Place an order for a pet
let cancellable = StoreAPI().placeOrder(body: body)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { response in
        dump(response)
    })
// Place an order for a pet
do {
    let response = try await StoreAPI().placeOrder(body: body)
    dump(response)
} catch {
    print(error)
}
// Place an order for a pet
StoreAPI().placeOrder(body: body) { result in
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
 **body** | [**Order**](Order.md) | order placed for purchasing the pet | 

### Return type

[**Order**](Order.md)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: application/xml, application/json

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

