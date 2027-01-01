# FakeClassnameTags123API

All URIs are relative to *http://petstore.swagger.io:80/v2*

Method | HTTP request | Description
------------- | ------------- | -------------
[**testClassname**](FakeClassnameTags123API.md#testclassname) | **PATCH** /fake_classname_test | To test class name in snake case


# **testClassname**
```swift
    open func testClassname(body: Client, completion: @Sendable @escaping (_ data: Client?, _ error: Error?) -> Void) -> RequestTask
    open func testClassname(body: Client) -> Promise<Client>
    open func testClassname(body: Client) -> Observable<Client>
    open func testClassname(body: Client) -> AnyPublisher<Client, Error>
    open func testClassname(body: Client) async throws(ErrorResponse) -> Client
    open func testClassname(body: Client, completion: @Sendable @escaping (_ result: Swift.Result<Client, ErrorResponse>) -> Void) -> RequestTask
```

To test class name in snake case

To test class name in snake case

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let body = Client(client: "client_example") // Client | client model

// To test class name in snake case
FakeClassnameTags123API().testClassname(body: body) { response, error in
    if let error {
        print(error)
        return
    }

    dump(response)
}
// To test class name in snake case
FakeClassnameTags123API().testClassname(body: body).done { response in
    dump(response)
}.catch { error in
    print(error)
}
// To test class name in snake case
let disposable = FakeClassnameTags123API().testClassname(body: body)
    .subscribe(onNext: { response in
        dump(response)
    }, onError: { error in
        print(error)
    })
// To test class name in snake case
let cancellable = FakeClassnameTags123API().testClassname(body: body)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { response in
        dump(response)
    })
// To test class name in snake case
do {
    let response = try await FakeClassnameTags123API().testClassname(body: body)
    dump(response)
} catch {
    print(error)
}
// To test class name in snake case
FakeClassnameTags123API().testClassname(body: body) { result in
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
 **body** | [**Client**](Client.md) | client model | 

### Return type

[**Client**](Client.md)

### Authorization

[api_key_query](../README.md#api_key_query)

### HTTP request headers

 - **Content-Type**: application/json
 - **Accept**: application/json

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

