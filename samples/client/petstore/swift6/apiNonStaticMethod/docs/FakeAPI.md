# FakeAPI

All URIs are relative to *http://petstore.swagger.io:80/v2*

Method | HTTP request | Description
------------- | ------------- | -------------
[**fakeOuterBooleanSerialize**](FakeAPI.md#fakeouterbooleanserialize) | **POST** /fake/outer/boolean | 
[**fakeOuterCompositeSerialize**](FakeAPI.md#fakeoutercompositeserialize) | **POST** /fake/outer/composite | 
[**fakeOuterNumberSerialize**](FakeAPI.md#fakeouternumberserialize) | **POST** /fake/outer/number | 
[**fakeOuterStringSerialize**](FakeAPI.md#fakeouterstringserialize) | **POST** /fake/outer/string | 
[**testBodyWithFileSchema**](FakeAPI.md#testbodywithfileschema) | **PUT** /fake/body-with-file-schema | 
[**testBodyWithQueryParams**](FakeAPI.md#testbodywithqueryparams) | **PUT** /fake/body-with-query-params | 
[**testClientModel**](FakeAPI.md#testclientmodel) | **PATCH** /fake | To test \&quot;client\&quot; model
[**testEndpointParameters**](FakeAPI.md#testendpointparameters) | **POST** /fake | Fake endpoint for testing various parameters  假端點  偽のエンドポイント  가짜 엔드 포인트
[**testEnumParameters**](FakeAPI.md#testenumparameters) | **GET** /fake | To test enum parameters
[**testGroupParameters**](FakeAPI.md#testgroupparameters) | **DELETE** /fake | Fake endpoint to test group parameters (optional)
[**testInlineAdditionalProperties**](FakeAPI.md#testinlineadditionalproperties) | **POST** /fake/inline-additionalProperties | test inline additionalProperties
[**testJsonFormData**](FakeAPI.md#testjsonformdata) | **GET** /fake/jsonFormData | test json serialization of form data


# **fakeOuterBooleanSerialize**
```swift
    open func fakeOuterBooleanSerialize(body: Bool? = nil, completion: @Sendable @escaping (_ data: Bool?, _ error: Error?) -> Void) -> RequestTask
    open func fakeOuterBooleanSerialize(body: Bool? = nil) -> Promise<Bool>
    open func fakeOuterBooleanSerialize(body: Bool? = nil) -> Observable<Bool>
    open func fakeOuterBooleanSerialize(body: Bool? = nil) -> AnyPublisher<Bool, Error>
    open func fakeOuterBooleanSerialize(body: Bool? = nil) async throws(ErrorResponse) -> Bool
    open func fakeOuterBooleanSerialize(body: Bool? = nil, completion: @Sendable @escaping (_ result: Swift.Result<Bool, ErrorResponse>) -> Void) -> RequestTask
```



Test serialization of outer boolean types

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let body = true // Bool | Input boolean as post body (optional)

FakeAPI().fakeOuterBooleanSerialize(body: body) { response, error in
    if let error {
        print(error)
        return
    }

    dump(response)
}
FakeAPI().fakeOuterBooleanSerialize(body: body).done { response in
    dump(response)
}.catch { error in
    print(error)
}
let disposable = FakeAPI().fakeOuterBooleanSerialize(body: body)
    .subscribe(onNext: { response in
        dump(response)
    }, onError: { error in
        print(error)
    })
let cancellable = FakeAPI().fakeOuterBooleanSerialize(body: body)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { response in
        dump(response)
    })
do {
    let response = try await FakeAPI().fakeOuterBooleanSerialize(body: body)
    dump(response)
} catch {
    print(error)
}
FakeAPI().fakeOuterBooleanSerialize(body: body) { result in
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
 **body** | **Bool** | Input boolean as post body | [optional] 

### Return type

**Bool**

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: */*

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **fakeOuterCompositeSerialize**
```swift
    open func fakeOuterCompositeSerialize(body: OuterComposite? = nil, completion: @Sendable @escaping (_ data: OuterComposite?, _ error: Error?) -> Void) -> RequestTask
    open func fakeOuterCompositeSerialize(body: OuterComposite? = nil) -> Promise<OuterComposite>
    open func fakeOuterCompositeSerialize(body: OuterComposite? = nil) -> Observable<OuterComposite>
    open func fakeOuterCompositeSerialize(body: OuterComposite? = nil) -> AnyPublisher<OuterComposite, Error>
    open func fakeOuterCompositeSerialize(body: OuterComposite? = nil) async throws(ErrorResponse) -> OuterComposite
    open func fakeOuterCompositeSerialize(body: OuterComposite? = nil, completion: @Sendable @escaping (_ result: Swift.Result<OuterComposite, ErrorResponse>) -> Void) -> RequestTask
```



Test serialization of object with outer number type

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let body = OuterComposite(myNumber: 123, myString: "myString_example", myBoolean: false) // OuterComposite | Input composite as post body (optional)

FakeAPI().fakeOuterCompositeSerialize(body: body) { response, error in
    if let error {
        print(error)
        return
    }

    dump(response)
}
FakeAPI().fakeOuterCompositeSerialize(body: body).done { response in
    dump(response)
}.catch { error in
    print(error)
}
let disposable = FakeAPI().fakeOuterCompositeSerialize(body: body)
    .subscribe(onNext: { response in
        dump(response)
    }, onError: { error in
        print(error)
    })
let cancellable = FakeAPI().fakeOuterCompositeSerialize(body: body)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { response in
        dump(response)
    })
do {
    let response = try await FakeAPI().fakeOuterCompositeSerialize(body: body)
    dump(response)
} catch {
    print(error)
}
FakeAPI().fakeOuterCompositeSerialize(body: body) { result in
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
 **body** | [**OuterComposite**](OuterComposite.md) | Input composite as post body | [optional] 

### Return type

[**OuterComposite**](OuterComposite.md)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: */*

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **fakeOuterNumberSerialize**
```swift
    open func fakeOuterNumberSerialize(body: Double? = nil, completion: @Sendable @escaping (_ data: Double?, _ error: Error?) -> Void) -> RequestTask
    open func fakeOuterNumberSerialize(body: Double? = nil) -> Promise<Double>
    open func fakeOuterNumberSerialize(body: Double? = nil) -> Observable<Double>
    open func fakeOuterNumberSerialize(body: Double? = nil) -> AnyPublisher<Double, Error>
    open func fakeOuterNumberSerialize(body: Double? = nil) async throws(ErrorResponse) -> Double
    open func fakeOuterNumberSerialize(body: Double? = nil, completion: @Sendable @escaping (_ result: Swift.Result<Double, ErrorResponse>) -> Void) -> RequestTask
```



Test serialization of outer number types

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let body = 987 // Double | Input number as post body (optional)

FakeAPI().fakeOuterNumberSerialize(body: body) { response, error in
    if let error {
        print(error)
        return
    }

    dump(response)
}
FakeAPI().fakeOuterNumberSerialize(body: body).done { response in
    dump(response)
}.catch { error in
    print(error)
}
let disposable = FakeAPI().fakeOuterNumberSerialize(body: body)
    .subscribe(onNext: { response in
        dump(response)
    }, onError: { error in
        print(error)
    })
let cancellable = FakeAPI().fakeOuterNumberSerialize(body: body)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { response in
        dump(response)
    })
do {
    let response = try await FakeAPI().fakeOuterNumberSerialize(body: body)
    dump(response)
} catch {
    print(error)
}
FakeAPI().fakeOuterNumberSerialize(body: body) { result in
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
 **body** | **Double** | Input number as post body | [optional] 

### Return type

**Double**

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: */*

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **fakeOuterStringSerialize**
```swift
    open func fakeOuterStringSerialize(body: String? = nil, completion: @Sendable @escaping (_ data: String?, _ error: Error?) -> Void) -> RequestTask
    open func fakeOuterStringSerialize(body: String? = nil) -> Promise<String>
    open func fakeOuterStringSerialize(body: String? = nil) -> Observable<String>
    open func fakeOuterStringSerialize(body: String? = nil) -> AnyPublisher<String, Error>
    open func fakeOuterStringSerialize(body: String? = nil) async throws(ErrorResponse) -> String
    open func fakeOuterStringSerialize(body: String? = nil, completion: @Sendable @escaping (_ result: Swift.Result<String, ErrorResponse>) -> Void) -> RequestTask
```



Test serialization of outer string types

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let body = "body_example" // String | Input string as post body (optional)

FakeAPI().fakeOuterStringSerialize(body: body) { response, error in
    if let error {
        print(error)
        return
    }

    dump(response)
}
FakeAPI().fakeOuterStringSerialize(body: body).done { response in
    dump(response)
}.catch { error in
    print(error)
}
let disposable = FakeAPI().fakeOuterStringSerialize(body: body)
    .subscribe(onNext: { response in
        dump(response)
    }, onError: { error in
        print(error)
    })
let cancellable = FakeAPI().fakeOuterStringSerialize(body: body)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { response in
        dump(response)
    })
do {
    let response = try await FakeAPI().fakeOuterStringSerialize(body: body)
    dump(response)
} catch {
    print(error)
}
FakeAPI().fakeOuterStringSerialize(body: body) { result in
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
 **body** | **String** | Input string as post body | [optional] 

### Return type

**String**

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: */*

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **testBodyWithFileSchema**
```swift
    open func testBodyWithFileSchema(body: FileSchemaTestClass, completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func testBodyWithFileSchema(body: FileSchemaTestClass) -> Promise<Void>
    open func testBodyWithFileSchema(body: FileSchemaTestClass) -> Observable<Void>
    open func testBodyWithFileSchema(body: FileSchemaTestClass) -> AnyPublisher<Void, Error>
    open func testBodyWithFileSchema(body: FileSchemaTestClass) async throws(ErrorResponse)
    open func testBodyWithFileSchema(body: FileSchemaTestClass, completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```



For this test, the body for this request much reference a schema named `File`.

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let body = FileSchemaTestClass(file: File(sourceURI: "sourceURI_example"), files: [nil]) // FileSchemaTestClass | 

FakeAPI().testBodyWithFileSchema(body: body) { response, error in
    if let error {
        print(error)
        return
    }
}
FakeAPI().testBodyWithFileSchema(body: body).done { _ in
}.catch { error in
    print(error)
}
let disposable = FakeAPI().testBodyWithFileSchema(body: body)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
let cancellable = FakeAPI().testBodyWithFileSchema(body: body)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
do {
    try await FakeAPI().testBodyWithFileSchema(body: body)
} catch {
    print(error)
}
FakeAPI().testBodyWithFileSchema(body: body) { result in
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
 **body** | [**FileSchemaTestClass**](FileSchemaTestClass.md) |  | 

### Return type

Void (empty response body)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: application/json
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **testBodyWithQueryParams**
```swift
    open func testBodyWithQueryParams(query: String, body: User, completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func testBodyWithQueryParams(query: String, body: User) -> Promise<Void>
    open func testBodyWithQueryParams(query: String, body: User) -> Observable<Void>
    open func testBodyWithQueryParams(query: String, body: User) -> AnyPublisher<Void, Error>
    open func testBodyWithQueryParams(query: String, body: User) async throws(ErrorResponse)
    open func testBodyWithQueryParams(query: String, body: User, completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```



### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let query = "query_example" // String | 
let body = User(id: 123, username: "username_example", firstName: "firstName_example", lastName: "lastName_example", email: "email_example", password: "password_example", phone: "phone_example", userStatus: 123) // User | 

FakeAPI().testBodyWithQueryParams(query: query, body: body) { response, error in
    if let error {
        print(error)
        return
    }
}
FakeAPI().testBodyWithQueryParams(query: query, body: body).done { _ in
}.catch { error in
    print(error)
}
let disposable = FakeAPI().testBodyWithQueryParams(query: query, body: body)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
let cancellable = FakeAPI().testBodyWithQueryParams(query: query, body: body)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
do {
    try await FakeAPI().testBodyWithQueryParams(query: query, body: body)
} catch {
    print(error)
}
FakeAPI().testBodyWithQueryParams(query: query, body: body) { result in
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
 **query** | **String** |  | 
 **body** | [**User**](User.md) |  | 

### Return type

Void (empty response body)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: application/json
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **testClientModel**
```swift
    open func testClientModel(body: Client, completion: @Sendable @escaping (_ data: Client?, _ error: Error?) -> Void) -> RequestTask
    open func testClientModel(body: Client) -> Promise<Client>
    open func testClientModel(body: Client) -> Observable<Client>
    open func testClientModel(body: Client) -> AnyPublisher<Client, Error>
    open func testClientModel(body: Client) async throws(ErrorResponse) -> Client
    open func testClientModel(body: Client, completion: @Sendable @escaping (_ result: Swift.Result<Client, ErrorResponse>) -> Void) -> RequestTask
```

To test \"client\" model

To test \"client\" model

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let body = Client(client: "client_example") // Client | client model

// To test \"client\" model
FakeAPI().testClientModel(body: body) { response, error in
    if let error {
        print(error)
        return
    }

    dump(response)
}
// To test \"client\" model
FakeAPI().testClientModel(body: body).done { response in
    dump(response)
}.catch { error in
    print(error)
}
// To test \"client\" model
let disposable = FakeAPI().testClientModel(body: body)
    .subscribe(onNext: { response in
        dump(response)
    }, onError: { error in
        print(error)
    })
// To test \"client\" model
let cancellable = FakeAPI().testClientModel(body: body)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { response in
        dump(response)
    })
// To test \"client\" model
do {
    let response = try await FakeAPI().testClientModel(body: body)
    dump(response)
} catch {
    print(error)
}
// To test \"client\" model
FakeAPI().testClientModel(body: body) { result in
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

No authorization required

### HTTP request headers

 - **Content-Type**: application/json
 - **Accept**: application/json

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **testEndpointParameters**
```swift
    open func testEndpointParameters(number: Double, double: Double, patternWithoutDelimiter: String, byte: Data, integer: Int? = nil, int32: Int? = nil, int64: Int64? = nil, float: Float? = nil, string: String? = nil, binary: Data? = nil, date: Date? = nil, dateTime: Date? = nil, password: String? = nil, callback: String? = nil, completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func testEndpointParameters(number: Double, double: Double, patternWithoutDelimiter: String, byte: Data, integer: Int? = nil, int32: Int? = nil, int64: Int64? = nil, float: Float? = nil, string: String? = nil, binary: Data? = nil, date: Date? = nil, dateTime: Date? = nil, password: String? = nil, callback: String? = nil) -> Promise<Void>
    open func testEndpointParameters(number: Double, double: Double, patternWithoutDelimiter: String, byte: Data, integer: Int? = nil, int32: Int? = nil, int64: Int64? = nil, float: Float? = nil, string: String? = nil, binary: Data? = nil, date: Date? = nil, dateTime: Date? = nil, password: String? = nil, callback: String? = nil) -> Observable<Void>
    open func testEndpointParameters(number: Double, double: Double, patternWithoutDelimiter: String, byte: Data, integer: Int? = nil, int32: Int? = nil, int64: Int64? = nil, float: Float? = nil, string: String? = nil, binary: Data? = nil, date: Date? = nil, dateTime: Date? = nil, password: String? = nil, callback: String? = nil) -> AnyPublisher<Void, Error>
    open func testEndpointParameters(number: Double, double: Double, patternWithoutDelimiter: String, byte: Data, integer: Int? = nil, int32: Int? = nil, int64: Int64? = nil, float: Float? = nil, string: String? = nil, binary: Data? = nil, date: Date? = nil, dateTime: Date? = nil, password: String? = nil, callback: String? = nil) async throws(ErrorResponse)
    open func testEndpointParameters(number: Double, double: Double, patternWithoutDelimiter: String, byte: Data, integer: Int? = nil, int32: Int? = nil, int64: Int64? = nil, float: Float? = nil, string: String? = nil, binary: Data? = nil, date: Date? = nil, dateTime: Date? = nil, password: String? = nil, callback: String? = nil, completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```

Fake endpoint for testing various parameters  假端點  偽のエンドポイント  가짜 엔드 포인트

Fake endpoint for testing various parameters  假端點  偽のエンドポイント  가짜 엔드 포인트

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let number = 987 // Double | None
let double = 987 // Double | None
let patternWithoutDelimiter = "patternWithoutDelimiter_example" // String | None
let byte = Data([9, 8, 7]) // Data | None
let integer = 987 // Int | None (optional)
let int32 = 987 // Int | None (optional)
let int64 = 987 // Int64 | None (optional)
let float = 987 // Float | None (optional)
let string = "string_example" // String | None (optional)
let binary = Data([9, 8, 7]) // Data | None (optional)
let date = Date() // Date | None (optional)
let dateTime = Date() // Date | None (optional)
let password = "password_example" // String | None (optional)
let callback = "callback_example" // String | None (optional)

// Fake endpoint for testing various parameters  假端點  偽のエンドポイント  가짜 엔드 포인트
FakeAPI().testEndpointParameters(number: number, double: double, patternWithoutDelimiter: patternWithoutDelimiter, byte: byte, integer: integer, int32: int32, int64: int64, float: float, string: string, binary: binary, date: date, dateTime: dateTime, password: password, callback: callback) { response, error in
    if let error {
        print(error)
        return
    }
}
// Fake endpoint for testing various parameters  假端點  偽のエンドポイント  가짜 엔드 포인트
FakeAPI().testEndpointParameters(number: number, double: double, patternWithoutDelimiter: patternWithoutDelimiter, byte: byte, integer: integer, int32: int32, int64: int64, float: float, string: string, binary: binary, date: date, dateTime: dateTime, password: password, callback: callback).done { _ in
}.catch { error in
    print(error)
}
// Fake endpoint for testing various parameters  假端點  偽のエンドポイント  가짜 엔드 포인트
let disposable = FakeAPI().testEndpointParameters(number: number, double: double, patternWithoutDelimiter: patternWithoutDelimiter, byte: byte, integer: integer, int32: int32, int64: int64, float: float, string: string, binary: binary, date: date, dateTime: dateTime, password: password, callback: callback)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
// Fake endpoint for testing various parameters  假端點  偽のエンドポイント  가짜 엔드 포인트
let cancellable = FakeAPI().testEndpointParameters(number: number, double: double, patternWithoutDelimiter: patternWithoutDelimiter, byte: byte, integer: integer, int32: int32, int64: int64, float: float, string: string, binary: binary, date: date, dateTime: dateTime, password: password, callback: callback)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
// Fake endpoint for testing various parameters  假端點  偽のエンドポイント  가짜 엔드 포인트
do {
    try await FakeAPI().testEndpointParameters(number: number, double: double, patternWithoutDelimiter: patternWithoutDelimiter, byte: byte, integer: integer, int32: int32, int64: int64, float: float, string: string, binary: binary, date: date, dateTime: dateTime, password: password, callback: callback)
} catch {
    print(error)
}
// Fake endpoint for testing various parameters  假端點  偽のエンドポイント  가짜 엔드 포인트
FakeAPI().testEndpointParameters(number: number, double: double, patternWithoutDelimiter: patternWithoutDelimiter, byte: byte, integer: integer, int32: int32, int64: int64, float: float, string: string, binary: binary, date: date, dateTime: dateTime, password: password, callback: callback) { result in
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
 **number** | **Double** | None | 
 **double** | **Double** | None | 
 **patternWithoutDelimiter** | **String** | None | 
 **byte** | **Data** | None | 
 **integer** | **Int** | None | [optional] 
 **int32** | **Int** | None | [optional] 
 **int64** | **Int64** | None | [optional] 
 **float** | **Float** | None | [optional] 
 **string** | **String** | None | [optional] 
 **binary** | **Data** | None | [optional] 
 **date** | **Date** | None | [optional] 
 **dateTime** | **Date** | None | [optional] 
 **password** | **String** | None | [optional] 
 **callback** | **String** | None | [optional] 

### Return type

Void (empty response body)

### Authorization

[http_basic_test](../README.md#http_basic_test)

### HTTP request headers

 - **Content-Type**: application/x-www-form-urlencoded
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **testEnumParameters**
```swift
    open func testEnumParameters(enumHeaderStringArray: [EnumHeaderStringArray_testEnumParameters]? = nil, enumHeaderString: EnumHeaderString_testEnumParameters? = nil, enumQueryStringArray: [EnumQueryStringArray_testEnumParameters]? = nil, enumQueryString: EnumQueryString_testEnumParameters? = nil, enumQueryInteger: EnumQueryInteger_testEnumParameters? = nil, enumQueryDouble: EnumQueryDouble_testEnumParameters? = nil, enumFormStringArray: [EnumFormStringArray_testEnumParameters]? = nil, enumFormString: EnumFormString_testEnumParameters? = nil, completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func testEnumParameters(enumHeaderStringArray: [EnumHeaderStringArray_testEnumParameters]? = nil, enumHeaderString: EnumHeaderString_testEnumParameters? = nil, enumQueryStringArray: [EnumQueryStringArray_testEnumParameters]? = nil, enumQueryString: EnumQueryString_testEnumParameters? = nil, enumQueryInteger: EnumQueryInteger_testEnumParameters? = nil, enumQueryDouble: EnumQueryDouble_testEnumParameters? = nil, enumFormStringArray: [EnumFormStringArray_testEnumParameters]? = nil, enumFormString: EnumFormString_testEnumParameters? = nil) -> Promise<Void>
    open func testEnumParameters(enumHeaderStringArray: [EnumHeaderStringArray_testEnumParameters]? = nil, enumHeaderString: EnumHeaderString_testEnumParameters? = nil, enumQueryStringArray: [EnumQueryStringArray_testEnumParameters]? = nil, enumQueryString: EnumQueryString_testEnumParameters? = nil, enumQueryInteger: EnumQueryInteger_testEnumParameters? = nil, enumQueryDouble: EnumQueryDouble_testEnumParameters? = nil, enumFormStringArray: [EnumFormStringArray_testEnumParameters]? = nil, enumFormString: EnumFormString_testEnumParameters? = nil) -> Observable<Void>
    open func testEnumParameters(enumHeaderStringArray: [EnumHeaderStringArray_testEnumParameters]? = nil, enumHeaderString: EnumHeaderString_testEnumParameters? = nil, enumQueryStringArray: [EnumQueryStringArray_testEnumParameters]? = nil, enumQueryString: EnumQueryString_testEnumParameters? = nil, enumQueryInteger: EnumQueryInteger_testEnumParameters? = nil, enumQueryDouble: EnumQueryDouble_testEnumParameters? = nil, enumFormStringArray: [EnumFormStringArray_testEnumParameters]? = nil, enumFormString: EnumFormString_testEnumParameters? = nil) -> AnyPublisher<Void, Error>
    open func testEnumParameters(enumHeaderStringArray: [EnumHeaderStringArray_testEnumParameters]? = nil, enumHeaderString: EnumHeaderString_testEnumParameters? = nil, enumQueryStringArray: [EnumQueryStringArray_testEnumParameters]? = nil, enumQueryString: EnumQueryString_testEnumParameters? = nil, enumQueryInteger: EnumQueryInteger_testEnumParameters? = nil, enumQueryDouble: EnumQueryDouble_testEnumParameters? = nil, enumFormStringArray: [EnumFormStringArray_testEnumParameters]? = nil, enumFormString: EnumFormString_testEnumParameters? = nil) async throws(ErrorResponse)
    open func testEnumParameters(enumHeaderStringArray: [EnumHeaderStringArray_testEnumParameters]? = nil, enumHeaderString: EnumHeaderString_testEnumParameters? = nil, enumQueryStringArray: [EnumQueryStringArray_testEnumParameters]? = nil, enumQueryString: EnumQueryString_testEnumParameters? = nil, enumQueryInteger: EnumQueryInteger_testEnumParameters? = nil, enumQueryDouble: EnumQueryDouble_testEnumParameters? = nil, enumFormStringArray: [EnumFormStringArray_testEnumParameters]? = nil, enumFormString: EnumFormString_testEnumParameters? = nil, completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```

To test enum parameters

To test enum parameters

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let enumHeaderStringArray = ["enumHeaderStringArray_example"] // [String] | Header parameter enum test (string array) (optional)
let enumHeaderString = "enumHeaderString_example" // String | Header parameter enum test (string) (optional) (default to .efg)
let enumQueryStringArray = ["enumQueryStringArray_example"] // [String] | Query parameter enum test (string array) (optional)
let enumQueryString = "enumQueryString_example" // String | Query parameter enum test (string) (optional) (default to .efg)
let enumQueryInteger = 987 // Int | Query parameter enum test (double) (optional)
let enumQueryDouble = 987 // Double | Query parameter enum test (double) (optional)
let enumFormStringArray = ["inner_example"] // [String] | Form parameter enum test (string array) (optional) (default to .dollar)
let enumFormString = "enumFormString_example" // String | Form parameter enum test (string) (optional) (default to .efg)

// To test enum parameters
FakeAPI().testEnumParameters(enumHeaderStringArray: enumHeaderStringArray, enumHeaderString: enumHeaderString, enumQueryStringArray: enumQueryStringArray, enumQueryString: enumQueryString, enumQueryInteger: enumQueryInteger, enumQueryDouble: enumQueryDouble, enumFormStringArray: enumFormStringArray, enumFormString: enumFormString) { response, error in
    if let error {
        print(error)
        return
    }
}
// To test enum parameters
FakeAPI().testEnumParameters(enumHeaderStringArray: enumHeaderStringArray, enumHeaderString: enumHeaderString, enumQueryStringArray: enumQueryStringArray, enumQueryString: enumQueryString, enumQueryInteger: enumQueryInteger, enumQueryDouble: enumQueryDouble, enumFormStringArray: enumFormStringArray, enumFormString: enumFormString).done { _ in
}.catch { error in
    print(error)
}
// To test enum parameters
let disposable = FakeAPI().testEnumParameters(enumHeaderStringArray: enumHeaderStringArray, enumHeaderString: enumHeaderString, enumQueryStringArray: enumQueryStringArray, enumQueryString: enumQueryString, enumQueryInteger: enumQueryInteger, enumQueryDouble: enumQueryDouble, enumFormStringArray: enumFormStringArray, enumFormString: enumFormString)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
// To test enum parameters
let cancellable = FakeAPI().testEnumParameters(enumHeaderStringArray: enumHeaderStringArray, enumHeaderString: enumHeaderString, enumQueryStringArray: enumQueryStringArray, enumQueryString: enumQueryString, enumQueryInteger: enumQueryInteger, enumQueryDouble: enumQueryDouble, enumFormStringArray: enumFormStringArray, enumFormString: enumFormString)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
// To test enum parameters
do {
    try await FakeAPI().testEnumParameters(enumHeaderStringArray: enumHeaderStringArray, enumHeaderString: enumHeaderString, enumQueryStringArray: enumQueryStringArray, enumQueryString: enumQueryString, enumQueryInteger: enumQueryInteger, enumQueryDouble: enumQueryDouble, enumFormStringArray: enumFormStringArray, enumFormString: enumFormString)
} catch {
    print(error)
}
// To test enum parameters
FakeAPI().testEnumParameters(enumHeaderStringArray: enumHeaderStringArray, enumHeaderString: enumHeaderString, enumQueryStringArray: enumQueryStringArray, enumQueryString: enumQueryString, enumQueryInteger: enumQueryInteger, enumQueryDouble: enumQueryDouble, enumFormStringArray: enumFormStringArray, enumFormString: enumFormString) { result in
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
 **enumHeaderStringArray** | [**[String]**](String.md) | Header parameter enum test (string array) | [optional] 
 **enumHeaderString** | **String** | Header parameter enum test (string) | [optional] [default to .efg]
 **enumQueryStringArray** | [**[String]**](String.md) | Query parameter enum test (string array) | [optional] 
 **enumQueryString** | **String** | Query parameter enum test (string) | [optional] [default to .efg]
 **enumQueryInteger** | **Int** | Query parameter enum test (double) | [optional] 
 **enumQueryDouble** | **Double** | Query parameter enum test (double) | [optional] 
 **enumFormStringArray** | [**[String]**](String.md) | Form parameter enum test (string array) | [optional] [default to .dollar]
 **enumFormString** | **String** | Form parameter enum test (string) | [optional] [default to .efg]

### Return type

Void (empty response body)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: application/x-www-form-urlencoded
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **testGroupParameters**
```swift
    open func testGroupParameters(requiredStringGroup: Int, requiredBooleanGroup: Bool, requiredInt64Group: Int64, stringGroup: Int? = nil, booleanGroup: Bool? = nil, int64Group: Int64? = nil, completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func testGroupParameters(requiredStringGroup: Int, requiredBooleanGroup: Bool, requiredInt64Group: Int64, stringGroup: Int? = nil, booleanGroup: Bool? = nil, int64Group: Int64? = nil) -> Promise<Void>
    open func testGroupParameters(requiredStringGroup: Int, requiredBooleanGroup: Bool, requiredInt64Group: Int64, stringGroup: Int? = nil, booleanGroup: Bool? = nil, int64Group: Int64? = nil) -> Observable<Void>
    open func testGroupParameters(requiredStringGroup: Int, requiredBooleanGroup: Bool, requiredInt64Group: Int64, stringGroup: Int? = nil, booleanGroup: Bool? = nil, int64Group: Int64? = nil) -> AnyPublisher<Void, Error>
    open func testGroupParameters(requiredStringGroup: Int, requiredBooleanGroup: Bool, requiredInt64Group: Int64, stringGroup: Int? = nil, booleanGroup: Bool? = nil, int64Group: Int64? = nil) async throws(ErrorResponse)
    open func testGroupParameters(requiredStringGroup: Int, requiredBooleanGroup: Bool, requiredInt64Group: Int64, stringGroup: Int? = nil, booleanGroup: Bool? = nil, int64Group: Int64? = nil, completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```

Fake endpoint to test group parameters (optional)

Fake endpoint to test group parameters (optional)

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let requiredStringGroup = 987 // Int | Required String in group parameters
let requiredBooleanGroup = true // Bool | Required Boolean in group parameters
let requiredInt64Group = 987 // Int64 | Required Integer in group parameters
let stringGroup = 987 // Int | String in group parameters (optional)
let booleanGroup = true // Bool | Boolean in group parameters (optional)
let int64Group = 987 // Int64 | Integer in group parameters (optional)

// Fake endpoint to test group parameters (optional)
FakeAPI().testGroupParameters(requiredStringGroup: requiredStringGroup, requiredBooleanGroup: requiredBooleanGroup, requiredInt64Group: requiredInt64Group, stringGroup: stringGroup, booleanGroup: booleanGroup, int64Group: int64Group) { response, error in
    if let error {
        print(error)
        return
    }
}
// Fake endpoint to test group parameters (optional)
FakeAPI().testGroupParameters(requiredStringGroup: requiredStringGroup, requiredBooleanGroup: requiredBooleanGroup, requiredInt64Group: requiredInt64Group, stringGroup: stringGroup, booleanGroup: booleanGroup, int64Group: int64Group).done { _ in
}.catch { error in
    print(error)
}
// Fake endpoint to test group parameters (optional)
let disposable = FakeAPI().testGroupParameters(requiredStringGroup: requiredStringGroup, requiredBooleanGroup: requiredBooleanGroup, requiredInt64Group: requiredInt64Group, stringGroup: stringGroup, booleanGroup: booleanGroup, int64Group: int64Group)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
// Fake endpoint to test group parameters (optional)
let cancellable = FakeAPI().testGroupParameters(requiredStringGroup: requiredStringGroup, requiredBooleanGroup: requiredBooleanGroup, requiredInt64Group: requiredInt64Group, stringGroup: stringGroup, booleanGroup: booleanGroup, int64Group: int64Group)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
// Fake endpoint to test group parameters (optional)
do {
    try await FakeAPI().testGroupParameters(requiredStringGroup: requiredStringGroup, requiredBooleanGroup: requiredBooleanGroup, requiredInt64Group: requiredInt64Group, stringGroup: stringGroup, booleanGroup: booleanGroup, int64Group: int64Group)
} catch {
    print(error)
}
// Fake endpoint to test group parameters (optional)
FakeAPI().testGroupParameters(requiredStringGroup: requiredStringGroup, requiredBooleanGroup: requiredBooleanGroup, requiredInt64Group: requiredInt64Group, stringGroup: stringGroup, booleanGroup: booleanGroup, int64Group: int64Group) { result in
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
 **requiredStringGroup** | **Int** | Required String in group parameters | 
 **requiredBooleanGroup** | **Bool** | Required Boolean in group parameters | 
 **requiredInt64Group** | **Int64** | Required Integer in group parameters | 
 **stringGroup** | **Int** | String in group parameters | [optional] 
 **booleanGroup** | **Bool** | Boolean in group parameters | [optional] 
 **int64Group** | **Int64** | Integer in group parameters | [optional] 

### Return type

Void (empty response body)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **testInlineAdditionalProperties**
```swift
    open func testInlineAdditionalProperties(param: [String: String], completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func testInlineAdditionalProperties(param: [String: String]) -> Promise<Void>
    open func testInlineAdditionalProperties(param: [String: String]) -> Observable<Void>
    open func testInlineAdditionalProperties(param: [String: String]) -> AnyPublisher<Void, Error>
    open func testInlineAdditionalProperties(param: [String: String]) async throws(ErrorResponse)
    open func testInlineAdditionalProperties(param: [String: String], completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```

test inline additionalProperties

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let param = "TODO" // [String: String] | request body

// test inline additionalProperties
FakeAPI().testInlineAdditionalProperties(param: param) { response, error in
    if let error {
        print(error)
        return
    }
}
// test inline additionalProperties
FakeAPI().testInlineAdditionalProperties(param: param).done { _ in
}.catch { error in
    print(error)
}
// test inline additionalProperties
let disposable = FakeAPI().testInlineAdditionalProperties(param: param)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
// test inline additionalProperties
let cancellable = FakeAPI().testInlineAdditionalProperties(param: param)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
// test inline additionalProperties
do {
    try await FakeAPI().testInlineAdditionalProperties(param: param)
} catch {
    print(error)
}
// test inline additionalProperties
FakeAPI().testInlineAdditionalProperties(param: param) { result in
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
 **param** | [**[String: String]**](String.md) | request body | 

### Return type

Void (empty response body)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: application/json
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **testJsonFormData**
```swift
    open func testJsonFormData(param: String, param2: String, completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func testJsonFormData(param: String, param2: String) -> Promise<Void>
    open func testJsonFormData(param: String, param2: String) -> Observable<Void>
    open func testJsonFormData(param: String, param2: String) -> AnyPublisher<Void, Error>
    open func testJsonFormData(param: String, param2: String) async throws(ErrorResponse)
    open func testJsonFormData(param: String, param2: String, completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```

test json serialization of form data

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let param = "param_example" // String | field1
let param2 = "param2_example" // String | field2

// test json serialization of form data
FakeAPI().testJsonFormData(param: param, param2: param2) { response, error in
    if let error {
        print(error)
        return
    }
}
// test json serialization of form data
FakeAPI().testJsonFormData(param: param, param2: param2).done { _ in
}.catch { error in
    print(error)
}
// test json serialization of form data
let disposable = FakeAPI().testJsonFormData(param: param, param2: param2)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
// test json serialization of form data
let cancellable = FakeAPI().testJsonFormData(param: param, param2: param2)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
// test json serialization of form data
do {
    try await FakeAPI().testJsonFormData(param: param, param2: param2)
} catch {
    print(error)
}
// test json serialization of form data
FakeAPI().testJsonFormData(param: param, param2: param2) { result in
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
 **param** | **String** | field1 | 
 **param2** | **String** | field2 | 

### Return type

Void (empty response body)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: application/x-www-form-urlencoded
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

