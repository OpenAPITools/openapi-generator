# UserAPI

All URIs are relative to *http://petstore.swagger.io:80/v2*

Method | HTTP request | Description
------------- | ------------- | -------------
[**createUser**](UserAPI.md#createuser) | **POST** /user | Create user
[**createUsersWithArrayInput**](UserAPI.md#createuserswitharrayinput) | **POST** /user/createWithArray | Creates list of users with given input array
[**createUsersWithListInput**](UserAPI.md#createuserswithlistinput) | **POST** /user/createWithList | Creates list of users with given input array
[**deleteUser**](UserAPI.md#deleteuser) | **DELETE** /user/{username} | Delete user
[**getUserByName**](UserAPI.md#getuserbyname) | **GET** /user/{username} | Get user by user name
[**loginUser**](UserAPI.md#loginuser) | **GET** /user/login | Logs user into the system
[**logoutUser**](UserAPI.md#logoutuser) | **GET** /user/logout | Logs out current logged in user session
[**updateUser**](UserAPI.md#updateuser) | **PUT** /user/{username} | Updated user


# **createUser**
```swift
    open func createUser(body: User, completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func createUser(body: User) -> Promise<Void>
    open func createUser(body: User) -> Observable<Void>
    open func createUser(body: User) -> AnyPublisher<Void, Error>
    open func createUser(body: User) async throws(ErrorResponse)
    open func createUser(body: User, completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```

Create user

This can only be done by the logged in user.

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let body = User(id: 123, username: "username_example", firstName: "firstName_example", lastName: "lastName_example", email: "email_example", password: "password_example", phone: "phone_example", userStatus: 123) // User | Created user object

// Create user
UserAPI().createUser(body: body) { response, error in
    if let error {
        print(error)
        return
    }
}
// Create user
UserAPI().createUser(body: body).done { _ in
}.catch { error in
    print(error)
}
// Create user
let disposable = UserAPI().createUser(body: body)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
// Create user
let cancellable = UserAPI().createUser(body: body)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
// Create user
do {
    try await UserAPI().createUser(body: body)
} catch {
    print(error)
}
// Create user
UserAPI().createUser(body: body) { result in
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
 **body** | [**User**](User.md) | Created user object | 

### Return type

Void (empty response body)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **createUsersWithArrayInput**
```swift
    open func createUsersWithArrayInput(body: [User], completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func createUsersWithArrayInput(body: [User]) -> Promise<Void>
    open func createUsersWithArrayInput(body: [User]) -> Observable<Void>
    open func createUsersWithArrayInput(body: [User]) -> AnyPublisher<Void, Error>
    open func createUsersWithArrayInput(body: [User]) async throws(ErrorResponse)
    open func createUsersWithArrayInput(body: [User], completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```

Creates list of users with given input array

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let body = [User(id: 123, username: "username_example", firstName: "firstName_example", lastName: "lastName_example", email: "email_example", password: "password_example", phone: "phone_example", userStatus: 123)] // [User] | List of user object

// Creates list of users with given input array
UserAPI().createUsersWithArrayInput(body: body) { response, error in
    if let error {
        print(error)
        return
    }
}
// Creates list of users with given input array
UserAPI().createUsersWithArrayInput(body: body).done { _ in
}.catch { error in
    print(error)
}
// Creates list of users with given input array
let disposable = UserAPI().createUsersWithArrayInput(body: body)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
// Creates list of users with given input array
let cancellable = UserAPI().createUsersWithArrayInput(body: body)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
// Creates list of users with given input array
do {
    try await UserAPI().createUsersWithArrayInput(body: body)
} catch {
    print(error)
}
// Creates list of users with given input array
UserAPI().createUsersWithArrayInput(body: body) { result in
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
 **body** | [**[User]**](User.md) | List of user object | 

### Return type

Void (empty response body)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **createUsersWithListInput**
```swift
    open func createUsersWithListInput(body: [User], completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func createUsersWithListInput(body: [User]) -> Promise<Void>
    open func createUsersWithListInput(body: [User]) -> Observable<Void>
    open func createUsersWithListInput(body: [User]) -> AnyPublisher<Void, Error>
    open func createUsersWithListInput(body: [User]) async throws(ErrorResponse)
    open func createUsersWithListInput(body: [User], completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```

Creates list of users with given input array

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let body = [User(id: 123, username: "username_example", firstName: "firstName_example", lastName: "lastName_example", email: "email_example", password: "password_example", phone: "phone_example", userStatus: 123)] // [User] | List of user object

// Creates list of users with given input array
UserAPI().createUsersWithListInput(body: body) { response, error in
    if let error {
        print(error)
        return
    }
}
// Creates list of users with given input array
UserAPI().createUsersWithListInput(body: body).done { _ in
}.catch { error in
    print(error)
}
// Creates list of users with given input array
let disposable = UserAPI().createUsersWithListInput(body: body)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
// Creates list of users with given input array
let cancellable = UserAPI().createUsersWithListInput(body: body)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
// Creates list of users with given input array
do {
    try await UserAPI().createUsersWithListInput(body: body)
} catch {
    print(error)
}
// Creates list of users with given input array
UserAPI().createUsersWithListInput(body: body) { result in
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
 **body** | [**[User]**](User.md) | List of user object | 

### Return type

Void (empty response body)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **deleteUser**
```swift
    open func deleteUser(username: String, completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func deleteUser(username: String) -> Promise<Void>
    open func deleteUser(username: String) -> Observable<Void>
    open func deleteUser(username: String) -> AnyPublisher<Void, Error>
    open func deleteUser(username: String) async throws(ErrorResponse)
    open func deleteUser(username: String, completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```

Delete user

This can only be done by the logged in user.

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let username = "username_example" // String | The name that needs to be deleted

// Delete user
UserAPI().deleteUser(username: username) { response, error in
    if let error {
        print(error)
        return
    }
}
// Delete user
UserAPI().deleteUser(username: username).done { _ in
}.catch { error in
    print(error)
}
// Delete user
let disposable = UserAPI().deleteUser(username: username)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
// Delete user
let cancellable = UserAPI().deleteUser(username: username)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
// Delete user
do {
    try await UserAPI().deleteUser(username: username)
} catch {
    print(error)
}
// Delete user
UserAPI().deleteUser(username: username) { result in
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
 **username** | **String** | The name that needs to be deleted | 

### Return type

Void (empty response body)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **getUserByName**
```swift
    open func getUserByName(username: String, completion: @Sendable @escaping (_ data: User?, _ error: Error?) -> Void) -> RequestTask
    open func getUserByName(username: String) -> Promise<User>
    open func getUserByName(username: String) -> Observable<User>
    open func getUserByName(username: String) -> AnyPublisher<User, Error>
    open func getUserByName(username: String) async throws(ErrorResponse) -> User
    open func getUserByName(username: String, completion: @Sendable @escaping (_ result: Swift.Result<User, ErrorResponse>) -> Void) -> RequestTask
```

Get user by user name

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let username = "username_example" // String | The name that needs to be fetched. Use user1 for testing.

// Get user by user name
UserAPI().getUserByName(username: username) { response, error in
    if let error {
        print(error)
        return
    }

    dump(response)
}
// Get user by user name
UserAPI().getUserByName(username: username).done { response in
    dump(response)
}.catch { error in
    print(error)
}
// Get user by user name
let disposable = UserAPI().getUserByName(username: username)
    .subscribe(onNext: { response in
        dump(response)
    }, onError: { error in
        print(error)
    })
// Get user by user name
let cancellable = UserAPI().getUserByName(username: username)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { response in
        dump(response)
    })
// Get user by user name
do {
    let response = try await UserAPI().getUserByName(username: username)
    dump(response)
} catch {
    print(error)
}
// Get user by user name
UserAPI().getUserByName(username: username) { result in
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
 **username** | **String** | The name that needs to be fetched. Use user1 for testing. | 

### Return type

[**User**](User.md)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: application/xml, application/json

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **loginUser**
```swift
    open func loginUser(username: String, password: String, completion: @Sendable @escaping (_ data: String?, _ error: Error?) -> Void) -> RequestTask
    open func loginUser(username: String, password: String) -> Promise<String>
    open func loginUser(username: String, password: String) -> Observable<String>
    open func loginUser(username: String, password: String) -> AnyPublisher<String, Error>
    open func loginUser(username: String, password: String) async throws(ErrorResponse) -> String
    open func loginUser(username: String, password: String, completion: @Sendable @escaping (_ result: Swift.Result<String, ErrorResponse>) -> Void) -> RequestTask
```

Logs user into the system

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let username = "username_example" // String | The user name for login
let password = "password_example" // String | The password for login in clear text

// Logs user into the system
UserAPI().loginUser(username: username, password: password) { response, error in
    if let error {
        print(error)
        return
    }

    dump(response)
}
// Logs user into the system
UserAPI().loginUser(username: username, password: password).done { response in
    dump(response)
}.catch { error in
    print(error)
}
// Logs user into the system
let disposable = UserAPI().loginUser(username: username, password: password)
    .subscribe(onNext: { response in
        dump(response)
    }, onError: { error in
        print(error)
    })
// Logs user into the system
let cancellable = UserAPI().loginUser(username: username, password: password)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { response in
        dump(response)
    })
// Logs user into the system
do {
    let response = try await UserAPI().loginUser(username: username, password: password)
    dump(response)
} catch {
    print(error)
}
// Logs user into the system
UserAPI().loginUser(username: username, password: password) { result in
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
 **username** | **String** | The user name for login | 
 **password** | **String** | The password for login in clear text | 

### Return type

**String**

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: application/xml, application/json

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **logoutUser**
```swift
    open func logoutUser(completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func logoutUser() -> Promise<Void>
    open func logoutUser() -> Observable<Void>
    open func logoutUser() -> AnyPublisher<Void, Error>
    open func logoutUser() async throws(ErrorResponse)
    open func logoutUser(completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```

Logs out current logged in user session

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine


// Logs out current logged in user session
UserAPI().logoutUser() { response, error in
    if let error {
        print(error)
        return
    }
}
// Logs out current logged in user session
UserAPI().logoutUser().done { _ in
}.catch { error in
    print(error)
}
// Logs out current logged in user session
let disposable = UserAPI().logoutUser()
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
// Logs out current logged in user session
let cancellable = UserAPI().logoutUser()
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
// Logs out current logged in user session
do {
    try await UserAPI().logoutUser()
} catch {
    print(error)
}
// Logs out current logged in user session
UserAPI().logoutUser() { result in
    switch result {
    case .success:
        break
    case .failure(let error):
        print(error)
    }
}
```

### Parameters
This endpoint does not need any parameter.

### Return type

Void (empty response body)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

# **updateUser**
```swift
    open func updateUser(username: String, body: User, completion: @Sendable @escaping (_ data: Void?, _ error: Error?) -> Void) -> RequestTask
    open func updateUser(username: String, body: User) -> Promise<Void>
    open func updateUser(username: String, body: User) -> Observable<Void>
    open func updateUser(username: String, body: User) -> AnyPublisher<Void, Error>
    open func updateUser(username: String, body: User) async throws(ErrorResponse)
    open func updateUser(username: String, body: User, completion: @Sendable @escaping (_ result: Swift.Result<Void, ErrorResponse>) -> Void) -> RequestTask
```

Updated user

This can only be done by the logged in user.

### Example
```swift
// The following code samples are still beta. For any issue, please report via http://github.com/OpenAPITools/openapi-generator/issues/new
import PetstoreClient
import PromiseKit
import RxSwift
import Combine

let username = "username_example" // String | name that need to be deleted
let body = User(id: 123, username: "username_example", firstName: "firstName_example", lastName: "lastName_example", email: "email_example", password: "password_example", phone: "phone_example", userStatus: 123) // User | Updated user object

// Updated user
UserAPI().updateUser(username: username, body: body) { response, error in
    if let error {
        print(error)
        return
    }
}
// Updated user
UserAPI().updateUser(username: username, body: body).done { _ in
}.catch { error in
    print(error)
}
// Updated user
let disposable = UserAPI().updateUser(username: username, body: body)
    .subscribe(onNext: { _ in
    }, onError: { error in
        print(error)
    })
// Updated user
let cancellable = UserAPI().updateUser(username: username, body: body)
    .sink(receiveCompletion: { completion in
        if case .failure(let error) = completion {
            print(error)
        }
    }, receiveValue: { _ in
    })
// Updated user
do {
    try await UserAPI().updateUser(username: username, body: body)
} catch {
    print(error)
}
// Updated user
UserAPI().updateUser(username: username, body: body) { result in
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
 **username** | **String** | name that need to be deleted | 
 **body** | [**User**](User.md) | Updated user object | 

### Return type

Void (empty response body)

### Authorization

No authorization required

### HTTP request headers

 - **Content-Type**: Not defined
 - **Accept**: Not defined

[[Back to top]](#) [[Back to API list]](../README.md#documentation-for-api-endpoints) [[Back to Model list]](../README.md#documentation-for-models) [[Back to README]](../README.md)

