//
//  UserAPITests.swift
//  SwaggerClient
//
//  Created by Robin Eggenkamp on 5/21/16.
//  Copyright © 2016 Swagger. All rights reserved.
//

import PetstoreClient
import Combine
import XCTest
@testable import SwaggerClient

@available(OSX 10.15, iOS 13.0, tvOS 13.0, watchOS 6.0, *)
class UserAPITests: XCTestCase {

    override func setUp() {
        super.setUp()
        // Put setup code here. This method is called before the invocation of each test method in the class.
    }

    override func tearDown() {
        // Put teardown code here. This method is called after the invocation of each test method in the class.
        super.tearDown()
    }

    func testLogin() async throws {
        do {
            let _ = try await UserAPI.loginUser(username: "swiftTester", password: "swift")
        } catch let errorType {
            // The server gives us no data back so alamofire parsing fails - at least
            // verify that is the error we get here
            // Error Domain=com.alamofire.error Code=-6006 "JSON could not be serialized. Input data was nil or zero
            // length." UserInfo={NSLocalizedFailureReason=JSON could not be serialized. Input data was nil or zero
            // length.}
            let error = errorType as NSError
            if error.code == -6006 {
                // Everything ok!
            } else {
                XCTFail("error deleting order")
            }
        }
    }

    func testLogout() async throws {
        do {
            try await UserAPI.logoutUser()
        } catch let errorType {
            // The server gives us no data back so alamofire parsing fails - at least
            // verify that is the error we get here
            // Error Domain=com.alamofire.error Code=-6006 "JSON could not be serialized. Input data was nil or zero
            // length." UserInfo={NSLocalizedFailureReason=JSON could not be serialized. Input data was nil or zero
            // length.}
            let error = errorType as NSError
            if error.code == -6006 {
                // Everything ok!
            } else {
                XCTFail("error deleting order")
            }
        }
    }

    func testPathParamSlashesAreEscaped() throws {
        let requestBuilder = UserAPI.getUserByNameWithRequestBuilder(username: "../a/b:c")
        let path = try XCTUnwrap(URLComponents(string: requestBuilder.URLString)?.percentEncodedPath)
        XCTAssertTrue(path.hasSuffix("/user/..%2Fa%2Fb%3Ac"), path)
    }

    func testLoginRequestEncodesPlusInQuery() throws {
        let requestBuilder = UserAPI.loginUserWithRequestBuilder(username: "a+b@example.com", password: "c d")
        let query = try XCTUnwrap(URLComponents(string: requestBuilder.URLString)?.percentEncodedQuery)
        XCTAssertTrue(query.contains("username=a%2Bb@example.com"), query)
        XCTAssertTrue(query.contains("password=c%20d"), query)
    }

    func testGetRequestKeepsQueryParametersWhenAddingFormParameters() async throws {
        let interceptor = URLCapturingInterceptor()
        let apiConfiguration = PetstoreClientAPIConfiguration(interceptor: interceptor)
        _ = try? await FakeAPI.testEnumParameters(enumQueryString: .efg, enumFormString: .abc, apiConfiguration: apiConfiguration)
        let query = try XCTUnwrap(interceptor.url.flatMap { URLComponents(url: $0, resolvingAgainstBaseURL: false)?.percentEncodedQuery })
        XCTAssertTrue(query.contains("enum_query_string=-efg"), query)
        XCTAssertTrue(query.contains("enum_form_string=_abc"), query)
    }

    func testAddHeaderReplacesEveryCapitalizationAndKeepsTheExistingName() {
        let requestBuilder = UserAPI.logoutUserWithRequestBuilder()
        requestBuilder.headers = ["Content-Type": "application/json", "x-a": "1", "X-A": "2"]
        _ = requestBuilder.addHeader(name: "content-type", value: "text/plain")
        requestBuilder.addHeaders(["x-A": "3"])
        let headers = requestBuilder.headers
        XCTAssertEqual(headers["Content-Type"], "text/plain")
        XCTAssertNil(headers["content-type"])
        XCTAssertEqual(headers.filter { $0.key.caseInsensitiveCompare("x-a") == .orderedSame }.map(\.value), ["3"])
    }

    func testExplicitHeaderIsKeptWhenTheCredentialChanges() async throws {
        let interceptor = URLCapturingInterceptor()
        let apiConfiguration = PetstoreClientAPIConfiguration(interceptor: interceptor)
        apiConfiguration.authentication["api_key"] = .token("first")
        let requestBuilder = PetAPI.getPetByIdWithRequestBuilder(petId: 1, apiConfiguration: apiConfiguration)
        _ = requestBuilder.addHeader(name: "API_KEY", value: "first")
        apiConfiguration.authentication["api_key"] = .token("second")
        _ = try? await requestBuilder.execute()
        XCTAssertEqual(interceptor.request?.value(forHTTPHeaderField: "api_key"), "first")
    }
}

private final class URLCapturingInterceptor: OpenAPIInterceptor, @unchecked Sendable {
    var request: URLRequest?
    var url: URL? { request?.url }

    func intercept<T>(urlRequest: URLRequest, urlSession: URLSessionProtocol, requestBuilder: RequestBuilder<T>, completion: @Sendable @escaping (Result<URLRequest, Error>) -> Void) {
        request = urlRequest
        completion(.failure(URLError(.cancelled)))
    }

    func retry<T>(urlRequest: URLRequest, urlSession: URLSessionProtocol, requestBuilder: RequestBuilder<T>, data: Data?, response: URLResponse?, error: Error, completion: @Sendable @escaping (OpenAPIInterceptorRetry) -> Void) {
        completion(.dontRetry)
    }
}
