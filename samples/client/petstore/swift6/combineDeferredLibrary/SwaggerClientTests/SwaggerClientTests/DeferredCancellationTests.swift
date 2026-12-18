//
//  DeferredCancellationTests.swift
//  SwaggerClient
//

import Combine
import Foundation
import PetstoreClient
import XCTest

@available(OSX 10.15, iOS 13.0, tvOS 13.0, watchOS 6.0, *)
final class DeferredCancellationTests: XCTestCase, @unchecked Sendable {

    func testCancellingOneSubscriptionDoesNotCancelAnother() {
        let session = FakeSessionRequestBuilder<Void>.session
        let resumedBefore = session.resumedTaskCount
        let interceptor = GatedInterceptor()
        let configuration = PetstoreClientAPIConfiguration(
            requestBuilderFactory: FakeSessionRequestBuilderFactory(),
            apiResponseQueue: .global(),
            interceptor: interceptor
        )

        let intercepting = expectation(description: "both subscriptions intercepted")
        intercepting.expectedFulfillmentCount = 2
        interceptor.onIntercept = { intercepting.fulfill() }

        let publisher = PetAPI.deletePet(petId: 1, apiConfiguration: configuration)

        let first = publisher.sink(receiveCompletion: { _ in }, receiveValue: { _ in })

        let secondFinished = expectation(description: "second subscription finished")
        let second = publisher.sink(
            receiveCompletion: { completion in
                if case let .failure(error) = completion {
                    XCTFail("second subscription failed: \(error)")
                }
                secondFinished.fulfill()
            },
            receiveValue: { _ in }
        )

        wait(for: [intercepting], timeout: 5)

        first.cancel()
        interceptor.releaseIntercepts()

        wait(for: [secondFinished], timeout: 5)
        XCTAssertEqual(session.resumedTaskCount - resumedBefore, 1, "only the uncancelled subscription sends its request")
        second.cancel()
    }
}

private struct FakeSessionRequestBuilderFactory: RequestBuilderFactory {
    func getNonDecodableBuilder<T>() -> RequestBuilder<T>.Type {
        FakeSessionRequestBuilder<T>.self
    }

    func getBuilder<T: Decodable>() -> RequestBuilder<T>.Type {
        FakeSessionRequestBuilder<T>.self
    }
}

private final class FakeSessionRequestBuilder<T: Sendable>: URLSessionRequestBuilder<T>, @unchecked Sendable {
    static var session: FakeSession { sharedFakeSession }

    override func createURLSession() -> URLSessionProtocol { sharedFakeSession }
}

private let sharedFakeSession = FakeSession()

private final class FakeSession: URLSessionProtocol, @unchecked Sendable {
    private let lock = NSLock()
    private var _resumedTaskCount = 0
    private var nextTaskIdentifier = 0

    var resumedTaskCount: Int { lock.withLock { _resumedTaskCount } }

    func dataTaskFromProtocol(with request: URLRequest, completionHandler: @escaping @Sendable (Data?, URLResponse?, (any Error)?) -> Void) -> URLSessionDataTaskProtocol {
        let response = HTTPURLResponse(url: request.url!, statusCode: 200, httpVersion: nil, headerFields: nil)
        let identifier = lock.withLock { () -> Int in
            nextTaskIdentifier += 1
            return nextTaskIdentifier
        }
        return FakeDataTask(
            taskIdentifier: identifier,
            onResume: { [self] in lock.withLock { _resumedTaskCount += 1 } },
            completionHandler: completionHandler,
            response: response
        )
    }
}

private final class FakeDataTask: URLSessionDataTaskProtocol, @unchecked Sendable {
    private let lock = NSLock()
    private var finished = false
    private let onResume: @Sendable () -> Void
    private let completionHandler: @Sendable (Data?, URLResponse?, (any Error)?) -> Void
    private let response: URLResponse?

    let taskIdentifier: Int
    let progress = Progress()

    init(taskIdentifier: Int, onResume: @escaping @Sendable () -> Void, completionHandler: @escaping @Sendable (Data?, URLResponse?, (any Error)?) -> Void, response: URLResponse?) {
        self.taskIdentifier = taskIdentifier
        self.onResume = onResume
        self.completionHandler = completionHandler
        self.response = response
    }

    func resume() {
        guard !isFinished else { return }
        onResume()
        DispatchQueue.global().async {
            guard self.finish() else { return }
            self.completionHandler(Data(), self.response, nil)
        }
    }

    func cancel() {
        guard finish() else { return }
        DispatchQueue.global().async { self.completionHandler(nil, nil, URLError(.cancelled)) }
    }

    private var isFinished: Bool { lock.withLock { finished } }

    private func finish() -> Bool {
        lock.withLock {
            defer { finished = true }
            return !finished
        }
    }
}

private final class GatedInterceptor: OpenAPIInterceptor, @unchecked Sendable {
    private let lock = NSLock()
    private var pending: [() -> Void] = []
    var onIntercept: (@Sendable () -> Void)?

    func releaseIntercepts() {
        let pending = lock.withLock { () -> [() -> Void] in
            defer { self.pending = [] }
            return self.pending
        }
        pending.forEach { $0() }
    }

    func intercept<T>(urlRequest: URLRequest, urlSession: URLSessionProtocol, requestBuilder: RequestBuilder<T>, completion: @Sendable @escaping (Result<URLRequest, Error>) -> Void) {
        lock.withLock {
            pending.append { Task { completion(.success(urlRequest)) } }
        }
        onIntercept?()
    }

    func retry<T>(urlRequest: URLRequest, urlSession: URLSessionProtocol, requestBuilder: RequestBuilder<T>, data: Data?, response: URLResponse?, error: Error, completion: @Sendable @escaping (OpenAPIInterceptorRetry) -> Void) {
        completion(.dontRetry)
    }
}
