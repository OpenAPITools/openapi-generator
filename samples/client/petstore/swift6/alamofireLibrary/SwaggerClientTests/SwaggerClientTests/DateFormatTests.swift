//
//  DateFormatTests.swift
//  SwaggerClientTests
//
//  Created by James on 14/11/2018.
//  Copyright © 2018 Swagger. All rights reserved.
//

import Foundation
import XCTest
@testable import PetstoreClient
@testable import SwaggerClient

class DateFormatTests: XCTestCase {

	struct DateTest: Codable {
		let date: Date
	}

	override func setUp() {
		super.setUp()
		// Put setup code here. This method is called before the invocation of each test method in the class.
	}

	override func tearDown() {
		// Put teardown code here. This method is called after the invocation of each test method in the class.
		super.tearDown()
	}

	func testAsParameterAlwaysResultsInUTCEncodedDate() {
		var dateComponents = DateComponents()
		dateComponents.calendar = Calendar(identifier: .gregorian)
		dateComponents.year = 2018
		dateComponents.month = 11
		dateComponents.day = 14
		dateComponents.hour = 11
		dateComponents.minute = 35
		dateComponents.second = 43
		dateComponents.nanosecond = 500

		// Testing a date with a timezone of +00:00 (UTC)
		dateComponents.timeZone = TimeZone(secondsFromGMT: 0)
		XCTAssert(dateComponents.isValidDate)

		guard let utcDate = dateComponents.date else {
			XCTFail("Couldn't get a valid date")
			return
		}

		var encodedDate = utcDate.asParameter(codableHelper: PetstoreClientAPIConfiguration.shared.codableHelper) as! String
		XCTAssert(encodedDate.hasSuffix("Z"))

		// test with a positive timzone offset from UTC
		dateComponents.timeZone = TimeZone(secondsFromGMT: 60 * 60) // +01:00
		XCTAssert(dateComponents.isValidDate)

		guard let nonUTCDate1 = dateComponents.date else {
			XCTFail("Couldn't get a valid date")
			return
		}

		encodedDate = nonUTCDate1.asParameter(codableHelper: PetstoreClientAPIConfiguration.shared.codableHelper) as! String
		XCTAssert(encodedDate.hasSuffix("Z"))

		// test with a negative timzone offset from UTC
		dateComponents.timeZone = TimeZone(secondsFromGMT: -(60 * 60)) // -01:00
		XCTAssert(dateComponents.isValidDate)

		guard let nonUTCDate2 = dateComponents.date else {
			XCTFail("Couldn't get a valid date")
			return
		}

		encodedDate = nonUTCDate2.asParameter(codableHelper: PetstoreClientAPIConfiguration.shared.codableHelper) as! String
		XCTAssert(encodedDate.hasSuffix("Z"))
	}

	func testCodableAlwaysResultsInUTCEncodedDate() throws {
        PetstoreClientAPIConfiguration.shared.codableHelper.jsonEncoder.outputFormatting.remove(.prettyPrinted)
		let jsonData = "{\"date\":\"1970-01-01T00:00:00.000Z\"}".data(using: .utf8)!
        let decodeResult = PetstoreClientAPIConfiguration.shared.codableHelper.decode(DateTest.self, from: jsonData)
        _ = try decodeResult.get()

		var dateComponents = DateComponents()
		dateComponents.calendar = Calendar(identifier: .gregorian)
		dateComponents.year = 1970
		dateComponents.month = 01
		dateComponents.day = 01
		dateComponents.hour = 00
		dateComponents.minute = 00
		dateComponents.second = 00

		// Testing a date with a timezone of +00:00 (UTC)
		dateComponents.timeZone = TimeZone(secondsFromGMT: 0)
		XCTAssert(dateComponents.isValidDate)

		guard let date = dateComponents.date else {
			XCTFail("Couldn't get a valid date")
			return
		}

		let dateTest = DateTest(date: date)
        let encodeResult = PetstoreClientAPIConfiguration.shared.codableHelper.encode(dateTest)
        let data = try encodeResult.get()
		guard let jsonString = String(data: data, encoding: .utf8) else {
			XCTFail("Unable to convert encoded data to string.")
			return
		}

		let exampleJSONString = "{\"date\":\"1970-01-01T00:00:00.000Z\"}"
		XCTAssert(jsonString == exampleJSONString, "Encoded JSON String: \(jsonString) should match: \(exampleJSONString)")
	}

    func testCodableOpenAPIDateWithoutTime() throws {
        let sut = OpenAPIDateWithoutTime(wrappedDate: Date(timeIntervalSince1970: 0))
        let encodedDate = try JSONEncoder().encode(sut)
        let decodedDate = try JSONDecoder().decode(OpenAPIDateWithoutTime.self, from: encodedDate)

        XCTAssert(sut == decodedDate, "Decoded date: \(decodedDate) should match initially given date: \(String(describing: sut))")
    }

    func testOpenAPIDateWithoutTimeEqualityAndHashUseTheEncodedDay() throws {
        let decodedDate = try JSONDecoder().decode(OpenAPIDateWithoutTime.self, from: Data("\"2024-01-01\"".utf8))
        let prague = try XCTUnwrap(TimeZone(identifier: "Europe/Prague"))
        var calendar = Calendar(identifier: .gregorian)
        calendar.timeZone = prague
        let localDate = OpenAPIDateWithoutTime(wrappedDate: try XCTUnwrap(calendar.date(from: DateComponents(year: 2024, month: 1, day: 1, hour: 9))), timezone: prague)

        XCTAssertEqual(decodedDate, localDate)
        XCTAssertEqual(decodedDate.hashValue, localDate.hashValue)
        XCTAssertEqual(Set([decodedDate, localDate]).count, 1)
        XCTAssertNotEqual(decodedDate, OpenAPIDateWithoutTime(rawValue: "2024-01-02"))
        XCTAssertEqual(OpenAPIDateWithoutTime(rawValue: "2024-01-01")?.rawValue, "2024-01-01")
    }
    func testDecodingKeepsFractionalSecondsBeyondMilliseconds() throws {
        let jsonData = "{\"date\":\"2018-11-14T11:35:43.123456+01:00\"}".data(using: .utf8)!
        let dateTest = try PetstoreClientAPIConfiguration.shared.codableHelper.decode(DateTest.self, from: jsonData).get()
        XCTAssertEqual(dateTest.date.timeIntervalSince1970, 1542191743.123456, accuracy: 0.000001)
    }

    func testDecodingDateTimeWithoutTimeZoneFails() {
        let jsonData = "{\"date\":\"2018-11-14T11:35:43\"}".data(using: .utf8)!
        XCTAssertThrowsError(try PetstoreClientAPIConfiguration.shared.codableHelper.decode(DateTest.self, from: jsonData).get())
    }

}
