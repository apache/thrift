/*
 * Licensed to the Apache Software Foundation (ASF) under one
 * or more contributor license agreements. See the NOTICE file
 * distributed with this work for additional information
 * regarding copyright ownership. The ASF licenses this file
 * to you under the Apache License, Version 2.0 (the
 * "License"); you may not use this file except in compliance
 * with the License. You may obtain a copy of the License at
 *
 *   http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing,
 * software distributed under the License is distributed on an
 * "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
 * KIND, either express or implied. See the License for the
 * specific language governing permissions and limitations
 * under the License.
 */

import Foundation
import Gen_codegen_CodegenTest
import Thrift
import XCTest

/// Constants have exactly the value that the IDL gives them.
final class ConstantTests: XCTestCase {
  func testConstantsDoNotHideTypes() {
    XCTAssertEqual(data, "text")
    XCTAssertEqual(int32, 5)
    XCTAssertEqual(Double_, 6)
  }

  func testContainers() {
    XCTAssertEqual(INTEGERS, [1, -2, 2147483647])
    XCTAssertEqual(TYPEDEF_INTEGERS, [3, 4])
    XCTAssertEqual(NAMES, ["a", "b"])
    XCTAssertEqual(NESTED, ["x": [1, 2], "y": []])
    XCTAssertEqual(NESTED_SET, [[1], [2, 3]])
    XCTAssertEqual(POINTS, [BasePoint(x: 1, color: .red), BasePoint(x: 2, color: .dark_green)])
  }

  func testEnums() {
    XCTAssertEqual(INCLUDED_ENUM, BaseColor.dark_green)
    XCTAssertEqual(TYPEDEF_ENUM, BaseColor.dark_green)
    XCTAssertEqual(ENUM_BY_NUMBER, BaseColor.dark_green)
  }

  func testUnions() {
    XCTAssertEqual(NUMBER_VALUE, .number(val: 5))
    XCTAssertEqual(VALUES, [.text(val: "x"), .numbers(val: [1, 2]),
                            .point(val: BasePoint(x: 3, color: .red))])
  }

  func testDoubles() {
    XCTAssertEqual(PI, 3.14159265358979323846)
    XCTAssertEqual(THIRD, 0.3333333333333333)
    XCTAssertEqual(LARGE, 1234567.891)
    XCTAssertEqual(LARGEST, Double.greatestFiniteMagnitude)
    XCTAssertEqual(SMALLEST, Double.leastNonzeroMagnitude)
    XCTAssertEqual(NEGATIVE_ZERO.sign, .minus)
    XCTAssertEqual(WHOLE, 5)
    XCTAssertEqual(DOUBLES, [1, 2.5, 1e100])
  }

  func testStrings() {
    func assertBytes(_ value: String, _ bytes: [UInt8], line: UInt = #line) {
      XCTAssertEqual([UInt8](value.utf8), bytes, line: line)
    }

    XCTAssertEqual(QUOTES, "\"say\" it's \"\"\" \"# ")
    XCTAssertEqual(BACKSLASHES, #"\ \n \u{41} \\"#)
    XCTAssertEqual(INTERPOLATION, #"\(1 + 1) #{x} ${y} %d"#)
    assertBytes(LINE_BREAKS, [0x61, 0x0d, 0x0a, 0x62, 0x09, 0x63, 0x0a])
    assertBytes(CONTROL_CHARACTERS, [0x01, 0x08, 0x1b, 0x7f])
    assertBytes(NON_ASCII, [0x47, 0x72, 0xc3, 0xbc, 0xc3, 0x9f, 0x65, 0x20, 0xe6, 0x97, 0xa5,
                            0xe6, 0x9c, 0xac, 0x20, 0xf0, 0x9f, 0x98, 0x80])
    XCTAssertEqual(STRINGS, [#"\(1)"#: #""\"#])
  }

  func testBinaries() {
    XCTAssertEqual(BINARY_TEXT, Data([0x61, 0x5c, 0x28, 0x31, 0x29, 0x22, 0x0a]))
    XCTAssertEqual(BINARY_BYTES, Data([0x01, 0xc3, 0xbc, 0x7f]))
    XCTAssertEqual(BINARY_EMPTY, Data())
    XCTAssertEqual(BINARIES, [Data([0x6b]): [Data([0x76]), Data()]])
  }
}
