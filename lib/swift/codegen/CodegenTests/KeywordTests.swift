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

private final class KeywordHandler: `import` {
  var numbers: [Int32] = []

  func `return`(self value: `class`, `inout`: `switch`) throws -> `class` {
    if case .return(let number) = `inout`, number == 0 {
      throw `throw`(default: "zero")
    }
    if case .return(let number) = `inout`, number == 1 {
      throw BaseError(reason: "one")
    }
    return value
  }

  func `init`(`init`: Int32, `let`: `while`) throws -> Int32 { return `init` + `let`.rawValue }
  func `repeat`(self number: Int32) throws { numbers.append(number) }
  func `Type`(`var`: Int32) throws { numbers.append(`var`) }
}

/// On Apple platforms, `class` is a method of NSObject inside of a test case.
private typealias ClassStruct = `class`

/// Names from the IDL that are keywords in Swift.
final class KeywordTests: XCTestCase {
  private func value() -> ClassStruct {
    return ClassStruct(return: 1, init: 2, Type: 3, `inout`: 4, let: 5, await: 6)
  }

  func testStruct() throws {
    let transport = TMemoryBufferTransport()
    try value().write(to: TBinaryProtocol(on: transport))
    let input = TBinaryProtocol(on: TMemoryBufferTransport(readBuffer: transport.writeBuffer))
    let read = try ClassStruct.read(from: input)

    XCTAssertEqual(read, value())
    XCTAssertEqual(read.return, 1)
    XCTAssertNil(read.`self`)
    XCTAssertEqual(read.`init`, 2)
    XCTAssertEqual(read.`Self`, 8)
    XCTAssertEqual(read.func, .`self`)
  }

  func testStructWithAFieldCalledSelfCanBeHashed() {
    var other = value()
    other.`self` = "x"
    XCTAssertEqual(Set([value(), value(), other]), [value(), other])
  }

  func testUnion() throws {
    for union in [`switch`.return(val: 1), .`self`(val: "x"), .`init`(val: value()),
                  .case(val: .`init`), .`Type`(val: 5), .`Protocol`(val: 6)] {
      let transport = TMemoryBufferTransport()
      try union.write(to: TBinaryProtocol(on: transport))
      let input = TBinaryProtocol(on: TMemoryBufferTransport(readBuffer: transport.writeBuffer))
      XCTAssertEqual(try `switch`.read(from: input), union)
    }
  }

  func testConstants() {
    XCTAssertEqual(`Self`, 1)
    XCTAssertEqual(`Protocol`.`init`, 1)
    XCTAssertEqual(`Protocol`.inout, 2)
    XCTAssertEqual(`Any`.count, 4)
    XCTAssertEqual(`Any`.first, .`self`(val: "x"))
    XCTAssertEqual(`Any`.last, .`Protocol`(val: 6))
  }

  func testService() throws {
    let handler = KeywordHandler()
    let transport = ProcessorTransport(processor: importProcessor(service: handler))
    let client = importClient(inoutProtocol: TBinaryProtocol(on: transport))

    XCTAssertEqual(try client.return(self: value(), `inout`: .return(val: 5)), value())
    XCTAssertThrowsError(try client.return(self: value(), `inout`: .return(val: 0))) { error in
      XCTAssertEqual(error as? `throw`, `throw`(default: "zero"))
    }
    XCTAssertThrowsError(try client.return(self: value(), `inout`: .return(val: 1))) { error in
      XCTAssertEqual(error as? BaseError, BaseError(reason: "one"))
    }
    XCTAssertEqual(try client.`init`(init: 1, let: .`init`), 3)
    try client.repeat(self: 7)
    try client.`Type`(var: 8)
    XCTAssertEqual(handler.numbers, [7, 8])
  }
}
