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

private final class DefaultArgumentHandler: DefaultArgumentService {
  func echo(number: Int32) throws -> Int32 { return number }
}

/// A field that nobody sets has the default value from the IDL, as in the other
/// languages: a writer may leave out a field that has its default value.
final class DefaultValueTests: XCTestCase {
  private func read<T: TStruct>(_ type: T.Type, _ bytes: [UInt8]) throws -> T {
    return try T.read(from: TBinaryProtocol(on: TMemoryBufferTransport(readBuffer: Data(bytes))))
  }

  private func assertDefaults(_ values: DefaultValues, line: UInt = #line) {
    XCTAssertEqual(values.number, 7, line: line)
    XCTAssertEqual(values.optionalNumber, 8, line: line)
    XCTAssertEqual(values.numbers, [1, 2], line: line)
    XCTAssertEqual(values.optionalMap, ["a": 1], line: line)
    XCTAssertEqual(values.point, BasePoint(x: 5, color: .dark_green), line: line)
    XCTAssertEqual(values.color, .dark_green, line: line)
    XCTAssertEqual(values.value, .text(val: "v"), line: line)
    XCTAssertEqual(values.ratio, 0.1, line: line)
    XCTAssertEqual(values.bytes, Data([0x62]), line: line)
    XCTAssertEqual(values.id, UUID(uuidString: "00112233-4455-6677-8899-aabbccddeeff"), line: line)
    XCTAssertNil(values.optionalNoDefault, line: line)
  }

  func testInitializer() {
    let values = DefaultValues(noDefault: 3)
    assertDefaults(values)
    XCTAssertEqual(values.text, "hey")
    XCTAssertEqual(values.noDefault, 3)
    XCTAssertEqual(DefaultValues(number: 1, noDefault: 3).number, 1)
  }

  func testReaderSetsTheFieldsThatTheDataLeavesOut() throws {
    let values = try read(DefaultValues.self, [0x0b, 0, 2, 0, 0, 0, 1, 0x78, 0])
    assertDefaults(values)
    XCTAssertEqual(values.text, "x")
    XCTAssertEqual(values.noDefault, 0)
  }

  func testReaderKeepsTheFieldsInTheData() throws {
    let values = try read(DefaultValues.self, [0x0b, 0, 2, 0, 0, 0, 1, 0x78,
                                               0x08, 0, 1, 0, 0, 0, 1,
                                               0x08, 0, 3, 0, 0, 0, 2, 0])
    XCTAssertEqual(values.number, 1)
    XCTAssertEqual(values.optionalNumber, 2)
  }

  func testRequiredFieldHasToBeInTheData() {
    XCTAssertThrowsError(try read(DefaultValues.self, [0])) { error in
      guard case .invalidData? = (error as? TProtocolError)?.error else {
        return XCTFail("\(error)")
      }
    }
  }

  func testStructThatTheDataLeavesOut() throws {
    let holder = try read(DefaultValuesHolder.self, [0])
    assertDefaults(holder.values)
    XCTAssertEqual(holder.values.text, "hey")
  }

  func testStructsInStructsThatTheDataLeavesOut() throws {
    let nothing = TBinaryProtocol(on: TMemoryBufferTransport(readBuffer: Data([0])))
    let read = try Nested4.read(from: nothing)
    XCTAssertEqual(read, .thriftDefault)
    XCTAssertEqual(read.a.b.a.b, Nested0(number: 0, text: "x"))
    XCTAssertFalse(read.a.b === read.b.b)
  }

  func testConstants() {
    assertDefaults(ONLY_DEFAULTS)
    XCTAssertEqual(ONLY_DEFAULTS, DefaultValues(noDefault: 0))

    XCTAssertEqual(SOME_DEFAULTS.number, 1)
    XCTAssertEqual(SOME_DEFAULTS.optionalNoDefault, 2)
    XCTAssertEqual(SOME_DEFAULTS.optionalNumber, 8)
    XCTAssertEqual(SOME_DEFAULTS.text, "hey")
  }

  func testDefaultValuesThatSwiftDoesNotHave() throws {
    let values = try read(IncompleteDefaults.self, [0])
    XCTAssertNil(values.value)
    XCTAssertEqual(values.number, RequiredNumber(number: 0))
    XCTAssertEqual(values.other, 3)
  }

  func testNumbersOutOfRangeKeepTheirLowestBits() throws {
    XCTAssertEqual(NumbersOutOfRange().color, -16_711_936)
    XCTAssertEqual(try read(NumbersOutOfRange.self, [0]).level, -56)
    XCTAssertEqual(OUT_OF_RANGE, -1)
  }

  func testMembersNamedLikeTheirTypes() throws {
    for values in [ShadowingDefaults(), try read(ShadowingDefaults.self, [0])] {
      XCTAssertEqual(values.Int32, 3)
      XCTAssertEqual(values.Value, .number(val: 1))
      XCTAssertEqual(values.BaseColor, .dark_green)
    }
  }

  func testArgumentThatTheClientLeavesOut() throws {
    let request = TMemoryBufferTransport()
    let output = TBinaryProtocol(on: request)
    try output.writeMessageBegin(name: "echo", type: .call, sequenceID: 0)
    try output.writeFieldStop()
    try output.writeMessageEnd()

    let transport = ProcessorTransport(
      processor: DefaultArgumentServiceProcessor(service: DefaultArgumentHandler()))
    try transport.write(data: request.writeBuffer)
    try transport.flush()

    let reply = TBinaryProtocol(on: transport)
    _ = try reply.readMessageBegin()
    let (_, type, id) = try reply.readFieldBegin()
    XCTAssertEqual(type, .i32)
    XCTAssertEqual(id, 0)
    XCTAssertEqual(try reply.read() as Int32, 7)
  }
}
