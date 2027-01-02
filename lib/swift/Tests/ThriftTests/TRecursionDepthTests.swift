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
import XCTest
@testable import Thrift

/// The count of nested structs. codegen/CodegenTests has the tests with generated code.
class TRecursionDepthTests: XCTestCase {
  var transport: TMemoryBufferTransport!
  var proto: TBinaryProtocol!

  override func setUp() {
    super.setUp()
    transport = TMemoryBufferTransport(flushHandler: { $0.reset(readBuffer: $1) })
    proto = TBinaryProtocol(on: transport)
  }

  private func assertDepthLimit(_ expression: @autoclosure () throws -> Void,
                                line: UInt = #line) {
    XCTAssertThrowsError(try expression(), line: line) { error in
      guard case .depthLimit? = (error as? TProtocolError)?.error else {
        return XCTFail("Expected .depthLimit, got \(error)", line: line)
      }
    }
  }

  func testInitialDepthIsZero() {
    XCTAssertEqual(proto.recursionDepth, 0)
  }

  func testIncrementAllowsUpToLimit() throws {
    for _ in 0..<64 {
      try proto.incrementRecursionDepth()
    }
    XCTAssertEqual(proto.recursionDepth, 64)
  }

  func testDepthStaysAtLimitAfterFailedIncrement() {
    proto.recursionDepth = 64
    assertDepthLimit(try proto.incrementRecursionDepth())
    XCTAssertEqual(proto.recursionDepth, 64)
  }

  func testDecrementRestoresCapacity() {
    proto.recursionDepth = 64
    proto.decrementRecursionDepth()
    XCTAssertEqual(proto.recursionDepth, 63)
    XCTAssertNoThrow(try proto.incrementRecursionDepth())
  }

  func testLimitComesFromTheTransport() throws {
    transport.configuration.recursionLimit = 2
    // A framed transport has the limits of the transport underneath, until it gets its own.
    let framed = TFramedTransport(transport: transport)
    proto = TBinaryProtocol(on: framed)
    try proto.incrementRecursionDepth()
    try proto.incrementRecursionDepth()
    assertDepthLimit(try proto.incrementRecursionDepth())
    framed.configuration.recursionLimit = 3
    XCTAssertNoThrow(try proto.incrementRecursionDepth())
  }

  func testWrappersShareTheDepthOfTheProtocolInside() throws {
    let multiplexed = TMultiplexedProtocol<TBinaryProtocol>(on: transport, serviceName: "S")
    let decorator = TProtocolDecorator(proto: multiplexed)
    try decorator.incrementRecursionDepth()
    XCTAssertEqual(multiplexed.recursionDepth, 1)
    XCTAssertEqual(multiplexed.concreteProtocol.recursionDepth, 1)
  }

  func testSkipCountsNestedStructs() throws {
    // Structs that are nested in field 1, 40 levels deep.
    let nested = Data([UInt8]([12, 0, 1]).cycled(39) + [UInt8](repeating: 0, count: 40))
    transport.reset(readBuffer: nested)
    proto.recursionDepth = 24
    XCTAssertNoThrow(try proto.skip(type: .struct))
    XCTAssertEqual(proto.recursionDepth, 24)

    transport.reset(readBuffer: nested)
    proto.recursionDepth = 25
    assertDepthLimit(try proto.skip(type: .struct))
    XCTAssertEqual(proto.recursionDepth, 25)
  }

  func testProtocolWithoutDepthStillHasALimitForSkip() {
    // It compiles without recursionDepth, as every protocol did before that was added.
    let proto = EndlessProtocol(on: transport)
    XCTAssertNoThrow(try proto.incrementRecursionDepth())
    XCTAssertEqual(proto.recursionDepth, 0)
    assertDepthLimit(try proto.skip(type: .struct))
  }
}

private extension Array {
  func cycled(_ times: Int) -> [Element] {
    return (0..<times).flatMap { _ in self }
  }
}

/// A protocol that reads structs without end, each nested in the one before.
private final class EndlessProtocol: TProtocol {
  var transport: TTransport

  init(on transport: TTransport) {
    self.transport = transport
  }

  func readStructBegin() throws -> String { return "" }
  func readStructEnd() throws { }
  func readFieldBegin() throws -> (String, TType, Int32) { return ("", .struct, 1) }
  func readFieldEnd() throws { }

  private func unused<T>() throws -> T { throw TProtocolError(error: .notImplemented) }

  func readMessageBegin() throws -> (String, TMessageType, Int32) { return try unused() }
  func readMessageEnd() throws { return try unused() }
  func readMapBegin() throws -> (TType, TType, Int32) { return try unused() }
  func readMapEnd() throws { return try unused() }
  func readSetBegin() throws -> (TType, Int32) { return try unused() }
  func readSetEnd() throws { return try unused() }
  func readListBegin() throws -> (TType, Int32) { return try unused() }
  func readListEnd() throws { return try unused() }
  func read() throws -> String { return try unused() }
  func read() throws -> Bool { return try unused() }
  func read() throws -> UInt8 { return try unused() }
  func read() throws -> Int8 { return try unused() }
  func read() throws -> Int16 { return try unused() }
  func read() throws -> Int32 { return try unused() }
  func read() throws -> Int64 { return try unused() }
  func read() throws -> Double { return try unused() }
  func read() throws -> Data { return try unused() }
  func read() throws -> UUID { return try unused() }

  func writeMessageBegin(name: String, type messageType: TMessageType,
                         sequenceID: Int32) throws { return try unused() }
  func writeMessageEnd() throws { return try unused() }
  func writeStructBegin(name: String) throws { return try unused() }
  func writeStructEnd() throws { return try unused() }
  func writeFieldBegin(name: String, type fieldType: TType,
                       fieldID: Int32) throws { return try unused() }
  func writeFieldStop() throws { return try unused() }
  func writeFieldEnd() throws { return try unused() }
  func writeMapBegin(keyType: TType, valueType: TType,
                     size: Int32) throws { return try unused() }
  func writeMapEnd() throws { return try unused() }
  func writeSetBegin(elementType: TType, size: Int32) throws { return try unused() }
  func writeSetEnd() throws { return try unused() }
  func writeListBegin(elementType: TType, size: Int32) throws { return try unused() }
  func writeListEnd() throws { return try unused() }
  func write(_ value: String) throws { return try unused() }
  func write(_ value: Bool) throws { return try unused() }
  func write(_ value: UInt8) throws { return try unused() }
  func write(_ value: Int8) throws { return try unused() }
  func write(_ value: Int16) throws { return try unused() }
  func write(_ value: Int32) throws { return try unused() }
  func write(_ value: Int64) throws { return try unused() }
  func write(_ value: Double) throws { return try unused() }
  func write(_ value: Data) throws { return try unused() }
  func write(_ value: UUID) throws { return try unused() }
}
