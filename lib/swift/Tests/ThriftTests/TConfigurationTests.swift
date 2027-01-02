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

/// The limits of TConfiguration for sizes. TRecursionDepthTests covers recursionLimit.
class TConfigurationTests: XCTestCase {
  let transport = TMemoryBufferTransport()

  private let types: [TProtocol.Type] = [TBinaryProtocol.self, TCompactProtocol.self,
                                         TJSONProtocol.self]

  private var protocols: [TProtocol] {
    return types.map { $0.init(on: transport) }
  }

  private func assertSizeLimit<T>(_ expression: @autoclosure () throws -> T,
                                  _ text: String = "", line: UInt = #line) {
    XCTAssertThrowsError(try expression(), text, line: line) { error in
      if case .sizeLimit? = (error as? TProtocolError)?.error { return }
      if case .sizeLimit? = (error as? TTransportError)?.error { return }
      XCTFail("\(text) \(error)", line: line)
    }
  }

  /// Hands the protocols what they have written.
  private func turnAround() {
    transport.reset(readBuffer: transport.writeBuffer)
  }

  func testDefaultsOfTheOtherLanguages() {
    let configuration = TBinaryProtocol(on: SliceTransport(backing: Data(), offset: 0))
      .transport.configuration
    XCTAssertEqual(configuration.maxMessageSize, 104_857_600)
    XCTAssertEqual(configuration.maxFrameSize, 16_384_000)
    XCTAssertEqual(configuration.recursionLimit, 64)
    XCTAssertNil(configuration.maxContainerSize)
  }

  func testDeclaredStringSizeIsHeldToTheMessageSize() {
    // 104857601 as an i32 and as a varint, and the largest sizes that there are
    for size: [UInt8] in [[0x06, 0x40, 0x00, 0x01], [0x7F, 0xFF, 0xFF, 0xFF]] {
      let input = RecordingTransport(Data(size))
      assertSizeLimit(try TBinaryProtocol(on: input).read() as Data)
      XCTAssertEqual(input.largestRead, 4)
    }
    for size: [UInt8] in [[0x81, 0x80, 0x80, 0x32], [0xFF, 0xFF, 0xFF, 0xFF, 0x07]] {
      let input = RecordingTransport(Data(size))
      assertSizeLimit(try TCompactProtocol(on: input).read() as String)
      XCTAssertEqual(input.largestRead, 1)
    }
  }

  func testMissingBytesOfAStringReserveNoMemory() {
    // Strings of 100,000,000 bytes, of which 100,000 arrive
    let rest = Data(count: 100_000)
    let binary = RecordingTransport(Data([0x05, 0xF5, 0xE1, 0x00]) + rest)
    XCTAssertThrowsError(try TBinaryProtocol(on: binary).read() as Data)
    XCTAssertLessThanOrEqual(binary.largestRead, 65536)
    let compact = RecordingTransport(Data([0x80, 0xC2, 0xD7, 0x2F]) + rest)
    XCTAssertThrowsError(try TCompactProtocol(on: compact).read() as Data)
    XCTAssertLessThanOrEqual(compact.largestRead, 65536)
  }

  func testLongStringsArriveComplete() throws {
    let bytes = Data((0..<200_000).map { UInt8(truncatingIfNeeded: $0 &* 31) })
    for proto in protocols {
      try proto.write(bytes)
      turnAround()
      XCTAssertEqual(try proto.read() as Data, bytes, "\(proto)")
    }
  }

  /// A message whose struct has `count` strings of 10 bytes.
  private func writeMessage(strings count: Int32, to proto: TProtocol) throws {
    try proto.writeMessageBegin(name: "f", type: .call, sequenceID: 1)
    try writeStruct(strings: count, to: proto)
    try proto.writeMessageEnd()
  }

  private func writeStruct(strings count: Int32, to proto: TProtocol) throws {
    try proto.writeStructBegin(name: "S")
    for id in 1...count {
      try proto.writeFieldValue("0123456789", name: "", type: .string, id: id)
    }
    try proto.writeFieldStop()
    try proto.writeStructEnd()
  }

  /// Reads a struct as generated code does.
  private func readStruct(from proto: TProtocol) throws {
    try proto.incrementRecursionDepth()
    defer { proto.decrementRecursionDepth() }
    _ = try proto.readStructBegin()
    while try proto.readFieldBegin().1 != .stop {
      let _: String = try proto.read()
      try proto.readFieldEnd()
    }
    try proto.readStructEnd()
  }

  func testMessageSizeCountsAllFields() throws {
    transport.configuration.maxMessageSize = 1000
    for proto in protocols {
      // The protocol has its count for every message.
      for _ in 1...5 {
        try writeMessage(strings: 20, to: proto)
      }
      turnAround()
      for _ in 1...5 {
        _ = try proto.readMessageBegin()
        XCTAssertNoThrow(try readStruct(from: proto), "\(proto)")
        try proto.readMessageEnd()
      }

      try writeMessage(strings: 100, to: proto)
      turnAround()
      _ = try proto.readMessageBegin()
      assertSizeLimit(try readStruct(from: proto), "\(proto)")

      // It starts again after an error, too.
      transport.clear()
      try writeStruct(strings: 20, to: proto)
      turnAround()
      XCTAssertNoThrow(try readStruct(from: proto), "\(proto)")
    }
  }

  func testMessageSizeCountsAnException() throws {
    transport.configuration.maxMessageSize = 1000
    for proto in protocols {
      transport.clear()
      try proto.writeMessageBegin(name: "f", type: .exception, sequenceID: 1)
      try proto.writeStructBegin(name: "")
      // The library does not know this field.
      try proto.writeFieldBegin(name: "", type: .struct, fieldID: 9)
      try writeStruct(strings: 1, to: proto)
      try proto.writeFieldEnd()
      for _ in 1...100 {
        try proto.writeFieldValue("0123456789", name: "", type: .string, id: 1)
      }
      try proto.writeFieldStop()
      try proto.writeStructEnd()
      try proto.writeMessageEnd()
      turnAround()
      assertSizeLimit(try proto.readResultMessageBegin(name: "f", sequenceID: 1), "\(proto)")
    }
  }

  func testStructsAndValuesOutsideOfAMessageHaveTheirOwnCount() throws {
    transport.configuration.maxMessageSize = 1000
    for proto in protocols {
      for _ in 1...20 {
        try writeStruct(strings: 20, to: proto)
      }
      turnAround()
      for _ in 1...20 {
        XCTAssertNoThrow(try readStruct(from: proto), "\(proto)")
      }

      try writeStruct(strings: 100, to: proto)
      turnAround()
      assertSizeLimit(try readStruct(from: proto), "\(proto)")
    }

    transport.configuration.maxMessageSize = 100
    let proto = TBinaryProtocol(on: transport)
    transport.reset(readBuffer: Data(count: 4000))
    for _ in 0..<1000 {
      XCTAssertEqual(try proto.read() as Int32, 0)
    }
  }

  func testJsonValuesWithoutAnEndAreHeldToTheMessageSize() {
    transport.configuration.maxMessageSize = 1000
    transport.reset(readBuffer: Data("\"".utf8) + Data(repeating: 0x78, count: 2000))
    assertSizeLimit(try TJSONProtocol(on: transport).read() as String)
    transport.reset(readBuffer: Data(repeating: 0x31, count: 2000))
    assertSizeLimit(try TJSONProtocol(on: transport).read() as Int64)
    transport.reset(readBuffer: Data(repeating: 0x31, count: 2000))
    assertSizeLimit(try TJSONProtocol(on: transport).read() as Double)
  }

  func testContainersAreHeldToTheMessageSize() throws {
    let types: [(TType, Int32)] = [(.bool, 1), (.i8, 1), (.i16, 2), (.i32, 4), (.i64, 8),
                                   (.double, 8), (.string, 4), (.struct, 1), (.map, 4), (.set, 4),
                                   (.list, 4), (.uuid, 16)]
    transport.configuration.maxMessageSize = 100_000
    for (type, size) in types {
      let proto = TBinaryProtocol(on: transport)
      for (count, fits) in [(90_000 / size, true), (100_000 / size + 1, false), (.max, false)] {
        try proto.writeListBegin(elementType: type, size: count)
        try proto.writeSetBegin(elementType: type, size: count)
        try proto.writeMapBegin(keyType: .bool, valueType: type, size: count)
        turnAround()
        if fits {
          XCTAssertEqual(try proto.readListBegin().1, count)
          XCTAssertEqual(try proto.readSetBegin().1, count)
        } else {
          assertSizeLimit(try proto.readListBegin(), "\(type)")
          assertSizeLimit(try proto.readSetBegin(), "\(type)")
          assertSizeLimit(try proto.readMapBegin(), "\(type)")
        }
      }
    }
    for type in self.types {
      try type.init(on: transport).writeListBegin(elementType: .struct, size: 100_001)
      turnAround()
      assertSizeLimit(try type.init(on: transport).readListBegin(), "\(type)")
    }
  }

  func testContainerSizeLimit() throws {
    transport.configuration.maxContainerSize = 3
    for type in types {
      for (count, fits) in [(3, true), (4, false)] as [(Int32, Bool)] {
        try type.init(on: transport).writeListBegin(elementType: .i32, size: count)
        turnAround()
        let list = Result { try type.init(on: transport).readListBegin() }
        try type.init(on: transport).writeSetBegin(elementType: .i32, size: count)
        turnAround()
        let set = Result { try type.init(on: transport).readSetBegin() }
        try type.init(on: transport).writeMapBegin(keyType: .i32, valueType: .i32, size: count)
        turnAround()
        let map = Result { try type.init(on: transport).readMapBegin() }
        if fits {
          XCTAssertEqual(try list.get().1, count)
          XCTAssertEqual(try set.get().1, count)
          XCTAssertEqual(try map.get().2, count)
        } else {
          assertSizeLimit(try list.get())
          assertSizeLimit(try set.get())
          assertSizeLimit(try map.get())
        }
      }
    }
  }

  func testOldStyleMethodNameIsHeldToTheMessageSize() {
    // "GET " of an HTTP request, read as the size of a name
    let input = RecordingTransport(Data("GET / HTTP/1.1".utf8))
    assertSizeLimit(try TBinaryProtocol(on: input).readMessageBegin())
    XCTAssertEqual(input.largestRead, 4)

    let proto = TBinaryProtocol(on: RecordingTransport(Data([0, 0, 0, 1, 0x66, 1, 0, 0, 0, 7])))
    proto.messageSizeLimit = .max
    XCTAssertEqual(try proto.readMessageBegin().0, "f")
  }
}

/// Knows the largest size that was asked for.
final class RecordingTransport: TTransport {
  private var data: Data
  private(set) var largestRead = 0
  private(set) var isClosed = false

  init(_ data: Data) {
    self.data = data
  }

  func read(size: Int) throws -> Data {
    largestRead = max(largestRead, size)
    let part = data.prefix(size)
    data = data.dropFirst(size)
    return part
  }

  func write(data: Data) throws { }
  func flush() throws { }
  func close() throws { isClosed = true }
}
