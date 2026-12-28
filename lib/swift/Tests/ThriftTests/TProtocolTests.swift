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

/// What all protocols have in common.
class TProtocolTests: XCTestCase {
  let transport = TMemoryBufferTransport()

  private var protocols: [TProtocol] {
    return [TBinaryProtocol(on: transport), TCompactProtocol(on: transport),
            TJSONProtocol(on: transport)]
  }

  /// Hands the protocols what they have written.
  private func turnAround() {
    transport.reset(readBuffer: transport.writeBuffer)
  }

  func testSkipTakesAnyBytesInAString() throws {
    // A string and a binary have the same type, so an unknown field can hold either.
    for proto in protocols {
      for value in [Data([0xFF, 0x00, 0xC3]), Data(), "no base64!"] as [TSerializable] {
        try proto.writeStructBegin(name: "S")
        try proto.writeFieldValue(value, name: "", type: .string, id: 1)
        try proto.writeFieldValue(Int32(7), name: "", type: .i32, id: 2)
        try proto.writeFieldStop()
        try proto.writeStructEnd()
        turnAround()
        XCTAssertNoThrow(try proto.skip(type: .struct), "\(proto) \(value)")
        XCTAssertEqual(transport.bytesRemainingInBuffer, 0, "\(proto) \(value)")
      }
    }
  }

  /// A message with a struct that has a field of every kind.
  private func writeMessage(to proto: TProtocol) throws {
    try proto.writeMessageBegin(name: "f", type: .call, sequenceID: 1)
    try proto.writeStructBegin(name: "S")
    let values: [TSerializable] = [true, Int8.min, Int16.max, Int32.min, Int64.max, 0.1, "text",
                                   Data([1, 2]), UUID(), TList<Bool>([true, false]),
                                   TSet<Int32>([1]), TMap<String, Int32>(["a": 1])]
    for (id, value) in zip(Int32(1)..., values) {
      try proto.writeFieldValue(value, name: "", type: value.thriftType, id: id)
    }
    try proto.writeFieldStop()
    try proto.writeStructEnd()
    try proto.writeMessageEnd()
  }

  private func readMessage(from proto: TProtocol) throws -> String {
    let (name, _, _) = try proto.readMessageBegin()
    try proto.skip(type: .struct)
    try proto.readMessageEnd()
    return name
  }

  private let makeProtocols: [(TTransport) -> TProtocol] = [
    { TBinaryProtocol(on: $0) }, { TCompactProtocol(on: $0) },
  ]

  /// Reads a value of any type.
  private func text(of type: TType, from proto: TProtocol) throws -> String {
    func texts(_ count: Int32, _ types: TType...) throws -> String {
      let all = try (0..<count).map { _ in try types.map { try text(of: $0, from: proto) } }
      return all.description
    }
    switch type {
    case .bool: return try "\(proto.read() as Bool)"
    case .i8: return try "\(proto.read() as Int8)"
    case .i16: return try "\(proto.read() as Int16)"
    case .i32: return try "\(proto.read() as Int32)"
    case .i64: return try "\(proto.read() as Int64)"
    case .double: return try "\(proto.read() as Double)"
    case .string: return try "\([UInt8](proto.read() as Data))"
    case .uuid: return try "\(proto.read() as UUID)"
    case .list, .set:
      let (element, count) = try proto.readListBegin()
      return try texts(count, element)
    case .map:
      let (key, value, count) = try proto.readMapBegin()
      return try texts(count, key, value)
    case .struct:
      _ = try proto.readStructBegin()
      var fields = ""
      while case let (_, field, id) = try proto.readFieldBegin(), field != .stop {
        fields += "\(id): \(try text(of: field, from: proto)), "
      }
      try proto.readStructEnd()
      return fields
    default: return ""
    }
  }

  func testReadsInPlaceWhatIsInMemory() throws {
    for makeProtocol in makeProtocols {
      try writeMessage(to: makeProtocol(transport))
      let source = CountingTransport(readBuffer: transport.writeBuffer)
      transport.reset()
      let proto = makeProtocol(source)
      _ = try proto.readMessageBegin()
      XCTAssert(try text(of: .struct, from: proto).hasSuffix("12: [[\"[97]\", \"1\"]], "))
      XCTAssertEqual(source.bytesRemainingInBuffer, 0, "\(proto)")
      XCTAssertEqual(source.calls, 0, "\(proto) made a Data for every value")
    }
  }

  /// A transport can lend what it has in memory, but it does not have to. That makes no difference
  /// for a value, for an error, or for where the next value begins.
  func testValuesAreTheSameWithEveryTransport() throws {
    for makeProtocol in makeProtocols {
      func check(_ bytes: Data, _ type: TType, limit: Int = 1000) {
        func result(_ wrap: (TMemoryBufferTransport) -> TTransport) -> String {
          let memory = TMemoryBufferTransport(readBuffer: bytes)
          memory.configuration.maxMessageSize = limit
          let proto = makeProtocol(wrap(memory))
          let value = Result { type == .struct ? "\(try proto.readMessageBegin())" : "" }
            .flatMap { name in Result { name + (try text(of: type, from: proto)) } }
          return "\(value), \(memory.bytesRemainingInBuffer) bytes left"
        }
        XCTAssertEqual(result { $0 }, result { PlainTransport($0) }, "\([UInt8](bytes)), \(limit)")
      }
      try writeMessage(to: makeProtocol(transport))
      let message = transport.writeBuffer
      transport.reset()
      for size in 0...message.count {
        check(message.prefix(size), .struct)
        check(message, .struct, limit: size)
      }
      // Varints of any length, and too few bytes for the other numbers
      for size in 0...12 {
        for last in [0x00, 0x01, 0x7F, 0x80, 0xFF] as [UInt8] {
          for type in [.i8, .i16, .i32, .i64, .double, .string] as [TType] {
            check(Data(repeating: 0x81, count: size) + [last, 1, 2, 3], type)
            check(Data(repeating: 0xFF, count: size) + [last], type, limit: 5)
          }
        }
      }
    }
  }

  /// If a value were a slice of its message, the whole message would stay in memory with it.
  func testBinariesAreCopied() throws {
    for makeProtocol in makeProtocols {
      try makeProtocol(transport).write(Data([1, 2, 3]))
      try makeProtocol(transport).write(Data([4, 5]))
      turnAround()
      _ = try makeProtocol(transport).read() as Data
      let second: Data = try makeProtocol(transport).read()
      XCTAssertEqual(second, Data([4, 5]))
      XCTAssertEqual(second.startIndex, 0)
      transport.reset()
    }
  }

  func testReadsFromTheTransportThatWasSetLast() throws {
    for var proto in protocols {
      try proto.write("second")
      let second = transport.writeBuffer
      transport.reset()
      try proto.write("first")
      turnAround()
      proto.transport = TMemoryBufferTransport(readBuffer: second)
      XCTAssertEqual(try proto.read() as String, "second", "\(proto)")
      transport.reset()
    }
  }

  func testReadsTheNextMessageAfterAnError() throws {
    for proto in protocols {
      try writeMessage(to: proto)
      let message = transport.writeBuffer
      transport.clear()
      // The input ends too early, at every place that there is.
      for size in 0..<message.count {
        transport.reset(readBuffer: message.prefix(size))
        XCTAssertThrowsError(try readMessage(from: proto), "\(proto) \(size)")
        transport.reset(readBuffer: message)
        XCTAssertEqual(try readMessage(from: proto), "f", "\(proto) \(size)")
      }
      // One byte is wrong. That is not always an error, such as in the text of a string.
      for index in message.indices {
        for byte: UInt8 in [0, 0x2D, 0xFF] {
          var damaged = message
          damaged[index] = byte
          transport.reset(readBuffer: damaged)
          _ = try? readMessage(from: proto)
          transport.reset(readBuffer: message)
          XCTAssertEqual(try readMessage(from: proto), "f", "\(proto) \(index) \(byte)")
        }
      }
    }
  }

  func testLongRunsOfCombiningMarksAreNotHashed() throws {
    // Swift sorts all of these marks when it hashes the string.
    let text = "a" + String(repeating: "\u{301}\u{323}", count: 250_000)
    for proto in protocols {
      // As a value it is fine, and so are a thousand marks in a key.
      let values: TList<String> = [text]
      try values.write(to: proto)
      turnAround()
      XCTAssertEqual(try TList<String>.read(from: proto), values, "\(proto)")
      let keys: TSet<String> = [String(text.unicodeScalars.prefix(1000)),
                                String(repeating: "\u{E9}", count: 9000)]
      try keys.write(to: proto)
      turnAround()
      XCTAssertEqual(try TSet<String>.read(from: proto), keys, "\(proto)")
    }
    for type in protocols.map({ Swift.type(of: $0) }) {
      let writes: [(TProtocol) throws -> Void] = [
        { try $0.writeSetBegin(elementType: .string, size: 1) },
        { try $0.writeMapBegin(keyType: .string, valueType: .i32, size: 1) }
      ]
      let reads: [(TProtocol) throws -> Void] = [{ _ = try TSet<String>.read(from: $0) },
                                                 { _ = try TMap<String, Int32>.read(from: $0) }]
      for (write, read) in zip(writes, reads) {
        let proto = type.init(on: transport)
        try write(proto)
        try proto.write(text)
        turnAround()
        XCTAssertThrowsError(try read(type.init(on: transport)), "\(type)") { error in
          XCTAssertTrue("\(error)".contains("combining marks"), "\(type) \(error)")
        }
      }
      try type.init(on: transport).writeMessageBegin(name: text, type: .call, sequenceID: 1)
      turnAround()
      XCTAssertThrowsError(try type.init(on: transport).readMessageBegin(), "\(type)") { error in
        XCTAssertTrue("\(error)".contains("combining marks"), "\(type) \(error)")
      }
    }
  }

  func testLongRunsOfCombiningMarksInsideOfAKeyAreNotHashed() throws {
    let text = "a" + String(repeating: "\u{301}\u{323}", count: 5000)
    let inKeys: [(TProtocol) throws -> Void] = [
      { try $0.writeSetBegin(elementType: .list, size: 1) },
      { try $0.writeMapBegin(keyType: .list, valueType: .i32, size: 1) },
      { try $0.writeSetBegin(elementType: .map, size: 1)
        try $0.writeMapBegin(keyType: .i32, valueType: .list, size: 1)
        try $0.write(1 as Int32) }
    ]
    let reads: [(TProtocol) throws -> Void] = [
      { _ = try TSet<TList<String>>.read(from: $0) },
      { _ = try TMap<TList<String>, Int32>.read(from: $0) },
      { _ = try TSet<TMap<Int32, TList<String>>>.read(from: $0) }
    ]
    let protocols: [() -> TProtocol] = [
      { TBinaryProtocol(on: self.transport) }, { TCompactProtocol(on: self.transport) },
      { TJSONProtocol(on: self.transport) },
      { TMultiplexedProtocol<TBinaryProtocol>(on: self.transport, serviceName: "a") },
      { TProtocolDecorator(proto: TCompactProtocol(on: self.transport)) }
    ]
    for makeProtocol in protocols {
      for (begin, read) in zip(inKeys, reads) {
        transport.clear()
        let proto = makeProtocol()
        try begin(proto)
        try TList<String>([text]).write(to: proto)
        turnAround()
        XCTAssertThrowsError(try read(makeProtocol()), "\(proto)") { error in
          XCTAssertTrue("\(error)".contains("combining marks"), "\(proto) \(error)")
        }
      }
      // The value of a map is not a key.
      transport.clear()
      let map: TMap<String, TList<String>> = ["a": [text]]
      try map.write(to: makeProtocol())
      turnAround()
      XCTAssertEqual(try TMap<String, TList<String>>.read(from: makeProtocol()), map)
    }
  }

  /// Passes a value through all protocols, one after the other, and checks that none of them
  /// reads a value from input that ends too early.
  private func assertRoundTrip<T: TSerializable & Equatable>(_ value: T,
                                                             line: UInt = #line) throws {
    var result = value
    for proto in protocols {
      try result.write(to: proto)
      let data = transport.writeBuffer
      for size in 0..<data.count {
        transport.reset(readBuffer: data.prefix(size))
        XCTAssertThrowsError(try T.read(from: type(of: proto).init(on: transport)),
                             "\(proto) \(size)", line: line)
      }
      transport.reset(readBuffer: data)
      result = try T.read(from: proto)
      XCTAssertEqual(result, value, "\(proto)", line: line)
      XCTAssertEqual(transport.bytesRemainingInBuffer, 0, "\(proto)", line: line)
    }
  }

  func testExtremeValuesPassThroughAllProtocols() throws {
    try assertRoundTrip(TList<Bool>([true, false]))
    try assertRoundTrip(TList<Int8>([.min, -1, 0, .max]))
    try assertRoundTrip(TList<Int16>([.min, -1, 0, .max]))
    try assertRoundTrip(TList<Int32>([.min, -1, 0, .max]))
    try assertRoundTrip(TList<Int64>([.min, -1, 0, .max]))
    try assertRoundTrip(TList<Double>([-.infinity, -.greatestFiniteMagnitude, -0.0, 0.1,
                                       .leastNonzeroMagnitude, .infinity]))
    try assertRoundTrip(TList<String>(["", "\0\u{1F}\"\\/\r\n\u{7F}", "\u{FFFD}\u{FFFF}\u{10FFFF}",
                                       "\u{FEFF}starts with a byte order mark"]))
    try assertRoundTrip(TList<Data>([Data(), Data([0]), Data([0, 0xFF]), Data(0...255)]))
    try assertRoundTrip(TList<UUID>([UUID(uuidString: "00000000-0000-0000-0000-000000000000")!,
                                     UUID(uuidString: "FFFFFFFF-FFFF-FFFF-FFFF-FFFFFFFFFFFF")!]))
    try assertRoundTrip(TMap<Int64, TSet<Int8>>([.min: [], .max: [.min, .max]]))
    try assertRoundTrip(TMap<Double, TMap<String, Bool>>([-.infinity: [:], 0.1: ["\"": true]]))
    try assertRoundTrip(TMap<Bool, TList<TList<Int32>>>([true: [[], [1]], false: []]))
    try assertRoundTrip(TMap<UUID, String>([UUID(): "text"]))
  }

  func testStructAsksForItsFieldIdsOnce() throws {
    CountingStruct.requests = 0
    try CountingStruct().write(to: TBinaryProtocol(on: transport))
    XCTAssertEqual(CountingStruct.requests, 1)
    XCTAssertEqual(transport.writeBuffer, Data([3, 0, 1, 7, 3, 0, 2, 8, 3, 0, 3, 9, 0]))
  }

  func testStructsOutsideOfAMessageAfterAnError() throws {
    let value = ErrorStruct("a")
    for proto in protocols {
      transport.clear()
      try value.write(to: proto)
      let good = transport.writeBuffer
      for size in 0..<good.count {
        transport.reset(readBuffer: good.prefix(size))
        XCTAssertThrowsError(try ErrorStruct.read(from: proto), "\(proto) \(size)")
        transport.reset(readBuffer: good)
        XCTAssertEqual(try ErrorStruct.read(from: proto), value, "\(proto) \(size)")
      }

      // The limit ends the struct in the middle.
      transport.configuration.recursionLimit = 1
      XCTAssertThrowsError(try ErrorStruct("a", inside: true).write(to: proto), "\(proto)")
      transport.configuration.recursionLimit = 64
      transport.clear()
      try value.write(to: proto)
      XCTAssertEqual(transport.writeBuffer, good, "\(proto)")

      // A struct in a list belongs to the list.
      transport.clear()
      let list: TList<ErrorStruct> = [value, value]
      try list.write(to: proto)
      turnAround()
      XCTAssertEqual(try TList<ErrorStruct>.read(from: proto), list, "\(proto)")
    }
  }

  func testStructWithoutTheNamesOfItsPropertiesIsNotWritten() throws {
    // As if its module had been built without them
    XCTAssertThrowsError(try NamelessStruct().write(to: TBinaryProtocol(on: transport))) {
      XCTAssertTrue("\($0)".contains("NamelessStruct"), "\($0)")
    }
  }

  func testReadsTheNextReplyAfterAnException() throws {
    for proto in protocols {
      try proto.writeException(messageName: "f", sequenceID: 1,
                               ex: TApplicationError(error: .internalError, message: "failed"))
      try writeMessage(to: proto)
      turnAround()
      XCTAssertThrowsError(try proto.readResultMessageBegin(name: "f", sequenceID: 1)) { error in
        XCTAssertEqual((error as? TApplicationError)?.message, "failed", "\(proto)")
      }
      XCTAssertEqual(try readMessage(from: proto), "f", "\(proto)")
    }
  }

  func testWritesTheNextMessageAfterAnError() throws {
    let proto = TCompactProtocol(on: BrokenTransport())
    try proto.writeFieldBegin(name: "", type: .bool, fieldID: 1)
    XCTAssertThrowsError(try proto.write(true))

    proto.transport = transport
    try proto.writeMessageBegin(name: "", type: .call, sequenceID: 0)
    let header = transport.writeBuffer.count
    try TList<Bool>([true]).write(to: proto)
    XCTAssertEqual(transport.writeBuffer.dropFirst(header), Data([0x12, 0x01]))
  }

  func testErrorsOfTheTransportCanBeToldApart() {
    let broken = BrokenTransport()
    for proto in [TBinaryProtocol(on: broken), TCompactProtocol(on: broken)] as [TProtocol] {
      for call in [{ _ = try proto.readMessageBegin() }, { try proto.write("text") },
                   { try proto.write(UUID()) }] as [() throws -> Void] {
        XCTAssertThrowsError(try call(), "\(proto)") { error in
          let underlying = (error as? TProtocolError)?.underlyingError
          guard case .notOpen? = (underlying as? TTransportError)?.error else {
            return XCTFail("\(proto): \(error)")
          }
        }
      }
    }
  }
}

/// A struct with an exception in it, or with another one of these
private struct ErrorStruct: TSerializable, Hashable {
  static let thriftType = TType.struct
  let error: TApplicationError
  let isInside: Bool

  init(_ message: String, inside isInside: Bool = false) {
    error = TApplicationError(error: .internalError, message: message)
    self.isInside = isInside
  }

  static func read(from proto: TProtocol) throws -> ErrorStruct {
    return ErrorStruct(try TApplicationError.read(from: proto).message ?? "")
  }

  func write(to proto: TProtocol) throws {
    guard isInside else {
      return try error.write(to: proto)
    }
    try proto.incrementRecursionDepth()
    defer { proto.decrementRecursionDepth() }
    try proto.writeStructBegin(name: "")
    try proto.writeFieldValue(error, name: "", type: .struct, id: 1)
    try proto.writeFieldStop()
    try proto.writeStructEnd()
  }
}

/// Knows how often it was asked for the ids of its fields. Generated code builds them each time.
private struct CountingStruct: TStruct {
  static var requests = 0
  static var fieldIds: [String: Int32] {
    requests += 1
    return ["a": 1, "b": 2, "c": 3]
  }
  static var structName: String { return "S" }

  var a: Int8 = 7
  var b: Int8 = 8
  var c: Int8 = 9

  static func read(from proto: TProtocol) throws -> CountingStruct {
    throw TProtocolError(error: .notImplemented)
  }
}

private struct NamelessStruct: TStruct {
  static let fieldIds: [String: Int32] = ["a": 1]
  static let structName = "S"

  var other: Int8 = 7

  static func read(from proto: TProtocol) throws -> NamelessStruct {
    throw TProtocolError(error: .notImplemented)
  }
}

private struct BrokenTransport: TTransport {
  func read(size: Int) throws -> Data { throw TTransportError(error: .notOpen) }
  func write(data: Data) throws { throw TTransportError(error: .notOpen) }
  func flush() throws { }
}
