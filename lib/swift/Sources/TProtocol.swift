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

public enum TMessageType: Int32 {
  case call = 1
  case reply = 2
  case exception = 3
  case oneway = 4
}

public enum TType: Int32 {
  case stop     = 0
  case void     = 1
  case bool     = 2
  case i8       = 3
  case double   = 4
  case i16      = 6
  case i32      = 8
  case i64      = 10
  case string   = 11
  case `struct` = 12
  case map      = 13
  case set      = 14
  case list     = 15
  case uuid     = 16
}

public protocol TProtocol {
  var transport: TTransport { get set }

  /// How many of the structs that are being read or written are nested in each other. A protocol
  /// has to store it: with the default, which is always 0, there is no limit.
  var recursionDepth: Int { get nonmutating set }

  init(on transport: TTransport)
  // Reading Methods

  func readMessageBegin() throws -> (String, TMessageType, Int32)
  func readMessageEnd() throws
  func readStructBegin() throws -> String
  func readStructEnd() throws
  func readFieldBegin() throws -> (String, TType, Int32)
  func readFieldEnd() throws
  func readMapBegin() throws -> (TType, TType, Int32)
  func readMapEnd() throws
  func readSetBegin() throws -> (TType, Int32)
  func readSetEnd() throws
  func readListBegin() throws -> (TType, Int32)
  func readListEnd() throws

  func read() throws -> String
  func read() throws -> Bool
  func read() throws -> UInt8
  func read() throws -> Int8
  func read() throws -> Int16
  func read() throws -> Int32
  func read() throws -> Int64
  func read() throws -> Double
  func read() throws -> Data
  func read() throws -> UUID

  // Writing methods

  func writeMessageBegin(name: String, type messageType: TMessageType, sequenceID: Int32) throws
  func writeMessageEnd() throws
  func writeStructBegin(name: String) throws
  func writeStructEnd() throws
  func writeFieldBegin(name: String, type fieldType: TType, fieldID: Int32) throws
  func writeFieldStop() throws
  func writeFieldEnd() throws
  func writeMapBegin(keyType: TType, valueType: TType, size: Int32) throws
  func writeMapEnd() throws
  func writeSetBegin(elementType: TType, size: Int32) throws
  func writeSetEnd() throws
  func writeListBegin(elementType: TType, size: Int32) throws
  func writeListEnd() throws

  func write(_ value: String) throws
  func write(_ value: Bool) throws
  func write(_ value: UInt8) throws
  func write(_ value: Int8) throws
  func write(_ value: Int16) throws
  func write(_ value: Int32) throws
  func write(_ value: Int64) throws
  func write(_ value: Double) throws
  func write(_ value: Data) throws
  func write(_ value: UUID) throws
}

public extension TProtocol {
  func writeFieldValue(_ value: TSerializable, name: String, type: TType, id: Int32) throws {
    try writeFieldBegin(name: name, type: type, fieldID: id)
    try value.write(to: self)
    try writeFieldEnd()
  }

  func validateValue(_ value: Any?, named name: String) throws {
    if value == nil {
      throw TProtocolError(error: .invalidData,
                           message: "Missing required value for field: \(name)")
    }
  }

  @available(*, deprecated, message: "Takes the reply to any call. Generate the code again.")
  func readResultMessageBegin() throws {
    _ = try readReplyHeader()
  }

  /// Reads the header of the reply to the call `sequenceID` of the function `name`. Throws the
  /// error that the server has answered with instead. A message that is not the reply to this call
  /// is skipped, and makes the call fail.
  func readResultMessageBegin(name: String, sequenceID: Int32) throws {
    let (replyName, type, replyID) = try readReplyHeader()
    let mismatch: TApplicationError
    if type != .reply {
      mismatch = TApplicationError(error: .invalidMessageType,
                                   message: "\(name) failed: invalid message type")
    } else if replyName != name {
      mismatch = TApplicationError(error: .wrongMethodName(methodName: replyName),
                                   message: "\(name) failed: wrong method name")
    } else if replyID != sequenceID {
      mismatch = TApplicationError(error: .badSequenceId,
                                   message: "\(name) failed: out of sequence response")
    } else {
      return
    }
    try skip(type: .struct)
    try readMessageEnd()
    throw mismatch
  }

  private func readReplyHeader() throws -> (String, TMessageType, Int32) {
    let header = try readMessageBegin()
    if header.1 == .exception {
      let x = try readException()
      try readMessageEnd()
      throw x
    }
    return header
  }

  func readException() throws -> TApplicationError {
    return try TApplicationError.read(from: self)
  }

  func writeException(messageName name: String, sequenceID: Int32, ex: TApplicationError) throws {
    try writeMessageBegin(name: name, type: .exception, sequenceID: sequenceID)
    try ex.write(to: self)
    try writeMessageEnd()
  }

  var recursionDepth: Int {
    get { return 0 }
    nonmutating set { }
  }

  /// Generated code calls this before it reads or writes a struct, and `decrementRecursionDepth()`
  /// when it is done, also after an error. The `write(to:)` that `TStruct` has for older generated
  /// code does the same.
  func incrementRecursionDepth() throws {
    guard recursionDepth < transport.configuration.recursionLimit else {
      throw TProtocolError(error: .depthLimit, message: "Maximum recursion depth exceeded")
    }
    recursionDepth += 1
  }

  func decrementRecursionDepth() {
    recursionDepth -= 1
  }

  func skip(type: TType) throws {
    try skip(type: type, depth: 0)
  }

  private func skip(type: TType, depth: Int) throws {
    // Counts containers as well, and holds for protocols that do not store recursionDepth.
    let nextDepth = depth + 1
    if nextDepth > transport.configuration.recursionLimit {
      throw TProtocolError(error: .depthLimit, message: "Maximum skip depth exceeded")
    }
    switch type {
    case .bool:   _ = try read() as Bool
    case .i8:   _ = try read() as Int8
    case .i16:    _ = try read() as Int16
    case .i32:    _ = try read() as Int32
    case .i64:    _ = try read() as Int64
    case .double: _ = try read() as Double
    // Not as a String: a binary has the same type, and its bytes can be anything.
    case .string: _ = try read() as Data
    case .uuid: _ = try read() as UUID

    case .struct:
      try incrementRecursionDepth()
      defer { decrementRecursionDepth() }
      _ = try readStructBegin()
      while true {
        let (_, fieldType, _) = try readFieldBegin()
        if fieldType == .stop {
          break
        }
        try skip(type: fieldType, depth: nextDepth)
        try readFieldEnd()
      }
      try readStructEnd()


    case .map:
      let (keyType, valueType, size) = try readMapBegin()
      if size < 0 {
        throw TProtocolError(error: .negativeSize, message: "Negative map size: \(size)")
      }
      for _ in 0..<size {
        try skip(type: keyType, depth: nextDepth)
        try skip(type: valueType, depth: nextDepth)
      }
      try readMapEnd()


    case .set:
      let (elemType, size) = try readSetBegin()
      if size < 0 {
        throw TProtocolError(error: .negativeSize, message: "Negative set size: \(size)")
      }
      for _ in 0..<size {
        try skip(type: elemType, depth: nextDepth)
      }
      try readSetEnd()

    case .list:
      let (elemType, size) = try readListBegin()
      if size < 0 {
        throw TProtocolError(error: .negativeSize, message: "Negative list size: \(size)")
      }
      for _ in 0..<size {
        try skip(type: elemType, depth: nextDepth)
      }
      try readListEnd()

    default:
      throw TProtocolError(error: .invalidData, message: "Invalid data")
    }
  }
}

extension String {
  /// The text of UTF-8 bytes, or nil if they are not valid. Foundation leaves out a byte order
  /// mark at the start; this keeps it.
  init?<Bytes: ContiguousBytes & Collection>(utf8 bytes: Bytes) where Bytes.Element == UInt8 {
    self.init(decoding: bytes, as: UTF8.self)
    // Bytes that are not valid have been replaced.
    let isValid = withUTF8 { text in
      bytes.withUnsafeBytes {
        $0.count == text.count
          && ($0.isEmpty || memcmp($0.baseAddress!, text.baseAddress!, $0.count) == 0)
      }
    }
    guard isValid else {
      return nil
    }
  }
}

extension UUID {
  /// The 16 bytes of a uuid on the wire: big-endian ("network") order, which
  /// is the order of its string form and of `uuid_t`.
  var thriftBytes: Data {
    return withUnsafeBytes(of: uuid) { Data($0) }
  }

  init(thriftBytes data: Data) throws {
    guard data.count == 16 else {
      throw TProtocolError(error: .invalidData, message: "A uuid has 16 bytes, not \(data.count)")
    }
    var bytes: uuid_t = (0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)
    withUnsafeMutableBytes(of: &bytes) { $0.copyBytes(from: data) }
    self.init(uuid: bytes)
  }
}
