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

public struct TBinaryProtocolVersion {
  static let version1    = Int32(bitPattern: 0x80010000)
  static let versionMask = Int32(bitPattern: 0xffff0000)
}

public class TBinaryProtocol: TProtocol, TKeyReadingProtocol {
  /// The longest method name to read from a message without a version, or 0. For the size of
  /// messages, see `TConfiguration.maxMessageSize`.
  public var messageSizeLimit: UInt32  = 0

  public var transport: TTransport {
    didSet { lender = transport as? TLendingTransport }
  }
  /// The transport, if it can lend what it has in memory
  private var lender: TLendingTransport?
  public var recursionDepth: Int = 0

  // class level properties for setting global config (useful for server in lieu of Factory design)
  public static var strictRead: Bool = false
  public static var strictWrite: Bool = true

  private var strictRead: Bool
  private var strictWrite: Bool
  private var budget = TMessageBudget()
  let keyReading: TKeyReading? = TKeyReading()

  var currentMessageName: String?
  var currentFieldName: String?


  public convenience init(transport: TTransport, strictRead: Bool, strictWrite: Bool) {
    self.init(on: transport)
    self.strictRead = strictRead
    self.strictWrite = strictWrite
  }

  public required init(on transport: TTransport) {
    self.transport = transport
    lender = transport as? TLendingTransport
    self.strictWrite = TBinaryProtocol.strictWrite
    self.strictRead = TBinaryProtocol.strictRead
  }

  /// Reads `size` bytes. The result can be a slice of what the transport has in memory.
  private func readBytes(_ size: Int) throws -> Data {
    budget.beginValue(in: self)
    try budget.take(size, in: self)
    if let bytes = lender?.take(size: size) {
      return bytes
    }
    var data = Data()
    try ProtocolTransportTry(error: TProtocolError(message: "Transport Read Failed")) {
      data = try self.transport.readPieces(size: size)
    }
    return data
  }

  /// Reads a number of at most 8 bytes, the highest one first.
  private func readNumber<T: FixedWidthInteger>() throws -> T {
    return try readBytes(MemoryLayout<T>.size).withUnsafeBytes { bytes in
      var number: T = 0
      for byte in bytes {
        number = number << 8 | T(truncatingIfNeeded: byte)
      }
      return number
    }
  }

  /// Reads the size of a string or a binary.
  private func readSize() throws -> Int {
    let size: Int32 = try read()
    if size < 0 {
      throw TProtocolError(error: .negativeSize, message: "Negative size")
    }
    try budget.checkSize(Int64(size), in: self)
    return Int(size)
  }

  func readStringBody(_ size: Int) throws -> String {
    guard let str = String(utf8: try readBytes(size)) else {
      throw TProtocolError(error: .invalidData, message: "Couldn't encode UTF-8 from data read")
    }
    return str
  }

  /// The fewest bytes that a value of a type takes.
  private func minimumSize(of type: TType) -> Int {
    switch type {
    case .stop, .void, .bool, .i8, .struct: return 1
    case .i16: return 2
    case .i32, .string, .map, .set, .list: return 4
    case .i64, .double: return 8
    case .uuid: return 16
    }
  }

  /// Mark: - TProtocol

  public func readMessageBegin() throws -> (String, TMessageType, Int32) {
    budget.beginMessage(in: self)
    let size: Int32 = try read()
    let messageName: String
    let rawType: Int32

    if size < 0 {
      let version = size & TBinaryProtocolVersion.versionMask
      if version != TBinaryProtocolVersion.version1 {
        throw TProtocolError(error: .badVersion(expected: "\(TBinaryProtocolVersion.version1)",
                                                got: "\(version)"))
      }
      rawType = size & 0x00FF
      messageName = try read()
    } else {
      if strictRead {
        let errorMessage = "Missing message version, old client? Message Name: \(currentMessageName ?? "")"
        throw TProtocolError(error: .invalidData,
                             message: errorMessage)
      }
      if messageSizeLimit > 0 && size > messageSizeLimit {
        throw TProtocolError(error: .sizeLimit(limit: Int(messageSizeLimit), got: Int(size)))
      }

      try budget.checkSize(Int64(size), in: self)
      messageName = try readStringBody(Int(size))
      rawType = Int32(try read() as UInt8)
    }
    guard let type = TMessageType(rawValue: rawType) else {
      throw TProtocolError(error: .invalidData, message: "Unknown message type: \(rawType)")
    }

    try messageName.checkCombiningMarks()

    let seqID: Int32 = try read()
    return (messageName, type, seqID)
  }

  public func readMessageEnd() throws {
    budget.endMessage()
  }

  public func readStructBegin() throws -> String {
    budget.beginStruct(in: self)
    return ""
  }

  public func readStructEnd() throws {
    return
  }

  public func readFieldBegin() throws -> (String, TType, Int32) {

    let raw = Int32(try read() as UInt8)
    guard let fieldType = TType(rawValue: raw) else {
      throw TProtocolError(error: .invalidData, message: "Unknown field type: \(raw)")
    }
    var fieldID: Int32 = 0

    if fieldType != .stop {
      fieldID = Int32(try read() as Int16)
    }

    return ("", fieldType, fieldID)
  }

  public func readFieldEnd() throws {
    return
  }

  public func readMapBegin() throws -> (TType, TType, Int32) {
    var raw = Int32(try read() as UInt8)
    guard let keyType = TType(rawValue: raw) else {
      throw TProtocolError(message: "Unknown value for keyType TType: \(raw)")
    }

    raw = Int32(try read() as UInt8)
    guard let valueType = TType(rawValue: raw) else {
      throw TProtocolError(message: "Unknown value for valueType TType: \(raw)")
    }
    let size: Int32 = try read()
    if size < 0 {
      throw TProtocolError(error: .negativeSize, message: "Negative size")
    }
    let entrySize = minimumSize(of: keyType) + minimumSize(of: valueType)
    try budget.checkContainer(size, elementSize: entrySize, in: self)
    return (keyType, valueType, size)
  }

  public func readMapEnd() throws {
    return
  }

  public func readSetBegin() throws -> (TType, Int32) {
    let raw = Int32(try read() as UInt8)
    guard let elementType = TType(rawValue: raw) else {
      throw TProtocolError(message: "Unknown value for elementType TType: \(raw)")
    }

    let size: Int32 = try read()
    if size < 0 {
      throw TProtocolError(error: .negativeSize, message: "Negative size")
    }
    try budget.checkContainer(size, elementSize: minimumSize(of: elementType), in: self)
    return (elementType, size)
  }

  public func readSetEnd() throws {
    return
  }

  public func readListBegin() throws -> (TType, Int32) {
    let raw = Int32(try read() as UInt8)
    guard let elementType = TType(rawValue: raw) else {
      throw TProtocolError(message: "Unknown value for elementType TType: \(raw)")
    }
    let size: Int32 = try read()
    if size < 0 {
      throw TProtocolError(error: .negativeSize, message: "Negative size")
    }
    try budget.checkContainer(size, elementSize: minimumSize(of: elementType), in: self)
    return (elementType, size)
  }

  public func readListEnd() throws {
    return
  }

  public func read() throws -> String {
    let string = try readStringBody(try readSize())
    try keyReading?.check(string)
    return string
  }

  public func read() throws -> Bool {
    return (try read() as UInt8) == 1
  }

  public func read() throws -> UInt8 {
    return try readNumber()
  }

  public func read() throws -> Int8 {
    return try readNumber()
  }

  public func read() throws -> Int16 {
    return try readNumber()
  }

  public func read() throws -> Int32 {
    return try readNumber()
  }

  public func read() throws -> Int64 {
    return try readNumber()
  }

  public func read() throws -> Double {
    let val = Double(bitPattern: UInt64(bitPattern: try read() as Int64))
    keyReading?.count(val)
    return val
  }

  public func read() throws -> Data {
    let bytes = try readBytes(try readSize())
    return bytes.subdata(in: bytes.startIndex..<bytes.endIndex)
  }

  public func read() throws -> UUID {
    return try UUID(thriftBytes: try readBytes(16))
  }

  // Write methods

  public func writeMessageBegin(name: String, type messageType: TMessageType, sequenceID: Int32) throws {
    if strictWrite {
      let version = TBinaryProtocolVersion.version1 | Int32(messageType.rawValue)
      try write(version)
      try write(name)
      try write(sequenceID)
    } else {
      try write(name)
      try write(UInt8(messageType.rawValue))
      try write(sequenceID)
    }
    currentMessageName = name
  }

  public func writeMessageEnd() throws {
    currentMessageName = nil
  }

  public func writeStructBegin(name: String) throws {
    return
  }

  public func writeStructEnd() throws {
    return
  }

  public func writeFieldBegin(name: String, type fieldType: TType, fieldID: Int32) throws {
    try write(UInt8(fieldType.rawValue))
    try write(Int16(fieldID))
  }

  public func writeFieldStop() throws {
    try write(UInt8(TType.stop.rawValue))
  }

  public func writeFieldEnd() throws {
    return
  }

  public func writeMapBegin(keyType: TType, valueType: TType, size: Int32) throws {
    try write(UInt8(keyType.rawValue))
    try write(UInt8(valueType.rawValue))
    try write(size)
  }

  public func writeMapEnd() throws {
    return
  }

  public func writeSetBegin(elementType: TType, size: Int32) throws {
    try write(UInt8(elementType.rawValue))
    try write(size)
  }

  public func writeSetEnd() throws {
    return
  }

  public func writeListBegin(elementType: TType, size: Int32) throws {
    try write(UInt8(elementType.rawValue))
    try write(size)
  }

  public func writeListEnd() throws {
    return
  }

  public func write(_ value: String) throws {
    try write(value.data(using: .utf8)!)
  }

  public func write(_ value: Bool) throws {
    let byteVal: UInt8 = value ? 1 : 0
    try write(byteVal)
  }

  public func write(_ value: UInt8) throws {
    let buff = Data([value])

    try ProtocolTransportTry(error: TProtocolError(message: "Transport write failed")) {
      try self.transport.write(data: buff)
    }
  }

  public func write(_ value: Int8) throws {
    var value = value
    let buff = Data(bytes: &value, count: MemoryLayout<Int8>.size(ofValue: value))
    try ProtocolTransportTry(error: TProtocolError(message: "Transport write failed")) {
      try self.transport.write(data: buff)
    }
  }

  public func write(_ value: Int16) throws {
    var buff = Data()
    buff.append(Data([UInt8(0xff & (value >> 8))]))
    buff.append(Data([UInt8(0xff & (value))]))
    try ProtocolTransportTry(error: TProtocolError(message: "Transport write failed")) {
      try self.transport.write(data: buff)
    }
  }

  public func write(_ value: Int32) throws {
    var buff = Data()
    buff.append(Data([UInt8(0xff & (value >> 24))]))
    buff.append(Data([UInt8(0xff & (value >> 16))]))
    buff.append(Data([UInt8(0xff & (value >> 8))]))
    buff.append(Data([UInt8(0xff & (value))]))

    try ProtocolTransportTry(error: TProtocolError(message: "Transport write failed")) {
      try self.transport.write(data: buff)
    }
  }

  public func write(_ value: Int64) throws {
    var buff = Data()
    buff.append(Data([UInt8(0xff & (value >> 56))]))
    buff.append(Data([UInt8(0xff & (value >> 48))]))
    buff.append(Data([UInt8(0xff & (value >> 40))]))
    buff.append(Data([UInt8(0xff & (value >> 32))]))
    buff.append(Data([UInt8(0xff & (value >> 24))]))
    buff.append(Data([UInt8(0xff & (value >> 16))]))
    buff.append(Data([UInt8(0xff & (value >> 8))]))
    buff.append(Data([UInt8(0xff & (value))]))

    try ProtocolTransportTry(error: TProtocolError(message: "Transport write failed")) {
      try self.transport.write(data: buff)
    }
  }

  public func write(_ value: Double) throws {
    // Notably unsafe, since Double and Int64 are the same size, this should work fine
    try self.write(Int64(bitPattern: value.bitPattern))
  }

  public func write(_ data: Data) throws {
    try write(Int32(data.count))

    try ProtocolTransportTry(error: TProtocolError(message: "Transport write failed")) {
      try self.transport.write(data: data)
    }
  }

  public func write(_ value: UUID) throws {
    try ProtocolTransportTry(error: TProtocolError(message: "Transport write failed")) {
      try self.transport.write(data: value.thriftBytes)
    }
  }
}
