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

public enum TCType: UInt8 {
  case stop          = 0x00
  case boolean_TRUE  = 0x01
  case boolean_FALSE = 0x02
  case i8            = 0x03
  case i16           = 0x04
  case i32           = 0x05
  case i64           = 0x06
  case double        = 0x07
  case binary        = 0x08
  case list          = 0x09
  case set           = 0x0A
  case map           = 0x0B
  case `struct`      = 0x0C
  case uuid          = 0x0D

  public static let typeMask: UInt8 = 0xE0 // 1110 0000
  public static let typeBits: UInt8 = 0x07 // 0000 0111
  public static let typeShiftAmount = 5

}


public class TCompactProtocol: TProtocol, TKeyReadingProtocol {
  public static let protocolID: UInt8  = 0x82
  public static let version: UInt8     = 1
  public static let versionMask: UInt8 = 0x1F // 0001 1111
  static let maxVarintBytes = 10 // ceil(64/7); matches protobuf wire format

  public var transport: TTransport {
    didSet { lender = transport as? TLendingTransport }
  }
  /// The transport, if it can lend what it has in memory
  private var lender: TLendingTransport?
  public var recursionDepth: Int = 0

  // Field ids are i16 on the wire, negative ones included.
  var lastField: [Int16] = []
  var lastFieldId: Int16 = 0

  var boolFieldName: String?
  var boolFieldType: TType?
  var boolFieldId: Int32?
  var booleanValue: Bool?

  var currentMessageName: String?

  private var budget = TMessageBudget()
  let keyReading: TKeyReading? = TKeyReading()

  public required init(on transport: TTransport) {
    self.transport = transport
    lender = transport as? TLendingTransport
  }


  /// Mark: - TCompactProtocol helpers

  func writebyteDirect(_ byte: UInt8) throws {
    let byte = Data([byte])
    try ProtocolTransportTry(error: TProtocolError(message: "Transport Write Failed")) {
      try self.transport.write(data: byte)
    }
  }

  func writeVarint32(_ val: UInt32) throws {
    var val = val
    var i32buf = [UInt8](repeating: 0, count: 5)
    var idx = 0
    while true {
      if (val & ~0x7F) == 0 {
        i32buf[idx] = UInt8(val)
        idx += 1
        break
      } else {
        i32buf[idx] = UInt8((val & 0x7F) | 0x80)
        idx += 1
        val >>= 7
      }
    }

    try ProtocolTransportTry(error: TProtocolError(message: "Transport Write Failed")) {
      try self.transport.write(data: Data(i32buf[0..<idx]))
    }
  }

  func writeVarint64(_ val: UInt64) throws {
    var val = val
    var varint64out = [UInt8](repeating: 0, count: 10)
    var idx = 0
    while true {
      if (val & ~0x7F) == 0{
        varint64out[idx] = UInt8(val)
        idx += 1
        break
      } else {
        varint64out[idx] = UInt8(val & 0x7F) | 0x80
        idx += 1
        val >>= 7
      }
    }

    try ProtocolTransportTry(error: TProtocolError(message: "Transport Write Failed")) {
      try self.transport.write(data: Data(varint64out[0..<idx]))
    }
  }

  func writeCollectionBegin(_ elementType: TType, size: Int32) throws {
    let ctype = compactType(elementType).rawValue
    if size <= 14 {
      try writebyteDirect(UInt8(size << 4) | ctype)
    } else {
      try writebyteDirect(0xF0 | ctype)
      try writeVarint32(UInt32(size))
    }
  }

  /// Reads a value of `size` bytes. The result can be a slice of what the transport has in memory.
  private func readBytes(_ size: Int) throws -> Data {
    budget.beginValue(in: self)
    return try readPart(size)
  }

  /// Reads the next `size` bytes of the current value.
  private func readPart(_ size: Int) throws -> Data {
    try budget.take(size, in: self)
    if let bytes = lender?.take(size: size) {
      return bytes
    }
    var result = Data()
    try ProtocolTransportTry(error: TProtocolError(message: "Transport Read Failed")) {
      result = try self.transport.readPieces(size: size)
    }
    return result
  }

  /// Reads the size of a string or a binary.
  private func readSize() throws -> Int {
    let size = try readContainerSize(try readVarint32())
    try budget.checkSize(Int64(size), in: self)
    return Int(size)
  }

  /// The fewest bytes that a value of a type takes.
  private func minimumSize(of type: TType) -> Int {
    switch type {
    case .double: return 8
    case .uuid: return 16
    default: return 1
    }
  }

  func readVarint32() throws -> UInt32 {
    // The rest of a varint that is too long for the type is left out.
    return UInt32(truncatingIfNeeded: try readVarint64())
  }

  func readVarint64() throws -> UInt64 {
    budget.beginValue(in: self)
    if let value = try takeVarint() {
      return value
    }
    var result: UInt64 = 0
    var shift: UInt64 = 0
    for _ in 0 ..< TCompactProtocol.maxVarintBytes {
      let byte = try readPart(1).first!

      result |= UInt64(byte & 0x7F) << shift
      if (byte & 0x80) == 0 {
        return result
      }

      shift += 7
    }
    throw TProtocolError(error: .invalidData, message: "Variable-length int over 10 bytes.")
  }


  /// Reads a varint if all of it is in memory and belongs to the message.
  private func takeVarint() throws -> UInt64? {
    let size = min(TCompactProtocol.maxVarintBytes, budget.bytesLeft)
    guard size > 0, let bytes = lender?.borrow(size: size) else {
      return nil
    }
    var result: UInt64 = 0
    var length = 0
    for byte in bytes {
      result |= UInt64(byte & 0x7F) << UInt64(7 * length)
      length += 1
      if (byte & 0x80) == 0 {
        try budget.take(length, in: self)
        lender?.consume(size: length)
        return result
      }
    }
    return nil
  }

  func ttype(_ compactTypeVal: UInt8) throws -> TType {
    guard let compactType = TCType(rawValue: compactTypeVal) else {
      throw TProtocolError(message: "Unknown TCType value: \(compactTypeVal)")
    }

    switch compactType {
    case .stop: return .stop;
    case .boolean_FALSE, .boolean_TRUE: return .bool;
    case .i8: return .i8;
    case .i16: return .i16;
    case .i32: return .i32;
    case .i64: return .i64;
    case .double: return .double;
    case .binary: return .string;
    case .list: return .list;
    case .set: return .set;
    case .map: return .map;
    case .struct: return .struct;
    case .uuid: return .uuid;
    }
  }

  func compactType(_ ttype: TType) -> TCType {
    switch ttype {
    case .stop:   return .stop
    case .void:   return .i8
    case .bool:   return .boolean_FALSE
    case .i8:   return .i8
    case .double: return .double
    case .i16:    return .i16
    case .i32:    return .i32
    case .i64:    return .i64
    case .string: return .binary
    case .struct: return .struct
    case .map:    return .map
    case .set:    return .set
    case .list:   return .list
    case .uuid:   return .uuid
    }
  }

  /// ZigZag encoding maps signed integers to unsigned integers so that
  /// numbers with a small absolute value (for instance, -1) have
  /// a small varint encoded value too. It does this in a way that
  /// "zig-zags" back and forth through the positive and negative integers,
  /// so that -1 is encoded as 1, 1 is encoded as 2, -2 is encoded as 3, and so
  ///
  /// - parameter n: number to zigzag
  ///
  /// - returns: zigzaged UInt32
  func i32ToZigZag(_ n : Int32) -> UInt32 {
    return UInt32(bitPattern: Int32(n << 1) ^ Int32(n >> 31))
  }

  func i64ToZigZag(_ n : Int64) -> UInt64 {
    return UInt64(bitPattern: Int64(n << 1) ^ Int64(n >> 63))
  }

  func zigZagToi32(_ n: UInt32) -> Int32 {
    return Int32(n >> 1) ^ (-Int32(n & 1))
  }

  func zigZagToi64(_ n: UInt64) -> Int64 {
    return Int64(n >> 1) ^ (-Int64(n & 1))
  }



  /// Mark: - TProtocol

  public func readMessageBegin() throws -> (String, TMessageType, Int32) {
    budget.beginMessage(in: self)
    // An error may have ended the last message inside of its structs.
    lastField = []
    booleanValue = nil
    let protocolId: UInt8 = try read()

    if protocolId != TCompactProtocol.protocolID {
      let expected = String(format:"%2X", TCompactProtocol.protocolID)
      let got      = String(format:"%2X", protocolId)
      throw TProtocolError(message: "Wrong Protocol ID \(got)",
                           extendedError: .mismatchedProtocol(expected: expected, got: got))
    }

    let versionAndType: UInt8 = try read()
    let version: UInt8 = versionAndType & TCompactProtocol.versionMask
    if version != TCompactProtocol.version {
      throw TProtocolError(error: .badVersion(expected: "\(TCompactProtocol.version)",
                                              got:"\(version)"))
    }

    let type = (versionAndType >> UInt8(TCType.typeShiftAmount)) & TCType.typeBits
    guard let mtype = TMessageType(rawValue: Int32(type)) else {
      throw TProtocolError(message: "Unknown TMessageType value: \(type)")
    }
    // The sequence id is a plain varint, not zigzag encoded.
    let sequenceId = Int32(bitPattern: try readVarint32())
    let name: String = try read()
    try name.checkCombiningMarks()

    return (name, mtype, sequenceId)
  }

  public func readMessageEnd() throws {
    budget.endMessage()
  }

  public func readStructBegin() throws -> String {
    budget.beginStruct(in: self)
    lastField.append(lastFieldId)
    lastFieldId = 0
    return ""
  }

  public func readStructEnd() throws {
    lastFieldId = lastField.popLast() ?? 0
  }

  public func readFieldBegin() throws -> (String, TType, Int32) {
    let byte: UInt8 = try read()
    guard let type = TCType(rawValue: byte & 0x0F) else {
      throw TProtocolError(message: "Unknown TCType \(byte & 0x0F)")
    }

    // if it's a stop, then we can return immediately, as the struct is over
    if type == .stop {
      return ("", .stop, 0)
    }

    var fieldId: Int16 = 0

    // mask off the 4MSB of the type header.  it could contain a field id delta
    let modifier = Int16((byte & 0xF0) >> 4)
    if modifier == 0 {
      // not a delta.  look ahead for the zigzag varint field id
      fieldId = try read()
    } else {
      // has a delta.  add the delta to the last Read field id.
      let (sum, overflow) = lastFieldId.addingReportingOverflow(modifier)
      guard !overflow else {
        throw TProtocolError(error: .invalidData,
                             message: "Field id out of range: \(lastFieldId) + \(modifier)")
      }
      fieldId = sum
    }

    let fieldType = try ttype(type.rawValue)

    // if this happens to be a boolean field, the value is encoded in the type
    if type == .boolean_TRUE || type == .boolean_FALSE {
      // save the boolean value in a special instance variable
      booleanValue = type == .boolean_TRUE
    }

    // push the new field onto the field stack so we can keep the deltas going
    lastFieldId = fieldId
    return ("", fieldType, Int32(fieldId))
  }

  public func readFieldEnd() throws { }

  public func read() throws -> String {
    guard let str = String(utf8: try readBytes(try readSize())) else {
      throw TProtocolError(error: .invalidData, message: "Couldn't encode UTF-8 from data read")
    }
    try keyReading?.check(str)
    return str
  }

  public func read() throws -> Bool {
    if let val = booleanValue {
      self.booleanValue = nil
      return val
    } else {
      let result = try read() as UInt8
      return TCType(rawValue: result) == .boolean_TRUE
    }
  }

  public func read() throws -> UInt8 {
    return try readBytes(1).first!
  }

  public func read() throws -> Int8 {
    return Int8(bitPattern: try read())
  }

  public func read() throws -> Int16 {
    let v = zigZagToi32(try readVarint32())
    guard let value = Int16(exactly: v) else {
      throw TProtocolError(error: .invalidData, message: "Value out of range for i16: \(v)")
    }
    return value
  }

  public func read() throws -> Int32 {
    let v = try readVarint32()
    return zigZagToi32(v)
  }

  public func read() throws -> Int64 {
    let v = try readVarint64()
    return zigZagToi64(v)
  }

  public func read() throws -> Double {
    let buff = try readBytes(8)
    // Doubles are little-endian on the wire. Assemble the bits byte by byte,
    // since the buffer is not necessarily aligned for a UInt64 load.
    var bits: UInt64 = 0
    for (index, byte) in buff.enumerated() {
      bits |= UInt64(byte) << (8 * UInt64(index))
    }
    let val = Double(bitPattern: bits)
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

  public func readMapBegin() throws -> (TType, TType, Int32) {
    var keyAndValueType: UInt8 = 8
    let size = try readContainerSize(try readVarint32())
    if size != 0 {
      keyAndValueType = try read()
    }

    let keyType = try ttype(keyAndValueType >> 4)
    let valueType = try ttype(keyAndValueType & 0xF)

    let entrySize = minimumSize(of: keyType) + minimumSize(of: valueType)
    try budget.checkContainer(size, elementSize: entrySize, in: self)
    return (keyType, valueType, size)
  }

  /// Sizes are unsigned varints on the wire, but i32 in the protocol: one that
  /// does not fit in an i32 is invalid data.
  func readContainerSize(_ size: UInt32) throws -> Int32 {
    guard let count = Int32(exactly: size) else {
      throw TProtocolError(error: .negativeSize, message: "Size out of range: \(size)")
    }
    return count
  }

  public func readMapEnd() throws { }

  public func readSetBegin() throws -> (TType, Int32) {
    return try readListBegin()
  }

  public func readSetEnd() throws { }

  public func readListBegin() throws -> (TType, Int32) {
    let sizeAndType: UInt8 = try read()
    var size: UInt32 = UInt32(sizeAndType >> 4) & 0x0f
    if size == 15 {
      size = try readVarint32()
    }
    let elementType = try ttype(sizeAndType & 0x0F)

    let count = try readContainerSize(size)
    try budget.checkContainer(count, elementSize: minimumSize(of: elementType), in: self)
    return (elementType, count)
  }

  public func readListEnd() throws { }

  public func writeMessageBegin(name: String,
                                type messageType: TMessageType,
                                sequenceID: Int32) throws {
    // An error may have ended the last message before the value of a bool field.
    boolFieldId = nil
    try writebyteDirect(TCompactProtocol.protocolID)
    let nextByte: UInt8 = (TCompactProtocol.version & TCompactProtocol.versionMask) |
                          (UInt8((UInt32(messageType.rawValue) << UInt32(TCType.typeShiftAmount))) &
                          TCType.typeMask)
    try writebyteDirect(nextByte)
    // The sequence id is a plain varint, not zigzag encoded.
    try writeVarint32(UInt32(bitPattern: sequenceID))
    try write(name)

    currentMessageName = name
  }

  public func writeMessageEnd() throws {
    currentMessageName = nil
  }

  public func writeStructBegin(name: String) throws {
    lastField.append(lastFieldId)
    lastFieldId = 0
  }

  public func writeStructEnd() throws {
    lastFieldId = lastField.popLast() ?? 0
  }

  public func writeFieldBegin(name: String,
                              type fieldType: TType,
                              fieldID: Int32) throws {
    if fieldType == .bool {
      boolFieldName = name
      boolFieldType = fieldType
      boolFieldId = fieldID
      return
    } else {
      try writeFieldBeginInternal(name: name,
                                  type: fieldType,
                                  fieldID: fieldID,
                                  typeOverride: 0xFF)
    }
  }

  func writeFieldBeginInternal(name: String,
                               type fieldType: TType,
                               fieldID: Int32,
                               typeOverride: UInt8) throws {

    let typeToWrite = typeOverride == 0xFF ? compactType(fieldType).rawValue : typeOverride

    let id = Int16(fieldID)

    // check if we can use delta encoding for the field id
    let delta = Int32(id) - Int32(lastFieldId)
    if delta > 0 && delta <= 15 {
      // Write them together
      try writebyteDirect(UInt8(delta) << 4 | typeToWrite)

    } else {
      // Write them separate
      try writebyteDirect(typeToWrite)
      try write(id)
    }

    lastFieldId = id
  }

  public func writeFieldStop() throws {
    try writebyteDirect(TCType.stop.rawValue)
  }

  public func writeFieldEnd() throws { }

  public func writeMapBegin(keyType: TType, valueType: TType, size: Int32) throws {
    if size == 0 {
      try writebyteDirect(0)
    } else {
      try writeVarint32(UInt32(size))

      let compactedTypes = compactType(keyType).rawValue << 4 | compactType(valueType).rawValue
      try writebyteDirect(compactedTypes)
    }
  }

  public func writeMapEnd() throws { }

  public func writeSetBegin(elementType: TType, size: Int32) throws {
    try writeCollectionBegin(elementType, size: size)
  }

  public func writeSetEnd() throws { }

  public func writeListBegin(elementType: TType, size: Int32) throws {
    try writeCollectionBegin(elementType, size: size)
  }

  public func writeListEnd() throws { }

  public func write(_ value: String) throws {
    try write(value.data(using: String.Encoding.utf8)!)
  }

  public func write(_ value: Bool) throws {
    if let boolFieldId = boolFieldId, let boolFieldType = boolFieldType,
       let boolFieldName = boolFieldName {

      // we haven't written the field header yet
      let compactType: TCType = value ? .boolean_TRUE : .boolean_FALSE
      try writeFieldBeginInternal(name: boolFieldName, type: boolFieldType, fieldID: boolFieldId,
                                  typeOverride: compactType.rawValue)
      self.boolFieldId = nil
      self.boolFieldType = nil
      self.boolFieldName = nil
    } else {
      // we're not part of a field, so just write the value.
      try writebyteDirect(value ? TCType.boolean_TRUE.rawValue : TCType.boolean_FALSE.rawValue)
    }
  }

  public func write(_ value: UInt8) throws {
    try writebyteDirect(value)
  }

  public func write(_ value: Int8) throws {
    var value = value
    let buff = Data(bytes: &value, count: MemoryLayout<Int8>.size(ofValue: value))
    try ProtocolTransportTry(error: TProtocolError(message: "Transport write failed")) {
      try self.transport.write(data: buff)
    }
  }

  public func write(_ value: Int16) throws {
    try writeVarint32(i32ToZigZag(Int32(value)))
  }

  public func write(_ value: Int32) throws {
    try writeVarint32(i32ToZigZag(value))
  }

  public func write(_ value: Int64) throws {
    try writeVarint64(i64ToZigZag(value))
  }

  public func write(_ value: Double) throws {
    let data = withUnsafeBytes(of: value.bitPattern.littleEndian) { Data($0) }
    try ProtocolTransportTry(error: TProtocolError(message: "Transport Write Failed")) {
      try self.transport.write(data: data)
    }
  }

  public func write(_ data: Data) throws {
    try writeVarint32(UInt32(data.count))
    try ProtocolTransportTry(error: TProtocolError(message: "Transport Write Failed")) {
      try self.transport.write(data: data)
    }
  }

  public func write(_ value: UUID) throws {
    try ProtocolTransportTry(error: TProtocolError(message: "Transport Write Failed")) {
      try self.transport.write(data: value.thriftBytes)
    }
  }
}
