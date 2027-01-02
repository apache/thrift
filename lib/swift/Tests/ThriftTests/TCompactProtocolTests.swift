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

//
//  TCompactProtocolTests.swift
//  Thrift
//
//  Created by Christopher Simpson on 8/19/16.
//
//

import XCTest
import Foundation
@testable import Thrift


/// Testing Binary protocol read/write against itself
/// Uses separate read/write transport/protocols
class TCompactProtocolTests: XCTestCase {
  var transport: TMemoryBufferTransport = TMemoryBufferTransport(flushHandler: {
    $0.reset(readBuffer: $1)
  })
  var proto: TCompactProtocol!

  override func setUp() {
    super.setUp()
    proto = TCompactProtocol(on: transport)
    transport.reset()
  }

  override func tearDown() {
    super.tearDown()
    transport.reset()
  }

  func testInt8WriteRead() {
    let writeVal: UInt8 = 250
    try? proto.write(writeVal)
    try? transport.flush()
    let readVal: UInt8 = (try? proto.read()) ?? 0
    XCTAssertEqual(writeVal, readVal, "Error with UInt8, wrote \(writeVal) but read \(readVal)")
  }

  func testInt16WriteRead() {
    let writeVal: Int16 = 12312
    try? proto.write(writeVal)
    try? transport.flush()

    let readVal: Int16 = (try? proto.read()) ?? 0
    XCTAssertEqual(writeVal, readVal, "Error with Int16, wrote \(writeVal) but read \(readVal)")
  }

  func testInt32WriteRead() {
    let writeVal: Int32 = 2029234
    try? proto.write(writeVal)
    try? transport.flush()

    let readVal: Int32 = (try? proto.read()) ?? 0
    XCTAssertEqual(writeVal, readVal, "Error with Int32, wrote \(writeVal) but read \(readVal)")
  }

  func testInt64WriteRead() {
    let writeVal: Int64 = 234234981374134
    try? proto.write(writeVal)
    try? transport.flush()

    let readVal: Int64 = (try? proto.read()) ?? 0
    XCTAssertEqual(writeVal, readVal, "Error with Int64, wrote \(writeVal) but read \(readVal)")
  }

  func testDoubleWriteRead() {
    let writeVal: Double = 3.1415926
    try? proto.write(writeVal)
    try? transport.flush()

    let readVal: Double = (try? proto.read()) ?? 0.0
    XCTAssertEqual(writeVal, readVal, "Error with Double, wrote \(writeVal) but read \(readVal)")
  }

  func testDoubleReadFromUnalignedBuffer() throws {
    // A transport can hand out a slice of a larger buffer, which is not
    // necessarily aligned for an 8 byte load.
    let value: Double = -1234.5678
    var backing = Data(repeating: 0, count: 1)
    withUnsafeBytes(of: value.bitPattern.littleEndian) { backing.append(contentsOf: $0) }
    backing.append(Data(repeating: 0, count: 64))

    let proto = TCompactProtocol(on: SliceTransport(backing: backing, offset: 1))
    let readVal: Double = try proto.read()
    XCTAssertEqual(value, readVal, "Error with Double, expected \(value) but read \(readVal)")
  }

  func testReadsSlicesOfALargerBuffer() throws {
    let id = UUID()
    try proto.write(Int8(-5))
    try proto.write(UInt8(200))
    try proto.write(Int64.min)
    try proto.write("text")
    try proto.write(id)
    let backing = Data([9, 9, 9]) + transport.writeBuffer

    let sliced = TCompactProtocol(on: SliceTransport(backing: backing, offset: 3))
    XCTAssertEqual(try sliced.read() as Int8, -5)
    XCTAssertEqual(try sliced.read() as UInt8, 200)
    XCTAssertEqual(try sliced.read() as Int64, .min)
    XCTAssertEqual(try sliced.read() as String, "text")
    XCTAssertEqual(try sliced.read() as UUID, id)
  }

  func testTextThatIsNotUtf8IsRejected() {
    for bytes: [UInt8] in [[2, 0xC3, 0x28], [0x82, 0x21, 7, 2, 0xC3, 0x28]] {
      transport.reset(readBuffer: Data(bytes))
      XCTAssertThrowsError(try bytes.count == 3 ? proto.read() as String
                                                : proto.readMessageBegin().0) { error in
        guard case .invalidData? = (error as? TProtocolError)?.error else {
          return XCTFail("\(error)")
        }
      }
    }
  }

  func testFieldIdsRoundTrip() throws {
    // Field ids are i16: ids above 255, negative ids (implicit field ids) and
    // ids that go down rather than up must all round-trip.
    let ids: [Int32] = [1, 300, 32767, -1, -32768, 5, 3, 20]
    try proto.writeStructBegin(name: "S")
    for id in ids {
      try proto.writeFieldBegin(name: "f", type: .i32, fieldID: id)
      try proto.write(id)
      try proto.writeFieldEnd()
    }
    try proto.writeFieldStop()
    try proto.writeStructEnd()
    try transport.flush()

    _ = try proto.readStructBegin()
    for id in ids {
      let (_, fieldType, fieldID) = try proto.readFieldBegin()
      XCTAssertEqual(fieldType, .i32)
      XCTAssertEqual(fieldID, id)
      let value: Int32 = try proto.read()
      XCTAssertEqual(value, id)
      try proto.readFieldEnd()
    }
    let (_, stop, _) = try proto.readFieldBegin()
    XCTAssertEqual(stop, .stop)
    try proto.readStructEnd()
  }

  func testFieldIdDeltaOverflowIsRejected() throws {
    // An i32 field with the long-form id 32767, then one with a delta of 1,
    // which would take the id past Int16.max.
    transport.reset(readBuffer: Data([0x05, 0xFE, 0xFF, 0x03, 0x00, 0x15, 0x00]))
    _ = try proto.readStructBegin()
    let (_, _, fieldID) = try proto.readFieldBegin()
    XCTAssertEqual(fieldID, 32767)
    let _: Int32 = try proto.read()
    XCTAssertThrowsError(try proto.readFieldBegin())
  }

  func testReadI16RejectsOutOfRangeValue() {
    // The zigzag varint of 70000, which does not fit in an i16.
    transport.reset(readBuffer: Data([0xE0, 0xC5, 0x08]))
    XCTAssertThrowsError(try proto.read() as Int16)
  }

  func testContainerSizesBeyondInt32AreRejected() {
    // A list header with the long-form size 0xFFFFFFFF, and a map with that size.
    let hugeSize: [UInt8] = [0xFF, 0xFF, 0xFF, 0xFF, 0x0F]
    transport.reset(readBuffer: Data([0xF5] + hugeSize))
    XCTAssertThrowsError(try proto.readListBegin())

    transport.reset(readBuffer: Data(hugeSize + [0x55]))
    XCTAssertThrowsError(try proto.readMapBegin())
  }

  func testUuidWireFormat() throws {
    // A uuid goes on the wire in big-endian ("network") order, the order of its
    // string form, as in the other languages.
    let uuid = UUID(uuidString: "00112233-4455-6677-8899-AABBCCDDEEFF")!
    try proto.write(uuid)
    XCTAssertEqual(transport.writeBuffer, Data([0x00, 0x11, 0x22, 0x33, 0x44, 0x55, 0x66, 0x77,
                                                0x88, 0x99, 0xAA, 0xBB, 0xCC, 0xDD, 0xEE, 0xFF]))

    try transport.flush()
    let readVal: UUID = try proto.read()
    XCTAssertEqual(readVal, uuid)
  }

  func testMessageHeaderWireFormat() throws {
    // The sequence id is a plain varint, not zigzag encoded: 300 is AC 02.
    try proto.writeMessageBegin(name: "m", type: .call, sequenceID: 300)
    XCTAssertEqual(transport.writeBuffer, Data([0x82, 0x21, 0xAC, 0x02, 0x01, 0x6D]))

    try transport.flush()
    let (name, type, sequenceID) = try proto.readMessageBegin()
    XCTAssertEqual(name, "m")
    XCTAssertEqual(type, .call)
    XCTAssertEqual(sequenceID, 300)
  }

  func testNegativeSequenceIdRoundTrips() throws {
    try proto.writeMessageBegin(name: "m", type: .reply, sequenceID: -1)
    try transport.flush()
    let (_, _, sequenceID) = try proto.readMessageBegin()
    XCTAssertEqual(sequenceID, -1)
  }

  func testBoolWriteRead() {
    let writeVal: Bool = true
    try? proto.write(writeVal)
    try? transport.flush()

    let readVal: Bool = (try? proto.read()) ?? false
    XCTAssertEqual(writeVal, readVal, "Error with Bool, wrote \(writeVal) but read \(readVal)")
  }

  func testStringWriteRead() {
    let writeVal: String = "Hello World"
    try? proto.write(writeVal)
    try? transport.flush()

    let readVal: String!
    do {
      readVal = try proto.read()
    } catch let error {
      XCTAssertFalse(true, "Error reading \(error)")
      return
    }

    XCTAssertEqual(writeVal, readVal, "Error with String, wrote \(writeVal) but read \(readVal)")
  }

  func testDataWriteRead() {
    let writeVal: Data = "Data World".data(using: .utf8)!
    try? proto.write(writeVal)
    try? transport.flush()

    let readVal: Data = (try? proto.read()) ?? "Goodbye World".data(using: .utf8)!
    XCTAssertEqual(writeVal, readVal, "Error with Data, wrote \(writeVal) but read \(readVal)")
  }

  func testStructWriteRead() {
    let msg = "Test Protocol Error"
    let writeVal = TApplicationError(error: .protocolError, message: msg)
    do {
      try writeVal.write(to: proto)
      try transport.flush()

    } catch let error {
      XCTAssertFalse(true, "Caught Error attempting to write \(error)")
    }

    do {
      let readVal = try TApplicationError.read(from: proto)
      XCTAssertEqual(readVal.error.thriftErrorCode, writeVal.error.thriftErrorCode, "Error case mismatch, expected \(readVal.error) got \(writeVal.error)")
      XCTAssertEqual(readVal.message, writeVal.message, "Error message mismatch, expected \(readVal.message) got \(writeVal.message)")
    } catch let error {
      XCTAssertFalse(true, "Caught Error attempting to read \(error)")
    }
  }

  func testInt32ZigZag() {
    let zero: Int32 = 0
    let one: Int32 = 1
    let nOne: Int32 = -1
    let two: Int32 = 2
    let nTwo: Int32 = -2
    let max = Int32.max
    let min = Int32.min

    XCTAssertEqual(proto.i32ToZigZag(zero), UInt32(0), "Error 32bit zigzag on \(zero)")
    XCTAssertEqual(proto.zigZagToi32(0), zero, "Error 32bit zigzag on \(zero)")

    XCTAssertEqual(proto.i32ToZigZag(nOne), UInt32(1), "Error 32bit zigzag on \(nOne)")
    XCTAssertEqual(proto.zigZagToi32(1), nOne, "Error 32bit zigzag on \(nOne)")

    XCTAssertEqual(proto.i32ToZigZag(one), UInt32(2), "Error 32bit zigzag on \(one)")
    XCTAssertEqual(proto.zigZagToi32(2), one, "Error 32bit zigzag on \(one)")

    XCTAssertEqual(proto.i32ToZigZag(nTwo), UInt32(3), "Error 32bit zigzag on \(nTwo)")
    XCTAssertEqual(proto.zigZagToi32(3), nTwo, "Error 32bit zigzag on \(nTwo)")

    XCTAssertEqual(proto.i32ToZigZag(two), UInt32(4), "Error 32bit zigzag on \(two)")
    XCTAssertEqual(proto.zigZagToi32(4), two, "Error 32bit zigzag on \(two)")

    let uMaxMinusOne: UInt32 = UInt32.max - 1
    XCTAssertEqual(proto.i32ToZigZag(max), uMaxMinusOne, "Error 32bit zigzag on \(max)")
    XCTAssertEqual(proto.zigZagToi32(uMaxMinusOne), max, "Error 32bit zigzag on \(max)")

    XCTAssertEqual(proto.i32ToZigZag(min), UInt32.max, "Error 32bit zigzag on \(min)")
    XCTAssertEqual(proto.zigZagToi32(UInt32.max), min, "Error 32bit zigzag on \(min)")
  }

  func testInt64ZigZag() {
    let zero: Int64 = 0
    let one: Int64 = 1
    let nOne: Int64 = -1
    let two: Int64 = 2
    let nTwo: Int64 = -2
    let max = Int64.max
    let min = Int64.min

    XCTAssertEqual(proto.i64ToZigZag(zero), UInt64(0), "Error 64bit zigzag on \(zero)")
    XCTAssertEqual(proto.zigZagToi64(0), zero, "Error 64bit zigzag on \(zero)")

    XCTAssertEqual(proto.i64ToZigZag(nOne), UInt64(1), "Error 64bit zigzag on \(nOne)")
    XCTAssertEqual(proto.zigZagToi64(1), nOne, "Error 64bit zigzag on \(nOne)")

    XCTAssertEqual(proto.i64ToZigZag(one), UInt64(2), "Error 64bit zigzag on \(one)")
    XCTAssertEqual(proto.zigZagToi64(2), one, "Error 64bit zigzag on \(one)")

    XCTAssertEqual(proto.i64ToZigZag(nTwo), UInt64(3), "Error 64bit zigzag on \(nTwo)")
    XCTAssertEqual(proto.zigZagToi64(3), nTwo, "Error 64bit zigzag on \(nTwo)")

    XCTAssertEqual(proto.i64ToZigZag(two), UInt64(4), "Error 64bit zigzag on \(two)")
    XCTAssertEqual(proto.zigZagToi64(4), two, "Error 64bit zigzag on \(two)")

    let uMaxMinusOne: UInt64 = UInt64.max - 1
    XCTAssertEqual(proto.i64ToZigZag(max), uMaxMinusOne, "Error 64bit zigzag on \(max)")
    XCTAssertEqual(proto.zigZagToi64(uMaxMinusOne), max, "Error 64bit zigzag on \(max)")

    XCTAssertEqual(proto.i64ToZigZag(min), UInt64.max, "Error 64bit zigzag on \(min)")
    XCTAssertEqual(proto.zigZagToi64(UInt64.max), min, "Error 64bit zigzag on \(min)")
  }

  func testVarintRejectsOverlong() {
    let buf = Data(repeating: 0x80, count: 11) // 11 continuation bytes, no terminator
    let t = TMemoryBufferTransport(readBuffer: buf)
    let p = TCompactProtocol(on: t)
    do {
      let _: Int64 = try p.read()
      XCTFail("Expected TProtocolError but no error was thrown")
    } catch let protoError as TProtocolError {
      guard case .invalidData = protoError.error else {
        XCTFail("Expected .invalidData, got \(protoError.error)"); return
      }
    } catch {
      XCTFail("Expected TProtocolError, got \(error)")
    }
  }

  func testVarintAcceptsValid10Byte() {
    var bytes = [UInt8](repeating: 0x80, count: 9)
    bytes.append(0x01) // terminating byte
    let buf = Data(bytes)
    let t = TMemoryBufferTransport(readBuffer: buf)
    let p = TCompactProtocol(on: t)
    XCTAssertNoThrow(try p.read() as Int64)
  }

}

/// Returns slices of one buffer, so the bytes it hands out keep their offset,
/// and alignment, within that buffer.
final class SliceTransport: TTransport {
  private let backing: Data
  private var position: Int

  init(backing: Data, offset: Int) {
    self.backing = backing
    self.position = backing.startIndex + offset
  }

  func read(size: Int) throws -> Data {
    return try readAll(size: size)
  }

  func readAll(size: Int) throws -> Data {
    guard position + size <= backing.endIndex else {
      throw TTransportError(error: .endOfFile)
    }
    let slice = backing[position..<(position + size)]
    position += size
    return slice
  }

  func write(data: Data) throws { }

  func flush() throws { }
}
