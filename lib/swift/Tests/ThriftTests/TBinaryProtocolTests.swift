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
//  TBinaryProtocolTests.swift
//  Thrift
//
//  Created by Christopher Simpson on 8/18/16.
//
//

import XCTest
import Foundation
@testable import Thrift


/// Testing Binary protocol read/write against itself
/// Uses separate read/write transport/protocols
class TBinaryProtocolTests: XCTestCase {
  var transport: TMemoryBufferTransport = TMemoryBufferTransport(flushHandler: {
    $0.reset(readBuffer: $1)
  })

  var proto: TBinaryProtocol!

  override func setUp() {
    super.setUp()
    proto = TBinaryProtocol(on: transport)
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
      try? transport.flush()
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

  func testUnsafeBitcastUpdate() {
    let value: Double = 3.14159
    let val: Int64 = 31415926
    let uval: UInt64 = 31415926

    let i64 = Int64(bitPattern: value.bitPattern)
    let ubc = unsafeBitCast(value, to: Int64.self)

    XCTAssertEqual(i64, ubc, "Bitcast Double-> i64 Values don't match")

    let dbl = Double(bitPattern: UInt64(val))
    let ubdb = unsafeBitCast(val, to: Double.self)

    XCTAssertEqual(dbl, ubdb, "Bitcast i64 -> Double Values don't match")

    let db2 = Double(bitPattern: uval)
    let usbc2 = unsafeBitCast(uval, to: Double.self)

    XCTAssertEqual(db2, usbc2, "Bitcast u64 -> Double Values don't match")


  }

  func makeProtoWithBytes(_ bytes: [UInt8]) -> TBinaryProtocol {
    let t = TMemoryBufferTransport(flushHandler: { $0.reset(readBuffer: $1) })
    let p = TBinaryProtocol(on: t)
    t.reset(readBuffer: Data(bytes))
    return p
  }

  func testReadsSlicesOfALargerBuffer() throws {
    let id = UUID()
    try proto.write(Int8(-5))
    try proto.write(UInt8(200))
    try proto.write(Int16.min)
    try proto.write(Int32.min)
    try proto.write(Int64.min)
    try proto.write(-1.5)
    try proto.write("text")
    try proto.write(id)
    let backing = Data([9, 9, 9]) + transport.writeBuffer

    let sliced = TBinaryProtocol(on: SliceTransport(backing: backing, offset: 3))
    XCTAssertEqual(try sliced.read() as Int8, -5)
    XCTAssertEqual(try sliced.read() as UInt8, 200)
    XCTAssertEqual(try sliced.read() as Int16, .min)
    XCTAssertEqual(try sliced.read() as Int32, .min)
    XCTAssertEqual(try sliced.read() as Int64, .min)
    XCTAssertEqual(try sliced.read() as Double, -1.5)
    XCTAssertEqual(try sliced.read() as String, "text")
    XCTAssertEqual(try sliced.read() as UUID, id)
  }

  private func assertInvalidData<T>(_ expression: @autoclosure () throws -> T,
                                    _ text: String = "", line: UInt = #line) {
    XCTAssertThrowsError(try expression(), text, line: line) { error in
      guard case .invalidData? = (error as? TProtocolError)?.error else {
        return XCTFail("\(text) \(error)", line: line)
      }
    }
  }

  func testUnknownFieldTypesAreRejected() throws {
    // Field 1 has a type that does not exist. It is not the end of the struct.
    for type: UInt8 in [5, 7, 9, 17, 0x80, 0xFF] {
      assertInvalidData(try makeProtoWithBytes([type, 0, 1]).readFieldBegin(), "type \(type)")
    }
    XCTAssertEqual(try makeProtoWithBytes([0]).readFieldBegin().1, .stop)
  }

  func testUnknownMessageTypesAreRejected() throws {
    let name: [UInt8] = [0, 0, 0, 1, 0x66]
    let id: [UInt8] = [0, 0, 0, 7]
    for type: UInt8 in [0, 5, 0xFF] {
      assertInvalidData(try makeProtoWithBytes([0x80, 1, 0, type] + name + id).readMessageBegin())
      assertInvalidData(try makeProtoWithBytes(name + [type] + id).readMessageBegin())
    }
    for type: UInt8 in 1...4 {
      for bytes in [[0x80, 1, 0, type] + name + id, name + [type] + id] {
        let message = try makeProtoWithBytes(bytes).readMessageBegin()
        XCTAssertEqual(message.0, "f")
        XCTAssertEqual(message.1.rawValue, Int32(type))
        XCTAssertEqual(message.2, 7)
      }
    }
  }

  func testTextThatIsNotUtf8IsRejected() {
    let bytes: [UInt8] = [0, 0, 0, 2, 0xC3, 0x28]
    assertInvalidData(try makeProtoWithBytes(bytes).read() as String)
    assertInvalidData(try makeProtoWithBytes([0, 0, 0, 4, 0xEF, 0xBB, 0xBF, 0xC3]).read() as String)
    assertInvalidData(try makeProtoWithBytes([0x80, 1, 0, 1] + bytes + [0, 0, 0, 7])
      .readMessageBegin())
    assertInvalidData(try makeProtoWithBytes(bytes + [1, 0, 0, 0, 7]).readMessageBegin())
  }

  func testReadMapBeginRejectsNegativeSize() {
    // ktype=I32(8), vtype=STRING(11), size=-1 (0xffffffff big-endian)
    let proto = makeProtoWithBytes([8, 11, 0xff, 0xff, 0xff, 0xff])
    XCTAssertThrowsError(try proto.readMapBegin()) { error in
      guard let pe = error as? TProtocolError else { return XCTFail("wrong error type") }
      XCTAssertEqual(pe.error.thriftErrorCode, TProtocolError.Code.negativeSize.thriftErrorCode)
    }
  }

  func testReadListBeginRejectsNegativeSize() {
    let proto = makeProtoWithBytes([11, 0xff, 0xff, 0xff, 0xff])
    XCTAssertThrowsError(try proto.readListBegin()) { error in
      guard let pe = error as? TProtocolError else { return XCTFail("wrong error type") }
      XCTAssertEqual(pe.error.thriftErrorCode, TProtocolError.Code.negativeSize.thriftErrorCode)
    }
  }

  func testReadSetBeginRejectsNegativeSize() {
    let proto = makeProtoWithBytes([11, 0xff, 0xff, 0xff, 0xff])
    XCTAssertThrowsError(try proto.readSetBegin()) { error in
      guard let pe = error as? TProtocolError else { return XCTFail("wrong error type") }
      XCTAssertEqual(pe.error.thriftErrorCode, TProtocolError.Code.negativeSize.thriftErrorCode)
    }
  }

  func testReadDataRejectsNegativeSize() {
    let proto = makeProtoWithBytes([0xff, 0xff, 0xff, 0xff])
    XCTAssertThrowsError(try proto.read() as Data) { error in
      guard let pe = error as? TProtocolError else { return XCTFail("wrong error type") }
      XCTAssertEqual(pe.error.thriftErrorCode, TProtocolError.Code.negativeSize.thriftErrorCode)
    }
  }

}
