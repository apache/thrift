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

import XCTest
import Foundation
@testable import Thrift

/// Testig TFramedTransport
///
class TFramedTransportTests: XCTestCase {
  var underlyingTransport: TMemoryBufferTransport = TMemoryBufferTransport(flushHandler: {
    $0.reset(readBuffer: $1)
  })

  var proto: TBinaryProtocol!
  var transport: TFramedTransport!

  override func setUp() {
    super.setUp()
    transport = TFramedTransport(transport:underlyingTransport)
    proto = TBinaryProtocol(on: transport)
    underlyingTransport.reset()
  }

  override func tearDown() {
    super.tearDown()
    underlyingTransport.reset()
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

  func testReadsSlicesOfALargerBuffer() throws {
    let backing = Data([9, 9, 9, 0, 0, 0, 2, 7, 8])
    let framed = TFramedTransport(transport: SliceTransport(backing: backing, offset: 3))
    XCTAssertEqual(try framed.readAll(size: 2), Data([7, 8]))
  }

  private func assertRefused(_ size: UInt32, _ framed: (TTransport) -> TFramedTransport,
                             _ code: TTransportError.ErrorCode, line: UInt = #line) {
    let input = RecordingTransport(withUnsafeBytes(of: size.bigEndian) { Data($0) })
    // Small reads as well, which are far below the limit
    XCTAssertThrowsError(try framed(input).read(size: 1), line: line) { error in
      XCTAssertEqual((error as? TTransportError)?.error.thriftErrorCode, code.thriftErrorCode,
                     "\(error)", line: line)
    }
    XCTAssertTrue(input.isClosed, line: line)
    XCTAssertEqual(input.largestRead, 4, line: line)
  }

  func testReadsFromTheTransportThatWasSetLast() throws {
    transport.transport = TMemoryBufferTransport(readBuffer: Data([0, 0, 0, 4, 0, 0, 0, 7]))
    XCTAssertEqual(try proto.read() as Int32, 7)
    XCTAssertEqual(transport.remainingBytes, 0)
  }

  func testFramesOverTheLimitAreRefused() throws {
    let tooLarge = TTransportError.ErrorCode.sizeLimit(limit: 0, got: 0)
    assertRefused(16_384_001, { TFramedTransport(transport: $0) }, tooLarge)
    assertRefused(101, { TFramedTransport(transport: $0, maxSize: 100) }, tooLarge)
    assertRefused(0x8000_0000, { TFramedTransport(transport: $0) }, .negativeSize)
    assertRefused(0xFFFF_FFFF, { TFramedTransport(transport: $0) }, .negativeSize)
    assertRefused(101, {
      let framed = TFramedTransport(transport: $0)
      framed.configuration.maxFrameSize = 100
      return framed
    }, tooLarge)
    // The smaller one of the two limits holds.
    assertRefused(101, {
      let framed = TFramedTransport(transport: $0)
      framed.configuration.maxMessageSize = 100
      return framed
    }, tooLarge)
  }

  func testFramesUpToTheLimitAreRead() throws {
    let frame = Data([0, 0, 0, 100]) + Data(repeating: 7, count: 100)
    let framed = TFramedTransport(transport: RecordingTransport(frame + frame), maxSize: 100)
    XCTAssertEqual(try framed.readAll(size: 200), Data(repeating: 7, count: 200))
  }

  func testFramesWithoutAValidSizeAreNotWritten() throws {
    // The size of a frame is an i32. A frame that is one byte larger would take 2 GiB here.
    XCTAssertEqual(try transport.encodeFrameSize(size: Int(Int32.max)),
                   Data([0x7F, 0xFF, 0xFF, 0xFF]))
    XCTAssertThrowsError(try transport.encodeFrameSize(size: Int(Int32.max) + 1)) {
      assertCode(of: $0, is: .sizeLimit(limit: 0, got: 0))
    }
  }

  func testDeclaredSizesAreHeldToTheFrame() throws {
    // A frame with the size of a string, a list or a map only. The next one has enough bytes.
    let next = Data([0, 0, 0, 50]) + Data(count: 50)
    for (bytes, read) in [([0, 0, 0, 20], { _ = try $0.read() as Data }),
                          ([8, 0, 0, 0, 2], { _ = try $0.readListBegin() }),
                          ([8, 0, 0, 0, 2], { _ = try $0.readSetBegin() }),
                          ([8, 8, 0, 0, 0, 2], { _ = try $0.readMapBegin() })]
      as [([UInt8], (TProtocol) throws -> Void)] {
      let frame = Data([0, 0, 0, UInt8(bytes.count)]) + Data(bytes)
      let proto = TBinaryProtocol(on: TFramedTransport(transport: RecordingTransport(frame + next)))
      XCTAssertThrowsError(try read(proto)) { error in
        guard case .sizeLimit? = (error as? TProtocolError)?.error else {
          return XCTFail("\(error)")
        }
      }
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

}
