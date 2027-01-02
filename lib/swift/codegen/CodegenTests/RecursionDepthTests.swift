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
import Gen_test_FuzzTest
import Gen_test_Recursive
import Gen_test_ThriftTest
import Thrift
import XCTest

/// The limit for nested structs, in the readers and writers of generated structs and unions.
final class RecursionDepthTests: XCTestCase {
  private let transport = TMemoryBufferTransport()

  private var protocols: [TProtocol] {
    return [TBinaryProtocol(on: transport), TCompactProtocol(on: transport),
            TJSONProtocol(on: transport)]
  }

  /// Writes structs that are nested in field 1, `depth` levels deep. Each is the only element of
  /// a list if `inLists` is set. The innermost one has the field `last`, unless that is nil.
  private func writeNested(_ depth: Int, inLists: Bool, last: Int32? = nil,
                           to proto: TProtocol) throws {
    try proto.writeStructBegin(name: "")
    if depth > 1 {
      try proto.writeFieldBegin(name: "", type: inLists ? .list : .struct, fieldID: 1)
      if inLists { try proto.writeListBegin(elementType: .struct, size: 1) }
      try writeNested(depth - 1, inLists: inLists, last: last, to: proto)
      if inLists { try proto.writeListEnd() }
      try proto.writeFieldEnd()
    } else if let id = last {
      try proto.writeFieldBegin(name: "", type: .struct, fieldID: id)
      try writeNested(20, inLists: false, to: proto)
      try proto.writeFieldEnd()
    }
    try proto.writeFieldStop()
    try proto.writeStructEnd()
  }

  /// Hands the protocols what they have written.
  private func turnAround() {
    transport.reset(readBuffer: transport.writeBuffer)
  }

  private func assertDepthLimit(_ expression: @autoclosure () throws -> Any, _ proto: TProtocol,
                                line: UInt = #line) {
    XCTAssertThrowsError(try expression(), "\(proto)", line: line) { error in
      guard case .depthLimit? = (error as? TProtocolError)?.error else {
        return XCTFail("\(proto): \(error)", line: line)
      }
    }
    XCTAssertEqual(proto.recursionDepth, 0, "\(proto)", line: line)
  }

  private func depth(of tree: RecTree) -> Int {
    return 1 + (tree.children.map { depth(of: $0) }.max() ?? 0)
  }

  func testStructsAreReadUpToTheLimit() throws {
    for proto in protocols {
      try writeNested(64, inLists: true, to: proto)
      turnAround()
      XCTAssertEqual(depth(of: try RecTree.read(from: proto)), 64, "\(proto)")
      XCTAssertEqual(proto.recursionDepth, 0, "\(proto)")

      try writeNested(65, inLists: true, to: proto)
      turnAround()
      assertDepthLimit(try RecTree.read(from: proto), proto)
    }
  }

  func testUnionsAreReadUpToTheLimit() throws {
    for proto in protocols {
      // A CoUnion always holds another union, so the innermost one lacks its value.
      try writeNested(64, inLists: false, to: proto)
      turnAround()
      XCTAssertThrowsError(try CoUnion.read(from: proto)) { error in
        XCTAssertTrue("\(error)".contains("Missing required value"), "\(proto): \(error)")
      }
      XCTAssertEqual(proto.recursionDepth, 0, "\(proto)")
    }
    for proto in protocols {
      try writeNested(65, inLists: false, to: proto)
      turnAround()
      assertDepthLimit(try CoUnion.read(from: proto), proto)
    }
  }

  func testSkippedStructsCountAsWell() throws {
    for proto in protocols {
      // An unknown field with 20 nested structs, in the innermost struct.
      try writeNested(44, inLists: true, last: 9, to: proto)
      turnAround()
      XCTAssertEqual(depth(of: try RecTree.read(from: proto)), 44, "\(proto)")

      try writeNested(45, inLists: true, last: 9, to: proto)
      turnAround()
      assertDepthLimit(try RecTree.read(from: proto), proto)
    }
  }

  func testDepthIsRightAfterAnErrorHalfWay() throws {
    for proto in [TBinaryProtocol(on: transport), TCompactProtocol(on: transport)] as [TProtocol] {
      transport.clear()
      try writeNested(64, inLists: true, to: proto)
      let data = transport.writeBuffer
      for _ in 0..<10 {
        transport.reset(readBuffer: data.dropLast(40))
        XCTAssertThrowsError(try RecTree.read(from: proto))
        XCTAssertEqual(proto.recursionDepth, 0, "\(proto)")
      }
      transport.reset(readBuffer: data)
      XCTAssertEqual(depth(of: try RecTree.read(from: proto)), 64, "\(proto)")
    }
  }

  func testStructsAreWrittenUpToTheLimit() throws {
    for proto in protocols {
      var tree = RecTree(children: [], item: 0)
      for _ in 1..<64 {
        tree = RecTree(children: [tree], item: 0)
      }
      XCTAssertNoThrow(try tree.write(to: proto), "\(proto)")
      XCTAssertEqual(proto.recursionDepth, 0, "\(proto)")
    }
    for proto in protocols {
      let tree = RecTree(children: [], item: 0)
      tree.children = [tree]
      assertDepthLimit(try tree.write(to: proto), proto)
      tree.children = []
    }
  }

  func testUnionsAndExceptionsCountWhenWritten() throws {
    for proto in protocols {
      for value in [TestUnion.int_field(val: 1), Xception(errorCode: 1, message: "")]
        as [TSerializable] {
        proto.recursionDepth = 63
        XCTAssertNoThrow(try value.write(to: proto), "\(proto)")
        proto.recursionDepth = 64
        XCTAssertThrowsError(try value.write(to: proto), "\(proto)")
        XCTAssertEqual(proto.recursionDepth, 64, "\(proto)")
      }
    }
  }

  func testLimitComesFromTheTransport() throws {
    transport.configuration.recursionLimit = 3
    for proto in protocols {
      try writeNested(3, inLists: true, to: proto)
      turnAround()
      XCTAssertNoThrow(try RecTree.read(from: proto), "\(proto)")
      try writeNested(4, inLists: true, to: proto)
      turnAround()
      assertDepthLimit(try RecTree.read(from: proto), proto)
    }
  }
}
