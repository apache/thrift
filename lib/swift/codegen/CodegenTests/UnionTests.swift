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
import Gen_codegen_CodegenTest
import Thrift
import XCTest

/// Unions in data from a peer whose IDL has more members.
final class UnionTests: XCTestCase {
  private func read<T: TStruct>(_ type: T.Type, _ bytes: [UInt8]) throws -> T {
    return try T.read(from: TBinaryProtocol(on: TMemoryBufferTransport(readBuffer: Data(bytes))))
  }

  /// A field of type i32 with the value 5
  private func field(_ id: UInt8) -> [UInt8] { return [0x08, 0, id, 0, 0, 0, 5] }

  /// A field of type struct
  private func field(_ id: UInt8, _ content: [UInt8]) -> [UInt8] {
    return [0x0c, 0, id] + content + [0]
  }

  func testOptionalFieldWithAnUnknownMemberIsNil() throws {
    for union in [field(9), [], field(3, field(9))] {
      let drawing = try read(Drawing.self, field(1, union) + field(2) + [0])
      XCTAssertNil(drawing.Shape)
      XCTAssertEqual(drawing.number, 5)
    }
  }

  func testOptionalFieldWithAnUnknownMemberDoesNotTakeTheDefaultValue() throws {
    XCTAssertEqual(try read(ShadowingDefaults.self, [0]).Value, .number(val: 1))
    XCTAssertNil(try read(ShadowingDefaults.self, field(2, field(9)) + [0]).Value)
  }

  func testKnownMemberNextToAnUnknownOne() throws {
    let drawing = try read(Drawing.self, field(1, field(9) + field(2)) + field(2) + [0])
    XCTAssertEqual(drawing.Shape, .radius(val: 5))
    let nested = try read(Drawing.self, field(1, field(3, field(1))) + [0])
    XCTAssertEqual(nested.Shape, .nested(val: .side(val: 5)))
  }

  func testRequiredFieldNeedsAKnownMember() {
    XCTAssertThrowsError(try read(Frame.self, field(1, field(9)) + [0])) { error in
      guard case .invalidData? = (error as? TProtocolError)?.error else {
        return XCTFail("\(error)")
      }
    }
  }

  func testNestedUnionsAreReadUpToTheLimitForStructs() throws {
    /// A drawing with `count` shapes, each inside of the one before
    func drawing(shapes count: Int) -> [UInt8] {
      return field(1, (1..<count).reduce(field(1)) { shape, _ in field(3, shape) }) + [0]
    }
    XCTAssertNotNil(try read(Drawing.self, drawing(shapes: 63)).Shape)
    XCTAssertThrowsError(try read(Drawing.self, drawing(shapes: 64))) { error in
      guard case .depthLimit? = (error as? TProtocolError)?.error else {
        return XCTFail("\(error)")
      }
    }
  }

  func testMembersWithTheSameValueHashDifferently() {
    XCTAssertNotEqual(Shape.side(val: 1).hashValue, Shape.radius(val: 1).hashValue)
  }
}
