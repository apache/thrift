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

/// Reading of TList, TSet and TMap.
class TContainerTests: XCTestCase {
  let transport = TMemoryBufferTransport(flushHandler: { $0.reset(readBuffer: $1) })
  lazy var proto = TBinaryProtocol(on: transport)

  /// NaNs with different bits
  private let nans = [Double.nan, -Double.nan, Double(nan: 1, signaling: false)]

  func testSetKeepsOneNaN() throws {
    // As in the other languages. A NaN does not equal itself, so a Set would keep all of them.
    try TList<Double>(nans + [1, -0.0, 0, 1]).write(to: proto)
    try transport.flush()
    let set = try TSet<Double>.read(from: proto)
    XCTAssertEqual(set.count, 3)
    XCTAssertEqual(set.filter { $0.isNaN }.count, 1)
  }

  func testMapKeepsTheLastValueOfNaN() throws {
    try proto.writeMapBegin(keyType: .double, valueType: .i32, size: 4)
    for (key, value) in zip(nans + [1], Int32(1)...) {
      try proto.write(key)
      try proto.write(value)
    }
    try transport.flush()
    let map = try TMap<Double, Int32>.read(from: proto)
    XCTAssertEqual(map.count, 2)
    XCTAssertEqual(map.first { $0.key.isNaN }?.value, 3)
    XCTAssertEqual(map[1], 4)
  }

  func testElementsThatHoldNaN() throws {
    let elements: [TList<Double>] = [[1, .nan], [1, .nan], [2, .nan], [1], [1]]
    try proto.writeSetBegin(elementType: .list, size: Int32(elements.count))
    for element in elements {
      try element.write(to: proto)
    }
    try transport.flush()
    XCTAssertEqual(try TSet<TList<Double>>.read(from: proto).count, 3)
  }

  func testElementsAreNotComparedWithThemselves() throws {
    // At every level of nested sets and maps, that would take as long as to read the element.
    for proto in [proto, TCompactProtocol(on: transport), TJSONProtocol(on: transport)]
      as [TProtocol] {
        let set: TSet<TSet<Element>> = [[Element(number: 1)], [Element(number: 2)]]
        let map: TMap<Element, Int32> = [Element(number: 1): 1, Element(number: 2): 2]
        try set.write(to: proto)
        try map.write(to: proto)
        try transport.flush()
        Element.comparisons = 0
        let sets = try TSet<TSet<Element>>.read(from: proto)
        let maps = try TMap<Element, Int32>.read(from: proto)
        XCTAssertEqual(Element.comparisons, 0, "\(proto)")
        XCTAssertEqual(sets, set, "\(proto)")
        XCTAssertEqual(maps, map, "\(proto)")
    }
  }

  func testNaNsAreReadInLinearTime() throws {
    let count: Int32 = 100_000
    let nan = withUnsafeBytes(of: Double.nan.bitPattern.bigEndian) { Data($0) }
    try proto.writeSetBegin(elementType: .double, size: count)
    for _ in 0..<count {
      try transport.write(data: nan)
    }
    try transport.flush()
    let start = Date()
    _ = try TSet<Double>.read(from: proto)
    XCTAssertLessThan(Date().timeIntervalSince(start), 10)
  }

  func testReadKeepsOneOfTheSetsAndMapsWithANaN() throws {
    let transport = TMemoryBufferTransport()
    let proto = TBinaryProtocol(on: transport)
    try proto.writeSetBegin(elementType: .set, size: 3)
    for _ in 0..<3 {
      try TSet<Double>([.nan, 1]).write(to: proto)
    }
    try proto.writeSetBegin(elementType: .map, size: 3)
    for _ in 0..<3 {
      try TMap<Int32, Double>([1: .nan]).write(to: proto)
    }
    transport.reset(readBuffer: transport.writeBuffer)
    XCTAssertEqual(try TSet<TSet<Double>>.read(from: proto).count, 1)
    XCTAssertEqual(try TSet<TMap<Int32, Double>>.read(from: proto).count, 1)
  }
}

/// Knows how often two elements with the same number were compared.
private struct Element: TSerializable, Hashable {
  static var comparisons = 0
  static let thriftType = TType.i32
  let number: Int32

  init(number: Int32) {
    self.number = number
  }

  static func read(from proto: TProtocol) throws -> Element {
    return Element(number: try proto.read())
  }

  func write(to proto: TProtocol) throws {
    try proto.write(number)
  }

  static func == (lhs: Element, rhs: Element) -> Bool {
    comparisons += lhs.number == rhs.number ? 1 : 0
    return lhs.number == rhs.number
  }
}
