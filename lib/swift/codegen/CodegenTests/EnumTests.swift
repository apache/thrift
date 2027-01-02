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

final class EnumTests: XCTestCase {
  func testEnumWithoutValuesKeepsTheNumber() throws {
    XCTAssertEqual(NoValues().rawValue, 0)
    // Field 1 with the value 5
    let bytes = Data([0x08, 0, 1, 0, 0, 0, 5, 0])
    let input = TBinaryProtocol(on: TMemoryBufferTransport(readBuffer: bytes))
    XCTAssertEqual(try EnumFields.read(from: input).noValue.rawValue, 5)
  }

  func testFieldThatTheDataLeavesOutIsZeroAsInCpp() throws {
    let input = TBinaryProtocol(on: TMemoryBufferTransport(readBuffer: Data([0])))
    XCTAssertEqual(try EnumFields.read(from: input).zeroLast, .zero)
  }

  func testValuesWithTheSameNumberAreEqual() throws {
    XCTAssertEqual(Level.low, .minor)
    XCTAssertEqual(Level(rawValue: 1), .minor)
    XCTAssertEqual(Level.minor.rawValue, 1)
    XCTAssertNotEqual(Level.minor, .high)
    XCTAssertEqual(MINOR_LEVEL, .low)
    XCTAssertEqual(LEVELS[.low], "minor")

    let transport = TMemoryBufferTransport()
    try LEVELS.write(to: TBinaryProtocol(on: transport))
    transport.reset(readBuffer: transport.writeBuffer)
    XCTAssertEqual(try TMap<Level, String>.read(from: TBinaryProtocol(on: transport)), LEVELS)
  }

  func testDefaultValueCalledNoneIsNotNil() throws {
    let nothing = TBinaryProtocol(on: TMemoryBufferTransport(readBuffer: Data([0])))
    for party in [Party(), QUIET_PARTY, Weekend().party, try Party.read(from: nothing)] {
      XCTAssertEqual(party.Noise?.rawValue, 2)
      XCTAssertEqual(party.later.map { $0.rawValue }, [2])
      XCTAssertEqual(party.level, .low)
    }
  }
}
