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
@testable import Thrift

class TApplicationErrorTests: XCTestCase {
  /// The numbers are part of the protocol: every language has the same ones.
  func testHasTheErrorCodesOfTheOtherLanguages() throws {
    let codes: [(Int, TApplicationError.Code)] = [
      (0, .unknown), (1, .unknownMethod(methodName: nil)), (2, .invalidMessageType),
      (3, .wrongMethodName(methodName: nil)), (4, .badSequenceId),
      (5, .missingResult(methodName: nil)), (6, .internalError), (7, .protocolError),
      (8, .invalidTransform), (9, .invalidProtocol), (10, .unsupportedClientType)
    ]
    for (number, code) in codes {
      XCTAssertEqual(code.thriftErrorCode, number)
      XCTAssertEqual("\(TApplicationError.Code(thriftErrorCode: number))", "\(code)")

      let transport = TMemoryBufferTransport { $0.reset(readBuffer: $1) }
      let proto = TBinaryProtocol(on: transport)
      try TApplicationError(error: code, message: "reason").write(to: proto)
      try transport.flush()
      let error = try TApplicationError.read(from: proto)
      XCTAssertEqual("\(error.error)", "\(code)")
      XCTAssertEqual(error.message, "reason")
    }
  }
}
