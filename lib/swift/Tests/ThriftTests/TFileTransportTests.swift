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

class TFileTransportTests: XCTestCase {
  private var path = ""

  override func setUp() {
    super.setUp()
    path = NSTemporaryDirectory() + "TFileTransportTests-\(UUID().uuidString)"
    XCTAssertTrue(FileManager.default.createFile(atPath: path, contents: nil))
  }

  override func tearDown() {
    try? FileManager.default.removeItem(atPath: path)
    super.tearDown()
  }

  func testWriteThenRead() throws {
    let payload = Data((0..<200).map { UInt8($0) })

    let writer = try TFileTransport(filename: path)
    try writer.write(data: payload)
    try writer.flush()

    let reader = try TFileTransport(filename: path)
    XCTAssertEqual(try reader.readAll(size: payload.count), payload)
    XCTAssertThrowsError(try reader.read(size: 1), "reading past the end of the file must throw")
  }

  func testReadReturnsWhatIsAvailable() throws {
    let writer = try TFileTransport(filename: path)
    try writer.write(data: Data([1, 2, 3]))
    try writer.flush()

    let reader = try TFileTransport(filename: path)
    XCTAssertEqual(try reader.read(size: 10), Data([1, 2, 3]))
  }

  func testOpeningAMissingFileThrows() {
    try? FileManager.default.removeItem(atPath: path)
    XCTAssertThrowsError(try TFileTransport(filename: path))
  }
}
