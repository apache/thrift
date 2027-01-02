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

class TMemoryBufferTransportTests: XCTestCase {
  func testResetReadsTheNewBufferFromTheStart() throws {
    let transport = TMemoryBufferTransport(readBuffer: Data([1, 2, 3]))
    XCTAssertEqual(try transport.readAll(size: 2), Data([1, 2]))

    transport.reset(readBuffer: Data([4, 5, 6]))
    XCTAssertEqual(try transport.readAll(size: 3), Data([4, 5, 6]))
  }

  func testReadsASliceOfALargerBuffer() throws {
    let slice = Data([9, 9, 9, 1, 2, 3]).dropFirst(3)
    let transport = TMemoryBufferTransport(readBuffer: slice)
    XCTAssertEqual(try transport.readAll(size: 1), Data([1]))
    XCTAssertEqual(try transport.readAll(size: 2), Data([2, 3]))
    XCTAssertEqual(transport.bytesRemainingInBuffer, 0)

    transport.reset(readBuffer: slice.dropFirst())
    XCTAssertEqual(try transport.readAll(size: 2), Data([2, 3]))
  }

  func testInitWithABufferKeepsTheFlushHandler() throws {
    var flushed = Data()
    let transport = TMemoryBufferTransport(readBuffer: Data([1])) { flushed = $1 }
    try transport.write(data: Data([2]))
    try transport.flush()
    XCTAssertEqual(flushed, Data([2]))
  }

  func testClearForgetsTheReadPosition() throws {
    let transport = TMemoryBufferTransport(readBuffer: Data([1, 2, 3]))
    XCTAssertEqual(try transport.readAll(size: 3), Data([1, 2, 3]))

    transport.clear()
    XCTAssertEqual(transport.bytesRemainingInBuffer, 0)
  }
}
