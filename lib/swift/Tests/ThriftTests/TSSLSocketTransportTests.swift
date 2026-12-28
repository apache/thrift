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

// The TLS transports are only available on Apple platforms.
#if !os(Linux)
import XCTest
import Foundation
import Security
@testable import Thrift

class TSSLSocketTransportTests: XCTestCase {
  /// Both transports that use TLS, on their way to `port` of this machine.
  private func transports(port: Int) throws -> [TStreamTransport] {
    return [try TSSLSocketTransport(hostname: "127.0.0.1", port: UInt16(port)),
            try XCTUnwrap(TCFSocketTransport(hostname: "127.0.0.1", port: port, secure: true))]
  }

  func testTakesNothingOlderThanTLS12() throws {
    let (listener, port) = try listenOnLoopback(AF_INET)
    defer { close(listener) }
    for transport in try transports(port: port) {
      let context = try XCTUnwrap(transport.output?.property(forKey: .SSLContext))
      var version = SSLProtocol.sslProtocolUnknown
      XCTAssertEqual(SSLGetProtocolVersionMin(context as! SSLContext, &version), errSecSuccess)
      XCTAssertEqual(version, .tlsProtocol12)
    }
  }

  func testThrowsWhenNothingListens() throws {
    let (listener, port) = try listenOnLoopback(AF_INET)
    close(listener)
    for transport in try transports(port: port) {
      XCTAssertThrowsError(try transport.write(data: Data("hello".utf8)))
    }
    let transport: TTransport = try TSSLSocketTransport(hostname: "127.0.0.1", port: UInt16(port))
    XCTAssertThrowsError(try transport.write(data: Data("hello".utf8)))
    XCTAssertFalse(try transport.isOpen())
  }

  func testSendsNothingInPlainText() throws {
    let (listener, port) = try listenOnLoopback(AF_INET)
    defer { close(listener) }
    for transport in try transports(port: port) {
      let received = expectation(description: "received")
      var first = [UInt8](repeating: 0, count: 256)
      var count = 0
      DispatchQueue.global().async {
        let connection = accept(listener, nil, nil)
        count = recv(connection, &first, first.count, 0)
        // Not an answer that TLS knows.
        _ = send(connection, [UInt8]("hello".utf8), 5, 0)
        close(connection)
        received.fulfill()
      }

      XCTAssertThrowsError(try transport.write(data: Data("hello".utf8)))
      wait(for: [received], timeout: 5)
      XCTAssertGreaterThan(count, 0)
      XCTAssertEqual(first[0], 0x16, "expected a TLS handshake")
    }
  }
}
#endif
