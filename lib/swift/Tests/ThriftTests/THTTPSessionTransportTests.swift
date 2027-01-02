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

#if os(Linux)
import Glibc
#else
import Darwin
#endif

import Foundation
#if canImport(FoundationNetworking)
import FoundationNetworking
#endif
import XCTest
@testable import Thrift

/// Reads an HTTP request with a Content-Length to its end.
private func readRequest(from client: Int32) {
  var request = ""
  var buffer = [UInt8](repeating: 0, count: 4096)
  while true {
    let parts = request.components(separatedBy: "\r\n\r\n")
    let length = parts[0].lowercased().components(separatedBy: "content-length: ").last!
    if parts.count > 1 && parts[1].utf8.count >= Int(length.prefix { $0.isNumber }) ?? 0 {
      return
    }
    let count = read(client, &buffer, buffer.count)
    if count <= 0 {
      return
    }
    request += String(decoding: buffer[0..<count], as: UTF8.self)
  }
}

/// Tests THTTPSessionTransport against an HTTP server in this process.
class THTTPSessionTransportTests: XCTestCase {
  private struct Refused: Error { }

  private var listener: Int32 = -1

  override func tearDown() {
    if listener >= 0 {
      shutdown(listener, Int32(SHUT_RDWR))
      close(listener)
      listener = -1
    }
  }

  /// Returns a transport to a server that gives `responses`, one for each connection, and closes
  /// the connection then.
  private func connect(to responses: [String], timeout: TimeInterval = 5)
    throws -> THTTPSessionTransport {
      let (listener, port) = try listenOnLoopback(AF_INET)
      self.listener = listener
      Thread.detachNewThread {
        for response in responses {
          let client = accept(listener, nil, nil)
          readRequest(from: client)
          _ = Array(response.utf8).withUnsafeBytes { write(client, $0.baseAddress, $0.count) }
          close(client)
        }
      }
      return newTransport(port: port, timeout: timeout)
  }

  private func newTransport(port: Int, timeout: TimeInterval = 5) -> THTTPSessionTransport {
    let configuration = URLSessionConfiguration.ephemeral
    configuration.timeoutIntervalForRequest = timeout
    let url = URL(string: "http://127.0.0.1:\(port)/")!
    return THTTPSessionTransport.Factory(session: URLSession(configuration: configuration),
                                         url: url).newTransport()
  }

  private func ok(_ body: String) -> String {
    return "HTTP/1.1 200 OK\r\nConnection: close\r\n"
      + "Content-Length: \(body.utf8.count)\r\n\r\n\(body)"
  }

  func testReadsTheResponse() throws {
    let transport = try connect(to: [ok("abcdef"), ok("gh")])
    try transport.write(data: Data("request".utf8))
    try transport.flush()
    XCTAssertEqual(try transport.readAll(size: 4), Data("abcd".utf8))
    try transport.flush()
    XCTAssertEqual(try transport.readAll(size: 2), Data("gh".utf8))
    XCTAssertThrowsError(try transport.readAll(size: 1)) { assertCode(of: $0, is: .endOfFile) }
    XCTAssertThrowsError(try transport.read(size: -1)) { assertCode(of: $0, is: .negativeSize) }
  }

  func testResponseValidateChecksEveryResponse() throws {
    let transport = try connect(to: [ok("abc"), "HTTP/1.1 500 No\r\nConnection: close\r\n\r\n"])
    var checked = [Int?]()
    transport.factory.responseValidate = { response, _ in
      checked.append(response?.statusCode)
      if response?.statusCode == 200 {
        throw Refused()
      }
    }
    XCTAssertThrowsError(try transport.flush()) { XCTAssertTrue($0 is Refused, "\($0)") }
    XCTAssertEqual(try transport.read(size: 1), Data(), "a refused response must not be read")
    XCTAssertThrowsError(try transport.flush()) {
      guard case .invalidStatus(500)? = ($0 as? THTTPTransportError)?.error else {
        return XCTFail("\($0)")
      }
    }
    XCTAssertEqual(checked, [200, 500])
  }

  func testLimitsTheSizeOfTheResponse() throws {
    let transport = try connect(to: [ok("abcde"), ok("abcdef")])
    transport.configuration.maxMessageSize = 5
    try transport.flush()
    XCTAssertEqual(try transport.readAll(size: 5), Data("abcde".utf8))
    XCTAssertThrowsError(try transport.flush()) {
      assertCode(of: $0, is: .sizeLimit(limit: 5, got: 6))
    }
    XCTAssertEqual(try transport.read(size: 1), Data())
  }

  func testStopsReadingAResponseThatIsTooLarge() throws {
    try stopsReading(header: "Content-Length: \(1 << 30)\r\n")
  }

  #if !os(Linux)
  // On Linux, URLSession does not tell how much of such a response has arrived.
  func testStopsReadingATooLargeResponseOfUnknownSize() throws {
    try stopsReading(header: "")
  }
  #endif

  /// Lets a server send up to 1 GiB in 5 seconds, as long as the client reads it.
  private func stopsReading(header: String) throws {
    let (listener, port) = try listenOnLoopback(AF_INET)
    self.listener = listener
    Thread.detachNewThread {
      let server = TSocketTransport(socketDescriptor: accept(listener, nil, nil))
      readRequest(from: server.socketDescriptor)
      do {
        let start = "HTTP/1.1 200 OK\r\nConnection: close\r\n\(header)\r\n"
        try server.write(data: Data(start.utf8))
        for _ in 0..<1024 {
          try server.write(data: Data(count: 1 << 20))
          usleep(5_000)
        }
      } catch {
        // The client has ended the connection.
      }
    }
    let transport = newTransport(port: port)
    transport.configuration.maxMessageSize = 1 << 20
    let before = peakMemory()
    XCTAssertThrowsError(try transport.flush()) {
      assertCode(of: $0, is: .sizeLimit(limit: 1 << 20, got: 0))
    }
    XCTAssertLessThan(peakMemory() - before, 500 << 20)
  }

  func testThrowsTheReasonOfAFailure() throws {
    // The first response is cut short, and nothing listens for the second request.
    let transport = try connect(to: ["HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\nabc"])
    for _ in 0..<2 {
      XCTAssertThrowsError(try transport.flush()) {
        assertCode(of: $0, is: .unknown)
        XCTAssertFalse(($0 as? TTransportError)?.message?.isEmpty ?? true)
      }
      tearDown()
    }
  }

  func testThrowsTimedOutWithoutAResponse() throws {
    let (listener, port) = try listenOnLoopback(AF_INET)
    self.listener = listener
    XCTAssertThrowsError(try newTransport(port: port, timeout: 1).flush()) {
      assertCode(of: $0, is: .timedOut)
    }
  }

  func testForgetsTheResponseBeforeAFailure() throws {
    let transport = try connect(to: [ok("abc")])
    try transport.flush()
    tearDown()
    XCTAssertThrowsError(try transport.flush())
    XCTAssertEqual(try transport.read(size: 3), Data())
  }
}
