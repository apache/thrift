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
import XCTest
@testable import Thrift

/// Tests TFileHandleTransport against the other end of a TCP connection, which
/// is what TSocketServer uses it for.
class TFileHandleTransportTests: XCTestCase {
  var transport: TFileHandleTransport!
  var peer: Int32 = -1

  override func setUpWithError() throws {
    let (listener, port) = try listenOnLoopback(AF_INET)
    defer { close(listener) }
    peer = connectToLoopback(port: port)
    transport = TFileHandleTransport(
      fileHandle: FileHandle(fileDescriptor: accept(listener, nil, nil), closeOnDealloc: true))
  }

  override func tearDown() {
    transport = nil
    if peer >= 0 {
      close(peer)
    }
  }

  func testReadsUpToTheEndOfTheConnection() throws {
    XCTAssertEqual(write(peer, [1, 2, 3, 4, 5] as [UInt8], 5), 5)
    XCTAssertEqual(try transport.read(size: 3), Data([1, 2, 3]))
    close(peer)
    peer = -1
    XCTAssertEqual(try transport.read(size: 3), Data([4, 5]))
    XCTAssertEqual(try transport.read(size: 3), Data())
    XCTAssertThrowsError(try transport.readAll(size: 3)) { assertCode(of: $0, is: .endOfFile) }
  }

  func testReadThrowsWhenThePeerResetsTheConnection() throws {
    XCTAssertEqual(write(peer, [1] as [UInt8], 1), 1)
    XCTAssertEqual(try transport.read(size: 1), Data([1]))
    resetConnection(peer)
    peer = -1
    XCTAssertThrowsError(try transport.read(size: 1)) { assertCode(of: $0, is: .notOpen) }
  }

  func testWriteThrowsOnceThePeerHasClosed() throws {
    let signals = BrokenPipeSignals()
    defer { signals.stopCounting() }
    resetConnection(peer)
    peer = -1
    // The reset takes a moment to arrive, and the first write may only learn of it.
    var event = pollfd(fd: transport.inputFileHandle.fileDescriptor, events: Int16(POLLIN),
                       revents: 0)
    XCTAssertEqual(poll(&event, 1, 5000), 1)
    _ = try? transport.write(data: Data([1]))
    XCTAssertThrowsError(try transport.write(data: Data([1]))) { assertCode(of: $0, is: .notOpen) }
    XCTAssertEqual(signals.count, 0, "the process got SIGPIPE")
  }

  func testReadThrowsOnceATimeoutOfTheSocketHasPassed() throws {
    TSocketTransport.setTimeout(0.05, on: transport.inputFileHandle.fileDescriptor)
    XCTAssertThrowsError(try transport.read(size: 1)) { assertCode(of: $0, is: .timedOut) }
  }

  func testReadGoesOnAfterASignal() throws {
    let signals = SignalSender(to: pthread_self())
    defer { signals.stop() }
    let peer = self.peer
    DispatchQueue.global().asyncAfter(deadline: .now() + 0.2) {
      _ = write(peer, [1, 2, 3] as [UInt8], 3)
    }
    XCTAssertEqual(try transport.read(size: 3), Data([1, 2, 3]))
  }

  func testConfigurationCanBeSet() {
    XCTAssertEqual(transport.configuration.maxMessageSize, TConfiguration.defaultMaxMessageSize)
    transport.configuration.maxMessageSize = 5
    XCTAssertEqual(TBinaryProtocol(on: transport).transport.configuration.maxMessageSize, 5)
  }

  func testNullDevice() throws {
    let transport = TFileHandleTransport(fileHandle: .nullDevice)
    try transport.write(data: Data([1, 2, 3]))
    XCTAssertEqual(try transport.read(size: 1), Data())
  }

  func testReadsAndWritesFilesAndPipes() throws {
    let pipe = Pipe()
    let ends = TFileHandleTransport(inputFileHandle: pipe.fileHandleForReading,
                                    outputFileHandle: pipe.fileHandleForWriting)
    try ends.write(data: Data([1, 2, 3]))
    XCTAssertEqual(try ends.read(size: 3), Data([1, 2, 3]))

    let path = NSTemporaryDirectory() + "TFileHandleTransportTests-\(UUID().uuidString)"
    XCTAssertTrue(FileManager.default.createFile(atPath: path, contents: nil))
    defer { try? FileManager.default.removeItem(atPath: path) }
    let file = try FileHandle(forUpdating: URL(fileURLWithPath: path))
    try TFileHandleTransport(fileHandle: file).write(data: Data([4, 5, 6]))
    file.seek(toFileOffset: 0)
    XCTAssertEqual(try TFileHandleTransport(fileHandle: file).read(size: 10), Data([4, 5, 6]))
    file.seek(toFileOffset: 0)
    // Others can read from the same handle, so a transport takes no more than it was asked for.
    XCTAssertEqual(try TFileHandleTransport(fileHandle: file).read(size: 1), Data([4]))
    XCTAssertEqual(try TFileHandleTransport(fileHandle: file).read(size: 10), Data([5, 6]))
  }
}
