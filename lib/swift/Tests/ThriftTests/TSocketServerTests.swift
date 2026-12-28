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

import XCTest
import Foundation
@testable import Thrift

/// Works like the processors that the compiler generates. "echo" returns its
/// argument, "slow" does so after 0.3 seconds, "fail" throws an error that the
/// service does not declare, and any other name is an unknown method.
private class EchoProcessor: TProcessor {
  struct HandlerError: Error { }

  func process(on inProtocol: TProtocol, outProtocol: TProtocol) throws {
    let (name, _, sequenceID) = try inProtocol.readMessageBegin()
    var argument = ""
    while case let (_, type, id) = try inProtocol.readFieldBegin(), type != .stop {
      if id == 1 {
        argument = try inProtocol.read()
      } else {
        try inProtocol.skip(type: type)
      }
      try inProtocol.readFieldEnd()
    }
    try inProtocol.readMessageEnd()

    switch name {
    case "echo", "slow":
      if name == "slow" {
        usleep(300_000)
      }
      try outProtocol.writeMessageBegin(name: name, type: .reply, sequenceID: sequenceID)
      try outProtocol.writeFieldValue(argument, name: "success", type: .string, id: 0)
      try outProtocol.writeFieldStop()
      try outProtocol.writeMessageEnd()
    case "fail":
      throw HandlerError()
    default:
      let error = TApplicationError(error: .unknownMethod(methodName: name))
      try outProtocol.writeException(messageName: name, sequenceID: sequenceID, ex: error)
    }
    try outProtocol.transport.flush()
  }
}

/// A client whose calls end after 5 seconds at the latest.
private class Client {
  let transport: TSocketTransport
  let proto: TBinaryProtocol

  convenience init(port: Int) throws {
    try self.init(TSocketTransport(hostname: "127.0.0.1", port: port, connectTimeout: 5))
  }

  init(_ transport: TSocketTransport) {
    self.transport = transport
    transport.timeout = 5
    proto = TBinaryProtocol(on: transport)
  }

  func send(_ name: String, _ argument: String, sequenceID: Int32 = 0) throws {
    try proto.writeMessageBegin(name: name, type: .call, sequenceID: sequenceID)
    try proto.writeFieldValue(argument, name: "argument", type: .string, id: 1)
    try proto.writeFieldStop()
    try proto.writeMessageEnd()
  }

  func echo(_ argument: String) throws -> String {
    try send("echo", argument)
    return try receive()
  }

  func receive(_ name: String = "echo") throws -> String {
    try proto.readResultMessageBegin(name: name, sequenceID: 0)
    _ = try proto.readFieldBegin()
    let result: String = try proto.read()
    _ = try proto.readFieldBegin()
    return result
  }
}

/// Sets the number of descriptors that the process may have, and returns the former one.
private func limitDescriptors(to number: rlim_t) -> rlim_t {
  #if os(Linux)
  let resource = __rlimit_resource_t(RLIMIT_NOFILE.rawValue)
  #else
  let resource = RLIMIT_NOFILE
  #endif
  var limit = rlimit()
  getrlimit(resource, &limit)
  let former = limit.rlim_cur
  limit.rlim_cur = number
  setrlimit(resource, &limit)
  return former
}

/// Runs `body` while the process can open no more than `number` descriptors.
func withFreeDescriptors<T>(_ number: Int, _ body: () throws -> T) rethrows -> T {
  let limit = limitDescriptors(to: rlim_t(openDescriptors() + 40))
  var files = [Int32]()
  repeat {
    files.append(dup(0))
  } while files.last! >= 0
  files.removeLast()
  files.suffix(number).forEach { close($0) }
  files.removeLast(number)
  defer {
    files.forEach { close($0) }
    _ = limitDescriptors(to: limit)
  }
  return try body()
}

/// The processor time that the process has used so far, in seconds.
private func processorTime() -> Double {
  return Double(clock()) / Double(CLOCKS_PER_SEC)
}

/// Returns what `body` writes to the standard output.
private func standardOutput(of body: () -> Void) throws -> String {
  let path = NSTemporaryDirectory() + "TSocketServerTests-\(UUID().uuidString)"
  defer { unlink(path) }
  let file = open(path, O_RDWR | O_CREAT, 0o600)
  fflush(stdout)
  let former = dup(1)
  dup2(file, 1)
  close(file)
  body()
  fflush(stdout)
  dup2(former, 1)
  close(former)
  return try String(contentsOfFile: path, encoding: .utf8)
}

#if os(Linux)
private func autoreleasepool(_ body: () throws -> Void) rethrows {
  try body()
}
#endif

/// Waits until `condition` is true, for 5 seconds at the most.
private func eventually(_ condition: () -> Bool) -> Bool {
  for _ in 0..<500 {
    if condition() {
      return true
    }
    usleep(10_000)
  }
  return false
}

/// Closes the descriptor itself, unlike a TFileHandleTransport. Something else has its number at
/// once.
private class OwningTransport: TSocketTransport {
  private static let lock = NSLock()
  private static var number: Int32 = -1

  static var reusedNumber: Int32 {
    get { return lock.withLock { number } }
    set { lock.withLock { number = newValue } }
  }

  override func close() {
    let number = socketDescriptor
    super.close()
    if number >= 0 {
      Self.reusedNumber = dup2(0, number)
    }
  }
}

private class OwningServer: TSocketServer<TBinaryProtocol, TBinaryProtocol, EchoProcessor> {
  override func createTransport(fileHandle: FileHandle) -> TTransport {
    return TFramedTransport(transport: OwningTransport(socketDescriptor: fileHandle.fileDescriptor))
  }
}

/// Reads something from a client before it serves it, for example a version.
private class GreetingServer: OwningServer {
  override func createTransport(fileHandle: FileHandle) -> TTransport {
    let transport = super.createTransport(fileHandle: fileHandle)
    _ = try? transport.readAll(size: 4)
    return transport
  }
}

/// Passes an error on after 0.5 seconds, like a processor that writes a log first.
private class SlowToFailProcessor: TProcessor {
  func process(on inProtocol: TProtocol, outProtocol: TProtocol) throws {
    do {
      try EchoProcessor().process(on: inProtocol, outProtocol: outProtocol)
    } catch {
      usleep(500_000)
      throw error
    }
  }
}

#if canImport(ObjectiveC)
/// An object that tells when it is freed.
private final class Autoreleased {
  static let isFreed = DispatchSemaphore(value: 0)

  deinit {
    Autoreleased.isFreed.signal()
  }
}

/// Leaves an object to the autorelease pool in each call, as many functions of Cocoa do.
private class AutoreleasingProcessor: TProcessor {
  func process(on inProtocol: TProtocol, outProtocol: TProtocol) throws {
    _ = Unmanaged.passRetained(Autoreleased()).autorelease()
    try EchoProcessor().process(on: inProtocol, outProtocol: outProtocol)
  }
}
#endif

private class SocketServer: TSocketServer<TBinaryProtocol, TBinaryProtocol, SlowToFailProcessor> {
  private let lock = NSLock()
  private var accepted = [Int32]()

  var descriptors: [Int32] {
    return lock.withLock { accepted }
  }

  override func createTransport(fileHandle: FileHandle) -> TTransport {
    lock.withLock { accepted.append(fileHandle.fileDescriptor) }
    return TSocketTransport(socketDescriptor: fileHandle.fileDescriptor)
  }
}

/// Runs a server and its clients in this process. Every test has a time limit.
class TSocketServerTests: XCTestCase {
  private typealias Server = TSocketServer<TBinaryProtocol, TBinaryProtocol, EchoProcessor>

  private var servers = [Server]()

  override func tearDown() {
    servers.forEach { $0.stop() }
    servers = []
  }

  private func startServer(port: Int = 0, configuration: TConfiguration = TConfiguration(),
                           clientTimeout: TimeInterval = 0) throws -> (Server, port: Int) {
    let server = try Server(port: port, inProtocol: TBinaryProtocol.self,
                            outProtocol: TBinaryProtocol.self, processor: EchoProcessor(),
                            configuration: configuration, clientTimeout: clientTimeout)
    servers.append(server)
    return (server, localPort(of: server.socketFileHandle.fileDescriptor))
  }

  private func startServer(path: String) throws {
    servers.append(try Server(path: path, inProtocol: TBinaryProtocol.self,
                              outProtocol: TBinaryProtocol.self, processor: EchoProcessor()))
  }

  /// Runs `clients` on another thread and fails the test if they take more than
  /// `limit` seconds.
  private func run(limit: TimeInterval = 20, clients: @escaping () throws -> Void) {
    let finished = expectation(description: "clients finished")
    Thread.detachNewThread {
      do {
        try clients()
      } catch {
        XCTFail("\(error)")
      }
      finished.fulfill()
    }
    wait(for: [finished], timeout: limit)
  }

  func testThrowsForAPortThatItCannotUse() throws {
    let (_, used) = try startServer()
    let before = openDescriptors()
    for port in [used, used + 65536, used - 65536, 65536, -1, Int.max] {
      for _ in 0..<10 {
        XCTAssertThrowsError(try startServer(port: port), "\(port)") {
          assertCode(of: $0, is: .notOpen)
        }
      }
    }
    XCTAssertLessThan(openDescriptors(), before + 10)
  }

  func testStopEndsConnectionsAndFreesThePort() throws {
    let (server, port) = try startServer()
    run {
      let client = try Client(port: port)
      XCTAssertEqual(try client.echo("a"), "a")
      server.stop()
      XCTAssertEqual(try client.transport.read(size: 1), Data(), "expected the end of the stream")
      XCTAssertThrowsError(try Client(port: port)) { assertCode(of: $0, is: .notOpen) }

      let (_, samePort) = try self.startServer(port: port)
      XCTAssertEqual(samePort, port)
      XCTAssertEqual(try Client(port: port).echo("b"), "b")
    }
  }

  func testThePortIsFreeForEveryoneWhoStopsTheServer() throws {
    let (server, port) = try startServer()
    run {
      // The server has no descriptor for this client. It makes a pause before it tries again, and
      // stop() has to wait for that.
      let waiting = withFreeDescriptors(1) { () -> Int32 in
        defer { usleep(200_000) }
        return connectToLoopback(port: port)
      }
      defer { close(waiting) }
      Thread.detachNewThread { server.stop() }
      usleep(20_000)
      server.stop()
      XCTAssertNoThrow(try self.startServer(port: port))
    }
  }

  func testLeavesADescriptorAloneThatTheTransportHasClosed() throws {
    let servers = try [
      OwningServer(port: 0, inProtocol: TBinaryProtocol.self, outProtocol: TBinaryProtocol.self,
                   processor: EchoProcessor()),
      GreetingServer(port: 0, inProtocol: TBinaryProtocol.self, outProtocol: TBinaryProtocol.self,
                     processor: EchoProcessor())
    ]
    defer { servers.forEach { $0.stop() } }
    for server in servers {
      let port = localPort(of: server.socketFileHandle.fileDescriptor)
      OwningTransport.reusedNumber = -1
      run {
        close(connectToLoopback(port: port))
        XCTAssertTrue(eventually { OwningTransport.reusedNumber >= 0 })
        usleep(200_000)
        XCTAssertNotEqual(fcntl(OwningTransport.reusedNumber, F_GETFD), -1,
                          "closed by the \(type(of: server))")
        close(OwningTransport.reusedNumber)
      }
    }
  }

  func testStopLetsACallFinish() throws {
    let (server, port) = try startServer()
    run {
      let client = try Client(port: port)
      try client.send("slow", "a")
      usleep(100_000)
      server.stop()
      XCTAssertEqual(try client.receive("slow"), "a")
      XCTAssertEqual(try client.transport.read(size: 1), Data(), "expected the end of the stream")
    }
  }

  func testStopEndsAConnectionWithTheDescriptorOfAFailedOne() throws {
    let server = try SocketServer(port: 0, inProtocol: TBinaryProtocol.self,
                                  outProtocol: TBinaryProtocol.self,
                                  processor: SlowToFailProcessor())
    defer { server.stop() }
    let port = localPort(of: server.socketFileHandle.fileDescriptor)
    run {
      let failed = connectToLoopback(port: port)
      XCTAssertEqual(write(failed, [0x80, 0x01] as [UInt8], 2), 2)
      XCTAssertTrue(eventually { !server.descriptors.isEmpty })
      usleep(100_000)
      resetConnection(failed)
      usleep(100_000)

      // The server's transport has closed its descriptor. Take the free numbers below that one, and
      // one for the next client, whose connection then gets the same number in the server.
      let next = dup(0)
      var files = [next]
      while files.last! < server.descriptors[0] {
        files.append(dup(0))
      }
      close(files.removeLast())
      defer { files.dropFirst().forEach { close($0) } }
      close(next)
      let client = try Client(port: port)
      XCTAssertEqual(try client.echo("a"), "a")
      try XCTSkipUnless(server.descriptors[1] == server.descriptors[0])
      usleep(600_000)
      server.stop()
      XCTAssertEqual(try client.transport.read(size: 1), Data(), "expected the end of the stream")
    }
  }

  func testStopEndsAConnectionThatTookTheLastDescriptor() throws {
    let server = try SocketServer(port: 0, inProtocol: TBinaryProtocol.self,
                                  outProtocol: TBinaryProtocol.self,
                                  processor: SlowToFailProcessor())
    defer { server.stop() }
    let port = localPort(of: server.socketFileHandle.fileDescriptor)
    run {
      // One for each end of the connection, and none for the server's duplicate.
      let client: Client = try withFreeDescriptors(2) {
        let client = try Client(port: port)
        usleep(200_000)
        return client
      }
      server.stop()
      XCTAssertEqual(try client.transport.read(size: 1), Data(), "expected the end of the stream")
    }
  }

  func testTakesWhatHasArrivedWithTheFirstRead() throws {
    let (server, _) = try startServer()
    let (listener, port) = try listenOnLoopback(AF_INET)
    let peer = connectToLoopback(port: port)
    let client = accept(listener, nil, nil)
    defer { [listener, peer, client].forEach { close($0) } }
    let bytes = Array("several small values".utf8)
    XCTAssertEqual(write(peer, bytes, bytes.count), bytes.count)

    let transport = server.createTransport(fileHandle: FileHandle(fileDescriptor: client))
    XCTAssertEqual(try transport.readAll(size: 1), Data(bytes[..<1]))
    XCTAssertFalse(hasData(client), "left the rest for more system calls")
    XCTAssertEqual(try transport.readAll(size: bytes.count - 1), Data(bytes[1...]))
  }

  func testAnswersAreSentWithoutDelay() throws {
    let server = try SocketServer(port: 0, inProtocol: TBinaryProtocol.self,
                                  outProtocol: TBinaryProtocol.self,
                                  processor: SlowToFailProcessor())
    defer { server.stop() }
    let port = localPort(of: server.socketFileHandle.fileDescriptor)
    run {
      let client = try Client(port: port)
      XCTAssertEqual(try client.echo("a"), "a")
      XCTAssertTrue(sendsWithoutDelay(server.descriptors[0]))
    }
  }

  #if canImport(ObjectiveC)
  func testFreesTheObjectsOfACallWhileTheClientStays() throws {
    let server = try TSocketServer(port: 0, inProtocol: TBinaryProtocol.self,
                                   outProtocol: TBinaryProtocol.self,
                                   processor: AutoreleasingProcessor())
    defer { server.stop() }
    let port = localPort(of: server.socketFileHandle.fileDescriptor)
    run {
      let client = try Client(port: port)
      XCTAssertEqual(try client.echo("a"), "a")
      XCTAssertEqual(Autoreleased.isFreed.wait(timeout: .now() + 5), .success)
      XCTAssertEqual(try client.echo("b"), "b")
    }
  }
  #endif

  func testStopReleasesTheServer() throws {
    weak var server: Server?
    try autoreleasepool {
      server = try startServer().0
      XCTAssertNotNil(server, "a server runs until it is stopped")
      servers.removeLast().stop()
    }
    XCTAssertTrue(eventually { server == nil })
  }

  func testConfigurationLimitsTheMessagesOfClients() throws {
    let (_, port) = try startServer(configuration: TConfiguration(maxMessageSize: 100))
    run {
      let client = try Client(port: port)
      XCTAssertEqual(try client.echo("a"), "a")
      // The server can end the connection before the client has sent the whole message.
      XCTAssertThrowsError(try client.echo(String(repeating: "a", count: 100)))
      XCTAssertEqual(try Client(port: port).echo("b"), "b")
    }
  }

  func testClientsHaveEnoughStackForDeeplyNestedStructs() throws {
    let (_, port) = try startServer(configuration: TConfiguration(recursionLimit: 1000))
    run {
      let client = try Client(port: port)
      // To skip a field with 500 structs in each other takes more than 1 MiB in a debug build.
      try client.proto.writeMessageBegin(name: "echo", type: .call, sequenceID: 0)
      for _ in 0..<500 {
        try client.proto.writeFieldBegin(name: "", type: .struct, fieldID: 2)
      }
      for _ in 0...500 {
        try client.proto.writeFieldStop()
      }
      try client.proto.writeMessageEnd()
      XCTAssertEqual(try client.receive(), "")
    }
  }

  func testServesClientsOnAPath() throws {
    let path = "/tmp/thrift-\(UUID().uuidString)"
    defer { unlink(path) }
    try startServer(path: path)
    run {
      XCTAssertEqual(try Client(TSocketTransport(path: path)).echo("a"), "a")
    }
  }

  func testGivesTheReasonWhenItCannotUseAPath() throws {
    let used = "/tmp/thrift-\(UUID().uuidString)"
    defer { unlink(used) }
    try startServer(path: used)
    for (path, code) in [(used, EADDRINUSE), ("/no/such/directory/socket", ENOENT), ("", EINVAL),
                         ("/tmp/" + String(repeating: "a", count: 200), ENAMETOOLONG)] {
      XCTAssertThrowsError(try startServer(path: path)) {
        assertCode(of: $0, is: .notOpen)
        XCTAssertTrue("\($0)".contains(String(cString: strerror(code))), "\($0)")
      }
    }
  }

  func testLeavesConnectionsOfOtherFileHandlesAlone() throws {
    let path = "/tmp/thrift-\(UUID().uuidString)"
    defer { unlink(path) }
    try startServer(path: path)

    // Another part of the program accepts a connection with a FileHandle of its own.
    var ends: [Int32] = [-1, -1]
    #if os(Linux)
    XCTAssertEqual(socketpair(AF_UNIX, Int32(SOCK_STREAM.rawValue), 0, &ends), 0)
    #else
    XCTAssertEqual(socketpair(AF_UNIX, SOCK_STREAM, 0, &ends), 0)
    #endif
    let accepted = FileHandle(fileDescriptor: ends[0], closeOnDealloc: true)
    let client = Client(TSocketTransport(socketDescriptor: ends[1]))
    client.transport.timeout = 0.3
    NotificationCenter.default.post(name: .NSFileHandleConnectionAccepted, object: nil,
                                    userInfo: [NSFileHandleNotificationFileHandleItem: accepted])
    run {
      XCTAssertThrowsError(try client.echo("a"), "the server took a connection that is not its own")
    }
  }

  func testClosesTheConnectionOfAClientThatSendsNoMessage() throws {
    let (_, port) = try startServer()
    run {
      let client = try Client(port: port)
      try client.transport.write(data: Data([0xff, 0xff, 0xff, 0xff]))
      XCTAssertEqual(try client.transport.read(size: 1), Data(), "expected the end of the stream")
      XCTAssertEqual(try Client(port: port).echo("a"), "a")
    }
  }

  func testReportsAnErrorButNotAClientThatLeaves() throws {
    let (server, port) = try startServer()
    let output = try standardOutput {
      run {
        XCTAssertEqual(try Client(port: port).echo("a"), "a")
        let idle = try Client(port: port)
        XCTAssertEqual(try idle.echo("a"), "a")
        server.stop()
        XCTAssertEqual(try idle.transport.read(size: 1), Data())
      }
    }
    XCTAssertFalse(output.contains("Error processing request"), output)

    let (_, otherPort) = try startServer()
    let errors = try standardOutput {
      run {
        let client = try Client(port: otherPort)
        try client.transport.write(data: Data([0xff, 0xff, 0xff, 0xff]))
        XCTAssertEqual(try client.transport.read(size: 1), Data())
      }
    }
    XCTAssertTrue(errors.contains("Error processing request"), errors)
  }

  func testDoesNotReportAClientThatLeavesBeforeItsAnswer() throws {
    let (_, port) = try startServer()
    let output = try standardOutput {
      run {
        for _ in 0..<20 {
          let client = try Client(port: port)
          try client.send("echo", "a")
          client.transport.close()
        }
        // The server finds out when it answers.
        usleep(300_000)
      }
    }
    XCTAssertFalse(output.contains("Error processing request"), output)
  }

  func testClosesTheConnectionAfterAnErrorOfTheHandler() throws {
    let (_, port) = try startServer()
    run {
      let client = try Client(port: port)
      try client.send("fail", "")
      XCTAssertEqual(try client.transport.read(size: 1), Data(), "expected the end of the stream")
      XCTAssertEqual(try Client(port: port).echo("a"), "a")
    }
  }

  func testFreesTheDescriptorsOfClientsThatHaveLeft() throws {
    let (_, port) = try startServer()
    run {
      XCTAssertEqual(try Client(port: port).echo("a"), "a")
      let before = openDescriptors()
      for _ in 0..<50 {
        XCTAssertEqual(try Client(port: port).echo("a"), "a")
      }
      XCTAssertTrue(eventually { openDescriptors() < before + 10 },
                    "\(openDescriptors() - before) descriptors more than before")
    }
  }

  func testAcceptsClientsAgainOnceDescriptorsAreFree() throws {
    let (_, port) = try startServer()
    run {
      XCTAssertEqual(try Client(port: port).echo("a"), "a")

      let limit = limitDescriptors(to: rlim_t(openDescriptors() + 20))
      var clients = [Int32]()
      repeat {
        clients.append(connectToLoopback(port: port))
      } while clients.last! >= 0
      // The server has no descriptor for the last of them. It must not try again all the time.
      usleep(100_000)
      let before = processorTime()
      usleep(300_000)
      let used = processorTime() - before
      clients.forEach { close($0) }
      _ = limitDescriptors(to: limit)

      XCTAssertLessThan(used, 0.15)
      XCTAssertEqual(try Client(port: port).echo("b"), "b")
    }
  }

  func testServesAClientWhileOthersSendNothing() throws {
    let (_, port) = try startServer()
    run {
      // Dispatch gives a concurrent queue 64 threads on Apple platforms.
      let silent = (0..<70).map { _ in connectToLoopback(port: port) }
      defer { silent.forEach { close($0) } }
      usleep(200_000)
      let start = Date()
      XCTAssertEqual(try Client(port: port).echo("a"), "a")
      XCTAssertLessThan(Date().timeIntervalSince(start), 1)
    }
  }

  func testEndsTheConnectionOfAClientThatSendsNothingForTooLong() throws {
    let (_, port) = try startServer(clientTimeout: 0.3)
    run {
      let client = try Client(port: port)
      for _ in 0..<3 {
        usleep(100_000)
        XCTAssertEqual(try client.echo("a"), "a")
      }
      XCTAssertEqual(try client.transport.read(size: 1), Data(), "expected the end of the stream")
    }
  }

  func testServesOthersAfterAClientResetsItsConnection() throws {
    let (_, port) = try startServer()
    run {
      let other = try Client(port: port)
      XCTAssertEqual(try other.echo("a"), "a")

      let client = connectToLoopback(port: port)
      XCTAssertEqual(write(client, [0x80, 0x01] as [UInt8], 2), 2)
      usleep(100_000)
      resetConnection(client)
      usleep(100_000)

      XCTAssertEqual(try other.echo("b"), "b")
      XCTAssertEqual(try Client(port: port).echo("c"), "c")
    }
  }

  func testServesOthersAfterAClientLeavesBeforeItsReplies() throws {
    let (_, port) = try startServer()
    run {
      for _ in 0..<5 {
        let client = try Client(port: port)
        for _ in 0..<200 {
          try client.send("echo", String(repeating: "x", count: 1000))
        }
        client.transport.close()
      }
      XCTAssertEqual(try Client(port: port).echo("a"), "a")
    }
  }
}
