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

/// Whether there is something to read from the socket `descriptor` without waiting.
func hasData(_ descriptor: Int32) -> Bool {
  var byte: UInt8 = 0
  return recv(descriptor, &byte, 1, Int32(MSG_PEEK) | Int32(MSG_DONTWAIT)) > 0
}

/// Tests TSocketTransport against the other end of a socket pair.
class TSocketTransportTests: XCTestCase {
  var transport: TSocketTransport!
  var peer: Int32 = -1

  override func setUp() {
    super.setUp()
    var fds: [Int32] = [-1, -1]
    #if os(Linux)
    let type = Int32(SOCK_STREAM.rawValue)
    #else
    let type = SOCK_STREAM
    #endif
    XCTAssertEqual(socketpair(AF_UNIX, type, 0, &fds), 0)
    transport = TSocketTransport(socketDescriptor: fds[0])
    peer = fds[1]
  }

  override func tearDown() {
    transport = nil
    if peer >= 0 {
      close(peer)
    }
    super.tearDown()
  }

  func testReadAllStopsAtTheRequestedSizeAfterAShortRead() throws {
    let start = Array("ab".utf8)
    XCTAssertEqual(write(peer, start, start.count), start.count)
    let peer = self.peer
    DispatchQueue.global().asyncAfter(deadline: .now() + 0.1) {
      let rest = Array("cdefgh".utf8)
      _ = write(peer, rest, rest.count)
    }

    XCTAssertEqual(try transport.readAll(size: 4), Data("abcd".utf8))
    XCTAssertEqual(try transport.read(size: 16), Data("efgh".utf8))
  }

  /// Protocols read most values on their own. A system call for each of them takes longer than
  /// everything else.
  func testTakesWhatHasArrivedWithTheFirstRead() throws {
    let bytes = Array("several small values".utf8)
    XCTAssertEqual(write(peer, bytes, bytes.count), bytes.count)
    XCTAssertEqual(try transport.read(size: 1), Data(bytes[..<1]))
    XCTAssertFalse(hasData(transport.socketDescriptor), "left the rest for more system calls")
    XCTAssertEqual(try transport.read(size: 0), Data())
    XCTAssertEqual(try transport.readAll(size: 7), Data(bytes[1..<8]))
    // A read does not wait for more as long as there is something.
    XCTAssertEqual(try transport.read(size: .max), Data(bytes[8...]))

    // More than a socket holds on Apple platforms, so the write only ends while this reads.
    let more = [UInt8](repeating: 7, count: TSocketTransport.maxReadSize + 10)
    let peer = self.peer
    self.peer = -1
    DispatchQueue.global().async {
      XCTAssertEqual(write(peer, more, more.count), more.count)
      close(peer)
    }
    XCTAssertEqual(try transport.readAll(size: 3), Data(more[..<3]))
    XCTAssertEqual(try transport.readAll(size: more.count - 3), Data(more[3...]))
    XCTAssertEqual(try transport.read(size: 1), Data())
  }

  func testReadAllThrowsAtEndOfFile() {
    let start = Array("ab".utf8)
    XCTAssertEqual(write(peer, start, start.count), start.count)
    close(peer)
    peer = -1

    XCTAssertThrowsError(try transport.readAll(size: 4)) { assertCode(of: $0, is: .endOfFile) }
  }

  func testReadUsesMemoryOnlyForWhatArrives() throws {
    XCTAssertEqual(write(peer, [1, 2, 3] as [UInt8], 3), 3)
    let before = peakMemory()
    XCTAssertEqual(try transport.read(size: Int(Int32.max)), Data([1, 2, 3]))
    XCTAssertLessThan(peakMemory() - before, 100 << 20)
  }

  func testReadRejectsANegativeSize() {
    XCTAssertThrowsError(try transport.read(size: -1)) { assertCode(of: $0, is: .negativeSize) }
  }

  func testConfigurationLimitsWhatAProtocolReads() throws {
    transport.configuration.maxMessageSize = 5
    let proto = TBinaryProtocol(on: transport)
    XCTAssertEqual(write(peer, [0, 0, 0, 1, 97, 0, 0, 0, 2] as [UInt8], 9), 9)
    XCTAssertEqual(try proto.read(), "a")
    XCTAssertThrowsError(try proto.read() as String) {
      guard case .sizeLimit(limit: 5, got: 6)? = ($0 as? TProtocolError)?.error else {
        return XCTFail("\($0)")
      }
    }
  }

  func testReadAndWriteReportSocketErrors() {
    let invalid = TSocketTransport(socketDescriptor: -1)
    XCTAssertThrowsError(try invalid.read(size: 4))
    XCTAssertThrowsError(try invalid.write(data: Data([1, 2, 3])))
  }

  func testReadGoesOnAfterASignal() throws {
    let signals = SignalSender(to: pthread_self())
    defer { signals.stop() }
    let peer = self.peer
    DispatchQueue.global().asyncAfter(deadline: .now() + 0.2) {
      _ = write(peer, [1, 2, 3] as [UInt8], 3)
    }
    XCTAssertEqual(try transport.readAll(size: 3), Data([1, 2, 3]))
  }

  func testReadThrowsOnceTheTimeoutHasPassed() throws {
    transport.timeout = 0.05
    XCTAssertThrowsError(try transport.readAll(size: 1)) { assertCode(of: $0, is: .timedOut) }
    // The answer may still come: the next call must not take it for its own.
    XCTAssertFalse(try transport.isOpen())
  }

  func testANonBlockingSocketWithoutDataStaysOpen() throws {
    let descriptor = transport.socketDescriptor
    _ = fcntl(descriptor, F_SETFL, fcntl(descriptor, F_GETFL) | O_NONBLOCK)
    XCTAssertThrowsError(try transport.read(size: 1)) { assertCode(of: $0, is: .timedOut) }
    XCTAssertTrue(try transport.isOpen())
  }

  #if os(Linux)
  // Other systems have no option that ends a connection as quickly.
  func testIsNotOpenOnceTheSystemHasGivenUpTheConnection() throws {
    let (listener, port) = try listenOnLoopback(AF_INET)
    defer { close(listener) }
    transport = try TSocketTransport(hostname: "127.0.0.1", port: port)
    let server = accept(listener, nil, nil)
    defer { close(server) }

    // The server does not take what the client sends.
    var milliseconds: UInt32 = 100
    setsockopt(transport.socketDescriptor, Int32(IPPROTO_TCP), TCP_USER_TIMEOUT, &milliseconds,
               socklen_t(MemoryLayout<UInt32>.size))
    let bytes = [UInt8](repeating: 0, count: 1 << 16)
    while send(transport.socketDescriptor, bytes, bytes.count, Int32(MSG_DONTWAIT)) > 0 { }

    XCTAssertThrowsError(try transport.read(size: 1)) {
      assertCode(of: $0, is: .notOpen)
      XCTAssertTrue("\($0)".contains(String(cString: strerror(ETIMEDOUT))), "\($0)")
    }
    XCTAssertFalse(try transport.isOpen())
  }
  #endif

  func testIsNotOpenOnceThePeerHasEndedTheConnection() throws {
    close(peer)
    peer = -1
    XCTAssertThrowsError(try transport.readAll(size: 1)) { assertCode(of: $0, is: .endOfFile) }
    XCTAssertFalse(try transport.isOpen())
  }

  func testWriteThrowsOnceTheTimeoutHasPassed() throws {
    transport.timeout = 0.05
    XCTAssertThrowsError(try transport.write(data: Data(count: 16 << 20))) {
      assertCode(of: $0, is: .timedOut)
    }
    XCTAssertFalse(try transport.isOpen())
  }

  func testSignalsDoNotPutTheTimeoutOff() throws {
    for call in [{ _ = try $0.read(size: 1) }, { try $0.write(data: Data(count: 16 << 20)) }]
      as [(TSocketTransport) throws -> Void] {
      tearDown()
      setUp()
      transport.timeout = 0.2
      let signals = SignalSender(to: pthread_self())
      // Without an end, a call that starts to count again after each signal would hang.
      DispatchQueue.global().asyncAfter(deadline: .now() + 2) { signals.stop() }
      let start = Date()
      XCTAssertThrowsError(try call(transport)) { assertCode(of: $0, is: .timedOut) }
      XCTAssertLessThan(Date().timeIntervalSince(start), 1)
      signals.stop()
    }
  }

  func testWriteThrowsOnceThePeerHasClosed() throws {
    let signals = BrokenPipeSignals()
    defer { signals.stopCounting() }
    close(peer)
    peer = -1

    XCTAssertThrowsError(try transport.write(data: Data([1, 2, 3]))) {
      assertCode(of: $0, is: .notOpen)
    }
    XCTAssertEqual(signals.count, 0, "the process got SIGPIPE")
  }

  func testClosesItsDescriptorOnce() throws {
    let number = transport.socketDescriptor
    transport.close()

    // The system hands out a number again once it is closed.
    let other = open("/dev/null", O_RDONLY)
    XCTAssertEqual(dup2(other, number), number)
    transport.close()
    transport = nil
    XCTAssertNotEqual(fcntl(number, F_GETFD), -1, "closed a descriptor it does not own")
    close(number)
    if other != number {
      close(other)
    }
  }

  func testIsNotOpenOnceClosed() throws {
    XCTAssertTrue(try transport.isOpen())
    XCTAssertNoThrow(try transport.open())

    transport.close()
    XCTAssertFalse(try transport.isOpen())
    XCTAssertThrowsError(try transport.open()) { assertCode(of: $0, is: .notOpen) }
    XCTAssertThrowsError(try transport.read(size: 1)) { assertCode(of: $0, is: .notOpen) }
    XCTAssertThrowsError(try transport.write(data: Data([1]))) { assertCode(of: $0, is: .notOpen) }
  }

  func testAddressOfAHostHasToBeIPv4() {
    var bytes = [CChar](repeating: 1, count: 16)
    bytes.withUnsafeMutableBufferPointer { bytes in
      var addresses = [bytes.baseAddress, nil]
      addresses.withUnsafeMutableBufferPointer { addresses in
        var host = hostent()
        host.h_addr_list = addresses.baseAddress
        host.h_addrtype = AF_INET
        host.h_length = 4
        XCTAssertEqual(in_addr(hostent: host)?.s_addr, 0x01010101)
        host.h_addrtype = AF_INET6
        host.h_length = 16
        XCTAssertNil(in_addr(hostent: host))
      }
    }
  }

  func testConnectsOverIPv4() throws {
    let (listener, port) = try listenOnLoopback(AF_INET)
    defer { close(listener) }
    XCTAssertNoThrow(try TSocketTransport(hostname: "127.0.0.1", port: port))
  }

  func testConnectsOverIPv6() throws {
    let (listener, port) = try listenOnLoopback(AF_INET6)
    defer { close(listener) }
    XCTAssertNoThrow(try TSocketTransport(hostname: "::1", port: port))
  }

  func testConnectThrowsOnceTheTimeoutHasPassed() throws {
    let (listener, port) = try listenOnLoopback(AF_INET)
    defer { close(listener) }
    let waiting = try fillBacklog(port: port)
    defer { waiting.forEach { close($0) } }

    let start = Date()
    XCTAssertThrowsError(try TSocketTransport(hostname: "127.0.0.1", port: port,
                                              connectTimeout: 0.2)) {
      assertCode(of: $0, is: .notOpen)
      XCTAssertTrue("\($0)".contains(String(cString: strerror(ETIMEDOUT))), "\($0)")
    }
    XCTAssertLessThan(Date().timeIntervalSince(start), 5)
  }

  func testConnectWithATimeoutThrowsWhenNothingListens() throws {
    let (listener, port) = try listenOnLoopback(AF_INET)
    close(listener)
    XCTAssertThrowsError(try TSocketTransport(hostname: "127.0.0.1", port: port,
                                              connectTimeout: 5)) {
      assertCode(of: $0, is: .notOpen)
      XCTAssertTrue("\($0)".contains(String(cString: strerror(ECONNREFUSED))), "\($0)")
    }
  }

  func testConnectGivesTheReasonWhenItCannotCreateASocket() throws {
    let (listener, port) = try listenOnLoopback(AF_INET)
    defer { close(listener) }
    try withFreeDescriptors(0) {
      XCTAssertThrowsError(try TSocketTransport(hostname: "127.0.0.1", port: port)) {
        assertCode(of: $0, is: .notOpen)
        XCTAssertTrue("\($0)".contains(String(cString: strerror(EMFILE))), "\($0)")
      }
    }
  }

  func testConnectWithATimeoutGivesABlockingSocket() throws {
    let (listener, port) = try listenOnLoopback(AF_INET)
    defer { close(listener) }
    let transport = try TSocketTransport(hostname: "127.0.0.1", port: port, connectTimeout: 5)
    XCTAssertEqual(fcntl(transport.socketDescriptor, F_GETFL) & O_NONBLOCK, 0)
  }

  func testCallsAreSentWithoutDelay() throws {
    for timeout in [0, 5] as [TimeInterval] {
      let (listener, port) = try listenOnLoopback(AF_INET)
      defer { close(listener) }
      let transport = try TSocketTransport(hostname: "127.0.0.1", port: port,
                                           connectTimeout: timeout)
      XCTAssertTrue(sendsWithoutDelay(transport.socketDescriptor))
    }
  }

  func testConnectGoesOnAfterASignal() throws {
    let (listener, port) = try listenOnLoopback(AF_INET)
    defer { close(listener) }
    let waiting = try fillBacklog(port: port)
    defer { waiting.forEach { close($0) } }

    let signals = SignalSender(to: pthread_self())
    defer { signals.stop() }
    let accepted = expectation(description: "accepted")
    DispatchQueue.global().asyncAfter(deadline: .now() + 0.2) {
      // One for each of them. The last one still waits, too, and could take the only free place.
      for _ in waiting {
        close(accept(listener, nil, nil))
      }
      accepted.fulfill()
    }
    XCTAssertNoThrow(try TSocketTransport(hostname: "127.0.0.1", port: port))
    wait(for: [accepted], timeout: 5)
  }

  func testConnectRejectsAPortOutOfRange() throws {
    let (listener, port) = try listenOnLoopback(AF_INET)
    defer { close(listener) }
    for port in [port + 65536, port - 65536, 65536, -1, Int.max] {
      XCTAssertThrowsError(try TSocketTransport(hostname: "127.0.0.1", port: port), "\(port)") {
        assertCode(of: $0, is: .notOpen)
      }
    }
  }

  #if os(Linux)
  // Apple platforms refuse the connection instead of waiting.
  func testConnectToAPathGoesOnAfterASignal() throws {
    let path = "/tmp/thrift-\(UUID().uuidString)"
    defer { unlink(path) }
    let listener = UnixSocket(path: path)
    defer { close(listener.fd) }
    XCTAssertEqual(listener.bind(), 0)
    XCTAssertEqual(listen(listener.fd, 0), 0)
    let waiting = try TSocketTransport(path: path)

    let signals = SignalSender(to: pthread_self())
    defer { signals.stop() }
    let accepted = expectation(description: "accepted")
    DispatchQueue.global().asyncAfter(deadline: .now() + 0.2) {
      close(accept(listener.fd, nil, nil))
      accepted.fulfill()
    }
    XCTAssertNoThrow(try TSocketTransport(path: path))
    wait(for: [accepted], timeout: 5)
    _ = waiting
  }
  #endif

  func testConnectRejectsAPathThatIsTooLong() {
    let path = "/tmp/" + String(repeating: "a", count: 200)
    XCTAssertThrowsError(try TSocketTransport(path: path)) { assertCode(of: $0, is: .notOpen) }
  }

  func testConnectRejectsAPathThatIsEmptyOrHasAZeroByte() {
    for path in ["", "\0name", "/tmp/a\0b"] {
      XCTAssertThrowsError(try TSocketTransport(path: path), path.debugDescription) {
        assertCode(of: $0, is: .notOpen)
        XCTAssertTrue("\($0)".contains(String(cString: strerror(EINVAL))), "\($0)")
      }
    }
  }

  func testFailedConnectToAPathGivesTheReasonAndClosesTheSocket() {
    let before = openDescriptors()
    for _ in 0..<10 {
      XCTAssertThrowsError(try TSocketTransport(path: "/tmp/thrift-no-such-socket-\(getpid())")) {
        assertCode(of: $0, is: .notOpen)
        XCTAssertTrue("\($0)".contains(String(cString: strerror(ENOENT))), "\($0)")
      }
    }
    XCTAssertLessThan(openDescriptors(), before + 10)
  }

  func testConnectThrowsWhenNothingListens() throws {
    let (listener, port) = try listenOnLoopback(AF_INET)
    close(listener)
    XCTAssertThrowsError(try TSocketTransport(hostname: "127.0.0.1", port: port)) {
      assertCode(of: $0, is: .notOpen)
    }
  }
}

private var brokenPipeSignals = 0

/// Counts the SIGPIPE signals that the process gets. By default, one ends it.
class BrokenPipeSignals {
  private let previous = signal(SIGPIPE) { _ in brokenPipeSignals += 1 }
  private let start = brokenPipeSignals

  var count: Int {
    return brokenPipeSignals - start
  }

  func stopCounting() {
    signal(SIGPIPE, previous)
  }
}

/// Sends a signal to a thread every 50 ms until stop(). The signal does nothing
/// but interrupt the system call that the thread is waiting in.
class SignalSender {
  private let timer = DispatchSource.makeTimerSource()

  init(to thread: pthread_t) {
    signal(SIGUSR1) { _ in }
    siginterrupt(SIGUSR1, 1)
    timer.setEventHandler { pthread_kill(thread, SIGUSR1) }
    timer.schedule(deadline: .now() + 0.05, repeating: 0.05)
    timer.resume()
  }

  func stop() {
    timer.cancel()
  }
}

/// Connects to `port` until the listening socket takes no more connections, and
/// returns the sockets. The next connect waits until some are accepted.
private func fillBacklog(port: Int) throws -> [Int32] {
  var waiting = [Int32]()
  while waiting.count < 200 {
    let fd = connectToLoopback(port: port, blocking: false)
    waiting.append(fd)
    var event = pollfd(fd: fd, events: Int16(POLLOUT), revents: 0)
    if poll(&event, 1, 100) == 0 {
      return waiting
    }
  }
  waiting.forEach { close($0) }
  throw XCTSkip("The listening socket takes any number of connections here")
}

/// Closes a TCP socket so that the peer gets a reset instead of the end of the
/// stream.
func resetConnection(_ fd: Int32) {
  var option = linger(l_onoff: 1, l_linger: 0)
  setsockopt(fd, SOL_SOCKET, SO_LINGER, &option, socklen_t(MemoryLayout<linger>.size))
  close(fd)
}

/// Connects a new socket to `port` of the IPv4 loopback address.
func connectToLoopback(port: Int, blocking: Bool = true) -> Int32 {
  #if os(Linux)
  let fd = socket(AF_INET, Int32(SOCK_STREAM.rawValue), 0)
  #else
  let fd = socket(AF_INET, SOCK_STREAM, 0)
  #endif
  if !blocking {
    _ = fcntl(fd, F_SETFL, fcntl(fd, F_GETFL) | O_NONBLOCK)
  }
  var address = sockaddr_in()
  #if !os(Linux)
  address.sin_len = UInt8(MemoryLayout<sockaddr_in>.size)
  #endif
  address.sin_family = sa_family_t(AF_INET)
  address.sin_port = in_port_t(port).bigEndian
  address.sin_addr.s_addr = inet_addr("127.0.0.1")
  _ = withUnsafePointer(to: &address) {
    $0.withMemoryRebound(to: sockaddr.self, capacity: 1) {
      connect(fd, $0, socklen_t(MemoryLayout<sockaddr_in>.size))
    }
  }
  return fd
}

/// Checks that `error` is a TTransportError with `code`.
func assertCode(of error: Error, is code: TTransportError.ErrorCode,
                file: StaticString = #filePath, line: UInt = #line) {
  guard let error = error as? TTransportError,
        error.error.thriftErrorCode == code.thriftErrorCode else {
    return XCTFail("Expected \(code), got \(error)", file: file, line: line)
  }
}

/// Whether TCP sends what is written to `descriptor` at once.
func sendsWithoutDelay(_ descriptor: Int32) -> Bool {
  var on: Int32 = 0
  var length = socklen_t(MemoryLayout<Int32>.size)
  return getsockopt(descriptor, Int32(IPPROTO_TCP), TCP_NODELAY, &on, &length) == 0 && on != 0
}

/// The number of descriptors that the process has open.
func openDescriptors() -> Int {
  return (0..<4096).filter { fcntl($0, F_GETFD) != -1 }.count
}

/// The most memory that the process has used so far, in bytes.
func peakMemory() -> Int {
  var usage = rusage()
  #if os(Linux)
  getrusage(RUSAGE_SELF.rawValue, &usage)
  return usage.ru_maxrss << 10
  #else
  getrusage(RUSAGE_SELF, &usage)
  return usage.ru_maxrss
  #endif
}

/// Listens on the loopback address of `family` and returns the socket and
/// its port, or skips the test where the machine has no such address.
/// It is a free function so that `bind` is the socket call, not NSObject's
/// `bind(_:to:withKeyPath:options:)`.
func listenOnLoopback(_ family: Int32) throws -> (Int32, Int) {
  #if os(Linux)
  let fd = socket(family, Int32(SOCK_STREAM.rawValue), 0)
  #else
  let fd = socket(family, SOCK_STREAM, 0)
  #endif
  guard fd >= 0 else {
    throw XCTSkip("No sockets of address family \(family) here")
  }
  var bound: Int32
  if family == AF_INET6 {
    var on: Int32 = 1
    setsockopt(fd, Int32(IPPROTO_IPV6), IPV6_V6ONLY, &on, socklen_t(MemoryLayout<Int32>.size))
    var addr = sockaddr_in6()
    #if !os(Linux)
    addr.sin6_len = UInt8(MemoryLayout<sockaddr_in6>.size)
    #endif
    addr.sin6_family = sa_family_t(AF_INET6)
    addr.sin6_addr = in6addr_loopback
    bound = withUnsafePointer(to: &addr) {
      $0.withMemoryRebound(to: sockaddr.self, capacity: 1) {
        bind(fd, $0, socklen_t(MemoryLayout<sockaddr_in6>.size))
      }
    }
  } else {
    var addr = sockaddr_in()
    #if !os(Linux)
    addr.sin_len = UInt8(MemoryLayout<sockaddr_in>.size)
    #endif
    addr.sin_family = sa_family_t(AF_INET)
    addr.sin_addr.s_addr = inet_addr("127.0.0.1")
    bound = withUnsafePointer(to: &addr) {
      $0.withMemoryRebound(to: sockaddr.self, capacity: 1) {
        bind(fd, $0, socklen_t(MemoryLayout<sockaddr_in>.size))
      }
    }
  }
  guard bound == 0, listen(fd, 1) == 0 else {
    close(fd)
    throw XCTSkip("No loopback address of address family \(family) here")
  }

  return (fd, localPort(of: fd))
}

/// The port that the socket `fd` is bound to.
func localPort(of fd: Int32) -> Int {
  var address = sockaddr_storage()
  var length = socklen_t(MemoryLayout<sockaddr_storage>.size)
  _ = withUnsafeMutablePointer(to: &address) {
    $0.withMemoryRebound(to: sockaddr.self, capacity: 1) { getsockname(fd, $0, &length) }
  }
  let port = withUnsafeBytes(of: &address) { bytes -> UInt16 in
    bytes.load(as: sockaddr.self).sa_family == sa_family_t(AF_INET6)
      ? bytes.load(as: sockaddr_in6.self).sin6_port
      : bytes.load(as: sockaddr_in.self).sin_port
  }
  return Int(UInt16(bigEndian: port))
}
