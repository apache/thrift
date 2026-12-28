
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


#if os(OSX) || os(iOS) || os(watchOS) || os(tvOS)
  import Darwin
#elseif os(Linux) || os(FreeBSD) || os(PS4) || os(Android)
  import Glibc
  import Dispatch
#endif

import Foundation
import CoreFoundation

#if !swift(>=4.2)
// Swift 3/4 compatibility
fileprivate extension RunLoopMode {
  static let `default` = defaultRunLoopMode
}
#endif

private struct Sys {
  #if os(Linux)
  static let read = Glibc.read
  static let close = Glibc.close
  static let connect = Glibc.connect

  /// Glibc.write, but once the peer has closed the connection it only fails with
  /// EPIPE. The original also raises SIGPIPE then, which ends the process.
  static func write(_ descriptor: Int32, _ bytes: UnsafeRawPointer, _ count: Int) -> Int {
    let sent = Glibc.send(descriptor, bytes, count, Int32(MSG_NOSIGNAL))
    // A file handle can be a file or a pipe as well.
    return sent < 0 && errno == ENOTSOCK ? Glibc.write(descriptor, bytes, count) : sent
  }
  #else
  static let read = Darwin.read
  static let close = Darwin.close
  static let connect = Darwin.connect

  /// Darwin.write without the SIGPIPE, like the Linux version. The option is set
  /// for each write because the descriptor can come from anywhere, for example
  /// from a FileHandle. A file or a pipe does not have it.
  static func write(_ descriptor: Int32, _ bytes: UnsafeRawPointer, _ count: Int) -> Int {
    var on: Int32 = 1
    let size = socklen_t(MemoryLayout<Int32>.size)
    if setsockopt(descriptor, SOL_SOCKET, SO_NOSIGPIPE, &on, size) != 0 && errno == EINVAL {
      // The connection is closed in both directions, and the option refused.
      errno = EPIPE
      return -1
    }
    return Darwin.write(descriptor, bytes, count)
  }
  #endif
}

extension in_addr {
  public init?(hostent: hostent?) {
    guard let host = hostent, host.h_addr_list != nil, host.h_addr_list.pointee != nil,
      host.h_length == MemoryLayout<in_addr>.size else {
        return nil
    }
    self.init()
    memcpy(&self, host.h_addr_list.pointee!, Int(host.h_length))

  }
}


#if os(Linux)
  /// TCFSocketTransport currently unavailable
  /// remove comments and build to see why/fix
  /// currently CF[Read|Write]Stream's can't cast to [Input|Output]Streams which breaks things
#else
extension Stream.PropertyKey {
  static let SSLContext = Stream.PropertyKey(kCFStreamPropertySSLContext as String)
}

/// TCFSocketTransport, uses CFSockets and (NS)Stream's
public class TCFSocketTransport: TStreamTransport {
  /// - parameter secure: whether to use TLS, see `openStreams`
  public init?(hostname: String, port: Int, secure: Bool = false) {
    let streams = TCFSocketTransport.openStreams(hostname: hostname, port: port, secure: secure)
    super.init(inputStream: streams?.input, outputStream: streams?.output)
    guard streams != nil else {
      return nil
    }

    // Without a delegate, a read or a write waits forever once the connection fails.
    self.input?.delegate = self
    self.output?.delegate = self
  }

  /// Opens a pair of streams to `hostname`. Once they have a delegate, the first read
  /// or write reports a connection that fails.
  ///
  /// - parameter secure: whether to use TLS. It then takes version 1.2, the latest
  ///                     that these streams support, and a server whose certificate
  ///                     the system trusts for `hostname`.
  static func openStreams(hostname: String, port: Int,
                          secure: Bool) -> (input: InputStream, output: OutputStream)? {
    guard let port = UInt16(exactly: port) else {
      return nil
    }
    var readStream: Unmanaged<CFReadStream>?
    var writeStream: Unmanaged<CFWriteStream>?
    CFStreamCreatePairWithSocketToHost(kCFAllocatorDefault, hostname as CFString, UInt32(port),
                                       &readStream, &writeStream)
    guard let input = readStream?.takeRetainedValue() as InputStream?,
      let output = writeStream?.takeRetainedValue() as OutputStream? else {
        return nil
    }
    CFReadStreamSetProperty(input, .shouldCloseNativeSocket, kCFBooleanTrue)
    CFWriteStreamSetProperty(output, .shouldCloseNativeSocket, kCFBooleanTrue)

    if secure {
      let level = StreamSocketSecurityLevel.negotiatedSSL.rawValue
      // Both streams share the context.
      guard input.setProperty(level, forKey: .socketSecurityLevelKey),
        output.setProperty(level, forKey: .socketSecurityLevelKey),
        let context = output.property(forKey: .SSLContext),
        SSLSetProtocolVersionMin(context as! SSLContext, .tlsProtocol12) == errSecSuccess else {
          return nil
      }
    }

    input.schedule(in: .current, forMode: .default)
    input.open()
    output.schedule(in: .current, forMode: .default)
    output.open()
    return (input, output)
  }
}

extension TCFSocketTransport: StreamDelegate { }
#endif


/// TSocketTransport, posix sockets over IPv4 or IPv6, or Unix domain sockets
public class TSocketTransport : TTransport, TLendingTransport {
  /// The most bytes that a read asks the system for at once. A caller that needs
  /// more reads on, so the size that a peer declares for a value takes no memory
  /// before the data arrives.
  static let maxReadSize = 16384

  /// The socket, or -1 once the transport is closed. Leave reading from it to the transport, which
  /// can have more of the data already than it was asked for.
  public var socketDescriptor: Int32
  private var readAhead = TReadAhead()

  /// The socket that the transport was created with, also once it is closed.
  let originalDescriptor: Int32

  /// The limits for what the protocols read from this transport.
  public var configuration = TConfiguration()

  /// The most seconds that a read or a write waits for the peer. After that it
  /// throws timedOut and closes the transport: the answer may still come, and the
  /// next call would take it for its own. 0, the default, sets no limit.
  public var timeout: TimeInterval = 0 {
    didSet {
      TSocketTransport.setTimeout(timeout, on: socketDescriptor)
    }
  }

  /// Initialize from an already set up socketDescriptor.
  /// Expects socket that's already bound/connected (i.e. from listening)
  ///
  /// - parameter socketDescriptor: posix socket descriptor (Int32)
  public init(socketDescriptor: Int32) {
    self.socketDescriptor = socketDescriptor
    originalDescriptor = socketDescriptor
  }


  /// Connects to the first address of `hostname` that accepts the
  /// connection, over IPv6 or IPv4.
  ///
  /// - parameter connectTimeout: the most seconds to wait for each address. 0,
  ///                             the default, leaves the limit to the system
  public convenience init(hostname: String, port: Int,
                          connectTimeout: TimeInterval = 0) throws {
    guard port >= 0 && port <= 65535 else {
      throw TTransportError(error: .notOpen, message: "Invalid port: \(port)")
    }
    var hints = addrinfo()
    hints.ai_family = AF_UNSPEC
    #if os(Linux)
      hints.ai_socktype = Int32(SOCK_STREAM.rawValue)
    #else
      hints.ai_socktype = SOCK_STREAM
    #endif
    var addresses: UnsafeMutablePointer<addrinfo>?
    let status = getaddrinfo(hostname, String(port), &hints, &addresses)
    guard status == 0, let first = addresses else {
      let reason = String(cString: gai_strerror(status))
      throw TTransportError(error: .unknown, message: "Invalid address: \(hostname) (\(reason))")
    }
    defer { freeaddrinfo(first) }

    var sock: Int32 = -1
    var code: Int32 = 0
    var next: UnsafeMutablePointer<addrinfo>? = first
    while let address = next?.pointee, sock < 0 {
      let candidate = socket(address.ai_family, address.ai_socktype, address.ai_protocol)
      code = candidate >= 0
        ? TSocketTransport.connect(candidate, address, timeout: connectTimeout) : errno
      if code == 0 {
        TSocketTransport.sendWithoutDelay(on: candidate)
        sock = candidate
      } else if candidate >= 0 {
        _ = Sys.close(candidate)
      }
      next = address.ai_next
    }
    guard sock >= 0 else {
      let reason = String(cString: strerror(code))
      throw TTransportError(error: .notOpen,
                            message: "Error connecting to host: \(hostname) \(port) (\(reason))")
    }

    self.init(socketDescriptor: sock)
  }

  /// Connects `descriptor` and returns 0, or the error if that fails.
  private static func connect(_ descriptor: Int32, _ address: addrinfo,
                              timeout: TimeInterval) -> Int32 {
    let flags = fcntl(descriptor, F_GETFL)
    if timeout > 0 {
      _ = fcntl(descriptor, F_SETFL, flags | O_NONBLOCK)
    }
    var code = Sys.connect(descriptor, address.ai_addr, address.ai_addrlen) == 0 ? 0 : errno
    // The connection is still being made. A signal ends only the wait for it.
    if code == EINPROGRESS || code == EINTR {
      code = waitForConnection(descriptor, timeout: timeout)
    }
    if timeout > 0 {
      _ = fcntl(descriptor, F_SETFL, flags)
    }
    return code
  }

  private static func waitForConnection(_ descriptor: Int32, timeout: TimeInterval) -> Int32 {
    let end = timeout > 0 ? ProcessInfo.processInfo.systemUptime + timeout : nil
    var code = wait(for: POLLOUT, on: descriptor, until: end)
    if code == 0 {
      var length = socklen_t(MemoryLayout<Int32>.size)
      getsockopt(descriptor, SOL_SOCKET, SO_ERROR, &code, &length)
    }
    return code
  }

  /// Waits until `descriptor` is ready for `event`, but not longer than until the system uptime
  /// `end`. Returns 0, or the error if that fails.
  private static func wait(for event: Int32, on descriptor: Int32,
                           until end: TimeInterval?) -> Int32 {
    var request = pollfd(fd: descriptor, events: Int16(event), revents: 0)
    var ready: Int32
    repeat {
      var milliseconds: Int32 = -1
      if let end = end {
        let left = (end - ProcessInfo.processInfo.systemUptime) * 1000
        milliseconds = Int32(max(0, min(left, 1e9)).rounded(.up))
      }
      ready = poll(&request, 1, milliseconds)
    } while ready < 0 && errno == EINTR
    return ready > 0 ? 0 : ready == 0 ? ETIMEDOUT : errno
  }

  /// Runs `call`, which reads from `descriptor` or writes to it, and repeats it after a signal has
  /// ended it. Returns the result and errno.
  ///
  /// The timeout of the socket, `option`, counts from the beginning in each call. So after a
  /// signal, this waits for `event` itself, for what is left of the timeout.
  private static func repeatAfterSignals(on descriptor: Int32, event: Int32, timeout option: Int32,
                                         _ call: () -> Int) -> (result: Int, code: Int32) {
    let start = ProcessInfo.processInfo.systemUptime
    while true {
      let result = call()
      let code = errno
      guard result < 0 && code == EINTR else {
        return (result, code)
      }
      var timeout = timeval()
      var length = socklen_t(MemoryLayout<timeval>.size)
      // A file or a pipe has no timeout.
      if getsockopt(descriptor, SOL_SOCKET, option, &timeout, &length) == 0,
        timeout.tv_sec > 0 || timeout.tv_usec > 0 {
          let seconds = TimeInterval(timeout.tv_sec) + TimeInterval(timeout.tv_usec) / 1e6
          let code = wait(for: event, on: descriptor, until: start + seconds)
          guard code == 0 else {
            // The system gives EAGAIN when the timeout of a call has passed.
            return (-1, code == ETIMEDOUT ? EAGAIN : code)
          }
      }
    }
  }

  /// Has TCP send what is written to `descriptor` at once, as in the C++ and Java libraries. The
  /// protocols write value by value. Without this, TCP holds the last ones back until the other
  /// side confirms the first, which can take 40 ms.
  static func sendWithoutDelay(on descriptor: Int32) {
    var on: Int32 = 1
    setsockopt(descriptor, Int32(IPPROTO_TCP), TCP_NODELAY, &on,
               socklen_t(MemoryLayout<Int32>.size))
  }

  /// Limits how long a read or a write on `descriptor` waits. 0 sets no limit.
  static func setTimeout(_ seconds: TimeInterval, on descriptor: Int32) {
    // A time of 0 µs would set no limit, so round up.
    let microseconds = (max(0, min(seconds, 1e9)) * 1e6).rounded(.up)
    var time = timeval(tv_sec: .init(microseconds / 1e6),
                       tv_usec: .init(microseconds.truncatingRemainder(dividingBy: 1e6)))
    let size = socklen_t(MemoryLayout<timeval>.size)
    setsockopt(descriptor, SOL_SOCKET, SO_RCVTIMEO, &time, size)
    setsockopt(descriptor, SOL_SOCKET, SO_SNDTIMEO, &time, size)
  }

  public convenience init(path: String) throws {
    let socket = UnixSocket(path: path)
    guard socket.fd >= 0 && socket.connect() == 0 else {
      let reason = String(cString: strerror(errno))
      if socket.fd >= 0 {
        _ = Sys.close(socket.fd)
      }
      throw TTransportError(error: .notOpen,
                            message: "Error connecting to socket at path: \(path) (\(reason))")
    }
    self.init(socketDescriptor: socket.fd)
  }

  deinit {
    close()
  }

  public func isOpen() throws -> Bool {
    return socketDescriptor >= 0
  }

  /// The initializers connect the socket, so there is nothing left to do here.
  /// A transport that was closed cannot be opened again.
  public func open() throws {
    try checkOpen()
  }

  private func checkOpen() throws {
    guard socketDescriptor >= 0 else {
      throw TTransportError(error: .notOpen, message: "The socket is closed")
    }
  }

  public func readAll(size: Int) throws -> Data {
    var out = Data()
    while out.count < size {
      // A read can return less than asked for: ask only for what is missing.
      let chunk = try self.read(size: size - out.count)
      if chunk.isEmpty {
        close()
        throw TTransportError(error: .endOfFile)
      }
      out.append(chunk)
    }
    return out
  }

  /// Waits for data and returns what has arrived, at most `size` bytes. Returns
  /// no data once the peer has closed the connection.
  public func read(size: Int) throws -> Data {
    try checkOpen()
    guard size >= 0 else {
      throw TTransportError(error: .negativeSize, message: "Cannot read \(size) bytes")
    }
    do {
      return try readAhead.read(from: socketDescriptor, size: size)
    } catch {
      // Without a timeout, this is a non-blocking socket that has no data yet.
      if timeout == 0, case .timedOut? = (error as? TTransportError)?.error {
        throw error
      }
      close()
      throw error
    }
  }

  func borrow(size: Int) -> Data {
    // close() leaves readAhead as it is, since another thread can be waiting in read(size:).
    return socketDescriptor >= 0 ? readAhead.borrow(size: size) : Data()
  }

  func consume(size: Int) {
    readAhead.consume(size: size)
  }

  public func write(data: Data) throws {
    try checkOpen()
    do {
      try TSocketTransport.write(data, to: socketDescriptor)
    } catch {
      close()
      throw error
    }
  }

  /// Waits for data on `descriptor` and returns what has arrived, at most `size`
  /// bytes.
  static func read(from descriptor: Int32, size: Int) throws -> Data {
    var buff = Array<UInt8>.init(repeating: 0, count: min(size, maxReadSize))
    let (readBytes, code) = repeatAfterSignals(on: descriptor, event: POLLIN,
                                               timeout: SO_RCVTIMEO) {
      Sys.read(descriptor, &buff, buff.count)
    }
    guard readBytes >= 0 else {
      throw error("Reading", code)
    }
    return Data(buff[0..<readBytes])
  }

  /// Writes all of `data` to `descriptor`.
  static func write(_ data: Data, to descriptor: Int32) throws {
    var offset = 0
    while offset < data.count {
      let (written, code) = repeatAfterSignals(on: descriptor, event: POLLOUT,
                                               timeout: SO_SNDTIMEO) {
        data.withUnsafeBytes {
          Sys.write(descriptor, $0.baseAddress! + offset, data.count - offset)
        }
      }
      guard written > 0 else {
        // A write that takes nothing would go on taking nothing.
        throw error("Writing", written == 0 ? EPIPE : code)
      }
      offset += written
    }
  }

  private static func error(_ operation: String, _ code: Int32) -> TTransportError {
    let reason = String(cString: strerror(code))
    let error: TTransportError.ErrorCode
    switch code {
    // ETIMEDOUT: the system has given the connection up. A timeout of the socket gives EAGAIN.
    case EPIPE, ECONNRESET, ENOTCONN, EBADF, ETIMEDOUT: error = .notOpen
    case EAGAIN:                                        error = .timedOut
    default:                                            error = .unknown
    }
    return TTransportError(error: error, message: "\(operation) failed: \(reason)")
  }

  public func flush() throws {
    // nothing to do
  }

  public func close() {
    guard socketDescriptor >= 0 else {
      return
    }
    let descriptor = socketDescriptor
    // Once it is closed, the number may stand for something else: forget it, so
    // that a second close, for example in deinit, leaves that alone.
    socketDescriptor = -1
    shutdown(descriptor, Int32(SHUT_RDWR))
    _ = Sys.close(descriptor)
  }
}
