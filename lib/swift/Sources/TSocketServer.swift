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

public let TSocketServerClientConnectionFinished = "TSocketServerClientConnectionFinished"
public let TSocketServerProcessorKey = "TSocketServerProcessor"
public let TSocketServerTransportKey = "TSocketServerTransport"

/// Runs `body` on a thread of its own. Returns false if the process cannot have
/// another thread, which Foundation's Thread does not tell.
private func startThread(_ body: @escaping () -> Void) -> Bool {
  final class Context {
    let body: () -> Void
    init(_ body: @escaping () -> Void) { self.body = body }
  }
  let context = Unmanaged.passRetained(Context(body))
  #if os(Linux)
  var thread = pthread_t()
  #else
  var thread: pthread_t?
  #endif
  var attributes = pthread_attr_t()
  pthread_attr_init(&attributes)
  defer { pthread_attr_destroy(&attributes) }
  pthread_attr_setdetachstate(&attributes, Int32(PTHREAD_CREATE_DETACHED))
  // The default is 8 MiB on Linux, but 512 KiB on Apple platforms. In a debug build, that is too
  // little for a struct with 100 fields that is nested as deep as the default limit allows. A stack
  // only takes memory for what is used of it, but 32-bit platforms are short of addresses.
  pthread_attr_setstacksize(&attributes, Int.bitWidth > 32 ? 8 << 20 : 2 << 20)
  let code = pthread_create(&thread, &attributes, { argument in
    // This is an Optional on Linux, but not on Apple platforms.
    let context = (argument as UnsafeMutableRawPointer?)!
    Unmanaged<Context>.fromOpaque(context).takeRetainedValue().body()
    return nil
  }, context.toOpaque())
  if code != 0 {
    context.release()
  }
  return code == 0
}

#if !canImport(ObjectiveC)
/// Only Objective-C has objects that wait in a pool for their release.
private func autoreleasepool(_ body: () throws -> Void) rethrows {
  try body()
}
#endif

/// The error of a server that cannot start on `path`. errno has the reason.
private func startError(_ step: String, _ path: String) -> TTransportError {
  let reason = String(cString: strerror(errno))
  let message = "Could not \(step) \(path) (\(reason))"
  print("TSocketServer: \(message)")
  return TTransportError(error: .notOpen, message: message)
}

/// In the server, `close` is the name of a method.
private func closeDescriptor(_ descriptor: Int32) {
  close(descriptor)
}

open class TSocketServer<InProtocol: TProtocol, OutProtocol: TProtocol, Processor: TProcessor> {
  var socketFileHandle: FileHandle
  let processor: Processor
  /// The limits for what the server reads from its clients.
  public let configuration: TConfiguration
  /// The most seconds that the server waits for a client to send or to take data.
  /// Then it ends the connection. 0, the default, sets no limit.
  public let clientTimeout: TimeInterval
  private let acceptQueue = DispatchQueue(label: "TSocketServer.accept")
  private var acceptSource: DispatchSourceRead?
  /// How many milliseconds to wait after accept has failed. It starts at 5 and
  /// doubles up to 1000, as in the C++ library.
  private var acceptPause: useconds_t = 0

  private let lock = NSLock()
  /// The descriptors of the connected clients. The lock guards this and isStopped.
  private var clients = Set<Int32>()
  private var isStopped = false
  /// Gets a signal when the listening socket is closed.
  private let listenerClosed = DispatchSemaphore(value: 0)

  public init(port: Int,
              inProtocol: InProtocol.Type,
              outProtocol: OutProtocol.Type,
              processor: Processor,
              configuration: TConfiguration = TConfiguration(),
              clientTimeout: TimeInterval = 0) throws {
    self.processor = processor
    self.configuration = configuration
    self.clientTimeout = clientTimeout
    guard let port = UInt16(exactly: port) else {
      throw TTransportError(error: .notOpen, message: "Invalid port: \(port)")
    }

    // create a socket
    #if os(Linux)
      let sock = CFSocketCreate(kCFAllocatorDefault, PF_INET, Int32(SOCK_STREAM.rawValue), Int32(IPPROTO_TCP), 0, nil, nil)
    #else
      let sock = CFSocketCreate(kCFAllocatorDefault, PF_INET, SOCK_STREAM, IPPROTO_TCP, 0, nil, nil)
    #endif
    if sock != nil {
      CFSocketSetSocketFlags(sock, CFSocketGetSocketFlags(sock) & ~CFOptionFlags(kCFSocketCloseOnInvalidate))

      let fd = CFSocketGetNative(sock)
      // wrap it in a file handle, which closes it if this throws
      socketFileHandle = FileHandle(fileDescriptor: fd, closeOnDealloc: true)

      var yes = 1
      setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &yes, UInt32(MemoryLayout<Int>.size))
      let networkPort = in_port_t(port.bigEndian)
      #if os(Linux)
        var addr = sockaddr_in(sin_family: sa_family_t(AF_INET),
                               sin_port: networkPort,
                               sin_addr: in_addr(s_addr: in_addr_t(0)),
                               sin_zero: (0, 0, 0, 0, 0, 0, 0, 0))
      #else
        var addr = sockaddr_in(sin_len: UInt8(MemoryLayout<sockaddr_in>.size),
                               sin_family: sa_family_t(AF_INET),
                               sin_port: networkPort,
                               sin_addr: in_addr(s_addr: in_addr_t(0)),
                               sin_zero: (0, 0, 0, 0, 0, 0, 0, 0))
      #endif

      let cfaddr = withUnsafeBytes(of: &addr) {
        CFDataCreate(kCFAllocatorDefault, $0.bindMemory(to: UInt8.self).baseAddress, $0.count)
      }
      if CFSocketSetAddress(sock, cfaddr) != CFSocketError.success { //kCFSocketSuccess {
        CFSocketInvalidate(sock)
        print("TSocketServer: Could not bind to address")
        throw TTransportError(error: .notOpen, message: "Could not bind to address")
      }

    } else {
      print("TSocketServer: No server socket")
      throw TTransportError(error: .notOpen, message: "Could not create socket")
    }

    // throw away our socket
    CFSocketInvalidate(sock)

    print("TSocketServer: Listening on TCP port \(port)")

    startAccepting()
  }

  /// Listens on a Unix domain socket. The system creates the file `path`, which must not exist yet.
  /// It stays when the server stops: remove it before you start another server there.
  public init(path: String,
              inProtocol: InProtocol.Type,
              outProtocol: OutProtocol.Type,
              processor: Processor,
              configuration: TConfiguration = TConfiguration(),
              clientTimeout: TimeInterval = 0) throws {
      self.processor = processor
      self.configuration = configuration
      self.clientTimeout = clientTimeout
      // create a socket
      let socket = UnixSocket(path: path)
      let fd = socket.fd

      if fd == -1 {
          throw startError("create a socket for", path)
      }

      // wrap it in a file handle, which closes it if this throws
      socketFileHandle = FileHandle(fileDescriptor: fd, closeOnDealloc: true)

      guard socket.bind() == 0 else {
          throw startError("bind to", path)
      }
      guard listen(fd, 1024) == 0 else {
          throw startError("listen on", path)
      }

      startAccepting()

      print("TSocketServer: Listening on unix path \(path)")
  }

  /// Stops the server, which runs until then. It accepts no more clients, and when
  /// this returns, its port is free again. A client still gets the answer to a call
  /// that the server is working on, and then its connection ends.
  public func stop() {
    lock.withLock {
      isStopped = true
      // The next read finds the end of the connection.
      clients.forEach { shutdown($0, Int32(SHUT_RD)) }
    }
    acceptSource?.cancel()
    listenerClosed.wait()
    // Others can call this as well, now or later.
    listenerClosed.signal()
  }

  /// Accepts a client whenever one is waiting.
  private func startAccepting() {
    let listener = socketFileHandle.fileDescriptor
    _ = fcntl(listener, F_SETFL, fcntl(listener, F_GETFL) | O_NONBLOCK)
    let source = DispatchSource.makeReadSource(fileDescriptor: listener, queue: acceptQueue)
    // These keep the server alive until it is stopped.
    source.setEventHandler { self.acceptClient(from: listener) }
    source.setCancelHandler {
      self.close(self.socketFileHandle)
      self.listenerClosed.signal()
    }
    // A client can come at once, and createTransport can call stop().
    acceptSource = source
    source.resume()
  }

  private func acceptClient(from listener: Int32) {
    let client = accept(listener, nil, nil)
    guard client >= 0 else {
      return acceptFailed(errno)
    }
    acceptPause = 0
    // On Apple platforms, the client's socket takes O_NONBLOCK from the listening one.
    _ = fcntl(client, F_SETFL, fcntl(client, F_GETFL) & ~O_NONBLOCK)
    TSocketTransport.sendWithoutDelay(on: client)
    TSocketTransport.setTimeout(clientTimeout, on: client)
    connectionAccepted(FileHandle(fileDescriptor: client, closeOnDealloc: false))
  }

  private func acceptFailed(_ code: Int32) {
    switch code {
    case EAGAIN, EINTR, ECONNABORTED, EPROTO:
      // The client has left before it was accepted. Others can follow.
      break
    default:
      // The process is out of descriptors or memory, for example. The client goes on
      // waiting, so without a pause the server would try again all the time.
      if acceptPause == 0 {
        print("TSocketServer: Could not accept a client: \(String(cString: strerror(code)))")
      }
      acceptPause = min(max(acceptPause * 2, 5), 1000)
      usleep(acceptPause * 1000)
    }
  }

  func connectionAccepted(_ clientSocket: FileHandle) {
    let descriptor = clientSocket.fileDescriptor
    lock.withLock { _ = clients.insert(descriptor) }
    // A thread of its own, as in the TThreadedServer of the other languages: a client keeps it
    // until it leaves, and dispatch has a limited number of threads.
    if !startThread({ self.handleClientConnection(clientSocket, descriptor) }) {
      print("TSocketServer: Could not start a thread for a client")
      lock.withLock { _ = clients.remove(descriptor) }
      close(clientSocket)
    }
  }

  /// The transport for a client. The server closes `fileHandle` once it is done with the client,
  /// unless this returns a TSocketTransport with the descriptor of `fileHandle`, which closes that
  /// itself, or a TFramedTransport around one. Any other transport that closes its descriptor needs
  /// one of its own: `dup(fileHandle.fileDescriptor)`.
  open func createTransport(fileHandle: FileHandle) -> TTransport {
    let transport = TFileHandleTransport(connection: fileHandle)
    transport.configuration = configuration
    return transport
  }

  /// Whether `transport` closes `descriptor` itself, or has done so already.
  private func closes(_ transport: TTransport, _ descriptor: Int32) -> Bool {
    if let framed = transport as? TFramedTransport {
      return closes(framed.transport, descriptor)
    }
    return (transport as? TSocketTransport)?.originalDescriptor == descriptor
  }

  /// Has stop() end a client's connection through the descriptor `new` instead of `old`.
  private func replaceClient(_ old: Int32, with new: Int32) {
    lock.withLock {
      clients.remove(old)
      clients.insert(new)
    }
  }

  private func handleClientConnection(_ clientSocket: FileHandle, _ descriptor: Int32) {
    // A transport that closes its descriptor does so as soon as it fails, even before
    // createTransport returns, and then something else can get the number. The server uses a
    // duplicate until it knows that it closes the descriptor itself.
    var ownDescriptor = dup(descriptor)
    replaceClient(descriptor, with: ownDescriptor)
    let transport = createTransport(fileHandle: clientSocket)
    let transportCloses = closes(transport, descriptor)
    if !transportCloses {
      replaceClient(ownDescriptor, with: descriptor)
      closeDescriptor(ownDescriptor)
      ownDescriptor = descriptor
    }
    let inProtocol = InProtocol(on: transport)
    let outProtocol = OutProtocol(on: transport)

    if ownDescriptor < 0 {
      // stop() could not end this connection, so end it now.
      print("TSocketServer: Could not serve a client: too many open files")
    }
    do {
      while ownDescriptor >= 0 && lock.withLock({ !isStopped }) {
        // Without a pool, what a handler leaves to one would stay until the client leaves.
        try autoreleasepool {
          try processor.process(on: inProtocol, outProtocol: outProtocol)
        }
      }
    } catch let error {
      if !isEndOfConnection(error, ownDescriptor) {
        print("Error processing request: \(error)")
      }
    }
    lock.withLock { _ = clients.remove(ownDescriptor) }
    try? transport.close()
    if transportCloses {
      closeDescriptor(ownDescriptor)
    } else {
      close(clientSocket)
    }
    DispatchQueue.main.async {
      NotificationCenter.default
        .post(name: Notification.Name(rawValue: TSocketServerClientConnectionFinished),
              object: nil,
              userInfo: [TSocketServerProcessorKey: self.processor,
                         TSocketServerTransportKey: transport])
    }
  }

  /// Whether `error` only means that the client has left, or stop() was called.
  private func isEndOfConnection(_ error: Error, _ descriptor: Int32) -> Bool {
    // The protocols pass an error of the transport on as an unknown one.
    if let error = error as? TProtocolError {
      guard case .unknown = error.error else {
        return false
      }
    } else if !(error is TTransportError) {
      return false
    }
    var byte: UInt8 = 0
    let count = recv(descriptor, &byte, 1, Int32(MSG_PEEK) | Int32(MSG_DONTWAIT))
    // A client that leaves before its answer is written resets the connection.
    return count == 0 || (count < 0 && errno == ECONNRESET)
  }

  /// Closes `socket` even if the program still has a reference to it.
  private func close(_ socket: FileHandle) {
    if #available(macOS 10.15.4, iOS 13.4, watchOS 6.2, tvOS 13.4, *) {
      // closeFile() has no way to report an error.
      try? socket.close()
    } else {
      socket.closeFile()
    }
  }
}

public class TFramedSocketServer<InProtocol: TProtocol, OutProtocol: TProtocol, Processor: TProcessor>: TSocketServer<InProtocol, OutProtocol, Processor> {
  open override func createTransport(fileHandle: FileHandle) -> TTransport {
    return TFramedTransport(transport: super.createTransport(fileHandle: fileHandle))
  }
}
