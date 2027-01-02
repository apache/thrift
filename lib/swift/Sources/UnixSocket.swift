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

private struct Sys {
#if os(Linux)
  static let read = Glibc.read
  static let write = Glibc.write
  static let close = Glibc.close
  static let socket = Glibc.socket
  static let connect = Glibc.connect
  static let bind = Glibc.bind
  static let recv = Glibc.recv
#else
  static let read = Darwin.read
  static let write = Darwin.write
  static let close = Darwin.close
  static let socket = Darwin.socket
  static let connect = Darwin.connect
  static let bind = Darwin.bind
  static let recv = Darwin.recv
#endif
}


public class UnixSocket {
  /// The socket, or -1 if it could not be created. errno has the reason then.
  public var fd: Int32
  private var socketAddress: sockaddr_un

  /// Creates a socket for `path`, which must fit into a socket address: that has
  /// room for 107 bytes on Linux and for 103 on Apple platforms.
  public init(path: String) {
    socketAddress = sockaddr_un()
    socketAddress.sun_family = sa_family_t(AF_UNIX)

    // A zero byte would end the path. On Linux, an address without a path is one of its own.
    guard !path.isEmpty, !path.utf8.contains(0) else {
      fd = -1
      errno = EINVAL
      return
    }

    let lengthOfPath = path.withCString { Int(strlen($0)) }

    guard lengthOfPath < MemoryLayout.size(ofValue: socketAddress.sun_path) else {
      fd = -1
      errno = ENAMETOOLONG
      return
    }

    _ = withUnsafeMutablePointer(to: &socketAddress.sun_path.0) { ptr in
      path.withCString {
        strncpy(ptr, $0, lengthOfPath)
      }
    }

#if os(Linux)
    fd = Sys.socket(AF_UNIX, 1 /*SOCK_STREAM*/, 0);
#else
    fd = Sys.socket(AF_UNIX, SOCK_STREAM, 0);
#endif
  }

  public func connect() -> Int32 {
    return withSocketAddress { address, length in
      var result: Int32
      repeat {
        result = Sys.connect(fd, address, length)
      } while result != 0 && errno == EINTR
      return result
    }
  }

  public func bind() -> Int32 {
    return withSocketAddress { Sys.bind(fd, $0, $1) }
  }

  private func withSocketAddress(_ body: (UnsafePointer<sockaddr>, socklen_t) -> Int32) -> Int32 {
    return withUnsafePointer(to: &socketAddress) {
      $0.withMemoryRebound(to: sockaddr.self, capacity: 1) {
        body($0, socklen_t(MemoryLayout<sockaddr_un>.size))
      }
    }
  }
}
