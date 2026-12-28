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

import Foundation

#if os(OSX) || os(iOS) || os(watchOS) || os(tvOS)
  import Darwin
#elseif os(Linux) || os(FreeBSD) || os(PS4) || os(Android)
  import Glibc
#endif

/// TFileTransport
/// Foundation-less Swift File transport.
/// Uses C fopen/fread/fwrite,
/// provided by Glibc in linux and Darwin on OSX/iOS
public class TFileTransport: TTransport {
  /// The limits for what the protocols read from this transport.
  public var configuration = TConfiguration()

  // Non-optional: since Swift 6, Glibc imports fread/fwrite/fclose with a
  // nonnull FILE* (as Darwin already did), so an optional handle no longer
  // compiles on Linux.
  let fileHandle: UnsafeMutablePointer<FILE>

  public init (fileHandle: UnsafeMutablePointer<FILE>) {
    self.fileHandle = fileHandle
  }

  public convenience init(filename: String) throws {
    // "r+" opens an existing file for reading and writing, and "r" one that the program may only
    // read, such as a file in an app bundle. Writing to that fails.
    guard let fileHandle = fopen(filename, "r+") ?? fopen(filename, "r") else {
      throw TTransportError(error: .notOpen)
    }
    self.init(fileHandle: fileHandle)
  }

  deinit {
    fclose(fileHandle)
  }

  public func readAll(size: Int) throws -> Data {
    let read = try self.read(size: size)

    if read.count != size {
      throw TTransportError(error: .endOfFile)
    }
    return read
  }

  public func read(size: Int) throws -> Data {
    guard size > 0 else {
      return Data()
    }
    var data = Data()
    // The size can come from the data, so it must not decide how much memory this takes.
    var buffer = [UInt8](repeating: 0, count: min(size, TSocketTransport.maxReadSize))
    while data.count < size {
      let count = fread(&buffer, 1, min(buffer.count, size - data.count), fileHandle)
      if count == 0 {
        let reason = String(cString: strerror(errno))
        guard feof(fileHandle) != 0 else {
          throw TTransportError(error: .unknown, message: "Reading failed: \(reason)")
        }
        break
      }
      data.append(contentsOf: buffer[0..<count])
    }
    if data.isEmpty {
      throw TTransportError(error: .endOfFile)
    }
    return data
  }

  public func write(data: Data) throws {
    guard !data.isEmpty else {
      return
    }
    let bytesWritten = data.withUnsafeBytes {
      fwrite($0.baseAddress!, 1, data.count, fileHandle)
    }
    if bytesWritten != data.count {
      throw TTransportError(error: .unknown)
    }
  }

  public func flush() throws {
    if fflush(fileHandle) != 0 {
      throw TTransportError(error: .unknown)
    }
  }
}
