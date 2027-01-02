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

/// Reads from a file handle and writes to one. They can stand for a socket, a file or a pipe.
///
/// Once nobody reads from a pipe any more, a write to it raises SIGPIPE, which ends the program by
/// default. With `signal(SIGPIPE, SIG_IGN)`, the write throws an error instead. A write to a socket
/// always does.
public class TFileHandleTransport: TTransport, TLendingTransport {
  /// The limits for what the protocols read from this transport.
  public var configuration = TConfiguration()

  var inputFileHandle: FileHandle
  var outputFileHandle: FileHandle
  /// Only for a connection of the server: anybody can read from another handle as well.
  private var readAhead: TReadAhead?

  public init(inputFileHandle: FileHandle, outputFileHandle: FileHandle) {
    self.inputFileHandle = inputFileHandle
    self.outputFileHandle = outputFileHandle
  }

  public convenience init(fileHandle: FileHandle) {
    self.init(inputFileHandle: fileHandle, outputFileHandle: fileHandle)
  }

  /// For a socket that only this transport reads from
  convenience init(connection: FileHandle) {
    self.init(fileHandle: connection)
    readAhead = TReadAhead()
  }

  // FileHandle's own readData(ofLength:) and write(_:) have no way to report an error.
  // The null device is the only handle without a descriptor.

  public func read(size: Int) throws -> Data {
    var data = Data()
    if inputFileHandle === FileHandle.nullDevice {
      return data
    }
    while data.count < size {
      let (descriptor, missing) = (inputFileHandle.fileDescriptor, size - data.count)
      let read = try readAhead?.read(from: descriptor, size: missing)
        ?? TSocketTransport.read(from: descriptor, size: missing)
      data.append(read)
      if read.count == 0 {
        break
      }
    }
    return data
  }

  func borrow(size: Int) -> Data {
    return readAhead?.borrow(size: size) ?? Data()
  }

  func consume(size: Int) {
    readAhead?.consume(size: size)
  }

  public func write(data: Data) throws {
    if outputFileHandle === FileHandle.nullDevice {
      return
    }
    try TSocketTransport.write(data, to: outputFileHandle.fileDescriptor)
  }

  public func flush() throws {
    return
  }
}
