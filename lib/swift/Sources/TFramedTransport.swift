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

public class TFramedTransport: TTransport, TLendingTransport {
  public static let headerSize    = 4
  public static let initFrameSize = 1024

  public var transport: TTransport {
    didSet { lender = transport as? TLendingTransport }
  }
  /// The transport, if it can lend what it has in memory
  private var lender: TLendingTransport?
  private var writeBuffer = Data()
  private var ownConfiguration: TConfiguration?

  /// The limits of the transport underneath, unless this one has been given its own.
  public var configuration: TConfiguration {
    get { return ownConfiguration ?? transport.configuration }
    set { ownConfiguration = newValue }
  }

  /// The largest frame to read, instead of `configuration.maxFrameSize`
  private let maxSize: Int?
  /// What is left of the current frame
  private(set) var remainingBytes = 0


  public init(transport: TTransport, maxSize: Int) {
    self.transport = transport
    lender = transport as? TLendingTransport
    self.maxSize = maxSize
  }

  public init(transport: TTransport) {
    self.transport = transport
    lender = transport as? TLendingTransport
    self.maxSize = nil
  }

  func readHeader() throws {
    let read = try transport.readAll(size: TFramedTransport.headerSize)
    let size = Int32(bitPattern: decodeFrameSize(data: Data(read)))
    if size < 0 {
        try close()
        throw TTransportError(error: .negativeSize,
                              message:  "Read a negative frame size (\(size))!")
    }

    let limit = min(maxSize ?? configuration.maxFrameSize, configuration.maxMessageSize)
    if size > limit {
        try close()
        throw TTransportError(error: .sizeLimit(limit: limit, got: Int(size)))
    }
    remainingBytes = Int(size)
  }

  /// Mark: - TTransport

  public func read(size: Int) throws -> Data {
    while (remainingBytes <= 0) {
        try readHeader()
    }

    let data = try transport.readAll(size: min(size, remainingBytes))
    remainingBytes -= data.count
    return data
  }

  func borrow(size: Int) -> Data {
    return lender?.borrow(size: min(size, max(0, remainingBytes))) ?? Data()
  }

  func consume(size: Int) {
    lender?.consume(size: size)
    remainingBytes -= size
  }

  public func flush() throws {
    // copy buffer and reset
    let buff = writeBuffer
    writeBuffer = Data()

    let frameSize = try encodeFrameSize(size: buff.count)

    try transport.write(data: frameSize)
    try transport.write(data: buff)
    try transport.flush()
  }

  public func write(data: Data) throws {
    writeBuffer.append(data)
  }



  func encodeFrameSize(size: Int) throws -> Data {
    guard size <= Int32.max else {
      throw TTransportError(error: .sizeLimit(limit: Int(Int32.max), got: size))
    }
    var data = Data()
    data.append(Data([UInt8(0xff & (size >> 24))]))
    data.append(Data([UInt8(0xff & (size >> 16))]))
    data.append(Data([UInt8(0xff & (size >> 8))]))
    data.append(Data([UInt8(0xff & (size))]))

    return data
  }

  private func decodeFrameSize(data: Data) -> UInt32 {
    var size: UInt32
    size  = (UInt32(data[0] & 0xff) << 24)
    size |= (UInt32(data[1] & 0xff) << 16)
    size |= (UInt32(data[2] & 0xff) <<  8)
    size |= (UInt32(data[3] & 0xff))
    return size
  }

  public func close() throws {
    try transport.close()
  }

  public func open() throws {
    try transport.open()
  }

  public func isOpen() throws -> Bool {
    return try transport.isOpen()
  }
}
