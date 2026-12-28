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

/// A transport that can lend the data that it already has in memory, like `borrow` and `consume` in
/// C++. So a protocol does not have to ask it for every byte.
protocol TLendingTransport {
  /// Returns at most `size` bytes that can be read without waiting for the peer, maybe none.
  func borrow(size: Int) -> Data

  /// Takes the first `size` bytes of these as read.
  func consume(size: Int)
}

extension TLendingTransport {
  /// Takes the next `size` bytes, if all of them are in memory. The result is a slice of what the
  /// transport has: copy it if a program gets it, or the whole message stays in memory.
  func take(size: Int) -> Data? {
    let bytes = borrow(size: size)
    guard bytes.count == size else {
      return nil
    }
    consume(size: size)
    return bytes
  }
}

extension Data {
  /// Returns at most `size` of the bytes that come after the first `offset` ones, without a copy.
  @inline(__always)
  func lend(size: Int, after offset: Int) -> Data {
    guard size > 0 && offset < count else {
      return Data()
    }
    // These bytes may be a slice of a larger buffer, whose first index is not 0.
    let start = startIndex + offset
    return self[start..<start + Swift.min(size, count - offset)]
  }
}

/// What a transport has read from its socket before anybody asked for it.
///
/// The protocols read most values on their own, and TJSONProtocol even most characters. A system
/// call for each of them takes longer than everything else. Only for a socket that nobody else
/// reads from.
struct TReadAhead {
  private var bytes = Data()
  /// How many of them have been read
  private var position = 0

  /// Returns what is left, at most `size` bytes. If nothing is, this waits for data on
  /// `descriptor`, and returns none once the peer has closed the connection.
  mutating func read(from descriptor: Int32, size: Int) throws -> Data {
    if position == bytes.count {
      guard size > 0 && size < TSocketTransport.maxReadSize else {
        return try TSocketTransport.read(from: descriptor, size: size)
      }
      bytes = try TSocketTransport.read(from: descriptor, size: TSocketTransport.maxReadSize)
      position = 0
    }
    let data = bytes.subdata(in: position..<position + min(size, bytes.count - position))
    consume(size: data.count)
    return data
  }

  func borrow(size: Int) -> Data {
    return bytes.lend(size: size, after: position)
  }

  mutating func consume(size: Int) {
    position += size
    if position == bytes.count {
      // A connection can be idle for a long time.
      self = TReadAhead()
    }
  }
}
