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

/// Holds what a protocol reads of a message to the `TConfiguration` of the transport. Outside of
/// a message, every struct and every single value has a budget of its own.
struct TMessageBudget {
  /// How many bytes the current message may still have
  private(set) var bytesLeft = TConfiguration.defaultMaxMessageSize
  /// The transport, if it reads frames
  private var framed: TFramedTransport?
  /// A message has begun, but not the struct in it.
  private var isMessageOpen = false

  private mutating func start<P: TProtocol>(in proto: P) {
    bytesLeft = proto.transport.configuration.maxMessageSize
    framed = proto.transport as? TFramedTransport
  }

  mutating func beginMessage<P: TProtocol>(in proto: P) {
    start(in: proto)
    isMessageOpen = true
  }

  mutating func endMessage() {
    isMessageOpen = false
  }

  /// Call this when a struct begins. The outermost one belongs to the message that has begun
  /// before it, or gets a new budget, also if an error has ended what was read before.
  mutating func beginStruct<P: TProtocol>(in proto: P) {
    guard proto.recursionDepth == 1 else { return }
    if isMessageOpen {
      isMessageOpen = false
    } else {
      start(in: proto)
    }
  }

  /// Call this when a value begins.
  mutating func beginValue<P: TProtocol>(in proto: P) {
    if proto.recursionDepth == 0 && !isMessageOpen {
      start(in: proto)
    }
  }

  /// Takes bytes that are about to be read from the budget.
  mutating func take<P: TProtocol>(_ bytes: Int, in proto: P) throws {
    try check(Int64(bytes), in: proto)
    bytesLeft -= bytes
  }

  /// Checks that the message may still have that many bytes.
  private func check<P: TProtocol>(_ bytes: Int64, in proto: P) throws {
    guard bytes <= Int64(bytesLeft) else {
      let limit = proto.transport.configuration.maxMessageSize
      let size = Int64(limit - bytesLeft) + bytes
      throw TProtocolError(error: .sizeLimit(limit: limit, got: Int(clamping: size)),
                           message: "Maximum message size exceeded")
    }
  }

  /// Checks a size that was read from a message: that many bytes have to fit in the rest of the
  /// message, and of the frame if there is one.
  func checkSize<P: TProtocol>(_ bytes: Int64, in proto: P) throws {
    try check(bytes, in: proto)
    if let framed = framed, bytes > framed.remainingBytes {
      throw TProtocolError(error: .sizeLimit(limit: framed.remainingBytes,
                                             got: Int(clamping: bytes)),
                           message: "The frame is too short for the size that was read")
    }
  }

  /// Checks the number of elements of a list, set or map. An element takes at least
  /// `elementSize` bytes.
  func checkContainer<P: TProtocol>(_ count: Int32, elementSize: Int, in proto: P) throws {
    if let limit = proto.transport.configuration.maxContainerSize, count > limit {
      throw TProtocolError(error: .sizeLimit(limit: limit, got: Int(count)),
                           message: "Maximum container size exceeded")
    }
    try checkSize(Int64(count) * Int64(elementSize), in: proto)
  }
}

extension TTransport {
  /// Reads `size` bytes in pieces, so that memory is reserved for what has arrived and not for a
  /// size that a peer has only declared. The indices of the result start at 0, also if the
  /// transport returns slices of a larger buffer.
  func readPieces(size: Int) throws -> Data {
    let pieceSize = 64 * 1024
    var data = Data()
    while data.count < size {
      let piece = try readAll(size: min(size - data.count, pieceSize))
      if piece.count == size && piece.startIndex == 0 {
        return piece
      }
      guard !piece.isEmpty else {
        throw TTransportError(error: .endOfFile)
      }
      data.append(piece)
    }
    return data
  }
}
