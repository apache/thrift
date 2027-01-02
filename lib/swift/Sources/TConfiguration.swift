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

/// The limits that a transport carries for the protocols on top of it, as in the other languages
/// (see doc/specs/thrift-tconfiguration.md).
public struct TConfiguration {
  /// 100 MB, as in the other languages
  public static let defaultMaxMessageSize = 100 * 1024 * 1024
  /// This value is used consistently across all Thrift libraries.
  public static let defaultMaxFrameSize = 16384000
  /// As in the other languages
  public static let defaultRecursionDepth = 64

  /// The most bytes that a message may have when it is read.
  public var maxMessageSize: Int

  /// The most bytes that a frame may have when `TFramedTransport` reads it. If `maxMessageSize`
  /// is smaller, that is the limit.
  public var maxFrameSize: Int

  /// How deep structs may be nested when they are read or written.
  public var recursionLimit: Int

  /// The most elements that a list, set or map may have when it is read. There is no such limit
  /// by default: what an element takes in memory can be far more than its bytes in the message,
  /// so set one if a peer may send lists of structs.
  public var maxContainerSize: Int?

  /// Every limit that is left out has its default value.
  public init(maxMessageSize: Int = TConfiguration.defaultMaxMessageSize,
              maxFrameSize: Int = TConfiguration.defaultMaxFrameSize,
              recursionLimit: Int = TConfiguration.defaultRecursionDepth,
              maxContainerSize: Int? = nil) {
    self.maxMessageSize = maxMessageSize
    self.maxFrameSize = maxFrameSize
    self.recursionLimit = recursionLimit
    self.maxContainerSize = maxContainerSize
  }
}
