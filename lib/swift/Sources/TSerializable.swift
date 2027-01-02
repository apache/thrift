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


public protocol TSerializable {

  /// TType for instance
  static var thriftType: TType { get }

  /// Read TSerializable instance from Protocol
  static func read(from proto: TProtocol) throws -> Self

  /// Write TSerializable instance to Protocol
  func write(to proto: TProtocol) throws

}

extension TSerializable {
  public static func write(_ value: Self, to proto: TProtocol) throws {
    try value.write(to: proto)
  }

  /// convenience for member access
  public var thriftType: TType { return Self.thriftType }
}

extension Hashable {
  /// Tells apart the values that hold a NaN, and is nil for all others. Such a value does not
  /// equal even itself, so a Set or a Dictionary would keep every one that is read, and compare
  /// each with all before it. TSet and TMap keep one of those that have the same key here.
  var nanKey: Int? {
    if self == self {
      return nil
    }
    return self is Double ? 0 : hashValue
  }
}

extension String {
  /// Throws if this string has a long run of combining marks. The standard library sorts each run
  /// when it hashes a string. Text has a few marks in a row at most.
  func checkCombiningMarks() throws {
    guard utf8.count > 4096 else { return }
    var run = 0
    for scalar in unicodeScalars {
      let isMark = scalar.value >= 0x300
        && scalar.properties.canonicalCombiningClass != .notReordered
      run = isMark ? run + 1 : 0
      if run > 1024 {
        throw TProtocolError(error: .invalidData,
                             message: "Too many combining marks in a key, an element or a name")
      }
    }
  }
}

/// What a protocol knows about the elements of sets and the keys of maps while it reads them.
final class TKeyReading {
  /// Whether the protocol calls check(_:) and count(_:). One from outside of this library does not.
  private let isInformed: Bool
  /// How many elements and keys the current value is part of
  private var depth = 0
  /// How many NaNs were read so far
  private(set) var numberOfNaNs = 0

  init(isInformed: Bool = true) {
    self.isInformed = isInformed
  }

  static func of(_ proto: TProtocol) -> TKeyReading {
    return (proto as? TKeyReadingProtocol)?.keyReading ?? TKeyReading(isInformed: false)
  }

  /// Call this for every string. It throws if the string is part of an element or a key and has a
  /// long run of combining marks: to hash a struct or a list is to hash all of its strings.
  func check(_ string: String) throws {
    if depth > 0 {
      try string.checkCombiningMarks()
    }
  }

  /// Call this for every double.
  func count(_ double: Double) {
    if double.isNaN {
      numberOfNaNs += 1
    }
  }

  /// Reads an element or a key.
  func read<Key: TSerializable>(from proto: TProtocol) throws -> Key {
    depth += 1
    defer { depth -= 1 }
    return try Key.read(from: proto)
  }

  /// The `nanKey` of an element or a key. Before it was read, `numberOfNaNs` was `number`.
  ///
  /// To compare a set with itself is to hash everything in it once more, and with sets inside of
  /// sets, that would happen at every level. So this only does it if there is a NaN.
  func nanKey<Key: Hashable>(of key: Key, since number: Int) throws -> Int? {
    if !isInformed {
      try (key as? String)?.checkCombiningMarks()
    } else if numberOfNaNs == number {
      return nil
    }
    return key.nanKey
  }
}

/// The protocols of this library, and the wrappers around them
protocol TKeyReadingProtocol {
  var keyReading: TKeyReading? { get }
}

/// Default read/write for primitive Thrift types:
/// Bool, Int8 (byte), Int16, Int32, Int64, Double, String

extension Bool : TSerializable {
  public static var thriftType: TType { return .bool }

  public static func read(from proto: TProtocol) throws -> Bool {
    return try proto.read()
  }

  public func write(to proto: TProtocol) throws {
    try proto.write(self)
  }
}

extension Int8 : TSerializable {
  public static var thriftType: TType { return .i8 }

  public static func read(from proto: TProtocol) throws -> Int8 {
    return try proto.read() as Int8
  }

  public func write(to proto: TProtocol) throws {
    try proto.write(Int8(self))
  }
}

extension Int16 : TSerializable {
  public static var thriftType: TType { return .i16 }

  public static func read(from proto: TProtocol) throws -> Int16 {
    return try proto.read()
  }

  public func write(to proto: TProtocol) throws {
    try proto.write(self)
  }
}

extension Int32 : TSerializable {
  public static var thriftType: TType { return .i32 }

  public static func read(from proto: TProtocol) throws -> Int32 {
    return try proto.read()
  }

  public func write(to proto: TProtocol) throws {
    try proto.write(self)
  }
}


extension Int64 : TSerializable {
  public static var thriftType: TType { return .i64 }

  public static func read(from proto: TProtocol) throws -> Int64 {
    return try proto.read()
  }

  public func write(to proto: TProtocol) throws {
    try proto.write(self)
  }
}

extension Double : TSerializable {
  public static var thriftType: TType { return .double }

  public static func read(from proto: TProtocol) throws -> Double {
    return try proto.read()
  }

  public func write(to proto: TProtocol) throws {
    try proto.write(self)
  }
}

extension String : TSerializable {
  public static var thriftType: TType { return .string }

  public static func read(from proto: TProtocol) throws -> String {
    return try proto.read()
  }

  public func write(to proto: TProtocol) throws {
    try proto.write(self)
  }
}

extension UUID : TSerializable {
  public static var thriftType: TType { .uuid }

  public static func read(from proto: TProtocol) throws -> UUID {
    return try proto.read()
  }

  public func write(to proto: TProtocol) throws {
    try proto.write(self)
  }
}
