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

import XCTest
import Foundation
@testable import Thrift

/// Counts how often a protocol turns to its transport.
class CountingTransport: TMemoryBufferTransport {
    var calls = 0

    override func read(size: Int) throws -> Data {
        calls += 1
        return try super.read(size: size)
    }

    override func write(data: Data) throws {
        calls += 1
        try super.write(data: data)
    }
}

/// Gives no more than it is asked for, like the transports of other programs.
class PlainTransport: TTransport {
    private let memory: TMemoryBufferTransport
    var configuration: TConfiguration

    init(_ memory: TMemoryBufferTransport) {
        self.memory = memory
        configuration = memory.configuration
    }

    func read(size: Int) throws -> Data { return try memory.read(size: size) }
    func write(data: Data) throws { try memory.write(data: data) }
    func flush() throws { }
}

class TJSONProtocolTests: XCTestCase {
    var transport: TMemoryBufferTransport = TMemoryBufferTransport(flushHandler: {
        $0.reset(readBuffer: $1)
    })

    var proto: TJSONProtocol!

    override func setUp() {
      super.setUp()
      proto = TJSONProtocol(on: transport)
      transport.reset()
    }

    override func tearDown() {
      super.tearDown()
      transport.reset()
    }

    func testContainerSizesOutOfRangeAreRejected() {
        for json in ["[\"i32\",-1]", "[\"i32\",4294967296]"] {
            transport.reset(readBuffer: json.data(using: .utf8)!)
            proto = TJSONProtocol(on: transport)
            XCTAssertThrowsError(try proto.readListBegin(), "accepted the list header \(json)")
        }
    }

    func testIntegersThatDoNotFitAreRejected() {
        transport.reset(readBuffer: "300".data(using: .utf8)!)
        proto = TJSONProtocol(on: transport)
        XCTAssertThrowsError(try proto.read() as Int8)

        transport.reset(readBuffer: "4294967296".data(using: .utf8)!)
        proto = TJSONProtocol(on: transport)
        XCTAssertThrowsError(try proto.read() as Int32)
    }

    func testUInt8WriteRead() {
      let writeVal: UInt8 = 250
      try? proto.write(writeVal)
      try? transport.flush()

      let readVal: UInt8 = (try? proto.read()) ?? 0
      XCTAssertEqual(writeVal, readVal, "Error with UInt8, wrote \(writeVal) but read \(readVal)")
    }

    func testInt8WriteRead() {
      let writeVal: Int8 = -120
      try? proto.write(writeVal)
      try? transport.flush()

      let readVal: Int8 = (try? proto.read()) ?? 0
      XCTAssertEqual(writeVal, readVal, "Error with UInt8, wrote \(writeVal) but read \(readVal)")
    }

    func testInt16WriteRead() {
      let writeVal: Int16 = 12312
      try? proto.write(writeVal)
      try? transport.flush()
      let readVal: Int16 = (try? proto.read()) ?? 0
      XCTAssertEqual(writeVal, readVal, "Error with Int16, wrote \(writeVal) but read \(readVal)")
    }

    func testInt32WriteRead() {
      let writeVal: Int32 = 2029234
      try? proto.write(writeVal)
      try? transport.flush()

      let readVal: Int32 = (try? proto.read()) ?? 0
      XCTAssertEqual(writeVal, readVal, "Error with Int32, wrote \(writeVal) but read \(readVal)")
    }

    func testInt64WriteRead() {
      let writeVal: Int64 = 234234981374134
      try? proto.write(writeVal)
      try? transport.flush()

      let readVal: Int64 = (try? proto.read()) ?? 0
      XCTAssertEqual(writeVal, readVal, "Error with Int64, wrote \(writeVal) but read \(readVal)")
    }

    func testDoubleWriteRead() {
      let writeVal: Double = 3.1415926
      try? proto.write(writeVal)
      try? transport.flush()

      let readVal: Double = (try? proto.read()) ?? 0.0
      XCTAssertEqual(writeVal, readVal, "Error with Double, wrote \(writeVal) but read \(readVal)")
    }

    func testBoolWriteRead() {
      let writeVal: Bool = true
      try? proto.write(writeVal)
      try? transport.flush()

      let readVal: Bool = (try? proto.read()) ?? false
      XCTAssertEqual(writeVal, readVal, "Error with Bool, wrote \(writeVal) but read \(readVal)")
    }

    func testStringWriteRead() {
      let writeVal: String = "Hello World"
      try? proto.write(writeVal)
      try? transport.flush()

      let readVal: String
      do {
        readVal = try proto.read()
      } catch let error {
        XCTAssertFalse(true, "Error reading \(error)")
        return
      }

      XCTAssertEqual(writeVal, readVal, "Error with String, wrote \(writeVal) but read \(readVal)")
    }

    func testStringWriteRead2() {
      let writeVal: String = "你好世界 means hello world!"
      try? proto.write(writeVal)
      try? transport.flush()

      let readVal: String
      do {
        print(writeVal)
        readVal = try proto.read()
        print(readVal)
      } catch let error {
        XCTAssertFalse(true, "Error reading \(error)")
        return
      }

      XCTAssertEqual(writeVal, readVal, "Error with String, wrote \(writeVal) but read \(readVal)")
    }

    func testDataWriteRead() {
      let writeVal: Data = "Data World".data(using: .utf8)!
      try? proto.write(writeVal)
      try? transport.flush()

      let readVal: Data = (try? proto.read()) ?? "Goodbye World".data(using: .utf8)!
      XCTAssertEqual(writeVal, readVal, "Error with Data, wrote \(writeVal) but read \(readVal)")
    }

    func testUUIDWriteRead() {
        let writeVal: UUID = UUID()
        try? proto.write(writeVal)
        try? transport.flush()

        let newUuid = UUID()
        let readVal: UUID = (try? proto.read()) ?? newUuid
        XCTAssertEqual(writeVal, readVal, "Error with Data, wrote \(writeVal) but read \(readVal)")
    }

    func testStructWriteRead() {
      let msg = "Test Protocol Error"
      let writeVal = TApplicationError(error: .protocolError, message: msg)
      do {
        try writeVal.write(to: proto)
        try? transport.flush()
      } catch let error {
        XCTAssertFalse(true, "Caught Error attempting to write \(error)")
      }

      do {
          let readVal: TApplicationError = try TApplicationError.read(from: proto)
          XCTAssertEqual(readVal.error.thriftErrorCode, writeVal.error.thriftErrorCode, "Error case mismatch, expected \(readVal.error) got \(writeVal.error)")
          let readValMessage = readVal.message ?? "", writeValMessage = writeVal.message ?? ""
          XCTAssertEqual(readVal.message, writeVal.message, "Error message mismatch, expected \(readValMessage) got \(writeValMessage)")
      } catch let error {
        XCTAssertFalse(true, "Caught Error attempting to read \(error)")
      }
    }

    /// A protocol that reads the given JSON text.
    private func makeProto(_ json: String) -> TJSONProtocol {
        transport.reset(readBuffer: json.data(using: .utf8)!)
        return TJSONProtocol(on: transport)
    }

    func testStringEscapesAreDecoded() throws {
        XCTAssertEqual(try makeProto(#""\"\\\/\b\f\n\r\t""#).read() as String,
                       "\"\\/\u{8}\u{C}\n\r\t")
        XCTAssertEqual(try makeProto(#""\u0041\u0001\u00e9\u20AC""#).read() as String,
                       "A\u{1}\u{E9}\u{20AC}")
        // U+1F600 is written as a surrogate pair.
        XCTAssertEqual(try makeProto(#""<\ud83d\ude00>""#).read() as String, "<\u{1F600}>")
    }

    func testStringEscapesRoundTrip() throws {
        var text = "/ \u{7F} \u{E9} \u{20AC} \u{1F600}"
        for value in UInt8(0)..<0x60 {
            text.unicodeScalars.append(UnicodeScalar(value))
        }
        try proto.write(text)
        try transport.flush()
        XCTAssertEqual(try proto.read() as String, text)
    }

    func testMalformedEscapesAreRejected() {
        for json in [#""\x""#, #""\0""#, #""\u12g4""#, #""\u+123""#, #""\ud83d""#,
                     #""\ud83dx""#, #""\ud83d\n""#, #""\ud83d\ud83d""#, #""\ud83d\u0041""#,
                     #""\ude00""#, #""\"#, #""\u12"#] {
            XCTAssertThrowsError(try makeProto(json).read() as String, "accepted \(json)")
        }
    }

    func testNonFiniteDoublesAreWrittenAsTheDefinedStrings() throws {
        // The strings that the protocol defines, as list elements and as map keys.
        try proto.writeListBegin(elementType: .double, size: 3)
        for value in [Double.nan, .infinity, -.infinity] {
            try proto.write(value)
        }
        try proto.writeListEnd()
        XCTAssertEqual(String(data: transport.writeBuffer, encoding: .utf8),
                       #"["dbl",3,"NaN","Infinity","-Infinity"]"#)

        transport.reset()
        proto = TJSONProtocol(on: transport)
        try TMap<Double, Bool>([-.infinity: true]).write(to: proto)
        XCTAssertEqual(String(data: transport.writeBuffer, encoding: .utf8),
                       #"["dbl","tf",1,{"-Infinity":1}]"#)
    }

    func testDoublesRoundTrip() throws {
        let values: TList<Double> = [0, -0.0, 0.1, -1.5e300, .greatestFiniteMagnitude,
                                     .leastNonzeroMagnitude, .infinity, -.infinity]
        try values.write(to: proto)
        let keys = TMap(Dictionary(uniqueKeysWithValues: values.map { ($0, $0.sign == .minus) }
                                                               .filter { $0.0 != 0 }))
        try keys.write(to: proto)
        try transport.flush()
        let readValues = try TList<Double>.read(from: proto)
        XCTAssertEqual(readValues.map { $0.bitPattern }, values.map { $0.bitPattern })
        XCTAssertEqual(try TMap<Double, Bool>.read(from: proto), keys)

        XCTAssertTrue((try makeProto(#""NaN""#).read() as Double).isNaN)
    }

    func testMalformedDoublesAreRejected() {
        for json in ["1e999", "-1e999", "", "-", "1.2.3", "1e", #""1.5""#, #""1e999""#, #""0x1p3""#,
                     #""nan""#, #""Infinity"#, "nan", "Infinity"] {
            XCTAssertThrowsError(try makeProto(json).read() as Double, "accepted \(json)")
        }
    }

    func testUuidFieldsAndContainers() throws {
        // The type name of a uuid is "uid", as in the other languages.
        let id = UUID(uuidString: "00112233-4455-6677-8899-AABBCCDDEEFF")!
        let ids: TList<UUID> = [id]
        try proto.writeStructBegin(name: "S")
        try proto.writeFieldValue(id, name: "id", type: .uuid, id: 1)
        try proto.writeFieldValue(ids, name: "ids", type: .list, id: 2)
        try proto.writeFieldStop()
        try proto.writeStructEnd()
        let text = "00112233-4455-6677-8899-aabbccddeeff"
        XCTAssertEqual(String(data: transport.writeBuffer, encoding: .utf8),
                       #"{"1":{"uid":"\#(text)"},"2":{"lst":["uid",1,"\#(text)"]}}"#)

        try transport.flush()
        _ = try proto.readStructBegin()
        var (_, fieldType, fieldID) = try proto.readFieldBegin()
        XCTAssertEqual(fieldType, .uuid)
        XCTAssertEqual(fieldID, 1)
        XCTAssertEqual(try proto.read() as UUID, id)
        try proto.readFieldEnd()
        (_, fieldType, fieldID) = try proto.readFieldBegin()
        XCTAssertEqual(fieldType, .list)
        XCTAssertEqual(fieldID, 2)
        XCTAssertEqual(try TList<UUID>.read(from: proto), ids)
        try proto.readFieldEnd()
        XCTAssertEqual(try proto.readFieldBegin().1, .stop)
        try proto.readStructEnd()
    }

    func testMalformedUuidsAreRejected() throws {
        let digits = "112233-4455-6677-8899-AABBCCDDEEFF"
        XCTAssertNoThrow(try makeProto("\"00\(digits)\"").read() as UUID)
        for start in ["0x", "+0", "-0", " 0", "0", "000", "g0", ""] {
            XCTAssertThrowsError(try makeProto("\"\(start)\(digits)\"").read() as UUID,
                                 "accepted \(start)\(digits)")
        }
        XCTAssertThrowsError(try makeProto(#""00112233445566778899AABBCCDDEEFF""#).read() as UUID)
    }

    func testProtocolAndTransportAreReleased() throws {
        weak var weakProto: TJSONProtocol?
        weak var weakTransport: TMemoryBufferTransport?
        do {
            let transport = TMemoryBufferTransport(readBuffer: Data(#"["i32",1,5]"#.utf8))
            let proto = TJSONProtocol(on: transport)
            weakProto = proto
            weakTransport = transport
            XCTAssertEqual(try TList<Int32>.read(from: proto), [5])
            try TList<Int32>([5]).write(to: proto)
        }
        XCTAssertNil(weakProto)
        XCTAssertNil(weakTransport)
    }

    func testBase64IsReadInLinearTime() throws {
        // Decoding must not copy the whole text for every four characters.
        let bytes = Data((0..<2_000_000).map { UInt8(truncatingIfNeeded: $0 &* 7) })
        try proto.write(bytes)
        try transport.flush()
        let start = Date()
        XCTAssertEqual(try proto.read() as Data, bytes)
        XCTAssertLessThan(Date().timeIntervalSince(start), 30)
    }

    func testLongValuesTakeFewCalls() throws {
        let text = String(repeating: "Größe: \"5\"\n", count: 1000)
        let data = Data((0..<10_000).map { UInt8(truncatingIfNeeded: $0) })
        let written = CountingTransport()
        try TJSONProtocol(on: written).write(text)
        try TJSONProtocol(on: written).write(data)
        XCTAssertLessThan(written.calls, 10)

        let read = CountingTransport(readBuffer: written.writeBuffer)
        XCTAssertEqual(try TJSONProtocol(on: read).read(), text)
        // The escapes are read one by one.
        XCTAssertLessThan(read.calls, 3 * 2 * 1000 + 10)
        read.calls = 0
        XCTAssertEqual(try TJSONProtocol(on: read).read(), data)
        XCTAssertLessThan(read.calls, 10)
    }

    /// A transport can lend what it has in memory, but it does not have to. That makes no
    /// difference for the value, for an error, or for where the next value begins.
    func testStringsAreTheSameWithEveryTransport() {
        let strings = [
            "", "a", "abc", "Größe 世界 😀", "\\n", "a\\n", "\\na", "a\\\"b\\\\c\\/d", "\\u0041",
            "a\\u00e9b", "\\ud83d\\ude00", "x\\ud83d\\ude00y", "\\ud83d", "\\ud83dx", "\\ud83d\\n",
            "\\ud83d\\u0041", "\\ude00",
            "\\x", "\\u12g4", "\\u12", "\\", "tab\there", String(repeating: "long ", count: 50),
        ]
        for string in strings {
            let quoted = "\"\(string)\""
            for (json, limit) in [(quoted, 1000), (quoted + ",1", 1000), ("\"\(string)", 1000),
                                  (string, 1000), (quoted, string.utf8.count + 1), (quoted, 1)] {
                func result(_ wrap: (TMemoryBufferTransport) -> TTransport) -> String {
                    let memory = TMemoryBufferTransport(readBuffer: Data("[\(json)".utf8))
                    _ = try? memory.read(size: 1)
                    memory.configuration.maxMessageSize = limit
                    let proto = TJSONProtocol(on: wrap(memory))
                    let value = Result { try proto.readJsonString(skipContext: false) }
                    return "\(value), \(memory.bytesRemainingInBuffer) bytes left"
                }
                XCTAssertEqual(result { $0 }, result { PlainTransport($0) },
                               "\(json), at most \(limit)")
            }
        }
    }

    func testBase64WithAndWithoutPadding() throws {
        for (text, bytes) in [("", ""), ("YQ", "a"), ("YQ==", "a"), ("YWI", "ab"), ("YWI=", "ab"),
                              ("YWJj", "abc"), ("YWJjZA==", "abcd"), ("YWJjZGVm", "abcdef")] {
            XCTAssertEqual(try makeProto("\"\(text)\"").read() as Data, Data(bytes.utf8), text)
        }
    }

    func testBase64WriteRead() {
        let writeText = "!testing base64 read and write ..."
        let writeData = writeText.data(using: .utf8)!
        let writeVal = [UInt8](writeData)
        try? proto.writeJsonBase64(bytes: writeVal)
        try? transport.flush()

        var data = Data()
        if let readVal = try? proto.readJsonBase64() {
            data = Data(bytes: readVal, count: readVal.count)
        }
        let readText = String(decoding: data, as: UTF8.self)
        XCTAssertEqual(readText, writeText, "Error message mismatch, expected \(readText) got \(writeText)")
    }

    func testBase64WriteRead2() {
        let writeText = "你好世界 means hello world!"
        let writeData = writeText.data(using: .utf8)!
        let writeVal = [UInt8](writeData)
        try? proto.writeJsonBase64(bytes: writeVal)
        try? transport.flush()

        var data = Data()
        if let readVal = try? proto.readJsonBase64() {
            data = Data(bytes: readVal, count: readVal.count)
        }
        let readText = String(decoding: data, as: UTF8.self)
        XCTAssertEqual(readText, writeText, "Error message mismatch, expected \(readText) got \(writeText)")
    }

}
